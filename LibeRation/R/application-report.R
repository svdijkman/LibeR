# Report application operations over lazy session/repository/event ports.
# No Shiny/session object or filesystem implementation is owned here.
.liber_report_service <- function(state, repository, ports) {
  # These are lazy presentation/event ports, not global session dependencies.
  record <- ports$record
  update_fit <- ports$update_fit
  reset_lazy_payloads <- ports$reset_lazy_payloads
  invalidate_ai_context <- ports$invalidate_ai_context
  start_background <- ports$start_background
  append_log <- ports$append_log
  send_workbench_patch <- ports$send_workbench_patch
  view <- ports$view
  saved_report_design <- repository$saved_report
  report_design_from_event <- function(event) {
    blocks <- lapply(event$blocks %||% list(), function(block) {
      nm_report_block(
        type = as.character(block$type),
        title = as.character(block$title %||% NULL),
        source = as.character(block$source %||% "user"),
        text = as.character(block$text %||% ""),
        run_ids = as.character(unlist(block$run_ids %||% character())),
        elements = as.character(unlist(block$elements %||% character())),
        options = as.list(block$options %||% list()),
        id = as.character(block$id)
      )
    })
    nm_report_design(
      blocks = blocks,
      title = as.character(event$title %||% "LibeRation modelling report"),
      formats = as.character(unlist(event$formats %||% c("docx", "pdf"))),
      style = list(
        filename = as.character(event$name %||% "liberation-report"),
        output_directory = as.character(event$directory %||% "")
      ),
      id = if (nzchar(as.character(event$id %||% ""))) as.character(event$id) else NULL
    )
  }
  knowledge <- ports$knowledge
  publish_document <- ports$publish_document

  handle <- function(action, event) {
    if (identical(action, "ai_context_request")) {
      requested_project <- as.character(event$project %||% "")[[1L]]
      request_id <- as.character(event$requestId %||% "")[[1L]]
      requested_scope <- as.character(event$scope %||% "index")[[1L]]
      requested_question <- as.character(event$question %||% "")[[1L]]
      if (!requested_scope %in% c("index", "results")) requested_scope <- "index"
      cached_context <- state$ai_context
      cache_valid_now <- isTRUE(cached_context$available) &&
        identical(
          as.character(cached_context$project %||% ""), requested_project
        ) &&
        identical(
          as.character(cached_context$scope %||% ""), requested_scope
        ) &&
        identical(
          as.character(cached_context$selected_run %||% ""),
          as.character(state$run %||% "")
        )
      if (!cache_valid_now) {
        start_background(
          "ai_context",
          list(
            workspace_path = repository$path(),
            project = requested_project,
            selected_run = state$run,
            max_runs = if (identical(requested_scope, "results")) 12L else 30L,
            detail = requested_scope,
            question = requested_question
          ),
          label = "Help AI evidence preparation",
          metadata = list(
            success = "Help AI evidence prepared",
            project = requested_project,
            request_id = request_id,
            scope = requested_scope
          )
        )
        return(invisible(NULL))
      }
      context <- tryCatch({
        if (nzchar(requested_project) &&
            !identical(requested_project, as.character(state$project %||% ""))) {
          .nm_stop("The requested Help context is no longer the selected project.")
        }
        cached <- state$ai_context
        cache_valid <- isTRUE(cached$available) &&
          identical(as.character(cached$project %||% ""), requested_project) &&
          identical(as.character(cached$scope %||% ""), requested_scope) &&
          identical(
            as.character(cached$selected_run %||% ""),
            as.character(state$run %||% "")
          )
        if (cache_valid) {
          cached$fit_quality_guide <- knowledge$guide()
          cached$documentation <- knowledge$documentation(
            requested_question
          )
          cached
        } else {
          .liber_project_evidence(
            repository, requested_project, knowledge = knowledge, selected_run = state$run,
            max_runs = if (identical(requested_scope, "results")) 12L else 30L,
            detail = requested_scope, question = requested_question
          )
        }
      }, error = function(error) list(
        available = FALSE, project = requested_project, project_name = "",
        scope = requested_scope, message = conditionMessage(error), run_count = 0L,
        included_runs = 0L, omitted_runs = 0L,
        fit_quality_guide = knowledge$guide(),
        documentation = knowledge$documentation(requested_question),
        runs = list()
      ))
      context$request_id <- request_id
      state$ai_context <- context
      context_useful <- isTRUE(context$available) || length(context$documentation)
      append_log(if (isTRUE(context$available)) {
        paste("Loaded", context$included_runs, "saved run summaries for local Help AI")
      } else if (length(context$documentation)) {
        paste("Loaded installed package documentation for local Help AI")
      } else {
        paste("Help AI project summaries unavailable:", context$message)
      }, if (context_useful) "info" else "error")
      return(invisible(NULL))
    }
    if (identical(action, "report_document")) {
      value <- tryCatch(repository$uploaded_text(event$name, event$data), error = identity)
      if (inherits(value, "error")) {
        append_log(conditionMessage(value), "error")
      } else {
        publish_document(list(
          input_id = "liber_workbench", nonce = as.character(event$nonce %||% ""),
          block_id = as.character(event$blockId),
          name = basename(as.character(event$name)), text = value
        ))
        append_log(paste("Loaded report source", basename(as.character(event$name))), "info")
      }
      return(invisible(NULL))
    }
    if (identical(action, "report_ai_context_request")) {
      requested_project <- as.character(event$project %||% state$project %||% "")[[1L]]
      request_id <- as.character(event$requestId %||% "")[[1L]]
      run_ids <- unique(as.character(unlist(event$runs %||% character())))
      if (!nzchar(requested_project) ||
          !identical(
            requested_project, as.character(state$project %||% "")
          )) {
        append_log(
          "The report evidence request is no longer for the selected project.",
          "error"
        )
        return(invisible(NULL))
      }
      start_background(
        "report_ai_context",
        list(
          workspace_path = repository$path(),
          project = requested_project,
          run_ids = run_ids
        ),
        label = "Report AI evidence preparation",
        metadata = list(
          success = "Report AI evidence prepared",
          project = requested_project,
          request_id = request_id,
          run_ids = run_ids
        )
      )
      return(invisible(NULL))
    }
    if (identical(action, "report_design_save")) {
      return(record("Report workflow saved", {
        if (is.null(state$project)) .nm_stop("Open a project before saving a report workflow.")
        design <- report_design_from_event(event)
        repository$save_report_design(state$project, design)
        state$report_design <- design
        structure(list(), class = "liber_gui_validation")
      }))
    }
    if (identical(action, "report_design_render")) {
      return(record("DOCX/PDF report generated", {
        if (is.null(state$project)) .nm_stop("Open a project before generating a report.")
        design <- report_design_from_event(event)
        repository$save_report_design(state$project, design)
        state$report_design <- design
        name <- as.character(event$name %||% "liberation-report")
        directory <- trimws(as.character(event$directory %||% "")[[1L]])
        if (!nzchar(directory)) {
          directory <- repository$default_report_directory(state$project)
        }
        directory <- repository$expand_path(directory)
        start_background(
          "report_design",
          list(
            design = design, workspace_path = repository$path(),
            project = state$project, directory = directory, name = name
          ),
          label = "DOCX/PDF report",
          metadata = list(
            success = "DOCX/PDF report generated",
            project = state$project
          )
        )
        structure(list(), class = "liber_gui_background_started")
      }))
    }
    if (identical(action, "report")) {
      return(record("Report generated", {
        if (!inherits(state$fit, "nm_fit")) .nm_stop("Run or retrieve an estimation before reporting.")
        name <- gsub("[^A-Za-z0-9_.-]+", "_", as.character(event$name %||% "report"))
        name <- sub("[.]pdf$", "", basename(name), ignore.case = TRUE)
        if (!nzchar(name)) name <- "report"
        directory <- repository$report_directory()
        start_background(
          "report",
          list(
            fit = state$fit,
            file = file.path(directory, paste0(name, ".pdf")),
            sections = as.character(unlist(event$sections %||% c(
              "summary", "parameters", "gof", "eta", "narrative_stub"
            ))),
            vpc = state$diagnostics$vpc
          ),
          label = "Model report",
          metadata = list(success = "Report generated")
        )
        structure(list(), class = "liber_gui_background_started")
      }))
    }
    invisible(NULL)
  }
  list(handle = handle)
}
