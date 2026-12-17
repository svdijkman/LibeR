# Model application operations over lazy session/repository/event ports.
# No Shiny/session object or filesystem implementation is owned here.
.liber_model_service <- function(state, repository, ports) {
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
  diagram_from_event <- function(graph) {
    if (!is.list(graph)) .nm_stop("The visual model payload is invalid.")
    nm_model_diagram(
      compartments = graph$compartments,
      flows = graph$flows,
      parameters = graph$parameters,
      advan = as.integer(graph$advan %||% 6L),
      residual = as.character(graph$residual %||% "additive"),
      covariates = as.character(unlist(graph$covariates %||% character())),
      title = as.character(graph$title %||%
        attr(state$model, "name", exact = TRUE) %||% "Diagram model")
    )
  }
  compile <- ports$compile

  handle <- function(action, event) {
    if (identical(action, "diagram_preview")) {
      return(record("Diagram code preview generated", {
        diagram <- diagram_from_event(event$graph)
        preview <- nm_diagram_preview(diagram)
        state$diagram_candidate <- diagram
        baseline <- if (is.null(state$model)) "" else {
          as.character(state$model$GRAPH$generated$DES %||% "")
        }
        structure(list(
          nonce = as.character(event$nonce %||% format(Sys.time(), "%OS6")),
          preview = list(
            pred = preview$PRED, des = preview$DES, error = preview$ERROR,
            theta = view$rows(preview$THETAS),
            omega = view$rows(preview$OMEGAS),
            sigma = view$rows(preview$SIGMAS)
          ),
          code_changed = nzchar(baseline) && !identical(trimws(baseline), trimws(state$model$DES))
        ), class = "liber_gui_diagram_preview")
      }))
    }
    if (identical(action, "diagram_apply")) {
      return(record("Visual model code generated and applied", {
        diagram <- if (is.list(event$graph)) diagram_from_event(event$graph) else state$diagram_candidate
        if (!inherits(diagram, "nm_model_diagram")) {
          .nm_stop("Preview the diagram before applying generated code.")
        }
        generated <- nm_diagram_generate(
          diagram,
          input = state$model$INPUT %||% c("ID", "TIME", "EVID", "AMT", "CMT", "DV", "MDV"),
          output = state$model$OUTPUT %||% c("PRED", "IPRED", "CWRES")
        )
        compile(generated)
        state$model <- generated
        state$diagram_candidate <- NULL
        state$draft_outputs <- NULL
        state$snapshot <- NULL
        state$run <- NULL
        state$diagnostics <- list()
        reset_lazy_payloads(data = FALSE)
        update_fit(NULL)
        structure(list(), class = "liber_gui_validation")
      }))
    }
    if (identical(action, "validate")) {
      return(record("Model validation completed", {
        if (is.null(state$model)) .nm_stop("Load a model before validation.")
        draft <- .liber_model_from_event(state$model, event)
        compile(draft)
        state$draft_outputs <- nm_model_outputs(draft)
        structure(
          list(
            kind = "model_validation",
            nonce = format(Sys.time(), "%Y%m%d%H%M%OS6"),
            outputs = state$draft_outputs,
            parameters = list(
              theta = view$rows(draft$THETAS),
              omega = view$rows(draft$OMEGAS),
              sigma = view$rows(draft$SIGMAS),
              priors = view$rows(draft$LIK_CONFIG$priors %||% data.frame())
            )
          ),
          class = "liber_gui_validation"
        )
      }))
    }
    if (identical(action, "load_csv")) {
      return(record("Dataset imported", {
        dataset <- repository$read_dataset(
          as.character(event$text %||% ""), "data.csv",
          name = as.character(event$name %||% "Imported dataset")
        )
        state$data <- dataset
        state$snapshot <- NULL
        state$run <- NULL
        state$diagnostics <- list()
        reset_lazy_payloads()
        update_fit(NULL)
        structure(list(), class = "liber_gui_validation")
      }))
    }
    if (identical(action, "control_import")) {
      return(record("NONMEM control stream imported", {
        text <- as.character(event$text %||% "")
        if (!nzchar(text)) .nm_stop("Select a NONMEM control stream.")
        control <- repository$control_read(text)
        project_id <- state$project
        if (is.null(project_id) || isTRUE(event$newProject)) {
          created <- repository$create(as.character(event$projectName %||% control$problem %||% "Imported NONMEM project")
          )
          project_id <- created$id
        }
        imported_data <- state$data
        data_text <- as.character(event$dataText %||% "")
        if (nzchar(data_text)) {
          filename <- tolower(as.character(event$dataName %||% "data.csv"))
          imported_data <- repository$read_dataset(data_text, filename, basename(filename))
        }
        state$project <- project_id
        state$report_design <- saved_report_design(project_id)
        state$model <- control$model
        state$draft_outputs <- NULL
        state$data <- imported_data
        state$snapshot <- repository$save(project_id, control$model, imported_data, NULL,
          label = as.character(event$label %||% control$problem %||% "NONMEM import")
        )
        state$run <- NULL
        state$diagnostics <- list()
        reset_lazy_payloads()
        update_fit(NULL)
        if (length(control$compatibility$warnings)) {
          append_log(paste(control$compatibility$warnings, collapse = " | "), "warning")
        }
        structure(list(), class = "liber_gui_validation")
      }))
    }
    if (identical(action, "library_import")) {
      return(record("LibeRary model imported", {
        repository$require_library()
        library_id <- as.character(event$libraryId %||% "")
        if (!nzchar(library_id)) .nm_stop("Select a LibeRary model.")
        target <- state$project
        if (isTRUE(event$newProject) || is.null(target)) {
          requested_name <- trimws(as.character(event$projectName %||% ""))
          if (nzchar(requested_name)) {
            target <- repository$create(requested_name)$id
          } else target <- paste0("lib_", library_id)
        }
        imported <- repository$library_import(library_id, target, as.character(event$label %||% ""))
        opened <- repository$load(imported$project, imported$version_id)
        state$project <- imported$project
        state$report_design <- saved_report_design(imported$project)
        state$snapshot <- imported$version_id
        state$run <- NULL
        state$model <- opened$model
        state$draft_outputs <- NULL
        state$data <- opened$data
        state$diagnostics <- list()
        reset_lazy_payloads()
        update_fit(NULL)
        structure(list(), class = "liber_gui_validation")
      }))
    }
    if (identical(action, "control_export")) {
      return(record("NONMEM control stream exported", {
        if (is.null(state$model)) .nm_stop("Load a model before exporting a control stream.")
        path <- repository$control_export(state$model, event$name, event$dataPath)
        structure(list(path = path),
                  class = "liber_gui_control_export")
      }))
    }
    if (identical(action, "model_template")) {
      return(record("Model template created", {
        structural <- as.character(event$structuralTemplate %||% "standard")
        state$model <- if (!identical(structural, "standard")) {
          nm_model_template(structural)
        } else {
          .liber_model_template(
            as.integer(event$advan %||% 1L), trans = event$trans,
            n_state = event$nState,
            problem = as.character(event$problem %||% "Template model")
          )
        }
        if (!identical(structural, "standard")) {
          requested_name <- trimws(as.character(event$problem %||% ""))
          if (nzchar(requested_name)) attr(state$model, "name") <- requested_name
        }
        state$draft_outputs <- NULL
        state$snapshot <- if (!!repository$available() && !is.null(state$project)) {
          repository$save(state$project, state$model, state$data, NULL,
            label = as.character(event$label %||% attr(state$model, "name"))
          )
        } else NULL
        state$run <- NULL
        state$diagnostics <- list()
        reset_lazy_payloads(data = FALSE)
        update_fit(NULL)
        structure(list(), class = "liber_gui_validation")
      }))
    }
    if (identical(action, "update_model") || identical(action, "update_parameters")) {
      return(record("Model changes applied", {
        if (is.null(state$model)) .nm_stop("Load a model before editing it.")
        edited <- .liber_model_from_event(state$model, event)
        compile(edited)
        state$model <- edited
        state$draft_outputs <- NULL
        state$snapshot <- NULL
        state$run <- NULL
        state$diagnostics <- list()
        reset_lazy_payloads(data = FALSE)
        update_fit(NULL)
        structure(list(), class = "liber_gui_validation")
      }))
    }
    invisible(NULL)
  }
  list(handle = handle)
}
