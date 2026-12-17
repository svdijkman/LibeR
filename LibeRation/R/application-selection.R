# Selection application operations over lazy session/repository/event ports.
# No Shiny/session object or filesystem implementation is owned here.
.liber_selection_service <- function(state, repository, ports) {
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
  load_snapshot <- function(project_id, snapshot_id = "latest") {
    opened <- repository$load(project_id, snapshot = snapshot_id)
    state$model <- opened$model
    state$draft_outputs <- NULL
    state$data <- opened$data
    state$project <- opened$project
    state$report_design <- saved_report_design(opened$project)
    state$snapshot <- opened$id
    state$run <- NULL
    state$diagnostics <- list()
    state$result <- structure(list(), class = "liber_gui_validation")
    reset_lazy_payloads()
    invalidate_ai_context()
    update_fit(NULL)
    opened
  }
  load_run <- function(project_id, run_id) {
    opened <- repository$load(project_id, snapshot = run_id)
    records <- repository$list(project_id)
    metadata <- records[records$id == run_id & records$entry_type == "run", , drop = FALSE]
    if (!nrow(metadata)) .nm_stop("The selected item is not a model run.")
    opened$entry_type <- "run"
    opened$parent_id <- opened$parent_id %||% metadata$parent_id[[1L]]
    opened$run_number <- opened$run_number %||% metadata$run_number[[1L]]
    state$model <- opened$model
    state$draft_outputs <- NULL
    state$data <- opened$data
    state$project <- opened$project
    state$report_design <- saved_report_design(opened$project)
    state$snapshot <- opened$parent_id
    state$run <- opened$id
    state$diagnostics <- repository$load_diagnostics(project_id, opened$id)
    state$result <- opened$result
    reset_lazy_payloads()
    update_fit(if (inherits(opened$result, "nm_fit")) opened$result else NULL)
    opened
  }
  persist_run <- function(result, label, project_id = state$project,
                          run_model = state$model, run_data = state$data,
                          parent_version = state$snapshot, select = TRUE) {
    is_simulation <- is.data.frame(result) && "IPRED" %in% names(result)
    if (!repository$available() || is.null(project_id) ||
        (!inherits(result, "nm_fit") && !is_simulation)) return(NULL)
    if (is.null(parent_version)) {
      parent_version <- repository$save(project_id, run_model, run_data, NULL, label = NULL
      )
    }
    id <- repository$save_run(project_id, parent_version, result, label = label,
      model = run_model, data = run_data
    )
    if (identical(project_id, state$project)) invalidate_ai_context()
    if (isTRUE(select) && identical(project_id, state$project)) {
      state$snapshot <- parent_version
      state$run <- id
      state$diagnostics <- list()
      reset_lazy_payloads(data = FALSE)
      if (is_simulation) {
        state$result <- result
        update_fit(NULL)
      }
    }
    id
  }
  ensure_parent_version <- function() {
    if (is.null(state$project)) return(NULL)
    if (is.null(state$snapshot)) {
      state$snapshot <- repository$save(state$project, state$model, state$data, NULL, label = NULL
      )
    }
    state$snapshot
  }

  handle <- function(action, event) {
    if (identical(action, "project_create")) {
      return(record("Project created", {
        if (!repository$available()) .nm_stop("Launch with `workspace` to manage projects.")
        created <- repository$create(as.character(event$name %||% "New project"),
          description = as.character(event$description %||% "")
        )
        initialize <- identical(as.character(event$mode %||% "empty"), "template")
        initial <- tryCatch({
          if (!initialize) {
            NULL
          } else {
            model <- .liber_model_template(
              as.integer(event$advan %||% 4L), trans = event$trans,
              n_state = event$nState,
              problem = as.character(event$problem %||% "Template model")
            )
            source <- as.character(event$dataSource %||% "synthetic")
            data <- if (identical(source, "upload")) {
              text <- as.character(event$text %||% "")
              if (!nzchar(text)) .nm_stop("Select a dataset file for the initial model version.")
              filename <- tolower(as.character(event$fileName %||% "dataset.csv"))
              dataset <- repository$read_dataset(text, filename,
                basename(as.character(event$fileName %||% "Uploaded dataset")))
              dataset
            } else {
              .liber_builtin_dataset(
                model, as.character(event$example %||% "theophylline"),
                as.integer(event$nSubjects %||% 10L)
              )
            }
            snapshot <- repository$save(created$id, model, data, NULL,
              label = as.character(event$label %||% attr(model, "name"))
            )
            list(model = model, data = data, snapshot = snapshot)
          }
        }, error = function(error) {
          try(repository$delete(created$id), silent = TRUE)
          stop(error)
        })
        state$project <- created$id
        invalidate_ai_context()
        state$report_design <- NULL
        state$snapshot <- initial$snapshot %||% NULL
        state$run <- NULL
        state$diagnostics <- list()
        state$model <- initial$model %||% NULL
        state$draft_outputs <- NULL
        state$data <- initial$data %||% NULL
        reset_lazy_payloads()
        update_fit(NULL)
        structure(list(), class = "liber_gui_validation")
      }))
    }
    if (identical(action, "project_save")) {
      return(record("New model version saved", {
        if (!repository$available() || is.null(state$project)) {
          .nm_stop("Create or open a project before saving a version.")
        }
        if (is.null(state$model)) .nm_stop("Create or load a model before saving a version.")
        state$snapshot <- repository$save(state$project, state$model, state$data, NULL,
          label = as.character(event$label %||% "")
        )
        state$run <- NULL
        state$diagnostics <- list()
        reset_lazy_payloads(data = FALSE)
        update_fit(NULL)
        structure(list(), class = "liber_gui_validation")
      }))
    }
    if (identical(action, "project_open")) {
      return(record("Project version opened", {
        if (!repository$available()) .nm_stop("Launch with `workspace` to open projects.")
        project_id <- as.character(event$id)
        records <- repository$list(project_id)
        versions <- records[records$entry_type == "version", , drop = FALSE]
        if (!nrow(versions)) {
          state$project <- project_id
          state$report_design <- saved_report_design(project_id)
          state$snapshot <- NULL
          state$run <- NULL
          state$model <- NULL
          state$draft_outputs <- NULL
          state$data <- NULL
          state$diagnostics <- list()
          reset_lazy_payloads()
          invalidate_ai_context()
          update_fit(NULL)
          structure(list(), class = "liber_gui_validation")
        } else {
          opened <- load_snapshot(
            project_id, as.character(event$snapshot %||% versions$id[[1L]])
          )
          opened$result %||% structure(list(), class = "liber_gui_validation")
        }
      }))
    }
    if (identical(action, "run_open")) {
      return(record("Model run opened", {
        if (!repository$available()) .nm_stop("Launch with `workspace` to open runs.")
        opened <- load_run(as.character(event$id %||% state$project), as.character(event$run))
        opened$result
      }))
    }
    if (identical(action, "project_copy")) {
      return(record("Model version copied", {
        if (!repository$available()) .nm_stop("Launch with `workspace` to copy versions.")
        project_id <- as.character(event$id %||% state$project)
        source <- repository$load(project_id,
          as.character(event$snapshot %||% state$snapshot %||% "latest")
        )
        copied_model <- source$model
        if (isTRUE(event$updateInits)) {
          fitted <- if (inherits(source$result, "nm_fit")) source$result else state$fit
          if (!inherits(fitted, "nm_fit")) {
            .nm_stop("No estimation result is available to update initial values.")
          }
          if (length(fitted$theta) != nrow(copied_model$THETAS) ||
              length(fitted$sigma) != nrow(copied_model$SIGMAS) ||
              length(fitted$omega) != nrow(copied_model$OMEGAS)) {
            .nm_stop("The fitted parameters do not match the source model version.")
          }
          copied_model$THETAS$Value <- fitted$theta
          copied_model$SIGMAS$Value <- fitted$sigma
          copied_model$OMEGAS$Value <- fitted$omega
        }
        state$snapshot <- repository$save(project_id, copied_model, source$data, NULL,
          label = paste(source$label, "copy")
        )
        load_snapshot(project_id, state$snapshot)
        structure(list(), class = "liber_gui_validation")
      }))
    }
    if (identical(action, "project_compare")) {
      return(record("Run comparison started", {
        if (!repository$available() || is.null(state$project)) {
          .nm_stop("Open a workspace project before comparing runs.")
        }
        ids <- unique(as.character(unlist(
          event$runs %||% event$snapshots %||% character()
        )))
        if (length(ids) != 2L) {
          .nm_stop("Select exactly two estimation runs to compare.")
        }
        start_background(
          "comparison",
          list(
            workspace_path = repository$path(),
            project = state$project,
            ids = ids
          ),
          label = "Run comparison",
          metadata = list(
            success = "Estimation runs compared",
            project = state$project, ids = ids
          )
        )
        state$comparison_open <- TRUE
        structure(list(), class = "liber_gui_background_started")
      }))
    }
    if (identical(action, "project_compare_sync")) {
      return(record("Estimation runs compared", {
        if (!repository$available() || is.null(state$project)) {
          .nm_stop("Open a workspace project before comparing runs.")
        }
        ids <- unique(as.character(unlist(event$runs %||% event$snapshots %||% character())))
        if (length(ids) != 2L) .nm_stop("Select exactly two estimation runs to compare.")
        entries <- lapply(ids, function(id) repository$load(state$project, id))
        fits <- lapply(entries, `[[`, "result")
        if (any(!vapply(fits, inherits, logical(1), "nm_fit"))) {
          .nm_stop("Both selected runs must contain estimation results.")
        }
        labels <- make.unique(vapply(entries, function(entry) entry$label, character(1)))
                gof_frames <- lapply(fits, nm_gof)
                parameter_vector <- function(fit) {
                  .liber_fit_parameter_values(fit)
                }
        vectors <- lapply(fits, parameter_vector)
        parameter_names <- unique(unlist(lapply(vectors, names), use.names = FALSE))
        parameters <- data.frame(Parameter = parameter_names, stringsAsFactors = FALSE)
        for (i in seq_along(vectors)) {
          parameters[[labels[[i]]]] <- unname(vectors[[i]][parameter_names])
          covariance <- fits[[i]]$covariance
          if (!is.null(covariance$se)) {
            parameters[[paste(labels[[i]], "SE")]] <- unname(covariance$se[parameter_names])
            parameters[[paste(labels[[i]], "RSE")]] <- unname(covariance$rse[parameter_names])
          }
        }
        gof_summary <- function(fit, gof) {
          observed <- gof$EVID == 0L & gof$MDV == 0L & is.finite(gof$DV)
          gof <- gof[observed, , drop = FALSE]
          n_parameters <- sum(!fit$model$THETAS$FIX) +
            sum(!fit$model$SIGMAS$FIX) + sum(!fit$model$OMEGAS$FIX)
          n_observations <- nrow(gof)
          c(
            `Reported objective` = fit$objective,
            OFV = if (.nm_fit_likelihood_comparable(fit)) {
              fit$objective
            } else NA_real_,
            AIC = if (.nm_fit_likelihood_comparable(fit)) {
              fit$objective + 2 * n_parameters
            } else NA_real_,
            BIC = if (.nm_fit_likelihood_comparable(fit)) {
              fit$objective + log(max(1, n_observations)) * n_parameters
            } else NA_real_,
            `Free parameters` = n_parameters,
            Observations = n_observations,
            `Population RMSE` = sqrt(mean((gof$DV - gof$PRED)^2, na.rm = TRUE)),
            `Individual RMSE` = sqrt(mean((gof$DV - gof$IPRED)^2, na.rm = TRUE)),
            `Mean WRES` = mean(gof$WRES, na.rm = TRUE),
            `SD WRES` = stats::sd(gof$WRES, na.rm = TRUE),
            `Mean IWRES` = mean(gof$IWRES, na.rm = TRUE),
            `SD IWRES` = stats::sd(gof$IWRES, na.rm = TRUE),
            `Mean CWRES` = mean(gof$CWRES, na.rm = TRUE),
            `SD CWRES` = stats::sd(gof$CWRES, na.rm = TRUE)
          )
        }
        summaries <- Map(gof_summary, fits, gof_frames)
        metric_names <- unique(unlist(lapply(summaries, names), use.names = FALSE))
        gof <- data.frame(Metric = metric_names, stringsAsFactors = FALSE)
        for (i in seq_along(summaries)) {
          gof[[labels[[i]]]] <- unname(summaries[[i]][metric_names])
        }
        runs <- data.frame(
          Run = labels,
          Method = vapply(fits, function(fit) fit$method, character(1)),
          Objective = vapply(fits, function(fit) fit$objective, numeric(1)),
          Convergence = vapply(fits, function(fit) fit$convergence, integer(1)),
          stringsAsFactors = FALSE
        )
        plots <- list(gof = unname(Map(function(label, frame) {
          list(
            label = label,
            fit = list(
              available = TRUE, gof_loaded = TRUE,
              gof = view$rows(frame, 5000L)
            )
          )
        }, labels, gof_frames)))
        run_diagnostics <- lapply(ids, function(id) {
          repository$load_diagnostics(state$project, id)
        })
        for (kind in c("vpc", "vpc_categorical", "vpc_count", "vpc_tte",
                       "vpc_competing",
                       "vpc_recurrent", "npde", "npc")) {
          if (all(vapply(run_diagnostics, function(item) !is.null(item[[kind]]), logical(1)))) {
            plots[[kind]] <- unname(Map(function(label, item) {
              list(label = label, result = view$result(item[[kind]]))
            }, labels, run_diagnostics))
          }
        }
        state$comparison_open <- TRUE
        structure(
          list(
            id = paste0(format(Sys.time(), "%Y%m%d%H%M%OS3"), "-", sample.int(999999L, 1L)),
            parameters = parameters, gof = gof, runs = runs, plots = plots
          ),
          class = "liber_gui_comparison"
        )
      }))
    }
    if (identical(action, "project_delete_snapshot")) {
      return(record("Model version deleted", {
        if (!repository$available()) .nm_stop("Launch with `workspace` to delete versions.")
        project_id <- as.character(event$id %||% state$project)
        repository$delete_snapshot(project_id, as.character(event$snapshot))
        remaining <- repository$list(project_id)
        remaining <- remaining[remaining$entry_type == "version", , drop = FALSE]
        if (nrow(remaining)) {
          load_snapshot(project_id, remaining$id[[1L]])
        } else {
          state$snapshot <- NULL
          state$run <- NULL
          state$model <- NULL
          state$draft_outputs <- NULL
          state$data <- NULL
          state$diagnostics <- list()
          reset_lazy_payloads()
          update_fit(NULL)
        }
        structure(list(), class = "liber_gui_validation")
      }))
    }
    if (identical(action, "project_delete_run")) {
      return(record("Model run deleted", {
        if (!repository$available()) .nm_stop("Launch with `workspace` to delete runs.")
        project_id <- as.character(event$id %||% state$project)
        repository$delete_snapshot(project_id, as.character(event$run))
        state$run <- NULL
        state$diagnostics <- list()
        reset_lazy_payloads(data = FALSE)
        if (!is.null(state$snapshot)) load_snapshot(project_id, state$snapshot)
        structure(list(), class = "liber_gui_validation")
      }))
    }
    if (identical(action, "project_delete")) {
      return(record("Project deleted", {
        if (!repository$available()) .nm_stop("Launch with `workspace` to delete projects.")
        if (!identical(as.character(event$confirmation %||% ""), "YES")) {
          .nm_stop('Type "YES" in the confirmation field before deleting a project.')
        }
        repository$delete(as.character(event$id %||% state$project))
        invalidate_ai_context()
        state$project <- NULL
        state$report_design <- NULL
        state$snapshot <- NULL
        state$run <- NULL
        state$model <- NULL
        state$draft_outputs <- NULL
        state$data <- NULL
        state$diagnostics <- list()
        reset_lazy_payloads()
        update_fit(NULL)
        structure(list(), class = "liber_gui_validation")
      }))
    }
    invisible(NULL)
  }
  list(handle = handle, load_snapshot = load_snapshot, load_run = load_run,
       persist_run = persist_run, ensure_parent = ensure_parent_version)
}
