# Diagnostic application operations over lazy session/repository/event ports.
# No Shiny/session object or filesystem implementation is owned here.
.liber_diagnostic_service <- function(state, repository, ports) {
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

  handle <- function(action, event) {
    if (identical(action, "load_payload")) {
      kind <- tolower(as.character(event$kind %||% ""))
      if (identical(kind, "data")) {
        state$data_payload <- !is.null(state$data)
      } else if (identical(kind, "gof")) {
        if (inherits(state$fit, "nm_fit")) {
          if (!is.null(state$diagnostics$gof)) {
            state$gof_payload <- TRUE
            state$fit_payload <- view$fit(
              state$fit, include_gof = TRUE,
              gof = state$diagnostics$gof
            )
            send_workbench_patch(
              run = as.character(state$run %||% ""),
              fit = state$fit_payload
            )
            return(invisible(NULL))
          } else {
            start_background(
              "gof", list(fit = state$fit),
              label = "Goodness-of-fit preparation",
              metadata = list(
                success = "Loaded GOF view data",
                project = state$project, run = state$run
              )
            )
            return(invisible(NULL))
          }
        }
      } else if (identical(kind, "hmm")) {
        if (!inherits(state$fit, "nm_fit") || is.null(state$model$HMM_CONFIG)) {
          append_log("Open a fitted hidden Markov model before loading HMM results.", "error")
          return(invisible(NULL))
        }
        start_background(
          "hmm", list(fit = state$fit),
          label = "HMM state decoding",
          metadata = list(
            success = "Loaded HMM view data",
            project = state$project, run = state$run
          )
        )
        return(invisible(NULL))
      } else if (identical(kind, "kalman")) {
        if (!inherits(state$fit, "nm_fit") || is.null(state$model$KALMAN_CONFIG)) {
          append_log("Open a fitted linear state-space model before loading state estimates.", "error")
          return(invisible(NULL))
        }
        start_background(
          "kalman", list(fit = state$fit),
          label = "State-space decoding",
          metadata = list(
            success = "Loaded KALMAN view data",
            project = state$project, run = state$run
          )
        )
        return(invisible(NULL))
      } else if (kind %in% c("vpc", "npc", "npde", "vpc_categorical", "vpc_count",
                            "vpc_tte", "vpc_competing", "vpc_recurrent",
                            "bootstrap", "profile", "sir", "ppc", "waic",
                            "psis_loo", "scm") &&
                 !is.null(state$diagnostics[[kind]])) {
        state$diagnostic_payload <- unique(c(state$diagnostic_payload, kind))
        prepared <- view$diagnostics(
          state$diagnostics, payload = kind
        )
        patch <- list(available = prepared$available)
        patch[[kind]] <- prepared[[kind]]
        send_workbench_patch(
          run = as.character(state$run %||% ""),
          diagnostics = patch
        )
        return(invisible(NULL))
      }
      append_log(paste("Loaded", toupper(kind), "view data"), "info")
      return(invisible(NULL))
    }
    if (identical(action, "run_diagnostic")) {
      return(record("Selected diagnostics completed and saved", {
        if (!inherits(state$fit, "nm_fit") || is.null(state$run)) {
          .nm_stop("Open a saved estimation run before running diagnostics.")
        }
        start_background(
          "diagnostics",
          list(fit = state$fit, options = as.list(event)),
          label = "Model diagnostics",
          metadata = list(
            success = "Selected diagnostics completed and saved",
            project = state$project, run = state$run
          )
        )
        structure(list(), class = "liber_gui_background_started")
      }, update_result = FALSE))
    }
    if (identical(action, "run_uncertainty")) {
      return(record("Uncertainty analyses completed and saved", {
        if (!inherits(state$fit, "nm_fit") || is.null(state$run)) {
          .nm_stop("Open a saved estimation run before running uncertainty analyses.")
        }
        start_background(
          "uncertainty",
          list(fit = state$fit, options = as.list(event)),
          label = "Uncertainty analysis",
          metadata = list(
            success = "Uncertainty analyses completed and saved",
            project = state$project, run = state$run
          )
        )
        structure(list(), class = "liber_gui_background_started")
      }, update_result = FALSE))
    }
    if (identical(action, "run_scm")) {
      return(record("Stepwise covariate modelling completed", {
        if (!inherits(state$fit, "nm_fit") || is.null(state$project)) {
          .nm_stop("Open an estimation run before starting SCM.")
        }
        start_background(
          "scm",
          list(fit = state$fit, options = as.list(event)),
          label = "Stepwise covariate modelling",
          metadata = list(
            success = "Stepwise covariate modelling completed",
            project = state$project, run = state$run,
            data = state$data,
            label = as.character(event$label %||% "SCM model")
          )
        )
        structure(list(), class = "liber_gui_background_started")
      }, update_result = FALSE))
    }
    invisible(NULL)
  }
  list(handle = handle)
}
