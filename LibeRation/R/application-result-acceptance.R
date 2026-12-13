# Background result acceptance keeps original project/run identity checks,
# persistence order and deferred diagnostic/plot payload semantics.
.liber_result_acceptance <- function(state, repository, selection, ports) {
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
  persist_run <- selection$persist_run
  apply_background_result <- function(job) {
    metadata <- job$metadata %||% list()
    operation <- metadata$operation
    result <- job$result
    same_project <- identical(
      as.character(metadata$project %||% ""),
      as.character(state$project %||% "")
    )
    same_run <- is.null(metadata$run) || identical(
      as.character(metadata$run %||% ""),
      as.character(state$run %||% "")
    )
    if (operation %in% c("simulate", "estimate", "estimate_sequence")) {
      run_id <- persist_run(
        result, metadata$label,
        project_id = metadata$project,
        run_model = metadata$model,
        run_data = metadata$data,
        parent_version = metadata$parent_version
      )
      if (same_project) {
        state$result <- result
        if (inherits(result, "nm_fit")) {
          state$run <- run_id
          update_fit(result)
        }
      }
    } else if (operation %in% c("diagnostics", "uncertainty")) {
      saved <- repository$save_diagnostics(metadata$project, metadata$run, result
      )
      invalidate_ai_context()
      if (same_project && same_run) {
        state$diagnostics <- saved
        state$diagnostic_payload <- character()
      }
    } else if (identical(operation, "scm")) {
      version <- repository$save(metadata$project,
        result$final_model, metadata$data, NULL,
        label = metadata$label
      )
      run <- repository$save_run(metadata$project, version, result$final_fit,
        label = paste("SCM", result$final_fit$method),
        model = result$final_model, data = metadata$data
      )
      saved <- repository$save_diagnostics(metadata$project, run, list(scm = result)
      )
      invalidate_ai_context()
      if (same_project) {
        state$model <- result$final_model
        state$draft_outputs <- NULL
        state$snapshot <- version
        state$run <- run
        state$diagnostics <- saved
        reset_lazy_payloads(data = FALSE)
        update_fit(result$final_fit)
        state$result <- result$final_fit
      }
    } else if (identical(operation, "report")) {
      state$report <- result
      state$result <- result
    } else if (identical(operation, "report_design")) {
      state$report <- result
      state$result <- result
    } else if (identical(operation, "gof")) {
      if (same_project && same_run && inherits(state$fit, "nm_fit")) {
        if (!is.null(state$run)) {
          state$diagnostics <- repository$save_diagnostics(state$project, state$run, list(gof = result)
          )
          invalidate_ai_context()
        }
        state$gof_payload <- TRUE
        state$fit_payload <- view$fit(
          state$fit, include_gof = TRUE, gof = result
        )
        send_workbench_patch(
          run = as.character(state$run %||% ""),
          fit = state$fit_payload
        )
      }
    } else if (identical(operation, "hmm")) {
      if (same_project && same_run) {
        state$hmm_payload <- view$hmm(result, available = TRUE)
      }
    } else if (identical(operation, "kalman")) {
      if (same_project && same_run) {
        state$kalman_payload <- view$kalman(result, available = TRUE)
      }
    } else if (identical(operation, "comparison")) {
      if (same_project) {
        for (run_id in as.character(metadata$ids %||% character())) {
          try(repository$save_diagnostics(metadata$project, run_id,
            list(comparison = result$comparison_object)
          ), silent = TRUE)
        }
        invalidate_ai_context()
        state$comparison_open <- TRUE
        state$result <- result
      }
    } else if (identical(operation, "ai_context")) {
      result$request_id <- metadata$request_id
      state$ai_context <- result
    } else if (identical(operation, "report_ai_context")) {
      result$request_id <- metadata$request_id
      state$report_ai_context <- result
    }
    append_log(metadata$success %||% paste(metadata$label, "completed"), "info")
    invisible(result)
  }
  apply_background_result
}
