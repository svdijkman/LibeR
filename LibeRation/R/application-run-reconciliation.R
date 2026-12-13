# Headless completed-job reconciliation and workspace import.
# Durable run storage, client context persistence, queue result retrieval, time,
# notifications and presentation invalidation are explicit ports. Construction
# never invokes a port or accesses a reactive value.
.liber_run_reconciliation_service <- function(
    run_repository, context_store, wall_time = Sys.time,
    notify = function(message, level) invisible(NULL),
    on_import = function(context) invisible(NULL)) {
  for (name in c("list", "load_version", "save_run")) {
    if (!is.function(run_repository[[name]])) {
      .nm_stop("Run repository must provide ", name, "().")
    }
  }
  for (name in c("get", "set", "save")) {
    if (!is.function(context_store[[name]])) {
      .nm_stop("Run context store must provide ", name, "().")
    }
  }
  if (!is.function(wall_time) || !is.function(notify) || !is.function(on_import)) {
    .nm_stop("Run reconciliation clock and event adapters must be functions.")
  }
  materialize_job_result <- function(context, q, id) {
    records <- run_repository$list(context$project)
    existing <- if (nrow(records) && "queue_job_id" %in% names(records)) {
      which(records$entry_type == "run" &
              records$queue_id == context$queue_id &
              records$queue_job_id == context$job_id)
    } else integer()
    if (length(existing)) {
      context$run_id <- as.character(records$id[[existing[[1L]]]])
      context$materialize_error <- NULL
      context$materialize_attempted_at <- NULL
      return(context)
    }
    result <- q$result(id)
    source <- run_repository$load_version(context$project, context$version)
    run_model <- context$model %||% if (inherits(result, "nm_fit")) {
      result$model
    } else source$model
    run_data <- context$data %||% if (inherits(result, "nm_fit")) {
      result$data
    } else source$data
    context$run_id <- run_repository$save_run(
      context$project, context$version, result,
      label = context$label, model = run_model, data = run_data,
      queue_id = context$queue_id, queue_job_id = context$job_id
    )
    on_import(context)
    context$materialize_error <- NULL
    context$materialize_attempted_at <- NULL
    context
  }
  materialization_due <- function(context, at = wall_time()) {
    if (!identical(as.character(context$status %||% ""), "completed") ||
        nzchar(as.character(context$run_id %||% ""))) return(FALSE)
    attempted <- suppressWarnings(as.POSIXct(
      as.character(context$materialize_attempted_at %||% NA_character_),
      format = "%Y-%m-%dT%H:%M:%OSZ", tz = "UTC"
    ))
    is.na(attempted) || as.numeric(difftime(at, attempted, units = "secs")) >= 30
  }
  reconcile_job_results <- function(jobs, q, queue_id) {
    if (is.null(q) || !nrow(jobs) ||
        !all(c("id", "status") %in% names(jobs))) return(invisible(FALSE))
    contexts <- context_store$get()
    changed <- FALSE
    for (row in seq_len(nrow(jobs))) {
      id <- as.character(jobs$id[[row]])
      key <- .liber_run_context_key(id, queue_id)
      # Keep the legacy bare-id fallback. Namespace migration remains tied to
      # an actual state change, exactly as in the original workbench controller.
      context <- contexts[[key]] %||% contexts[[id]]
      if (is.null(context)) next
      status <- as.character(jobs$status[[row]])
      if (!identical(as.character(context$status %||% ""), status)) {
        context$status <- status
        changed <- TRUE
      }
      if (materialization_due(context) &&
          nzchar(as.character(context$project %||% "")) &&
          nzchar(as.character(context$version %||% ""))) {
        context$materialize_attempted_at <- format(
          wall_time(), "%Y-%m-%dT%H:%M:%OS3Z", tz = "UTC"
        )
        materialized <- tryCatch(
          materialize_job_result(context, q, id), error = identity
        )
        if (inherits(materialized, "error")) {
          message <- conditionMessage(materialized)
          if (!identical(as.character(context$materialize_error %||% ""), message)) {
            notify(
              paste("Completed job could not yet be saved as a model run:", message),
              "error"
            )
          }
          context$materialize_error <- message
          changed <- TRUE
        } else {
          context <- materialized
          changed <- TRUE
          notify(paste("Saved completed queued run", context$label), "info")
        }
      }
      contexts[[key]] <- context
      if (!identical(key, id)) contexts[[id]] <- NULL
    }
    if (changed) {
      context_store$set(contexts)
      context_store$save()
    }
    invisible(changed)
  }
  list(
    materialize = materialize_job_result,
    reconcile = reconcile_job_results,
    due = materialization_due
  )
}
