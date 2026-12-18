# Queue and job IDs are single components of a "queue::job" key. Do not
# index a list with a numeric ID, an NA, a vector or an already-qualified key.
.liber_run_identity <- function(value) {
  if (length(value) != 1L || !is.null(dim(value)) ||
      !(is.character(value) || is.factor(value) || (is.numeric(value) && is.finite(value))) ||
      is.na(value)) return(NULL)
  value <- as.character(value)
  if (!nzchar(trimws(value)) || grepl("::", value, fixed = TRUE) ||
      startsWith(value, ":") || endsWith(value, ":")) return(NULL)
  value
}

# Historical preferences already stored both identities. A bare key alone
# proves nothing about its queue. Keep other queues' records intact, collapse
# identical aliases, and leave contradictory records untouched for review.
.liber_run_context_lookup <- function(contexts, id, queue_id, manual = FALSE) {
  reject <- function() {
    if (manual) .nm_stop("Invalid or conflicting queued job identity. Check the saved job records.")
    NULL
  }
  id <- .liber_run_identity(id)
  queue_id <- .liber_run_identity(queue_id)
  if (is.null(id) || is.null(queue_id)) return(reject())
  key <- .liber_run_context_key(id, queue_id)
  keys <- names(contexts)
  if (anyDuplicated(keys[keys %in% c(key, id)])) return(reject())
  matches <- function(item) {
    is.list(item) && !anyDuplicated(names(item)) &&
      identical(.liber_run_identity(item[["queue_id"]]), queue_id) &&
      identical(.liber_run_identity(item[["job_id"]]), id)
  }
  canonical <- contexts[[key]]
  legacy <- contexts[[id]]
  if (key %in% keys && !matches(canonical)) return(reject())
  migrate <- matches(legacy)
  if (migrate && !is.null(canonical) && !identical(canonical, legacy)) return(reject())
  if (is.null(canonical) && !migrate) {
    # A job with no association on this queue can still be opened directly.
    # A malformed association for this key must not become a direct download.
    if (id %in% keys && (!is.list(legacy) || anyDuplicated(names(legacy)) ||
        is.null(.liber_run_identity(legacy[["queue_id"]])) ||
        !identical(.liber_run_identity(legacy[["job_id"]]), id))) return(reject())
    return(NULL)
  }
  list(key = key, id = id, context = canonical %||% legacy, migrate = migrate)
}

.liber_run_context_update <- function(contexts, match, context) {
  contexts[[match$key]] <- context
  if (match$migrate) contexts[[match$id]] <- NULL
  contexts
}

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
  has_saved_run <- function(context) {
    !is.null(context[["run_id"]]) && !identical(context[["run_id"]], "")
  }
  materialize_job_result <- function(context, q, id) {
    id <- .liber_run_identity(id)
    if (is.null(id) || !is.list(context) || anyDuplicated(names(context)) ||
        is.null(.liber_run_identity(context[["queue_id"]])) ||
        !identical(.liber_run_identity(context[["job_id"]]), id)) {
      .nm_stop("Invalid queued job identity for result import.")
    }
    records <- run_repository$list(context$project)
    existing <- if (nrow(records) && "queue_job_id" %in% names(records)) {
      which(records$entry_type == "run" &
              records$queue_id == context$queue_id &
              records$queue_job_id == context$job_id)
    } else integer()
    if (length(existing) || has_saved_run(context)) {
      # A crash can leave the project committed but the journal unacknowledged.
      # Check both the index and the hydrated snapshot before claiming that run.
      if (length(existing) != 1L ||
          !identical(records$parent_id[[existing]], context$version)) {
        .nm_stop("Saved run does not uniquely match the queued job and model version.")
      }
      run_id <- .liber_run_identity(records$id[[existing]])
      if (is.null(run_id) || (has_saved_run(context) &&
          !identical(.liber_run_identity(context[["run_id"]]), run_id))) {
        .nm_stop("Saved run identity conflicts with the queued job.")
      }
      run <- run_repository$load_version(context$project, run_id)
      if (!identical(run$entry_type, "run") || !identical(run$id, run_id) ||
          !identical(run$project, context$project) ||
          !identical(run$parent_id, context$version) || is.null(run$result) ||
          !identical(run$provenance$queue_id, .liber_run_identity(context$queue_id)) ||
          !identical(run$provenance$queue_job_id, id)) {
        .nm_stop("Saved run payload conflicts with the queued job or model version.")
      }
      context$run_id <- run_id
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
      match <- .liber_run_context_lookup(contexts, jobs$id[[row]], queue_id)
      if (is.null(match)) next
      id <- match$id
      context <- match$context
      if (match$migrate) {
        if (has_saved_run(context)) {
          context <- tryCatch(materialize_job_result(context, q, id), error = identity)
          if (inherits(context, "error")) {
            notify(conditionMessage(context), "error")
            next
          }
        }
        changed <- TRUE
      }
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
      contexts <- .liber_run_context_update(contexts, match, context)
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
