# The journal owns associations only. The typed job payload remains in the
# intent repository until the queue acknowledgement has been committed.
.liber_job_journal_path <- function(workspace) {
  file.path(.nm_workspace_path(workspace), ".liberation", "pending-jobs.rds")
}

.liber_job_records <- function(contexts, legacy = FALSE) {
  fields <- c(
    "queue_id", "job_id", "project", "version", "label", "type", "method",
    "status", "run_id", "submission_key", "submission_created",
    "submission_attempted_at", "submission_error", "idempotency_key",
    "materialize_attempted_at", "materialize_error"
  )
  scalar <- function(x) !is.null(.liber_run_identity(x))
  valid <- function(item) {
    if (!is.list(item) || anyDuplicated(names(item)) ||
        !scalar(item[["queue_id"]])) return(FALSE)
    if (identical(item[["status"]], "submitting")) {
      key <- item[["submission_key"]]
      return(identical(item[["job_id"]] %||% "", "") && scalar(key) &&
               grepl("^liberation-[a-f0-9]{64}$", key))
    }
    scalar(item[["job_id"]])
  }
  if (!is.list(contexts)) .nm_stop("Invalid pending job collection.")
  if (!length(contexts)) return(list())
  if (is.null(names(contexts)) || anyNA(names(contexts)) ||
      any(!nzchar(names(contexts))) || anyDuplicated(names(contexts))) {
    .nm_stop("Pending jobs need unique context keys.")
  }
  ok <- vapply(contexts, valid, logical(1))
  if (!legacy && !all(ok)) .nm_stop("Invalid pending job identity.")
  # Exclude invalid identities when migrating historical client preferences.
  # Only durable fields are carried over. In particular, exclude model and data.
  lapply(contexts[ok], function(item) item[intersect(names(item), fields)])
}

.liber_job_journal_publish <- function(path, jobs) {
  .nm_workspace_atomic_save(list(
    schema = "liberation.pending-jobs", version = 1L, jobs = jobs,
    sha256 = digest::digest(jobs, algo = "sha256", serialize = TRUE)
  ), path)
}

# The caller holds the workspace journal lock through read, merge and publish.
.liber_job_journal_load <- function(workspace) {
  path <- .liber_job_journal_path(workspace)
  previous <- paste0(path, ".previous")
  if (!file.exists(path) && file.exists(previous)) {
    # Repair the rotation before starting another publish. Otherwise the
    # publisher could discard the last readable copy as an obsolete backup.
    if (!file.rename(previous, path)) .nm_stop("Unable to restore pending job journal.")
  }
  if (file.exists(path)) {
    value <- tryCatch(readRDS(path), error = function(error) NULL)
    if (!is.list(value) || !identical(value$schema, "liberation.pending-jobs") ||
        !identical(value$version, 1L) || !is.list(value$jobs) ||
        !identical(value$sha256, digest::digest(value$jobs, algo = "sha256", serialize = TRUE))) {
      .nm_stop("Pending job journal failed integrity validation. Restore it from backup.")
    }
    return(.liber_job_records(value$jobs))
  }
  # Journal first. If migration is interrupted before preferences are rewritten,
  # even an empty journal takes precedence over the old pending_jobs field.
  preferences <- .liber_client_preferences_read(workspace)
  if (is.null(preferences$pending_jobs)) return(list())
  jobs <- .liber_job_records(preferences$pending_jobs, legacy = TRUE)
  .liber_job_journal_publish(path, jobs)
  jobs
}

.liber_job_journal_read <- function(workspace) {
  lock <- .nm_workspace_lock(workspace, "pending-jobs")
  on.exit(.nm_workspace_unlock(lock), add = TRUE)
  .liber_job_journal_load(workspace)
}

.liber_job_journal <- function(workspace, initial) {
  previous <- .liber_job_records(initial)
  function(contexts) {
    current <- .liber_job_records(contexts)
    keys <- union(names(previous), names(current))
    changes <- keys[!vapply(keys, function(key) {
      identical(previous[[key]], current[[key]])
    }, logical(1))]
    if (!length(changes)) return(invisible(NULL))
    lock <- .nm_workspace_lock(workspace, "pending-jobs")
    on.exit(.nm_workspace_unlock(lock), add = TRUE)
    jobs <- .liber_job_journal_load(workspace)
    # Merge independent sessions by key. Never revert another client's
    # acknowledgement, completion or migration with an older snapshot.
    for (key in changes) {
      if (!identical(jobs[[key]], previous[[key]]) &&
          !identical(jobs[[key]], current[[key]])) {
        .nm_stop("Pending job was changed by another session. Reopen the workspace.")
      }
      jobs[[key]] <- current[[key]]
    }
    .liber_job_journal_publish(.liber_job_journal_path(workspace), jobs)
    previous <<- current
    invisible(NULL)
  }
}
