# The queue reserves a launch under the metadata lock. The scheduler adapter
# writes an independent receipt before constructing its process handle. No
# queue lock is held across an external command or a worker's publication.
.ls_scheduler_pending <- function(metadata) {
  identical(metadata$scheduler_state, "SUBMISSION_UNCONFIRMED") &&
    !nzchar(metadata$scheduler_job_id %||% "")
}

.ls_scheduler_reserved <- function(metadata) {
  .ls_scheduler_pending(metadata) || nzchar(metadata$scheduler_job_id %||% "")
}

# Only errors known to precede the scheduler command can finish a launch as
# failed. Treat unforeseen adapter errors as uncertain by default.
.ls_before_scheduler_send <- function(expr) {
  tryCatch(expr, error = function(error) {
    class(error) <- c("liberties_not_submitted", class(error))
    stop(error)
  })
}

.ls_scheduler_begin <- function(job_dir, executor, legacy = FALSE) {
  .ls_with_job_lock(job_dir, function() {
    metadata <- .ls_read_meta(job_dir)
    # A legacy compute worker can already be running without an allocation ID.
    # Only a fresh queued job may pass through here to an actual launch.
    eligible <- identical(metadata$status, "queued") ||
      (legacy && identical(metadata$status, "running"))
    if (!eligible || .ls_scheduler_reserved(metadata)) return(NULL)
    if (.ls_scheduler_has_receipt(job_dir)) {
      .ls_stop("Unexpected scheduler receipt. Automatic resubmission is disabled.")
    }
    if (!identical(metadata$executor, executor$type)) {
      .ls_stop("Restore the original scheduler executor before submitting this job.")
    }
    metadata$scheduler_backend <- executor$type
    metadata$scheduler_queue <- if (executor$type == "slurm") executor$partition else executor$queue
    metadata$scheduler_job_name <- .ls_scheduler_job_name(executor, metadata)
    metadata$scheduler_submitted <- if (legacy) metadata$submitted else .ls_now()
    metadata$scheduler_state <- "SUBMISSION_UNCONFIRMED"
    if (identical(metadata$status, "queued")) {
      metadata$error <- paste0(
        "Scheduler acceptance unconfirmed for ", metadata$scheduler_job_name,
        ". Automatic resubmission is disabled. Check scheduler history before reconciliation."
      )
    }
    .ls_write_meta(job_dir, metadata)
    metadata
  })
}

.ls_scheduler_receipt_path <- function(job_dir) file.path(job_dir, "scheduler-receipt.rds")

.ls_scheduler_has_receipt <- function(job_dir) {
  path <- .ls_scheduler_receipt_path(job_dir)
  file.exists(path) || file.exists(paste0(path, ".previous"))
}

.ls_scheduler_binding <- function(metadata) {
  metadata[c("id", "user", "payload_object_sha256", "executor", "scheduler_backend",
             "scheduler_queue", "scheduler_job_name", "scheduler_submitted", "requested_cores")]
}

.ls_scheduler_valid_id <- function(id) {
  is.character(id) && length(id) == 1L && !is.na(id) &&
    grepl("^[1-9][0-9]{0,127}$", id)
}

.ls_scheduler_receipt <- function(job_dir, metadata, launch) {
  if (.ls_scheduler_has_receipt(job_dir) ||
      !.ls_scheduler_valid_id(launch$scheduler_job_id) ||
      !identical(metadata$scheduler_backend, launch$scheduler_backend)) {
    .ls_stop("Scheduler acknowledgement does not match this submission.")
  }
  receipt <- list(
    schema = "liberties.scheduler.receipt", version = 1L,
    binding = .ls_scheduler_binding(metadata),
    scheduler_job_id = launch$scheduler_job_id, profile = launch$profile,
    script_sha256 = launch$script_sha256
  )
  .ls_atomic_save_rds(receipt, .ls_scheduler_receipt_path(job_dir))
}

# Called under the job lock with freshly read metadata. Never replace a worker
# outcome or error with the submitter's older copy of the job.
.ls_scheduler_publish_locked <- function(job_dir, metadata) {
  if (!.ls_scheduler_pending(metadata) || !.ls_scheduler_has_receipt(job_dir)) {
    return(metadata)
  }
  receipt <- .ls_read_rds(.ls_scheduler_receipt_path(job_dir))
  if (!is.list(receipt) ||
      !identical(receipt$schema, "liberties.scheduler.receipt") ||
      !identical(receipt$version, 1L) ||
      !identical(receipt$binding, .ls_scheduler_binding(metadata)) ||
      !.ls_scheduler_valid_id(receipt$scheduler_job_id) ||
      !is.character(receipt$profile) || length(receipt$profile) != 1L ||
      is.na(receipt$profile) || !is.character(receipt$script_sha256) ||
      length(receipt$script_sha256) != 1L ||
      !grepl("^[0-9a-f]{64}$", receipt$script_sha256)) {
    .ls_stop("Invalid scheduler receipt for this submission. No launch was retried.")
  }
  metadata$scheduler_job_id <- receipt$scheduler_job_id
  metadata$scheduler_profile <- receipt$profile
  metadata$scheduler_script_sha256 <- receipt$script_sha256
  metadata$scheduler_state <- "SUBMITTED"
  if (identical(metadata$status, "queued")) metadata$error <- ""
  .ls_write_meta(job_dir, metadata)
  metadata
}

.ls_scheduler_recover <- function(job_dir, metadata, executor = NULL) {
  # Earlier releases wrote a wrapper before sending but no durable intent.
  # A running scheduler job is already evidence of a remote worker, even
  # after the worker has removed its claim or the wrapper is unavailable.
  if (!is.null(executor) &&
      !.ls_scheduler_reserved(metadata) &&
      (metadata$executor %||% "") %in% c("slurm", "grid_engine") &&
      (identical(metadata$status, "running") ||
       (identical(metadata$status, "queued") && file.exists(file.path(job_dir, "scheduler-job.sh"))))) {
    metadata <- .ls_scheduler_begin(job_dir, executor, legacy = TRUE) %||% .ls_read_meta(job_dir)
  }
  if (!.ls_scheduler_pending(metadata) || !.ls_scheduler_has_receipt(job_dir)) {
    return(metadata)
  }
  .ls_with_job_lock(job_dir, function() {
    .ls_scheduler_publish_locked(job_dir, .ls_read_meta(job_dir))
  })
}

#' Reconcile an unconfirmed Slurm or Grid Engine submission
#'
#' Local operator action only. Stop all submitting supervisors and wait for any
#' submission command to finish. Independently verify ownership, job name,
#' script, submission time and allocation in scheduler history. Supply the
#' verified ID or explicitly confirm that the scheduler never accepted the job.
#' An absent job in the live queue alone is insufficient evidence.
#'
#' @param queue The original local queue with its original scheduler executor.
#' @param id Durable LibeRties job identifier.
#' @param scheduler_job_id Verified positive decimal scheduler ID as a string.
#' @param confirmed_absent Set to TRUE only after confirming non-acceptance.
#' @param user Tenant owning this job.
#' @return Updated job metadata, invisibly. No external command is issued.
#' @export
ls_reconcile_scheduler_submission <- function(queue, id, scheduler_job_id = NULL,
                                              confirmed_absent = FALSE, user = queue$user) {
  if (!inherits(queue, "LibeRQueue") ||
      !queue$executor$type %in% c("slurm", "grid_engine")) {
    .ls_stop("Reconciliation requires the original local scheduler queue.")
  }
  if (!(identical(confirmed_absent, TRUE) && is.null(scheduler_job_id)) &&
      !(identical(confirmed_absent, FALSE) && .ls_scheduler_valid_id(scheduler_job_id))) {
    .ls_stop("Supply exactly one verified scheduler job ID or confirmed_absent = TRUE.")
  }
  job_dir <- .ls_job_dir(queue$root, user, id)
  if (!dir.exists(job_dir)) .ls_stop("Unknown job id.")
  value <- .ls_with_job_lock(job_dir, function() {
    metadata <- .ls_read_meta(job_dir)
    if (!.ls_scheduler_pending(metadata) ||
        !identical(metadata$id, as.character(id)) || !identical(metadata$user, user) ||
        !identical(metadata$executor, queue$executor$type) ||
        !identical(metadata$scheduler_backend, queue$executor$type) ||
        !identical(metadata$scheduler_job_name, .ls_scheduler_job_name(queue$executor, metadata)) ||
        .ls_scheduler_has_receipt(job_dir)) {
      .ls_stop("No matching unconfirmed submission without a receipt. Poll the original queue.")
    }
    if (confirmed_absent) {
      if (!identical(metadata$status, "queued") || nzchar(metadata$started) ||
          !is.na(metadata$pid) || file.exists(.ls_result_path(job_dir))) {
        .ls_stop("Worker evidence contradicts confirmed non-acceptance.")
      }
      metadata$status <- "failed"
      metadata$finished <- .ls_now()
      metadata$error <- "Operator confirmed that the scheduler did not accept the submission."
      metadata$scheduler_state <- "NOT_ACCEPTED"
      .ls_write_meta(job_dir, metadata)
      .ls_job_lifecycle(job_dir)$release_claim()
      return(metadata)
    }
    .ls_scheduler_receipt(job_dir, metadata, list(
      scheduler_job_id = scheduler_job_id, scheduler_backend = queue$executor$type,
      profile = "operator-reconciled", script_sha256 = .ls_sha256(file.path(job_dir, "scheduler-job.sh"))
    ))
    .ls_scheduler_publish_locked(job_dir, metadata)
  })
  invisible(value)
}
