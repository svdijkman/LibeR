# Durable job repository. This is a persistence boundary, not a worker manager:
# it never launches, polls, cancels, or reconstructs an executor. The queue owns
# those lifecycles and supplies its effective limits and isolation metadata.
# All records retain the existing storage, encryption, checksum and lock helpers.
#
# Construction is deliberately lazy and has no I/O. Queue facades construct a
# repository from their current root, so changing a public queue root cannot
# leave a cached repository pointing at the previous directory.
.ls_job_repository <- function(root) {
  force(root)

  status <- function(id, user) {
    job_dir <- .ls_job_dir(root, user, id)
    if (!dir.exists(job_dir)) .ls_stop("Unknown job id.")
    tryCatch(
      .ls_read_meta(job_dir),
      error = function(error) {
        primary <- .ls_meta_path(job_dir)
        if (!file.exists(primary) && !file.exists(paste0(primary, ".previous"))) {
          .ls_stop("Unknown job id.")
        }
        stop(error)
      }
    )
  }

  list_jobs <- function(user) {
    user <- .ls_safe_component(user, "user id")
    jobs_root <- file.path(root, "users", user, "jobs")
    if (!dir.exists(jobs_root)) return(.ls_empty_jobs())
    directories <- list.dirs(jobs_root, full.names = TRUE, recursive = FALSE)
    if (!length(directories)) return(.ls_empty_jobs())
    records <- lapply(directories, function(path) {
      tryCatch(.ls_read_meta(path), error = function(e) NULL)
    })
    records <- Filter(Negate(is.null), records)
    if (!length(records)) return(.ls_empty_jobs())
    result <- do.call(rbind, lapply(records, function(x) data.frame(
      id = x$id, user = x$user, type = x$type, label = x$label,
      status = x$status, submitted = x$submitted, started = x$started,
      finished = x$finished, stringsAsFactors = FALSE
    )))
    result[order(result$submitted, decreasing = TRUE), , drop = FALSE]
  }

  result <- function(id, user) {
    job_dir <- .ls_job_dir(root, user, id)
    metadata <- .ls_read_meta(job_dir)
    if (!identical(metadata$status, "completed")) {
      .ls_stop("Job ", id, " is ", metadata$status, "; no completed result is available.")
    }
    path <- .ls_result_path(job_dir)
    if (!.ls_digest_matches(path, metadata, "result")) {
      .ls_stop("Result checksum mismatch for job ", id, ".")
    }
    .ls_read_rds(path)
  }

  # Called only under the tenant submission lock. The order of claim, payload,
  # metadata and commit publication is the existing restart-recovery contract.
  submit_locked <- function(job, user, payload_bytes, key, digest,
                            limits, isolation, executor_type, list_current) {
    record_path <- .ls_idempotency_path(root, user, key)
    record <- NULL
    replayed <- FALSE
    # The claim itself uses the same recoverable atomic storage as metadata.
    # Losing its primary during publication must not allocate a second job id.
    if (!is.null(record_path) &&
        (file.exists(record_path) || file.exists(paste0(record_path, ".previous")))) {
      record <- .ls_read_rds(record_path)
      replayed <- TRUE
      if (!is.list(record) ||
          !identical(record$schema %||% "", "liberties.idempotency") ||
          !identical(as.integer(record$version %||% 0L), 1L) ||
          !nzchar(as.character(record$id %||% ""))) {
        .ls_stop("The idempotency record is malformed; submission was not retried.")
      }
      if (!identical(record$payload_sha256 %||% "", digest)) {
        .ls_stop("The idempotency key was already used for a different payload.")
      }
      job_dir <- .ls_job_dir(root, user, record$id)
      metadata_path <- .ls_meta_path(job_dir)
      # An interrupted atomic replacement can leave only the recoverable
      # previous record. Treat it as an existing job, not an unfinished new
      # submission: replay must never reset a completed job to queued.
      if (file.exists(metadata_path) || file.exists(paste0(metadata_path, ".previous"))) {
        metadata <- .ls_read_meta(job_dir)
        if (!identical(metadata$id, record$id) ||
            !identical(metadata$user, user) ||
            !identical(metadata$payload_object_sha256 %||% "", digest)) {
          .ls_stop("The idempotent job metadata does not match its submission claim.")
        }
        return(list(id = record$id, replayed = TRUE))
      }
    }

    jobs <- list_current(user)
    if (sum(jobs$status == "queued") >= limits$max_queued_jobs) {
      .ls_stop("Queued-job limit reached for user ", user, ".")
    }
    if (.ls_storage_bytes(root, user) + payload_bytes >
        limits$max_storage_mb * 1024^2) {
      .ls_stop("Storage quota reached for user ", user, ".")
    }

    id <- if (is.null(record)) .ls_new_id() else as.character(record$id)
    key_hash <- if (is.null(record_path)) "" else
      tools::file_path_sans_ext(basename(record_path))
    if (!is.null(record_path) && is.null(record)) {
      record <- list(
        schema = "liberties.idempotency", version = 1L,
        id = id, user = user, payload_sha256 = digest,
        key_sha256 = key_hash, state = "claimed", created = .ls_now()
      )
      .ls_atomic_save_rds(record, record_path)
    }

    job_dir <- .ls_job_dir(root, user, id)
    if (!dir.exists(job_dir) &&
        !dir.create(job_dir, recursive = FALSE, showWarnings = FALSE)) {
      .ls_stop("Unable to create job sandbox: ", job_dir)
    }
    payload <- .ls_payload_path(job_dir)
    .ls_atomic_save_rds(job, payload)
    metadata <- list(
      schema = "liber.queue.metadata", version = 2L, id = id, user = user,
      type = job$type, label = job$label, status = "queued",
      submitted = .ls_now(), started = "", finished = "", updated = .ls_now(),
      pid = NA_integer_, pid_started = NA_real_, error = "", payload_md5 = .ls_md5(payload),
      payload_sha256 = .ls_sha256(payload), payload_object_sha256 = digest,
      idempotency_key_sha256 = key_hash, result_md5 = "",
      result_sha256 = "", result_bytes = 0,
      limits = limits, isolation = isolation,
      executor = executor_type,
      requested_cores = .ls_job_requested_cores(job),
      systemd_unit = "", systemd_profile = "", tasks_max = NA_integer_,
      scheduler_job_id = "", scheduler_backend = "", scheduler_queue = "",
      scheduler_profile = "", scheduler_submitted = "",
      scheduler_script_sha256 = "", scheduler_state = "",
      peak_memory_mb = 0, cpu_seconds = 0, elapsed_seconds = 0,
      termination_reason = ""
    )
    .ls_write_meta(job_dir, metadata)
    if (!is.null(record_path)) {
      record$state <- "committed"
      record$committed <- .ls_now()
      .ls_atomic_save_rds(record, record_path)
    }
    list(id = id, replayed = replayed)
  }

  submit <- function(job, user, payload_bytes, key, digest, limits,
                     isolation, executor_type, list_current = list_jobs) {
    # list_current is an explicit read port. The queue passes its public list
    # facade, preserving the existing behaviour of R6 subclasses/overrides;
    # direct repository clients use the repository's own durable job listing.
    .liber_shared_with_lock(
      .ls_submission_lock(root, user),
      function() submit_locked(
        job, user, payload_bytes, key, digest, limits, isolation,
        executor_type, list_current
      ),
      timeout = 10, stale_after = 60,
      owner = paste(Sys.getpid(), .ls_now()),
      error = function(message) .ls_stop(message)
    )
  }

  structure(
    list(submit = submit, status = status, list = list_jobs, result = result),
    class = "liberties_job_repository"
  )
}
