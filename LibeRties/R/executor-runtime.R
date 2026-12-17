# Executor-side operations used by the queue lifecycle coordinator.
#
# The runtime performs external actions and reports executor facts. It never
# changes a durable job status, owns a .claimed directory, decides queue slots,
# or treats a successful process exit as proof of a published job result.
# Existing scheduler/systemd adapters retain their isolation and uncertainty
# policies. Constructing this port is lazy: no command or worker is started.
.ls_executor_runtime <- function(executor, library_paths = .libPaths()) {
  force(executor)

  start <- function(job_dir, metadata) {
    if (identical(executor$type, "systemd")) {
      job <- .ls_read_rds(.ls_payload_path(job_dir))
      .ls_systemd_start(executor, job, metadata, job_dir, library_paths)
    } else if (executor$type %in% c("slurm", "grid_engine")) {
      job <- .ls_before_scheduler_send(.ls_read_rds(.ls_payload_path(job_dir)))
      .ls_scheduler_start(executor, job, metadata, job_dir, library_paths)
    } else {
      list(process = r_bg(
        function(job_dir, library_paths) {
          .libPaths(unique(c(library_paths, .libPaths())))
          library(LibeRties)
          # callr evaluates this bootstrap in a fresh process, not in the
          # package's lexical environment. Resolve its private worker there.
          worker <- get(".ls_run_job", envir = asNamespace("LibeRties"),
                        inherits = FALSE)
          worker(job_dir)
        },
        args = list(job_dir = job_dir, library_paths = library_paths),
        libpath = library_paths, supervise = TRUE,
        wd = job_dir, env = .ls_worker_env(job_dir),
        stdout = file.path(job_dir, "stdout.log"),
        stderr = file.path(job_dir, "stderr.log")
      ))
    }
  }

  # Keep provenance construction separate from start. The queue's launch error
  # boundary ends before metadata construction/publication; changing that order
  # could silently turn a metadata failure into a second launch attempt. Native
  # submission timestamps are also retained at their existing call position.
  provenance <- function(launch) {
    if (identical(executor$type, "systemd")) {
      list(
        systemd_unit = launch$unit,
        systemd_profile = launch$profile,
        requested_cores = launch$cores,
        tasks_max = launch$tasks
      )
    } else if (executor$type %in% c("slurm", "grid_engine")) {
      list(
        scheduler_job_id = launch$scheduler_job_id,
        scheduler_backend = launch$scheduler_backend,
        scheduler_queue = launch$scheduler_queue,
        scheduler_profile = launch$profile,
        scheduler_submitted = .ls_now(),
        scheduler_script_sha256 = launch$script_sha256,
        scheduler_state = "SUBMITTED",
        requested_cores = launch$cores
      )
    } else {
      NULL
    }
  }

  reattach <- function(metadata) .ls_executor_process(executor, metadata)

  recovery_issue <- function(metadata) {
    if (.ls_scheduler_executor_mismatch(executor, metadata)) {
      .ls_scheduler_mismatch_message(executor, metadata)
    } else NULL
  }

  status <- function(process) {
    if (executor$type %in% c("slurm", "grid_engine")) {
      tryCatch(process$status(), error = function(error) NULL)
    } else NULL
  }

  usage <- function(process) .ls_process_resource_usage(process)

  terminate <- function(process) {
    if (is.function(process$kill_tree)) {
      try(process$kill_tree(), silent = TRUE)
    } else {
      pid <- tryCatch(process$get_pid(), error = function(error) NA_integer_)
      if (!is.na(pid) && pid > 0L) .ls_kill_process_tree(pid)
      try(process$kill(), silent = TRUE)
    }
    invisible(TRUE)
  }

  cancel <- function(process) {
    # User cancellation requires scheduler acknowledgement. Forced termination
    # retains the existing best-effort policy; these operations are not aliases.
    if (executor$type %in% c("slurm", "grid_engine")) {
      accepted <- isTRUE(tryCatch(
        process$kill(), error = function(error) FALSE
      ))
      if (!accepted) {
        .ls_stop(
          "The ", executor$type,
          " scheduler did not accept the cancellation request; job state was not changed."
        )
      }
      return(invisible(TRUE))
    }
    terminate(process)
  }

  structure(
    list(start = start, provenance = provenance, reattach = reattach,
         recovery_issue = recovery_issue, status = status, usage = usage,
         cancel = cancel, terminate = terminate),
    class = "liberties_executor_runtime"
  )
}
