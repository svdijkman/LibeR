# Guarded durable lifecycle shared by queue coordination and worker publication.
# Allowed predecessor states are policy, not caller-supplied transport data.
# Every write still uses the existing lock-protected compare/update primitive.
# Claim acquisition/release is separate from metadata transitions to preserve the
# established spawn/PID hand-off and scheduler recovery ordering.
.ls_job_lifecycle <- function(job_dir) {
  rules <- list(
    cancel = list(from = c("queued", "running"), to = "cancelled"),
    recover_queued = list(from = "queued", to = NULL),
    recover_running = list(from = "running", to = NULL),
    fail_active = list(from = c("queued", "running"), to = "failed"),
    fail_running = list(from = "running", to = "failed"),
    observe_active = list(from = c("queued", "running"), to = NULL),
    observe_running = list(from = "running", to = NULL),
    account_terminal = list(from = c("completed", "failed", "cancelled"), to = NULL),
    launch_failure = list(from = "queued", to = "failed"),
    worker_start = list(from = "queued", to = "running"),
    worker_complete = list(from = "running", to = "completed"),
    provenance = list(from = c("queued", "running", "completed", "failed", "cancelled"),
                      to = NULL)
  )
  transition <- function(event, updates, scheduler_id = NULL) {
    rule <- rules[[event]]
    if (is.null(rule)) .ls_stop("Unknown lifecycle event: ", event, ".")
    if (!identical(updates$status, rule$to)) {
      .ls_stop("Lifecycle event has an invalid target status: ", event, ".")
    }
    # Only the invocation that changes queued to running owns execution.
    # Return NULL to a losing worker even if the job is now running.
    .ls_update_meta(job_dir, updates, allowed_status = rule$from,
                    scheduler_id = scheduler_id, require_change = event == "worker_start")
  }
  list(
    transition = transition,
    claim = function() dir.create(file.path(job_dir, ".claimed"), showWarnings = FALSE),
    release_claim = function() unlink(file.path(job_dir, ".claimed"),
                                      recursive = TRUE, force = TRUE)
  )
}
