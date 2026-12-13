.ls_admin_jobs <- function(root, users = ls_user_list(root), executor = NULL) {
  if (!nrow(users)) return(.ls_empty_jobs())
  records <- lapply(seq_len(nrow(users)), function(index) {
    limits <- as.list(users[index, c(
      "max_concurrent_jobs", "max_queued_jobs", "max_payload_mb", "max_result_mb",
      "max_storage_mb", "max_runtime_seconds", "max_cpu_seconds", "max_memory_mb"
    ), drop = FALSE])
    LibeRQueue$new(
      root, users$username[[index]], max_workers = 1L, limits = limits,
      executor = executor
    )$list()
  })
  records <- Filter(nrow, records)
  if (!length(records)) return(.ls_empty_jobs())
  do.call(rbind, records)
}

.ls_admin_limit_names <- c(
  "max_concurrent_jobs", "max_queued_jobs", "max_payload_mb", "max_result_mb",
  "max_storage_mb", "max_runtime_seconds", "max_cpu_seconds", "max_memory_mb"
)

.ls_admin_user_limits <- function(row) {
  as.list(row[1L, .ls_admin_limit_names, drop = FALSE])
}


# Administrative operations require the session's explicit capability check.
# Keeping this boundary outside Shiny prevents hidden controls being mistaken
# for authorization. Read models never include credential digests or secrets.
.ls_admin_service <- function(root, executor, authorized) {
  require_admin <- function() {
    if (!isTRUE(authorized())) .ls_stop("Unauthorized: administrator authentication required.")
  }
  queue_for <- function(user, row, backend = executor) {
    LibeRQueue$new(root, user, 1L, limits = .ls_admin_user_limits(row),
                  executor = backend)
  }
  list(
    users = function() { require_admin(); ls_user_list(root) },
    jobs = function(users) { require_admin(); .ls_admin_jobs(root, users, executor) },
    logs = function(user, id, row) {
      require_admin()
      # Log reads did not reattach or poll an executor; preserve that behavior.
      queue <- queue_for(user, row, NULL)
      c("--- stdout ---", queue$logs(id, stream = "stdout"),
        "--- stderr ---", queue$logs(id, stream = "stderr"))
    },
    runtime = function(frame, queue, package_version) {
      require_admin()
      .ls_admin_runtime_view(root, executor, frame, queue, package_version)
    },
    create = function(...) { require_admin(); ls_user_create(root, ...) },
    update = function(...) { require_admin(); ls_user_update(root, ...) },
    rotate = function(...) { require_admin(); ls_user_rotate_token(root, ...) },
    delete = function(...) { require_admin(); ls_user_delete(root, ...) },
    cancel = function(user, id, row) {
      require_admin()
      queue_for(user, row)$cancel(id)
    }
  )
}

.ls_admin_runtime_view <- function(root, executor, frame, queue, package_version) {
  count <- function(status) sum(queue$status == status)
  data.frame(
    Setting = c(
      "LibeRties version", "Execution backend", "Storage root", "Platform", "R version", "Users", "Running jobs",
      "Failed jobs", "Cancelled jobs", "Completed jobs", "Queued jobs",
      "Storage used (MB)"
    ),
    Value = c(
      package_version, executor$type, normalizePath(root, winslash = "/"), R.version$platform, R.version.string,
      nrow(frame), count("running"), count("failed"), count("cancelled"),
      count("completed"), count("queued"),
      sprintf("%.2f", .ls_storage_bytes(root, "") / 1024^2)
    ), stringsAsFactors = FALSE
  )
}
