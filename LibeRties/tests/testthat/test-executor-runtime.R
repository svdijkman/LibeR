test_that("executor runtime construction is lazy and side-effect free", {
  forbidden <- function(...) stop("Unexpected executor action")
  local_mocked_bindings(
    r_bg = forbidden, .ls_systemd_start = forbidden,
    .ls_scheduler_start = forbidden, .ls_read_rds = forbidden,
    .ls_executor_process = forbidden, .ls_now = forbidden,
    .package = "LibeRties"
  )
  for (type in c("subprocess", "systemd", "slurm", "grid_engine")) {
    runtime <- LibeRties:::.ls_executor_runtime(list(type = type))
    expect_s3_class(runtime, "liberties_executor_runtime")
    expect_named(runtime, c("start", "provenance", "reattach", "recovery_issue",
                            "status", "usage", "cancel", "terminate"))
  }
})

test_that("subprocess launch preserves the complete isolated worker contract", {
  captured <- NULL
  process <- new.env(parent = emptyenv())
  libraries <- c("/library/primary", "/library/secondary")
  worker_env <- c(R_ENVIRON_USER = "/dev/null", LIBERTIES_WORKER = "1")
  local_mocked_bindings(
    r_bg = function(func, ...) {
      captured <<- c(list(func = func), list(...))
      process
    },
    .ls_worker_env = function(job_dir) {
      expect_identical(job_dir, "job-dir")
      worker_env
    },
    .ls_read_rds = function(...) stop("The parent must not load subprocess payloads"),
    .package = "LibeRties"
  )
  runtime <- LibeRties:::.ls_executor_runtime(list(type = "subprocess"), libraries)
  launch <- runtime$start("job-dir", list(id = "job-1"))
  expect_identical(launch$process, process)
  expect_null(runtime$provenance(launch))
  expect_identical(captured$args, list(job_dir = "job-dir", library_paths = libraries))
  expect_identical(captured$libpath, libraries)
  expect_true(captured$supervise)
  expect_identical(captured$wd, "job-dir")
  expect_identical(captured$env, worker_env)
  expect_identical(captured$stdout, file.path("job-dir", "stdout.log"))
  expect_identical(captured$stderr, file.path("job-dir", "stderr.log"))
  expected_worker <- function(job_dir, library_paths) {
    .libPaths(unique(c(library_paths, .libPaths())))
    library(LibeRties)
    worker <- get(".ls_run_job", envir = asNamespace("LibeRties"),
                  inherits = FALSE)
    worker(job_dir)
  }
  expect_identical(formals(captured$func), formals(expected_worker))
  expect_identical(body(captured$func), body(expected_worker))
  # A callr bootstrap cannot depend on the parent's package lexical scope.
  received_directory <- NULL
  local_mocked_bindings(.ls_run_job = function(job_dir) {
    received_directory <<- job_dir
    "worker-result"
  }, .package = "LibeRties")
  bootstrap <- captured$func
  environment(bootstrap) <- globalenv()
  expect_identical(bootstrap("job-dir", .libPaths()), "worker-result")
  expect_identical(received_directory, "job-dir")
})

test_that("external launches preserve payloads and defer provenance construction", {
  job <- list(type = "estimate", arguments = list(n_cores = 2L))
  metadata <- list(id = "job-2", user = "alice")
  libraries <- c("/library/primary", "/library/secondary")
  launch <- list(process = new.env(parent = emptyenv()),
                 unit = "liberties-job.service", profile = "restricted",
                 cores = 2L, tasks = 64L, scheduler_job_id = "123",
                 scheduler_backend = "slurm", scheduler_queue = "compute",
                 script_sha256 = "sha256")
  captured <- NULL
  clock_calls <- 0L
  launcher <- function(executor, job, metadata, job_dir, library_paths) {
    captured <<- list(executor = executor, job = job, metadata = metadata,
                      job_dir = job_dir, library_paths = library_paths)
    launch
  }
  local_mocked_bindings(
    .ls_read_rds = function(path) {
      expect_identical(path, LibeRties:::.ls_payload_path("job-dir"))
      job
    },
    .ls_systemd_start = launcher, .ls_scheduler_start = launcher,
    .ls_now = function() { clock_calls <<- clock_calls + 1L; "timestamp" },
    .package = "LibeRties"
  )
  for (type in c("systemd", "slurm", "grid_engine")) {
    executor <- list(type = type, site_setting = "unchanged")
    runtime <- LibeRties:::.ls_executor_runtime(executor, libraries)
    before <- clock_calls
    expect_identical(runtime$start("job-dir", metadata), launch)
    expect_identical(clock_calls, before)
    expect_identical(captured, list(executor = executor, job = job,
      metadata = metadata, job_dir = "job-dir", library_paths = libraries))
    provenance <- runtime$provenance(launch)
    if (type == "systemd") {
      expect_identical(provenance, list(systemd_unit = launch$unit,
        systemd_profile = launch$profile, requested_cores = 2L, tasks_max = 64L))
      expect_identical(clock_calls, before)
    } else {
      expect_identical(provenance, list(scheduler_job_id = "123",
        scheduler_backend = "slurm", scheduler_queue = "compute",
        scheduler_profile = "restricted", scheduler_submitted = "timestamp",
        scheduler_script_sha256 = "sha256", scheduler_state = "SUBMITTED",
        requested_cores = 2L))
      expect_identical(clock_calls, before + 1L)
    }
  }
})

test_that("reattachment and mismatch policy use existing durable executor adapters", {
  executor <- list(type = "slurm")
  metadata <- list(scheduler_backend = "grid_engine", scheduler_job_id = "123")
  process <- new.env(parent = emptyenv())
  local_mocked_bindings(
    .ls_executor_process = function(current, saved) {
      expect_identical(current, executor)
      expect_identical(saved, metadata)
      process
    },
    .package = "LibeRties"
  )
  runtime <- LibeRties:::.ls_executor_runtime(executor)
  expect_identical(runtime$reattach(metadata), process)
  expect_identical(runtime$recovery_issue(metadata),
    LibeRties:::.ls_scheduler_mismatch_message(executor, metadata))
  metadata$scheduler_backend <- "slurm"
  expect_null(runtime$recovery_issue(metadata))
})

test_that("runtime preserves scheduler uncertainty and delegates resource normalization", {
  unknown <- list(active = TRUE, state = "UNKNOWN", detail = "connection unavailable")
  process <- list(status = function() unknown)
  normalized <- list(memory_mb = 12, cpu_seconds = 3)
  local_mocked_bindings(
    .ls_process_resource_usage = function(handle) {
      expect_identical(handle, process)
      normalized
    },
    .package = "LibeRties"
  )
  runtime <- LibeRties:::.ls_executor_runtime(list(type = "slurm"))
  expect_identical(runtime$status(process), unknown)
  expect_identical(runtime$usage(process), normalized)
  unavailable <- list(status = function() stop("query failed"))
  expect_null(runtime$status(unavailable))
  local_runtime <- LibeRties:::.ls_executor_runtime(list(type = "subprocess"))
  expect_null(local_runtime$status(unavailable))
})

test_that("user cancellation requires scheduler acknowledgement", {
  for (type in c("slurm", "grid_engine")) {
    runtime <- LibeRties:::.ls_executor_runtime(list(type = type))
    expect_true(runtime$cancel(list(kill = function() TRUE)))
    for (kill in list(function() FALSE, function() 0L, function() stop("offline"))) {
      expect_error(runtime$cancel(list(kill = kill)),
        paste0("The ", type, " scheduler did not accept the cancellation request; ",
               "job state was not changed."), fixed = TRUE)
    }
  }
})

test_that("forced termination preserves tree-first best-effort behavior", {
  actions <- character()
  local_mocked_bindings(
    .ls_kill_process_tree = function(pid) {
      actions <<- c(actions, paste0("pid:", pid))
    },
    .package = "LibeRties"
  )
  runtime <- LibeRties:::.ls_executor_runtime(list(type = "subprocess"))
  tree <- list(
    kill_tree = function() { actions <<- c(actions, "tree"); stop("gone") },
    get_pid = function() stop("must not query pid"),
    kill = function() stop("must not kill twice")
  )
  expect_true(runtime$cancel(tree))
  expect_identical(actions, "tree")
  actions <- character()
  fallback <- list(get_pid = function() 123L,
    kill = function() { actions <<- c(actions, "kill"); stop("gone") })
  expect_true(runtime$terminate(fallback))
  expect_identical(actions, c("pid:123", "kill"))
  actions <- character()
  fallback$get_pid <- function() stop("no pid")
  expect_true(runtime$terminate(fallback))
  expect_identical(actions, "kill")
})

test_that("queue launch failures retain durable failure and release claims", {
  root <- tempfile("executor-launch-failed-")
  on.exit(unlink(root, recursive = TRUE, force = TRUE), add = TRUE)
  local_mocked_bindings(
    r_bg = function(...) stop("injected launch failure"),
    .package = "LibeRties"
  )
  queue <- ls_local_queue(root)
  id <- queue$submit(ls_job("simulate", model = list(),
    data = data.frame(ID = 1, TIME = 0)))
  expect_identical(queue$status(id)$status, "failed")
  expect_match(queue$status(id)$error, "injected launch failure", fixed = TRUE)
  expect_false(dir.exists(file.path(root, "users", "local", "jobs", id, ".claimed")))
  expect_length(ls(queue$processes), 0L)
})

test_that("queue cancellation failure leaves durable state and claim untouched", {
  root <- tempfile("executor-cancel-rejected-")
  on.exit(unlink(root, recursive = TRUE, force = TRUE), add = TRUE)
  executor <- ls_slurm_executor(submit = "sbatch", query = "squeue",
    accounting = "sacct", cancel = "scancel")
  queue <- ls_local_queue(root, executor = executor)
  id <- queue$submit(ls_job("simulate", model = list(),
    data = data.frame(ID = 1, TIME = 0)), start = FALSE)
  job_dir <- file.path(root, "users", "local", "jobs", id)
  dir.create(file.path(job_dir, ".claimed"))
  before <- queue$status(id)
  assign(paste("local", id, sep = "::"), list(is_alive = function() TRUE,
    kill = function() FALSE), envir = queue$processes)
  expect_error(queue$cancel(id), "job state was not changed", fixed = TRUE)
  expect_identical(queue$status(id), before)
  expect_true(dir.exists(file.path(job_dir, ".claimed")))
})

test_that("queue reaping preserves published outcome while adding executor accounting", {
  root <- tempfile("executor-terminal-reap-")
  on.exit(unlink(root, recursive = TRUE, force = TRUE), add = TRUE)
  executor <- ls_slurm_executor(submit = "sbatch", query = "squeue",
    accounting = "sacct", cancel = "scancel")
  queue <- ls_local_queue(root, executor = executor)
  id <- queue$submit(ls_job("simulate", model = list(),
    data = data.frame(ID = 1, TIME = 0)), start = FALSE)
  job_dir <- file.path(root, "users", "local", "jobs", id)
  LibeRties:::.ls_update_meta(job_dir,
    list(status = "completed", finished = "worker-finished", result_sha256 = "result-checksum"))
  process <- list(is_alive = function() FALSE,
    status = function() list(state = "COMPLETED", detail = "allocation accounted"),
    resource_usage = function() list(memory_mb = 42, cpu_seconds = 7, elapsed_seconds = 9),
    get_exit_status = function() stop("published success must not become process failure"))
  assign(paste("local", id, sep = "::"), process, envir = queue$processes)
  queue$poll(start = FALSE)
  after <- queue$status(id)
  expect_identical(after$status, "completed")
  expect_identical(after$finished, "worker-finished")
  expect_identical(after$result_sha256, "result-checksum")
  expect_identical(after$scheduler_state, "COMPLETED")
  expect_equal(after$peak_memory_mb, 42)
  expect_equal(after$cpu_seconds, 7)
  expect_equal(after$elapsed_seconds, 9)
  expect_length(ls(queue$processes), 0L)
})
