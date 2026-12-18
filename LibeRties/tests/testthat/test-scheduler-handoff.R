# Exercise the real adapters and storage. Only scheduler commands are fake.
.handoff_fixture <- function(backend = "slurm", root = tempfile("handoff-")) {
  executor <- if (backend == "slurm") {
    ls_slurm_executor(submit = "send", query = "query", cancel = "cancel")
  } else ls_grid_engine_executor(submit = "send", query = "query", cancel = "cancel")
  reopen <- function() ls_local_queue(root, executor = executor)
  job <- ls_library_job("library_triage", list(metadata = list(title = "probe")))
  queue <- reopen()
  id <- queue$submit(job, start = FALSE, idempotency_key = "request")
  path <- file.path(root, "users", "local", "jobs", id)
  log <- new.env(parent = emptyenv())
  log$sent <- 0L
  log$cancelled <- character()
  log$reply <- list(status = 0L, stdout = if (backend == "slurm") "723;cluster\n" else "723\n")
  run <- function(command, args, timeout) {
    if (identical(command, "send")) {
      log$sent <- log$sent + 1L
      expect_identical(queue$status(id)$scheduler_state, "SUBMISSION_UNCONFIRMED")
      return(log$reply)
    }
    if (identical(command, "cancel")) log$cancelled <- c(log$cancelled, args)
    list(status = 0L, stdout = "PENDING", stderr = "")
  }
  list(root = root, executor = executor, reopen = reopen, job = job, queue = queue,
       id = id, path = path, log = log, run = run)
}

test_that("a durable receipt recovers a lost publication, even without a claim", {
  f <- .handoff_fixture()
  on.exit(unlink(f$root, recursive = TRUE), add = TRUE)
  write_meta <- LibeRties:::.ls_write_meta
  interrupt <- TRUE
  local_mocked_bindings(
    .ls_scheduler_run = f$run,
    .ls_write_meta = function(job_dir, metadata) {
      if (interrupt && nzchar(metadata$scheduler_job_id)) stop("injected metadata interruption")
      write_meta(job_dir, metadata)
    }, .package = "LibeRties"
  )
  expect_error(f$queue$poll(), "injected metadata interruption")
  interrupt <- FALSE
  expect_length(ls(f$queue$processes), 0)
  unlink(file.path(f$path, ".claimed"), recursive = TRUE)
  queue <- f$reopen()
  expect_error(ls_reconcile_scheduler_submission(queue, f$id, "724"), "receipt")
  replay <- queue$submit(f$job, idempotency_key = "request")
  expect_true(attr(replay, "idempotent_replay"))
  after <- queue$status(f$id)
  expect_identical(after$scheduler_job_id, "723")
  expect_identical(after$scheduler_state, "SUBMITTED")
  expect_identical(after$error, "")
  expect_identical(after$scheduler_script_sha256,
                   LibeRties:::.ls_sha256(file.path(f$path, "scheduler-job.sh")))
  expect_length(ls(queue$processes), 1)
  expect_error(ls_local_queue(f$root)$cancel(f$id), "original executor")
  expect_true(queue$cancel(f$id))
  expect_identical(f$log$cancelled, "723")
  expect_identical(f$log$sent, 1L)
})

test_that("a worker publishing first keeps its terminal outcome during receipt recovery", {
  f <- .handoff_fixture("grid_engine")
  on.exit(unlink(f$root, recursive = TRUE), add = TRUE)
  local_mocked_bindings(
    .ls_scheduler_run = function(...) {
      reply <- f$run(...)
      LibeRties:::.ls_update_meta(f$path, list(
        status = "failed", finished = "worker-finished", error = "worker failure"
      ))
      LibeRties:::.ls_job_lifecycle(f$path)$release_claim()
      reply
    },
    .ls_scheduler_process = function(...) stop("interrupted after acknowledgement"),
    .package = "LibeRties"
  )
  f$queue$poll()
  metadata <- f$reopen()$status(f$id)
  expect_identical(metadata$status, "failed")
  expect_identical(metadata$finished, "worker-finished")
  expect_identical(metadata$error, "worker failure")
  expect_identical(metadata$scheduler_job_id, "723")
  expect_identical(f$log$sent, 1L)
})

test_that("a receipt for another submission is never used to query or cancel", {
  f <- .handoff_fixture()
  on.exit(unlink(f$root, recursive = TRUE), add = TRUE)
  receipt <- LibeRties:::.ls_scheduler_receipt
  local_mocked_bindings(
    .ls_scheduler_run = f$run,
    .ls_scheduler_receipt = function(job_dir, metadata, launch) {
      metadata$id <- "another-job"
      receipt(job_dir, metadata, launch)
    }, .package = "LibeRties"
  )
  expect_error(f$queue$poll(), "Invalid scheduler receipt")
  queue <- f$reopen()
  expect_error(queue$poll(), "Invalid scheduler receipt")
  expect_error(queue$cancel(f$id), "Invalid scheduler receipt")
  expect_identical(queue$status(f$id)$scheduler_job_id, "")
  expect_identical(f$log$sent, 1L)
  expect_length(f$log$cancelled, 0)
})

test_that("a known pre-command failure releases the launch slot", {
  f <- .handoff_fixture()
  on.exit(unlink(f$root, recursive = TRUE), add = TRUE)
  local_mocked_bindings(
    .ls_scheduler_run = f$run,
    .ls_scheduler_write_script = function(...) stop("preparation failed"),
    .package = "LibeRties"
  )
  f$queue$poll()
  after <- f$queue$status(f$id)
  expect_identical(after$scheduler_state, "NOT_SUBMITTED")
  expect_identical(after$status, "failed")
  expect_identical(after$error, "preparation failed")
  expect_false(dir.exists(file.path(f$path, ".claimed")))
  expect_identical(f$log$sent, 0L)
})

test_that("old scheduler wrappers prevent unsafe stale-claim retries", {
  f <- .handoff_fixture()
  on.exit(unlink(f$root, recursive = TRUE), add = TRUE)
  local_mocked_bindings(.ls_scheduler_run = f$run, .package = "LibeRties")
  dir.create(file.path(f$path, ".claimed"))
  Sys.setFileTime(file.path(f$path, ".claimed"), Sys.time() - 120)
  writeLines("old scheduler wrapper", file.path(f$path, "scheduler-job.sh"))
  f$reopen()$poll()
  expect_identical(f$queue$status(f$id)$scheduler_state, "SUBMISSION_UNCONFIRMED")
  expect_identical(f$log$sent, 0L)
})

test_that("a legacy worker starting before acknowledgement keeps its allocation", {
  f <- .handoff_fixture()
  on.exit(unlink(f$root, recursive = TRUE), add = TRUE)
  writeLines("old scheduler wrapper", file.path(f$path, "scheduler-job.sh"))
  # Older workers cleared .claimed as soon as they published their remote PID.
  started <- LibeRties:::.ls_now()
  LibeRties:::.ls_update_meta(f$path, list(
    status = "running", started = started, pid = 123L, pid_started = 1
  ))
  local_mocked_bindings(
    .ls_scheduler_run = f$run, .ls_pid_matches = function(...) FALSE,
    .package = "LibeRties"
  )
  queue <- f$reopen()
  queue$poll(start = FALSE)
  after <- queue$status(f$id)
  expect_identical(after$status, "running")
  expect_identical(after$scheduler_state, "SUBMISSION_UNCONFIRMED")
  expect_identical(after$started, started)
  expect_identical(after$pid, 123L)
  queue$submit(f$job, idempotency_key = "another-request")
  expect_identical(f$log$sent, 0L)
  expect_error(ls_reconcile_scheduler_submission(queue, f$id, confirmed_absent = TRUE),
               "contradicts")
  verified <- ls_reconcile_scheduler_submission(queue, f$id, "723")
  expect_identical(verified$status, "running")
  expect_identical(verified$error, "")
  expect_true(queue$cancel(f$id))
  expect_identical(f$log$cancelled, "723")
})

test_that("cancelling a legacy remote worker before polling never uses a local PID", {
  f <- .handoff_fixture("grid_engine")
  on.exit(unlink(f$root, recursive = TRUE), add = TRUE)
  writeLines("old scheduler wrapper", file.path(f$path, "scheduler-job.sh"))
  LibeRties:::.ls_update_meta(f$path, list(
    status = "running", started = LibeRties:::.ls_now(), pid = 123L, pid_started = 1
  ))
  local_mocked_bindings(
    .ls_scheduler_run = f$run,
    .ls_pid_matches = function(...) stop("unexpected local PID lookup"),
    .package = "LibeRties"
  )
  expect_error(f$reopen()$cancel(f$id), "unconfirmed")
  expect_identical(f$queue$status(f$id)$status, "running")
  expect_identical(f$queue$status(f$id)$scheduler_state, "SUBMISSION_UNCONFIRMED")
  expect_length(f$log$cancelled, 0)
  expect_identical(f$log$sent, 0L)
})

test_that("loss before the receipt holds capacity until a verified operator decision", {
  f <- .handoff_fixture("grid_engine")
  on.exit(unlink(f$root, recursive = TRUE), add = TRUE)
  receipt <- LibeRties:::.ls_scheduler_receipt
  interrupt <- TRUE
  local_mocked_bindings(
    .ls_scheduler_run = f$run,
    .ls_scheduler_receipt = function(...) {
      if (interrupt) stop("injected receipt interruption")
      receipt(...)
    }, .package = "LibeRties"
  )
  expect_warning(f$queue$poll(), "injected receipt interruption")
  interrupt <- FALSE
  Sys.setFileTime(file.path(f$path, ".claimed"), Sys.time() - 120)
  queue <- f$reopen()
  queue$poll()
  expect_true(dir.exists(file.path(f$path, ".claimed")))
  expect_identical(queue$status(f$id)$scheduler_state, "SUBMISSION_UNCONFIRMED")
  expect_error(queue$cancel(f$id), "unconfirmed")
  unlink(file.path(f$path, ".claimed"), recursive = TRUE)
  queue$submit(f$job, idempotency_key = "request")
  queue$submit(f$job, idempotency_key = "another-request")
  expect_identical(f$log$sent, 1L)
  expect_identical(f$log$cancelled, character())
  for (bad in list(NULL, "", "0", "723 junk", 723L, c("1", "2"))) {
    expect_error(ls_reconcile_scheduler_submission(queue, f$id, bad), "exactly one")
  }
  expect_error(ls_reconcile_scheduler_submission(queue, f$id, "723", TRUE), "exactly one")
  other <- ls_local_queue(f$root, executor = ls_slurm_executor())
  expect_error(ls_reconcile_scheduler_submission(other, f$id, "723"), "No matching")
  updated <- ls_reconcile_scheduler_submission(queue, f$id, "723")
  expect_identical(updated$scheduler_job_id, "723")
  expect_error(ls_reconcile_scheduler_submission(queue, f$id, "724"), "No matching")
  queue$poll()
  expect_true(queue$cancel(f$id))
  expect_identical(f$log$cancelled, "723")
  expect_identical(f$log$sent, 1L)
})

test_that("ambiguous scheduler replies never prove rejection or authorize a launch", {
  f <- .handoff_fixture()
  on.exit(unlink(f$root, recursive = TRUE), add = TRUE)
  f$log$reply <- list(status = 127L, stdout = "", stderr = "timeout")
  local_mocked_bindings(.ls_scheduler_run = f$run, .package = "LibeRties")
  expect_warning(f$queue$poll(), "unconfirmed")
  queue <- f$reopen()
  queue$poll()
  expect_error(LibeRties:::.ls_job_lifecycle(f$path)$transition(
    "cancel", list(status = "cancelled"), scheduler_id = ""), "changed during cancellation")
  updated <- ls_reconcile_scheduler_submission(queue, f$id, confirmed_absent = TRUE)
  expect_identical(updated$status, "failed")
  expect_identical(updated$scheduler_state, "NOT_ACCEPTED")
  expect_false(dir.exists(file.path(f$path, ".claimed")))
  queue$submit(f$job, idempotency_key = "request")
  expect_identical(f$log$sent, 1L)
})

test_that("an unconfirmed remote worker is never failed on a local PID check", {
  f <- .handoff_fixture("grid_engine")
  on.exit(unlink(f$root, recursive = TRUE), add = TRUE)
  f$log$reply <- list(status = 0L, stdout = "723 trailing text")
  local_mocked_bindings(.ls_scheduler_run = f$run, .package = "LibeRties")
  expect_warning(f$queue$poll(), "unconfirmed")
  LibeRties:::.ls_update_meta(f$path, list(status = "running", started = "worker-started"))
  queue <- f$reopen()
  queue$poll()
  expect_identical(queue$status(f$id)$status, "running")
  expect_error(ls_reconcile_scheduler_submission(queue, f$id, confirmed_absent = TRUE),
               "contradicts")
  expect_error(queue$cancel(f$id), "unconfirmed")
  expect_identical(f$log$sent, 1L)
})

test_that("direct SSH retries recover encrypted receipts without a second submission", {
  root <- tempfile("direct-handoff-")
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  job <- ls_library_job("library_triage", list(metadata = list(title = "probe")))
  request <- list(
    schema = "liberties.direct-scheduler", version = 1L, operation = "submit",
    storage_key = ls_generate_storage_key(),
    config = list(backend = "slurm", root = root, user = "local"),
    job = ls_job_to_wire(job), idempotency_key = "ssh-retry"
  )
  write_meta <- LibeRties:::.ls_write_meta
  interrupt <- TRUE
  sent <- 0L
  local_mocked_bindings(
    .ls_scheduler_run = function(command, args, timeout) {
      if ("--parsable" %in% args) {
        sent <<- sent + 1L
        return(list(status = 0L, stdout = "827"))
      }
      list(status = 0L, stdout = "PENDING")
    },
    .ls_write_meta = function(job_dir, metadata) {
      if (interrupt && nzchar(metadata$scheduler_job_id)) stop("interrupted SSH publication")
      write_meta(job_dir, metadata)
    }, .package = "LibeRties"
  )
  expect_error(LibeRties:::.ls_direct_dispatch(request), "interrupted SSH publication")
  interrupt <- FALSE
  replay <- LibeRties:::.ls_direct_dispatch(request)
  expect_true(replay$idempotent_replay)
  path <- file.path(root, "users", "local", "jobs", replay$id)
  envelope <- readRDS(LibeRties:::.ls_scheduler_receipt_path(path))
  expect_identical(envelope$schema, "liberties.encrypted-rds")
  request$operation <- "status"
  request$id <- replay$id
  expect_identical(LibeRties:::.ls_direct_dispatch(request)$scheduler_job_id, "827")
  expect_identical(sent, 1L)
})
