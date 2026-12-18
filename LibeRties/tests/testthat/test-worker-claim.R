test_that("only the worker winning queued-to-running executes a scheduler payload", {
  root <- tempfile("worker-claim-")
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  queue <- ls_local_queue(root, executor = ls_slurm_executor())
  job <- ls_library_job("library_triage", list(metadata = list(title = "probe")))
  id <- queue$submit(job, start = FALSE)
  path <- LibeRties:::.ls_job_dir(root, "local", id)
  lifecycle <- LibeRties:::.ls_job_lifecycle(path)
  payload <- LibeRties:::.ls_payload_path(path)
  digest <- LibeRties:::.ls_digest_matches
  read <- LibeRties:::.ls_read_rds
  reads <- 0L
  winner <- NULL
  local_mocked_bindings(
    .ls_digest_matches = function(...) {
      verified <- digest(...)
      # A second worker wins after the first read but before the first
      # worker's transition. Identical PIDs can occur on different nodes.
      if (is.null(winner)) {
        lifecycle$transition("worker_start", list(
          status = "running", started = LibeRties:::.ls_now(), pid = Sys.getpid()
        ))
        winner <<- queue$status(id)
      }
      verified
    },
    .ls_read_rds = function(path, ...) {
      if (identical(path, payload)) {
        reads <<- reads + 1L
        stop("Duplicate worker entered payload execution")
      }
      read(path, ...)
    },
    .package = "LibeRties"
  )
  LibeRties:::.ls_run_job(path)
  expect_identical(winner$status, "running")
  expect_identical(queue$status(id), winner)
  # A later duplicate can see the running state from its first read.
  LibeRties:::.ls_run_job(path)
  expect_identical(queue$status(id), winner)
  expect_identical(reads, 0L)
  expect_false(file.exists(file.path(path, "error.txt")))
})

test_that("a late checksum failure cannot fail a worker that already started", {
  root <- tempfile("worker-checksum-")
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  queue <- ls_local_queue(root, executor = ls_grid_engine_executor())
  id <- queue$submit(ls_job("simulate", list(), data.frame(ID = 1)), start = FALSE)
  path <- LibeRties:::.ls_job_dir(root, "local", id)
  local_mocked_bindings(
    .ls_digest_matches = function(...) {
      LibeRties:::.ls_job_lifecycle(path)$transition("worker_start", list(
        status = "running", pid = 123L, started = LibeRties:::.ls_now()
      ))
      FALSE
    },
    .package = "LibeRties"
  )
  LibeRties:::.ls_run_job(path)
  expect_identical(queue$status(id)$status, "running")
  expect_identical(queue$status(id)$error, "")
})
