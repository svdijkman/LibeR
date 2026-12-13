repository_test_job <- function(label = "repository test") {
  ls_job("simulate", model = list(version = 1L),
         data = data.frame(ID = 1, TIME = 0), label = label)
}

repository_test_submit <- function(repository, job, user = "alice", key = NULL,
                                   limits = LibeRties:::.ls_limits()) {
  repository$submit(
    job, user, payload_bytes = length(serialize(job, NULL, version = 3)),
    key = key, digest = LibeRties:::.ls_object_sha256(job),
    limits = limits, isolation = "restricted-subprocess",
    executor_type = "subprocess"
  )
}

test_that("job repository construction and empty listing do not launch or create state", {
  root <- tempfile("repository-lazy-")
  repository <- LibeRties:::.ls_job_repository(root)
  expect_s3_class(repository, "liberties_job_repository")
  expect_named(repository, c("submit", "status", "list", "result"))
  expect_equal(nrow(repository$list("alice")), 0L)
  expect_false(dir.exists(root))
  expect_error(repository$list("../bob"), "Invalid user id")
})

test_that("queue submission is a facade over the same durable repository contract", {
  job <- repository_test_job()
  queue <- ls_local_queue(tempfile("repository-queue-"), user = "alice")
  repository <- LibeRties:::.ls_job_repository(tempfile("repository-direct-"))
  testthat::local_mocked_bindings(
    .ls_now = function() "2026-12-11T12:00:00.000Z",
    .ls_new_id = function() "job-fixed",
    .ls_storage_key = function(required = FALSE) NULL,
    r_bg = function(...) stop("Repository operations must not launch workers"),
    .package = "LibeRties"
  )
  direct <- repository_test_submit(repository, job, key = "same-request")
  queued <- queue$submit(job, start = FALSE, idempotency_key = "same-request")
  expect_identical(direct$id, as.character(queued))
  expect_identical(repository$status(direct$id, "alice"), queue$status(queued))
  expect_identical(repository$list("alice"), queue$list())
  expect_length(ls(queue$processes), 0L)
})

test_that("repository submissions preserve tenant-scoped payload-bound idempotency", {
  repository <- LibeRties:::.ls_job_repository(tempfile("repository-replay-"))
  job <- repository_test_job()
  first <- repository_test_submit(repository, job, key = "request-1")
  replay <- repository_test_submit(repository, job, key = "request-1")
  expect_false(first$replayed)
  expect_true(replay$replayed)
  expect_identical(first$id, replay$id)
  expect_equal(nrow(repository$list("alice")), 1L)
  expect_equal(nrow(repository$list("bob")), 0L)
  expect_error(repository$status(first$id, "bob"), "Unknown job id")
  changed <- job
  changed$label <- "changed payload"
  expect_error(repository_test_submit(repository, changed, key = "request-1"),
               "different payload")
  bob <- repository_test_submit(repository, job, user = "bob", key = "request-1")
  expect_false(identical(first$id, bob$id))
  expect_identical(repository$status(bob$id, "bob")$user, "bob")
})

test_that("repository resumes a claimed submission after metadata publication fails", {
  root <- tempfile("repository-claim-")
  repository <- LibeRties:::.ls_job_repository(root)
  job <- repository_test_job()
  write_meta <- LibeRties:::.ls_write_meta
  fail_once <- TRUE
  testthat::local_mocked_bindings(
    .ls_write_meta = function(...) {
      if (fail_once) {
        fail_once <<- FALSE
        stop("injected metadata publication failure")
      }
      write_meta(...)
    },
    .package = "LibeRties"
  )
  expect_error(repository_test_submit(repository, job, key = "interrupted"),
               "injected metadata publication failure")
  path <- LibeRties:::.ls_idempotency_path(root, "alice", "interrupted")
  claim <- LibeRties:::.ls_read_rds(path)
  expect_identical(claim$state, "claimed")
  expect_equal(nrow(repository$list("alice")), 0L)
  resumed <- repository_test_submit(repository, job, key = "interrupted")
  expect_identical(resumed$id, claim$id)
  expect_true(resumed$replayed)
  expect_identical(LibeRties:::.ls_read_rds(path)$state, "committed")
  expect_identical(repository$status(resumed$id, "alice")$status, "queued")
  expect_equal(nrow(repository$list("alice")), 1L)
})

test_that("repository quota checks remain inside submission and allow idempotent replay", {
  repository <- LibeRties:::.ls_job_repository(tempfile("repository-quota-"))
  job <- repository_test_job()
  limits <- LibeRties:::.ls_limits(list(max_queued_jobs = 1L))
  first <- repository_test_submit(repository, job, key = "accepted", limits = limits)
  replay <- repository_test_submit(repository, job, key = "accepted", limits = limits)
  expect_identical(first$id, replay$id)
  expect_error(repository_test_submit(repository, job, key = "second", limits = limits),
               "Queued-job limit")
  expect_equal(nrow(repository$list("alice")), 1L)
  expect_equal(nrow(repository$list("bob")), 0L)
})

test_that("idempotent replay never requeues a completed job with recoverable metadata", {
  root <- tempfile("repository-recovered-replay-")
  repository <- LibeRties:::.ls_job_repository(root)
  job <- repository_test_job()
  first <- repository_test_submit(repository, job, key = "completed-request")
  job_dir <- LibeRties:::.ls_job_dir(root, "alice", first$id)
  LibeRties:::.ls_update_meta(job_dir, list(status = "completed"),
                             allowed_status = "queued")
  primary <- LibeRties:::.ls_meta_path(job_dir)
  # Simulate the documented atomic-publish interruption point: the old durable
  # record has been renamed, but its replacement has not yet been published.
  expect_true(file.rename(primary, paste0(primary, ".previous")))
  expect_warning(
    replay <- repository_test_submit(repository, job, key = "completed-request"),
    "Recovered interrupted durable write"
  )
  expect_identical(replay$id, first$id)
  expect_true(replay$replayed)
  expect_warning(metadata <- repository$status(first$id, "alice"),
                 "Recovered interrupted durable write")
  expect_identical(metadata$status, "completed")
  expect_false(file.exists(primary))
})

test_that("recoverable idempotency claims do not allocate duplicate jobs", {
  root <- tempfile("repository-recovered-claim-")
  repository <- LibeRties:::.ls_job_repository(root)
  job <- repository_test_job()
  first <- repository_test_submit(repository, job, key = "existing-request")
  primary <- LibeRties:::.ls_idempotency_path(root, "alice", "existing-request")
  expect_true(file.rename(primary, paste0(primary, ".previous")))
  expect_warning(
    replay <- repository_test_submit(repository, job, key = "existing-request"),
    "Recovered interrupted durable write"
  )
  expect_identical(replay$id, first$id)
  expect_true(replay$replayed)
  expect_equal(nrow(repository$list("alice")), 1L)
  changed <- job
  changed$label <- "different payload"
  expect_error(suppressWarnings(
    repository_test_submit(repository, changed, key = "existing-request")
  ), "different payload")
})

test_that("repository only reads completed checksum-verified results", {
  root <- tempfile("repository-result-")
  repository <- LibeRties:::.ls_job_repository(root)
  submitted <- repository_test_submit(repository, repository_test_job())
  id <- submitted$id
  expect_error(repository$result(id, "alice"), "no completed result")
  job_dir <- LibeRties:::.ls_job_dir(root, "alice", id)
  result_path <- LibeRties:::.ls_result_path(job_dir)
  value <- list(predictions = c(1, 0.5))
  LibeRties:::.ls_atomic_save_rds(value, result_path)
  LibeRties:::.ls_update_meta(job_dir, list(
    status = "completed", result_sha256 = LibeRties:::.ls_sha256(result_path),
    result_md5 = LibeRties:::.ls_md5(result_path)
  ), allowed_status = "queued")
  expect_identical(repository$result(id, "alice"), value)
  LibeRties:::.ls_atomic_save_rds(list(predictions = c(9, 9)), result_path)
  expect_error(repository$result(id, "alice"), "Result checksum mismatch")
})

test_that("queue facades use current root rather than a stale cached repository", {
  queue <- ls_local_queue(tempfile("repository-root-a-"))
  root_a <- queue$root
  first <- queue$submit(repository_test_job(), start = FALSE)
  queue$root <- LibeRties:::.ls_ensure_dir(tempfile("repository-root-b-"))
  expect_equal(nrow(queue$list()), 0L)
  expect_error(queue$status(first), "Unknown job id")
  second <- queue$submit(repository_test_job(), start = FALSE)
  expect_identical(queue$list()$id, as.character(second))
  expect_identical(LibeRties:::.ls_job_repository(root_a)$list("local")$id,
                   as.character(first))
})
