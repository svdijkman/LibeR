journal_test_jobs <- function() {
  list(`team::1` = list(queue_id = "team", job_id = "1", project = "p",
                        version = "v", status = "running"))
}

test_that("old settings migrate journal first, including on a direct preferences write", {
  for (read_first in c(TRUE, FALSE)) {
    ws <- nm_workspace(tempfile("migrate-"))
    prefs <- .liber_client_settings_path(ws)
    path <- .liber_job_journal_path(ws)
    jobs <- journal_test_jobs()
    legacy <- jobs
    legacy[[1]]$data <- data.frame(id = 1)
    legacy[[1]]$model <- list(secret = "model")
    legacy[[1]]$token <- "secret"
    .nm_workspace_atomic_save(list(
      version = 9L, selected_queue = "team", pending_jobs = legacy
    ), prefs)
    if (read_first) {
      expect_identical(.liber_client_settings_read(ws)$pending_jobs, jobs)
      expect_identical(readRDS(prefs)$pending_jobs, legacy)
      expect_identical(readRDS(path)$jobs, jobs)
      save <- .liber_job_journal(ws, jobs)
      save(list())
      # Simulate restart before the old settings have been rewritten.
      expect_length(.liber_client_settings_read(ws)$pending_jobs, 0L)
    }
    .liber_client_settings_write(ws, "local")
    expect_identical(readRDS(prefs)$version, 10L)
    expect_null(readRDS(prefs)$pending_jobs)
    expect_identical(.liber_job_journal_read(ws), if (read_first) list() else jobs)
  }
})

test_that("migration preserves damaged settings and conflicting associations for repair", {
  ws <- nm_workspace(tempfile("damaged-"))
  prefs <- .liber_client_settings_path(ws)
  journal <- .liber_job_journal_path(ws)
  bare <- list(queue_id = "local", job_id = "1")
  check <- function(pattern) {
    fingerprint <- tools::md5sum(prefs)
    expect_error(.liber_client_settings_read(ws), pattern)
    expect_error(.liber_client_settings_write(ws), pattern)
    expect_identical(tools::md5sum(prefs), fingerprint)
    expect_false(file.exists(journal))
  }
  for (bad in list(list(queue_id = NA_character_, job_id = "1"),
                   c(bare, list(status = c("running", "queued"))),
                   c(bare, list(status = "submitting")))) {
    jobs <- list("1" = bare, "local::1" = bad)
    .nm_workspace_atomic_save(list(version = 9L, pending_jobs = jobs), prefs)
    check("identity")
  }
  writeLines("unreadable", prefs)
  check("Restore the client settings")
  .nm_workspace_atomic_save(list(version = 10L), prefs)
  check("journal is missing")
})

test_that("preferences cannot roll back or corrupt the pending job journal", {
  ws <- nm_workspace(tempfile("journal-"))
  prefs <- .liber_client_settings_path(ws)
  path <- .liber_job_journal_path(ws)
  jobs <- journal_test_jobs()
  save <- .liber_job_journal(ws, list())
  save(jobs)
  expect_false(file.exists(prefs))
  expect_identical(.liber_client_settings_read(ws)$pending_jobs, jobs)
  fingerprint <- tools::md5sum(path)
  .liber_client_settings_write(ws, "other")
  expect_identical(tools::md5sum(path), fingerprint)
  writeLines("corrupt", prefs)
  expect_identical(.liber_client_settings_read(ws)$pending_jobs, jobs)
  expect_true(file.rename(path, paste0(path, ".previous")))
  expect_identical(.liber_job_journal_read(ws), jobs)
  expect_true(file.exists(path))
  .nm_workspace_atomic_save(list(version = 9L, pending_jobs = jobs), prefs)
  damaged <- readRDS(path)
  damaged$jobs[[1L]]$project <- "wrong"
  saveRDS(damaged, path)
  expect_error(.liber_client_settings_read(ws), "integrity")
  expect_error(save(list()), "integrity")
  expect_identical(readRDS(path), damaged)
  damaged$version <- 2L
  damaged$jobs <- jobs
  saveRDS(damaged, path)
  expect_error(.liber_client_settings_read(ws), "integrity")
})

test_that("independent sessions merge changes and reject stale rewrites atomically", {
  ws <- nm_workspace(tempfile("writers-"))
  first <- .liber_job_journal(ws, list())
  other <- .liber_job_journal(ws, list())
  jobs <- journal_test_jobs()
  extra <- list(`local::1` = list(queue_id = "local", job_id = "1", status = "queued"))
  first(jobs)
  other(extra)
  both <- .liber_job_journal_read(ws)
  expect_identical(both, c(jobs, extra))
  stale <- .liber_job_journal(ws, both)
  jobs[[1L]]$status <- "completed"
  first(jobs)
  both[[1L]]$status <- "failed"
  both[[2L]]$status <- "running"
  expect_error(stale(rev(both)), "another session")
  expect_identical(.liber_job_journal_read(ws), c(jobs, extra))
  expect_error(first(list(bad = list(job_id = "42"))), "identity")
  expect_identical(.liber_job_journal_read(ws), c(jobs, extra))
})

test_that("live sessions roll back a failed acknowledgement and retry the same intent", {
  ws <- nm_workspace(tempfile("save-"))
  contexts <- .liber_job_journal_read(ws)
  save <- .liber_job_journal(ws, contexts)
  fail <- TRUE
  store <- .liber_job_context_store(
    ws, contexts, get = function() contexts, set = function(value) contexts <<- value,
    journal = function(value) {
      if (fail && !is.null(value[["team::1"]])) stop("disk full")
      save(value)
    }
  )
  key <- paste0("liberation-", strrep("b", 64L))
  attempts <- character()
  removed <- FALSE
  intents <- list(write = function(job) key, read = function(id) "job",
                  remove = function(id) removed <<- TRUE)
  q <- list(submit = function(job, idempotency_key) {
    attempts <<- c(attempts, idempotency_key)
    "1"
  })
  service <- .liber_run_submission_service(intents, store)
  expect_error(service$submit(q, "job", list(queue_id = "team")), "disk full")
  expect_false(removed)
  expect_identical(contexts, .liber_job_journal_read(ws))
  expect_identical(contexts[[1L]]$status, "submitting")
  fail <- FALSE
  expect_true(service$retry(q, "team", force = TRUE))
  expect_identical(attempts, c(key, key))
  expect_true(removed)
  expect_named(contexts, "team::1")
  expect_identical(contexts, .liber_job_journal_read(ws))
  previous <- contexts
  other <- .liber_job_journal(ws, previous)
  other(list())
  contexts[[1L]]$status <- "running"
  expect_error(store$save(), "another session")
  expect_identical(contexts, previous)
  expect_length(.liber_job_journal_read(ws), 0L)
})

test_that("a crash after acceptance restarts from the persisted submission key", {
  ws <- nm_workspace(tempfile("ack-"))
  key <- paste0("liberation-", strrep("a", 64L))
  attempts <- character()
  removed <- FALSE
  intents <- list(
    write = function(job) key, read = function(id) "job",
    remove = function(id) {
      expect_identical(.liber_job_journal_read(ws)[["team::1"]]$status, "queued")
      removed <<- TRUE
    }
  )
  q <- list(submit = function(job, idempotency_key) {
    expect_identical(.liber_job_journal_read(ws)[[1L]]$submission_key, key)
    attempts <<- c(attempts, idempotency_key)
    "1"
  })
  start <- function(fail = FALSE) {
    contexts <- .liber_client_settings_read(ws)$pending_jobs
    save <- .liber_job_journal(ws, contexts)
    store <- list(
      get = function() contexts, set = function(value) contexts <<- value,
      save = function() {
        if (fail && !is.null(contexts[["team::1"]])) stop("interrupted")
        save(contexts)
      }
    )
    .liber_run_submission_service(intents, store)
  }
  expect_error(start(TRUE)$submit(q, "job", list(queue_id = "team")), "interrupted")
  expect_false(removed)
  expect_identical(.liber_job_journal_read(ws)[[1L]]$status, "submitting")
  expect_true(start()$retry(q, "team", force = TRUE))
  expect_identical(attempts, c(key, key))
  expect_true(removed)
  expect_named(.liber_job_journal_read(ws), "team::1")
  expect_false(start()$retry(q, "team", force = TRUE))
  expect_false(file.exists(.liber_client_settings_path(ws)))
})
