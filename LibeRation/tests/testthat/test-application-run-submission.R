submission_service_fixture <- function() {
  state <- new.env(parent = emptyenv())
  state$contexts <- list()
  state$intents <- list()
  state$saved <- list()
  state$events <- character()
  state$notifications <- list()
  state$clock <- as.POSIXct("2026-12-11 12:00:00", tz = "UTC")
  state$key <- paste0("liberation-", paste(rep("a", 64L), collapse = ""))
  record <- function(event) state$events <- c(state$events, event)
  repository <- list(
    write = function(job) {
      record("write-intent")
      state$intents[[state$key]] <- job
      state$key
    },
    read = function(key) {
      record("read-intent")
      state$intents[[key]]
    },
    remove = function(key) {
      record("remove-intent")
      state$intents[[key]] <- NULL
      invisible(TRUE)
    }
  )
  contexts <- list(
    get = function() state$contexts,
    set = function(value) {
      record("set-contexts")
      state$contexts <- value
    },
    save = function() {
      record("save-contexts")
      state$saved <- state$contexts
    }
  )
  service <- LibeRation:::.liber_run_submission_service(
    repository, contexts,
    now = function() format(state$clock, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
    wall_time = function() state$clock,
    notify = function(message, level) {
      state$notifications <- c(state$notifications, list(list(message = message, level = level)))
    }
  )
  list(state = state, service = service, record = record)
}

test_that("submission service construction does not call its adapters", {
  forbidden <- function(...) stop("adapter was invoked at construction")
  service <- LibeRation:::.liber_run_submission_service(
    list(write = forbidden, read = forbidden, remove = forbidden),
    list(get = forbidden, set = forbidden, save = forbidden),
    now = forbidden, wall_time = forbidden, notify = forbidden
  )
  expect_named(service, c("submit", "retry", "attempt", "due"))
  expect_true(all(vapply(service, is.function, logical(1))))
})

test_that("submission persists intent before sending and acknowledgement before cleanup", {
  fixture <- submission_service_fixture()
  state <- fixture$state
  job <- list(type = "simulate", label = "Headless run")
  queue <- list(submit = function(received, idempotency_key) {
    fixture$record("submit")
    expect_identical(received, job)
    expect_identical(idempotency_key, state$key)
    expect_identical(state$saved[[1L]]$status, "submitting")
    expect_identical(state$saved[[1L]]$submission_attempted_at, "2026-12-11T12:00:00Z")
    "job-1"
  })
  id <- fixture$service$submit(queue, job, list(queue_id = "remote", project = "p", version = "v"))
  expect_identical(id, "job-1")
  expect_identical(state$events, c(
    "write-intent", "set-contexts", "save-contexts",
    "set-contexts", "save-contexts", "read-intent", "submit",
    "set-contexts", "save-contexts", "remove-intent"
  ))
  expect_named(state$contexts, "remote::job-1")
  context <- state$contexts[[1L]]
  expect_identical(context$status, "queued")
  expect_identical(context$idempotency_key, state$key)
  expect_null(context$submission_key)
  expect_null(context$submission_attempted_at)
  expect_identical(state$saved, state$contexts)
  expect_length(state$intents, 0L)
})

test_that("ambiguous submission retains the same intent and respects retry timing", {
  fixture <- submission_service_fixture()
  state <- fixture$state
  state$calls <- 0L
  state$keys <- character()
  queue <- list(submit = function(job, idempotency_key) {
    state$calls <- state$calls + 1L
    state$keys <- c(state$keys, idempotency_key)
    if (state$calls == 1L) stop("connection lost after acceptance")
    "job-1"
  })
  expect_error(
    fixture$service$submit(queue, list(type = "simulate"), list(queue_id = "remote")),
    "connection lost after acceptance"
  )
  expect_identical(state$saved[[1L]]$status, "submitting")
  expect_identical(state$saved[[1L]]$submission_key, state$key)
  expect_identical(state$saved[[1L]]$submission_error, "connection lost after acceptance")
  expect_length(state$intents, 1L)
  state$clock <- state$clock + 29
  expect_false(fixture$service$retry(queue, "remote"))
  expect_identical(state$calls, 1L)
  state$clock <- state$clock + 1
  expect_true(fixture$service$retry(queue, "remote"))
  expect_identical(state$keys, rep(state$key, 2L))
  expect_named(state$contexts, "remote::job-1")
  expect_length(state$intents, 0L)
  expect_identical(state$notifications, list(list(message = "Recovered queued submission job-1", level = "info")))
})

test_that("retries select the requested queue and avoid repeated error notifications", {
  fixture <- submission_service_fixture()
  state <- fixture$state
  state$error <- "unavailable"
  queue <- list(submit = function(...) stop(state$error))
  expect_error(fixture$service$submit(queue, list(), list(queue_id = "remote")), "unavailable")
  expect_false(fixture$service$retry(queue, "different", force = TRUE))
  expect_false(fixture$service$retry(queue, "remote", force = TRUE))
  expect_length(state$notifications, 0L)
  state$error <- "changed failure"
  expect_false(fixture$service$retry(queue, "remote", force = TRUE))
  expect_length(state$notifications, 1L)
  expect_identical(state$notifications[[1L]]$level, "error")
  expect_match(state$notifications[[1L]]$message, "changed failure", fixed = TRUE)
  expect_false(fixture$service$retry(queue, "remote", force = TRUE))
  expect_length(state$notifications, 1L)
  expect_length(state$intents, 1L)
})

test_that("queue callbacks cannot overwrite unrelated context updates", {
  fixture <- submission_service_fixture()
  state <- fixture$state
  queue <- list(submit = function(...) {
    state$contexts$unrelated <- list(status = "completed", queue_id = "other")
    "job-1"
  })
  fixture$service$submit(queue, list(), list(queue_id = "remote"))
  expect_identical(state$contexts$unrelated, list(status = "completed", queue_id = "other"))
  expect_identical(state$contexts[["remote::job-1"]]$status, "queued")
})

test_that("persistence failure does not send a job or discard its durable intent", {
  fixture <- submission_service_fixture()
  called <- FALSE
  service <- LibeRation:::.liber_run_submission_service(
    list(write = function(job) "intent", read = function(key) list(), remove = function(key) stop("removed")),
    list(get = function() list(), set = function(value) invisible(NULL), save = function() stop("disk full"))
  )
  expect_error(service$submit(list(submit = function(...) called <<- TRUE), list(), list(queue_id = "remote")), "disk full")
  expect_false(called)
})

test_that("submission repository retains the existing typed envelope and integrity gate", {
  skip_if_not_installed("LibeRties")
  root <- tempfile("headless-submission-repository-")
  on.exit(unlink(root, recursive = TRUE, force = TRUE), add = TRUE)
  workspace <- nm_workspace(root)
  model <- nm_model(
    INPUT = c("ID", "TIME", "EVID", "AMT", "DV", "MDV"), ADVAN = 1,
    PRED = "CL=THETA(1);V=THETA(2);S1=V", ERROR = "Y=F",
    THETAS = data.frame(THETA = 1:2, Value = c(2, 20))
  )
  job <- LibeRties::ls_job("simulate", model,
    data.frame(ID = 1, TIME = c(0, 1), EVID = c(1, 0), AMT = c(100, 0), DV = NA_real_, MDV = c(1, 0)))
  repository <- LibeRation:::.liber_submission_repository(workspace)
  key <- repository$write(job)
  recovered <- repository$read(key)
  expect_identical(recovered$type, job$type)
  expect_equal(recovered$data, job$data)
  path <- LibeRation:::.liber_submission_path(workspace, key)
  envelope <- readRDS(path)
  expect_identical(envelope$schema, "liberation.submission-intent")
  expect_identical(envelope$version, 1L)
  envelope$wire_sha256 <- "tampered"
  saveRDS(envelope, path)
  expect_error(repository$read(key), "integrity validation", fixed = TRUE)
  expect_true(repository$remove(key))
  expect_false(file.exists(path))
})
