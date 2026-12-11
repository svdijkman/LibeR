reconciliation_service_fixture <- function() {
  state <- new.env(parent = emptyenv())
  state$events <- character()
  state$records <- data.frame(id = character(), entry_type = character(),
                              queue_id = character(), queue_job_id = character())
  state$contexts <- list("remote::job-1" = list(
    queue_id = "remote", job_id = "job-1", status = "running",
    project = "project", version = "version", label = "Imported run"
  ))
  state$source <- list(model = "source-model", data = "source-data")
  state$result <- data.frame(IPRED = c(1, 2))
  state$result_error <- NULL
  state$saves <- list()
  state$persisted <- NULL
  state$notifications <- list()
  state$imported <- list()
  state$clock <- as.POSIXct("2026-12-11 12:00:00", tz = "UTC")
  record <- function(event) state$events <- c(state$events, event)
  repository <- list(
    list = function(project) { record("list"); state$records },
    load_version = function(project, version) { record("load-version"); state$source },
    save_run = function(project, version, result, label, model, data, queue_id, queue_job_id) {
      record("save-run")
      state$saves <- c(state$saves, list(list(
        project = project, version = version, result = result, label = label,
        model = model, data = data, queue_id = queue_id, queue_job_id = queue_job_id
      )))
      state$records <- rbind(state$records, data.frame(
        id = "run-1", entry_type = "run", queue_id = queue_id, queue_job_id = queue_job_id
      ))
      "run-1"
    }
  )
  context_store <- list(
    get = function() { record("get-contexts"); state$contexts },
    set = function(contexts) { record("set-contexts"); state$contexts <- contexts },
    save = function() { record("persist-contexts"); state$persisted <- state$contexts }
  )
  queue <- list(result = function(id) {
    record("retrieve-result")
    if (!is.null(state$result_error)) stop(state$result_error)
    state$result
  })
  service <- .liber_run_reconciliation_service(
    repository, context_store, wall_time = function() state$clock,
    notify = function(message, level) {
      state$notifications <- c(state$notifications, list(list(message = message, level = level)))
    },
    on_import = function(context) {
      record("on-import")
      state$imported <- c(state$imported, list(context))
    }
  )
  list(state = state, service = service, queue = queue)
}

test_that("reconciliation service and repository construction are lazy", {
  forbidden <- function(...) stop("adapter invoked during construction")
  service <- .liber_run_reconciliation_service(
    list(list = forbidden, load_version = forbidden, save_run = forbidden),
    list(get = forbidden, set = forbidden, save = forbidden),
    wall_time = forbidden, notify = forbidden, on_import = forbidden
  )
  expect_named(service, c("materialize", "reconcile", "due"))
  repository <- .liber_run_repository(stop("workspace evaluated during construction"))
  expect_named(repository, c("list", "load_version", "save_run"))
})

test_that("completed-run reconciliation preserves import and persistence ordering", {
  fixture <- reconciliation_service_fixture()
  state <- fixture$state
  expect_length(state$events, 0L)
  expect_true(fixture$service$reconcile(
    data.frame(id = "job-1", status = "completed"), fixture$queue, "remote"
  ))
  expect_identical(state$events, c(
    "get-contexts", "list", "retrieve-result", "load-version", "save-run",
    "on-import", "set-contexts", "persist-contexts"
  ))
  expect_identical(state$contexts[[1L]]$run_id, "run-1")
  expect_identical(state$contexts[[1L]]$status, "completed")
  expect_null(state$contexts[[1L]]$materialize_attempted_at)
  expect_null(state$contexts[[1L]]$materialize_error)
  expect_identical(state$persisted, state$contexts)
  expect_identical(state$saves[[1L]]$model, "source-model")
  expect_identical(state$saves[[1L]]$data, "source-data")
  expect_identical(state$saves[[1L]]$queue_id, "remote")
  expect_identical(state$saves[[1L]]$queue_job_id, "job-1")
  expect_length(state$imported, 1L)
})

test_that("an already imported run is reused without downloading or notifying import", {
  fixture <- reconciliation_service_fixture()
  state <- fixture$state
  state$records <- data.frame(id = "saved-run", entry_type = "run", queue_id = "remote", queue_job_id = "job-1")
  context <- state$contexts[[1L]]
  context$materialize_error <- "old failure"
  context$materialize_attempted_at <- "2026-12-11T10:00:00Z"
  imported <- fixture$service$materialize(context, fixture$queue, "job-1")
  expect_identical(state$events, "list")
  expect_identical(imported$run_id, "saved-run")
  expect_null(imported$materialize_error)
  expect_null(imported$materialize_attempted_at)
  expect_length(state$saves, 0L)
  expect_length(state$imported, 0L)
})

test_that("run import retains context then fit then parent-source precedence", {
  for (explicit in c(FALSE, TRUE)) {
    fixture <- reconciliation_service_fixture()
    state <- fixture$state
    state$result <- structure(list(model = "fit-model", data = "fit-data"), class = "nm_fit")
    context <- state$contexts[[1L]]
    if (explicit) {
      context$model <- "context-model"
      context$data <- "context-data"
    }
    fixture$service$materialize(context, fixture$queue, "job-1")
    expect_identical(state$saves[[1L]]$model, if (explicit) "context-model" else "fit-model")
    expect_identical(state$saves[[1L]]$data, if (explicit) "context-data" else "fit-data")
    expect_identical(state$events, c("list", "retrieve-result", "load-version", "save-run", "on-import"))
  }
})

test_that("failed completed-result downloads retain retry state and the 30-second delay", {
  fixture <- reconciliation_service_fixture()
  state <- fixture$state
  state$result_error <- "temporary result download failure"
  jobs <- data.frame(id = "job-1", status = "completed")
  expect_true(fixture$service$reconcile(jobs, fixture$queue, "remote"))
  expect_identical(state$persisted[[1L]]$status, "completed")
  expect_identical(state$persisted[[1L]]$materialize_error, state$result_error)
  expect_length(state$saves, 0L)
  expect_length(state$notifications, 1L)
  state$clock <- state$clock + 29
  expect_false(fixture$service$reconcile(jobs, fixture$queue, "remote"))
  expect_equal(sum(state$events == "retrieve-result"), 1L)
  state$clock <- state$clock + 1
  expect_true(fixture$service$reconcile(jobs, fixture$queue, "remote"))
  expect_length(state$notifications, 1L)
  state$result_error <- NULL
  state$clock <- state$clock + 30
  expect_true(fixture$service$reconcile(jobs, fixture$queue, "remote"))
  expect_identical(state$persisted[[1L]]$run_id, "run-1")
  expect_null(state$persisted[[1L]]$materialize_error)
  expect_length(state$saves, 1L)
})

test_that("queue namespaces and legacy context keys retain their reconciliation semantics", {
  fixture <- reconciliation_service_fixture()
  state <- fixture$state
  jobs <- data.frame(id = "job-1", status = "completed")
  expect_false(fixture$service$reconcile(jobs, fixture$queue, "other"))
  expect_identical(state$events, "get-contexts")
  expect_length(state$saves, 0L)
  names(state$contexts) <- "job-1"
  expect_true(fixture$service$reconcile(jobs, fixture$queue, "remote"))
  expect_named(state$contexts, "remote::job-1")
  expect_length(state$saves, 1L)
})

test_that("status-only updates persist without loading data or results", {
  fixture <- reconciliation_service_fixture()
  state <- fixture$state
  expect_true(fixture$service$reconcile(
    data.frame(id = "job-1", status = "cancelled"), fixture$queue, "remote"
  ))
  expect_identical(state$events, c("get-contexts", "set-contexts", "persist-contexts"))
  expect_identical(state$persisted[[1L]]$status, "cancelled")
  expect_false(fixture$service$due(state$contexts[[1L]]))
  expect_false(fixture$service$reconcile(data.frame(), fixture$queue, "remote"))
  expect_false(fixture$service$reconcile(data.frame(id = "job-1"), fixture$queue, "remote"))
  expect_false(fixture$service$reconcile(data.frame(id = "job-1", status = "completed"), NULL, "remote"))
})
