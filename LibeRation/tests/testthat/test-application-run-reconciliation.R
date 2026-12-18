reconciliation_service_fixture <- function() {
  state <- new.env(parent = emptyenv())
  state$events <- character()
  state$records <- data.frame(id = character(), entry_type = character(), parent_id = character(),
                              queue_id = character(), queue_job_id = character())
  state$contexts <- list("remote::job-1" = list(
    queue_id = "remote", job_id = "job-1", status = "running",
    project = "project", version = "version", label = "Imported run"
  ))
  state$source <- list(model = "source-model", data = "source-data")
  state$result <- data.frame(IPRED = c(1, 2))
  state$saved <- list(id = "saved-run", entry_type = "run", parent_id = "version",
                      project = "project", result = state$result,
                      provenance = list(queue_id = "remote", queue_job_id = "job-1"))
  state$result_error <- NULL
  state$saves <- list()
  state$persisted <- NULL
  state$notifications <- list()
  state$imported <- list()
  state$clock <- as.POSIXct("2026-12-11 12:00:00", tz = "UTC")
  record <- function(event) state$events <- c(state$events, event)
  repository <- list(
    list = function(project) { record("list"); state$records },
    load_version = function(project, version) {
      if (identical(version, "version")) {
        record("load-version")
        return(state$source)
      }
      record("load-saved")
      state$saved
    },
    save_run = function(project, version, result, label, model, data, queue_id, queue_job_id) {
      record("save-run")
      state$saves <- c(state$saves, list(list(
        project = project, version = version, result = result, label = label,
        model = model, data = data, queue_id = queue_id, queue_job_id = queue_job_id
      )))
      state$records <- rbind(state$records, data.frame(
        id = "run-1", entry_type = "run", parent_id = version,
        queue_id = queue_id, queue_job_id = queue_job_id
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
  state$records <- data.frame(id = "saved-run", entry_type = "run", parent_id = "version",
                              queue_id = "remote", queue_job_id = "job-1")
  context <- state$contexts[[1L]]
  context$materialize_error <- "old failure"
  context$materialize_attempted_at <- "2026-12-11T10:00:00Z"
  imported <- fixture$service$materialize(context, fixture$queue, "job-1")
  expect_identical(state$events, c("list", "load-saved"))
  expect_identical(imported$run_id, "saved-run")
  expect_null(imported$materialize_error)
  expect_null(imported$materialize_attempted_at)
  expect_length(state$saves, 0L)
  expect_length(state$imported, 0L)
})

test_that("saved-run recovery rejects contradictory metadata before acknowledging a job", {
  fixture <- reconciliation_service_fixture()
  state <- fixture$state
  context <- state$contexts[[1L]]
  recover <- function(value = context) fixture$service$materialize(value, fixture$queue, "job-1")
  claimed <- c(context, list(run_id = "saved-run"))
  expect_error(recover(claimed), "uniquely")
  record <- data.frame(id = "saved-run", entry_type = "run", parent_id = "version",
                       queue_id = "remote", queue_job_id = "job-1")
  state$records <- rbind(record, record)
  expect_error(recover(), "uniquely")
  state$records <- transform(record, parent_id = "other")
  expect_error(recover(), "model version")
  state$records <- record
  expect_error(recover(c(context, list(run_id = "other"))), "identity")
  saved <- state$saved
  for (change in list(list(id = "other"), list(project = "other"),
                      list(parent_id = "other"), list(entry_type = "version"),
                      list(result = NULL), list(provenance = list(queue_id = "other")),
                      list(provenance = list(queue_job_id = "other")))) {
    state$saved <- utils::modifyList(saved, change)
    expect_error(recover(), "payload")
  }
  state$contexts <- list("job-1" = claimed)
  jobs <- data.frame(id = "job-1", status = "completed")
  expect_false(fixture$service$reconcile(jobs, fixture$queue, "remote"))
  expect_named(state$contexts, "job-1")
  expect_null(state$persisted)
  state$saved <- saved
  expect_true(fixture$service$reconcile(jobs, fixture$queue, "remote"))
  expect_named(state$persisted, "remote::job-1")
  expect_false("retrieve-result" %in% state$events)
  expect_length(state$saves, 0L)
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

test_that("an unchanged legacy association migrates once and only on its owning queue", {
  fixture <- reconciliation_service_fixture()
  state <- fixture$state
  names(state$contexts) <- "job-1"
  original <- state$contexts
  jobs <- data.frame(id = "job-1", status = "running")
  expect_false(fixture$service$reconcile(transform(jobs, status = "completed"), fixture$queue, "other"))
  expect_identical(state$contexts, original)
  expect_identical(state$events, "get-contexts")
  expect_true(fixture$service$reconcile(jobs, fixture$queue, "remote"))
  expect_named(state$persisted, "remote::job-1")
  expect_identical(state$persisted[[1L]], original[[1L]])
  expect_false(fixture$service$reconcile(jobs, fixture$queue, "remote"))
  expect_length(state$saves, 0L)
  expect_equal(sum(state$events == "persist-contexts"), 1L)
})

test_that("matching aliases collapse but another queue's legacy record survives", {
  fixture <- reconciliation_service_fixture()
  state <- fixture$state
  jobs <- data.frame(id = "job-1", status = "running")
  state$contexts[["job-1"]] <- state$contexts[[1L]]
  expect_true(fixture$service$reconcile(jobs, fixture$queue, "remote"))
  expect_named(state$persisted, "remote::job-1")
  other <- state$contexts[[1L]]
  other$queue_id <- "local"
  state$contexts[["job-1"]] <- other
  jobs$status <- "completed"
  expect_true(fixture$service$reconcile(jobs, fixture$queue, "remote"))
  expect_identical(state$persisted[["job-1"]], other)
  expect_identical(state$saves[[1L]]$queue_id, "remote")
  expect_true(fixture$service$reconcile(jobs, fixture$queue, "local"))
  expect_setequal(names(state$persisted), c("local::job-1", "remote::job-1"))
  expect_identical(state$saves[[2L]]$queue_id, "local")
})

test_that("ambiguous or invalid associations cannot be downloaded, relabelled or deleted", {
  fixture <- reconciliation_service_fixture()
  state <- fixture$state
  canonical <- state$contexts
  context <- canonical[[1L]]
  jobs <- data.frame(id = "job-1", status = "completed")
  check <- function(contexts) {
    state$contexts <- contexts
    expect_false(fixture$service$reconcile(jobs, fixture$queue, "remote"))
    expect_identical(state$contexts, contexts)
  }
  for (key in c("queue_id", "job_id")) {
    for (invalid in list(NULL, NA_character_, "", "  ", c("remote", "job-1"),
                         list(context[[key]]), "other::job-1")) {
      bad <- context
      bad[[key]] <- invalid
      check(list("job-1" = bad))
      check(list("remote::job-1" = bad, "job-1" = context))
    }
  }
  check(list("job-1" = utils::modifyList(context, list(job_id = "other"))))
  check(list("remote::job-1" = utils::modifyList(context, list(queue_id = "local"))))
  check(c(canonical, canonical))
  check(c(canonical, list("job-1" = utils::modifyList(context, list(project = "other")))))
  expect_true(all(state$events == "get-contexts"))
  expect_error(fixture$service$materialize(context, fixture$queue, "wrong"), "identity")
  expect_length(state$saves, 0L)
  expect_null(state$persisted)
})

test_that("manual results migrate only the matching v9 association, including saved runs", {
  workspace <- nm_workspace(tempfile("job-manual-"))
  project <- nm_project_create(workspace, "Queue migration")$id
  version <- nm_project_save(workspace, project, label = "Source")
  result <- data.frame(ID = 1, TIME = 1, IPRED = 2)
  run <- nm_project_save_run(workspace, project, version, result,
    queue_id = "local", queue_job_id = "saved")
  context <- function(id, queue = "local") list(
    queue_id = queue, job_id = id, status = "completed", label = id,
    project = project, version = version
  )
  legacy <- list(
    saved = c(context("saved"), list(run_id = run)),
    wrong = c(context("wrong"), list(run_id = run)),
    new = context("new"), foreign = context("foreign", "other"),
    shared = context("shared", "other"), "local::shared" = context("shared"),
    conflict = context("conflict"), "local::conflict" = c(context("conflict"), list(run_id = run)),
    "local::bad" = context("different")
  )
  .nm_workspace_atomic_save(list(version = 9L, selected_queue = "local", pending_jobs = legacy),
                            .liber_client_settings_path(workspace))
  downloads <- character()
  queue <- list(list = function() data.frame(), result = function(id) {
    downloads <<- c(downloads, id)
    result
  })
  app <- liber_gui(queue = queue, workspace = workspace, launch.browser = NULL)
  shiny::testServer(app[["serverFuncSource"]](), {
    session$setInputs(liber_workbench_event = list(action = "noop"))
    open <- function(id, queue = "local") {
      session$setInputs(liber_workbench_event = list(action = "job_result", id = id, queueId = queue))
    }
    open("saved")
    expect_identical(state$run, run)
    expect_null(state$job_context[["saved"]])
    expect_identical(state$job_context[["local::saved"]], legacy$saved)
    open("new")
    expect_identical(state$job_context[["local::new"]]$run_id, state$run)
    open("shared")
    expect_identical(state$job_context[["shared"]], legacy$shared)
    expect_identical(state$job_context[["local::shared"]]$run_id, state$run)
    open("foreign")
    expect_identical(state$job_context[["foreign"]], legacy$foreign)
    expect_null(state$job_context[["local::foreign"]])
    before <- state$job_context
    for (id in list("wrong", "conflict", "bad", "", NA_character_, c("new", "saved"), "local::new")) {
      open(id)
      expect_s3_class(state$result, "error")
      expect_identical(state$job_context, before)
    }
    open("new", c("local", "other"))
    expect_s3_class(state$result, "error")
    expect_identical(state$queue_id, "local")
  })
  expect_identical(downloads, c("new", "shared", "foreign"))
  jobs <- .liber_job_journal_read(workspace)
  expect_identical(jobs[["local::saved"]]$run_id, run)
  expect_null(jobs[["new"]])
  expect_identical(jobs[["wrong"]], legacy$wrong)
  expect_null(jobs[["local::wrong"]])
  expect_identical(jobs[["shared"]], legacy$shared)
  records <- nm_project_list(workspace, project)
  expect_setequal(records$queue_job_id[records$entry_type == "run"], c("saved", "new", "shared"))
})
