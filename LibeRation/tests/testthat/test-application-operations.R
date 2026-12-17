liber_operation_test_ports <- function() {
  list(
    record = function(success, value, update_result = TRUE) force(value),
    update_fit = function(...) invisible(NULL),
    reset_lazy_payloads = function(...) invisible(NULL),
    invalidate_ai_context = function(...) invisible(NULL),
    start_background = function(...) invisible(NULL),
    append_log = function(...) invisible(NULL),
    send_workbench_patch = function(...) invisible(NULL),
    compile = function(model) invisible(model),
    view = list(rows = .liber_payload_rows),
    knowledge = list(guide = function() list(), documentation = function(...) list()),
    publish_document = function(...) invisible(NULL)
  )
}

test_that("workbench application services and repositories construct lazily", {
  ports <- liber_operation_test_ports()
  expect_type(.liber_project_repository(stop("workspace forced")), "list")
  for (factory in list(.liber_model_service, .liber_selection_service,
                       .liber_report_service, .liber_diagnostic_service)) {
    expect_type(factory(stop("state forced"), list(), ports), "list")
  }
})

test_that("model edits compile before replacing the selected model", {
  state <- new.env(parent = emptyenv())
  state$model <- .liber_model_template(1L)
  before <- state$model
  state$snapshot <- "saved-version"
  ports <- liber_operation_test_ports()
  ports$compile <- function(model) stop("compile rejected")
  service <- .liber_model_service(state, list(), ports)
  expect_error(service$handle("update_model", list()), "compile rejected")
  expect_identical(state$model, before)
  expect_identical(state$snapshot, "saved-version")
  ports$compile <- function(model) invisible(NULL)
  service <- .liber_model_service(state, list(), ports)
  service$handle("update_model", list())
  expect_null(state$snapshot)
  expect_null(state$run)
  expect_identical(state$diagnostics, list())
})

test_that("opening a run retains lookup order and lazy view invalidation", {
  state <- new.env(parent = emptyenv())
  events <- character()
  result <- data.frame(IPRED = 2)
  opened <- list(id = "run", project = "project", model = "model",
                 data = "data", result = result)
  repository <- list(
    load = function(project, snapshot) { events <<- c(events, "load"); opened },
    list = function(project) {
      events <<- c(events, "list")
      data.frame(id = "run", entry_type = "run", parent_id = "version", run_number = 1L)
    },
    saved_report = function(project) { events <<- c(events, "report"); NULL },
    load_diagnostics = function(project, run) { events <<- c(events, "diagnostics"); list(vpc = "saved") }
  )
  ports <- liber_operation_test_ports()
  ports$reset_lazy_payloads <- function(...) events <<- c(events, "reset-lazy")
  ports$update_fit <- function(...) events <<- c(events, "fit-summary")
  service <- .liber_selection_service(state, repository, ports)
  service$load_run("project", "run")
  expect_identical(events, c("load", "list", "report", "diagnostics", "reset-lazy", "fit-summary"))
  expect_identical(state$snapshot, "version")
  expect_identical(state$run, "run")
  expect_identical(state$result, result)
})

test_that("saved diagnostic payloads are projected without starting computation", {
  state <- new.env(parent = emptyenv())
  state$run <- "run"
  state$fit <- structure(list(), class = "nm_fit")
  state$diagnostics <- list(gof = "saved-gof", vpc = "saved-vpc")
  state$diagnostic_payload <- character()
  patches <- list()
  ports <- liber_operation_test_ports()
  ports$start_background <- function(...) stop("unexpected computation")
  ports$view$fit <- function(fit, include_gof, gof) list(gof = gof)
  ports$view$diagnostics <- function(diagnostics, payload) list(available = payload, vpc = diagnostics$vpc)
  ports$send_workbench_patch <- function(...) patches[[length(patches) + 1L]] <<- list(...)
  service <- .liber_diagnostic_service(state, list(), ports)
  service$handle("load_payload", list(kind = "gof"))
  service$handle("load_payload", list(kind = "vpc"))
  expect_true(state$gof_payload)
  expect_identical(patches[[1L]]$fit$gof, "saved-gof")
  expect_identical(patches[[2L]]$diagnostics$vpc, "saved-vpc")
  expect_identical(state$diagnostic_payload, "vpc")
})

test_that("background diagnostics persist without replacing a different selected run", {
  state <- new.env(parent = emptyenv())
  state$project <- "project"; state$run <- "currently-open"
  state$diagnostics <- list(current = TRUE)
  saved <- NULL
  repository <- list(save_diagnostics = function(project, run, diagnostics) {
    saved <<- list(project, run, diagnostics)
    diagnostics
  })
  accept <- .liber_result_acceptance(state, repository, list(), liber_operation_test_ports())
  accept(list(metadata = list(operation = "diagnostics", project = "project", run = "older-run"),
              result = list(vpc = "completed")))
  expect_identical(saved, list("project", "older-run", list(vpc = "completed")))
  expect_identical(state$diagnostics, list(current = TRUE))
})

test_that("returning to the same run never revives an earlier plot or report", {
  state <- new.env(parent = emptyenv())
  state$project <- "project"
  state$run <- "same-id"
  state$selection_revision <- 1L
  state$fit <- structure(list(), class = "nm_fit")
  state$result <- "current"
  ports <- liber_operation_test_ports()
  ports$send_workbench_patch <- function(...) stop("stale patch")
  ports$view$fit <- function(...) stop("stale GOF projected")
  accept <- .liber_result_acceptance(state, list(), list(), ports)
  metadata <- list(project = state$project, run = state$run,
                   selection_revision = state$selection_revision)
  state$run <- "other"
  state$selection_revision <- 2L
  state$run <- "same-id"
  state$selection_revision <- 3L
  for (operation in c("gof", "hmm", "kalman", "report", "report_design",
                      "ai_context", "report_ai_context")) {
    accept(list(metadata = c(metadata, list(operation = operation)), result = list(old = TRUE)))
  }
  expect_identical(state$result, "current")
  expect_null(state$report)
  expect_null(state$ai_context)
  expect_null(state$report_ai_context)
  # An unsaved fit is a real selection, never a wildcard.
  metadata <- list(operation = "gof", project = "project", run = NULL,
                   selection_revision = 3L)
  accept(list(metadata = metadata, result = list(old = TRUE)))
  expect_null(state$gof_payload)
})

test_that("a delayed fit is saved under its submitted version without selecting it", {
  state <- new.env(parent = emptyenv())
  state$project <- "project"
  state$selection_revision <- 1L
  state$snapshot <- "submitted"
  state$model <- .liber_model_template(1L)
  state$fit <- structure(list(), class = "nm_fit")
  state$result <- "current"
  metadata <- list(operation = "estimate", project = state$project,
                   parent_version = state$snapshot, model = state$model,
                   selection_revision = state$selection_revision)
  saved <- list()
  repository <- list(
    available = function() TRUE,
    save_run = function(project, parent, result, ...) {
      saved <<- list(project, parent, result)
      "completed"
    },
    read_dataset = function(...) "new-data"
  )
  ports <- liber_operation_test_ports()
  ports$reset_lazy_payloads <- function(...) {
    state$selection_revision <- state$selection_revision + 1L
  }
  ports$update_fit <- function(fit) state$fit <- fit
  selection <- .liber_selection_service(state, repository, ports)
  accept <- .liber_result_acceptance(state, repository, selection, ports)
  model <- .liber_model_service(state, repository, ports)
  model$handle("update_model", list())
  expect_null(state$fit)
  result <- structure(list(old = TRUE), class = "nm_fit")
  accept(list(metadata = metadata, result = result))
  expect_identical(saved, list("project", "submitted", result))
  expect_null(state$snapshot)
  expect_null(state$run)
  expect_null(state$fit)
  expect_identical(state$result, "current")
  metadata$selection_revision <- state$selection_revision
  accept(list(metadata = metadata, result = result))
  expect_identical(state$fit, result)
  expect_identical(state$run, "completed")
  model$handle("load_csv", list())
  expect_null(state$fit)
  expect_null(state$run)
  expect_null(state$snapshot)
  expect_identical(state$data, "new-data")
})

test_that("repeat lazy requests cannot terminate the session or replace a worker", {
  app <- liber_gui(workspace = tempfile("gui-busy-"), queue = FALSE, launch.browser = NULL)
  shiny::testServer(app[["serverFuncSource"]](), {
    session$setInputs(liber_workbench_event = list(action = "noop"))
    state$fit <- structure(list(), class = "nm_fit")
    tasks$jobs$first <- list(
      id = "first", label = "Preparing plot", started_at = Sys.time(),
      metadata = list(operation = "gof", selection_revision = state$selection_revision,
                      success = "Loaded GOF view data", project = state$project, run = state$run),
      process = list(is_alive = function() TRUE, kill = function() invisible(NULL))
    )
    session$setInputs(liber_workbench_event = list(action = "load_payload", kind = "gof"))
    expect_identical(names(tasks$jobs), "first")
    expect_identical(state$log_current, "Workbench ready")
    session$setInputs(liber_workbench_event = list(
      action = "ai_context_request", project = "", requestId = "second"
    ))
    expect_identical(state$ai_context$request_id, "second")
    expect_false(state$ai_context$available)
    expect_match(state$ai_context$message, "already running")
    expect_identical(names(tasks$jobs), "first")
    session$setInputs(liber_workbench_event = list(action = "cancel_task", id = "old"))
    expect_identical(names(tasks$jobs), "first")
    session$setInputs(liber_workbench_event = list(action = "cancel_task", id = "first"))
    session$setInputs(liber_workbench_event = list(action = "cancel_task", id = "first", nonce = 2))
    expect_length(tasks$jobs, 0L)
  })
})

test_that("AI evidence index does not hydrate run payloads", {
  accesses <- character()
  records <- data.frame(id = c("version", "run"), entry_type = c("version", "run"),
                        label = c("Model", "Fit"), parent_id = c("", "version"),
                        has_result = c(FALSE, TRUE), result_type = c("", "simulation"),
                        created = c("1", "2"), run_number = c(NA_integer_, 1L))
  repository <- list(
    available = function() TRUE, prepare = function() invisible(NULL),
    list = function(project = NULL) if (is.null(project)) data.frame(id = "project", name = "Project") else records,
    load_diagnostics = function(...) { accesses <<- c(accesses, "diagnostics"); list() },
    load = function(...) stop("index hydrated a run")
  )
  evidence <- .liber_project_evidence(repository, "project", detail = "index",
    knowledge = list(guide = function() list(), documentation = function(...) list()))
  expect_true(evidence$available)
  expect_identical(evidence$runs[[1L]]$id, "run")
  expect_identical(accesses, "diagnostics")
  expect_error(.liber_report_evidence(repository, "project", "missing",
    knowledge = list(guide = function() list(), documentation = function(...) list())), "unavailable")
})
test_that("headless result projection preserves diagnostic wire values", {
  projection <- .liber_result_projection
  isolated <- new.env(parent = environment(projection))
  isolated$.liber_gui_rows <- function(...) stop("GUI rows queried")
  isolated$.liber_gui_parameter_values <- function(...) stop("GUI fit queried")
  environment(projection) <- isolated
  expect_identical(projection(NULL), list(status = "idle", message = "Ready"))
  frame <- data.frame(TIME = c(0, 1), median = c(2, 3))
  diagnostic <- structure(list(
    nsim = 20L, observed = frame, simulated = frame, points = frame,
    pc_correct = TRUE, stratify = "SEX",
    stratified = list(list(level = "F", observed = frame, simulated = frame))
  ), class = "nm_vpc")
  payload <- projection(diagnostic)
  expect_identical(payload$observed, .liber_payload_rows(frame))
  expect_identical(payload$points, .liber_payload_rows(frame, 10000L))
  expect_identical(payload$nsim, 20L)
  expect_identical(payload$stratified[[1L]]$level, "F")
  expect_identical(payload$stratified[[1L]]$nsim, 20L)
  expect_true(payload$stratified[[1L]]$pc_correct)
})
