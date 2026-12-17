test_that("design services are lazy and enforce save/discard transitions", {
  fail <- function(...) stop("unexpected port access")
  expect_type(.lity_design_session(stop("state forced"), stop("repository forced")), "list")
  expect_type(.lity_model_selection_service(stop("state forced"), stop("repository forced"),
                                            stop("catalogue forced"), fail), "list")
  expect_type(.lity_design_operation_service(stop("state forced"), stop("executor forced")), "list")
  state <- new.env(parent = emptyenv())
  state$design <- list(name = "Original", metadata = list())
  state$criterion <- structure(list(type = "D", name = "D"), class = "lity_criterion")
  state$saved_hash <- ""
  state$current_series <- "series"
  state$current_version <- "old"
  state$revision <- 2L
  loaded <- list(name = "Restored", metadata = list(design_criterion = state$criterion))
  events <- character()
  repository <- list(
    history = function() data.frame(series_id = "series", version_id = "new",
                                    series_name = "Saved", label = "New"),
    load_version = function(...) { events <<- c(events, "load"); loaded },
    save_version = function(...) {
      events <<- c(events, "save")
      list(series_id = "series", version_id = "saved", design_hash = "hash")
    }
  )
  service <- .lity_design_session(state, repository)
  expect_true(service$dirty())
  expect_error(service$handle("design_switch", list(seriesId = "series", versionId = "new")),
               "unsaved changes")
  expect_length(events, 0L)
  service$handle("design_switch", list(seriesId = "series", versionId = "new", resolution = "save"))
  expect_identical(events, c("save", "load"))
  expect_identical(state$design, loaded)
  expect_identical(state$revision, 3L)
  expect_false(service$dirty())
})

test_that("design operation requests preserve controls and reject stale results", {
  state <- new.env(parent = emptyenv())
  state$design <- list(variables = list())
  state$criterion <- list(type = "D")
  state$revision <- 7L
  requests <- list()
  signals <- 0L
  executor <- list(
    start = function(...) requests[[length(requests) + 1L]] <<- list(...),
    signal = function() signals <<- signals + 1L,
    notify = function() invisible(NULL), cancel = function(id) identical(id, "current")
  )
  service <- .lity_design_operation_service(state, executor)
  service$handle("simulate", list(n = 3L, seed = 81L, fit = TRUE, method = "FO"))
  expect_identical(requests[[1L]]$args$arguments$seed, 81L)
  expect_identical(requests[[1L]]$metadata$revision, 7L)
  expect_identical(signals, 1L)
  service$accept(list(status = "completed", metadata = list(operation = "simulate", revision = 6L, n = 3L), result = "old"))
  expect_null(state$simulation)
  expect_identical(state$status$level, "warning")
  service$accept(list(status = "completed", metadata = list(operation = "simulate", revision = 7L, n = 3L), result = "current"))
  expect_identical(state$simulation, "current")
  service$handle("cancel_task", list(id = "old"))
  expect_identical(state$status$level, "success")
  service$handle("cancel_task", list(id = "current"))
  expect_identical(state$status$level, "warning")
  state$revision <- 8L
  service$accept(list(status = "failed", metadata = requests[[1L]]$metadata, error = "old"))
  expect_false(identical(state$status$level, "error"))
  service$accept(list(status = "completed", metadata = list(operation = "report", revision = 7L),
                      result = "old-report"))
  expect_false(identical(state$status$level, "success"))
})

test_that("model preview requires matching selection before applying", {
  state <- new.env(parent = emptyenv())
  state$revision <- 1L
  state$design <- lity_example()$design
  model <- state$design$model
  messages <- list()
  service <- .lity_model_selection_service(
    state, list(resolve = function(record) list(model = model, provenance = list(source = "test"))),
    list(records = list(list(key = "chosen"))),
    function(message) messages[[length(messages) + 1L]] <<- message
  )
  expect_error(service$handle("model_apply", list(key = "chosen")), "Preview")
  service$handle("model_preview", list(key = "chosen"))
  expect_identical(state$model_candidate$key, "chosen")
  expect_identical(vapply(messages, `[[`, logical(1), "busy"), c(TRUE, FALSE))
  expect_error(service$handle("model_apply", list(key = "other")), "Preview")
  service$handle("model_preview", list(key = "chosen", requestId = "new"))
  expect_error(service$handle("model_apply", list(key = "chosen", requestId = "old")), "Preview")
  state$revision <- 2L
  expect_error(service$handle("model_apply", list(key = "chosen", requestId = "new")), "Preview")
  expect_error(service$handle("model_preview", list(key = "missing")), "Unknown")
  expect_null(state$model_candidate)
})
