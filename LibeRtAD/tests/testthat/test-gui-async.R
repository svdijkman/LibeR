test_that("GUI background registry returns a native benchmark", {
  registry <- .liber_shared_task_registry()
  id <- .liber_shared_task_start(
    registry, "LibeRtAD", ".ad_gui_background_task",
    args = list(
      case = "rosenbrock", iterations = 2L, warmups = 0L,
      optimize = TRUE, finite_difference = FALSE
    ),
    label = "test benchmark",
    metadata = list(operation = "native")
  )
  expect_true(nzchar(id))
  expect_true(.liber_shared_task_snapshot(registry)$running)
  deadline <- Sys.time() + 30
  while (.liber_shared_task_active(registry) && Sys.time() < deadline) {
    Sys.sleep(0.05)
    .liber_shared_task_poll(registry)
  }
  completed <- .liber_shared_task_take_completed(registry)
  expect_length(completed, 1L)
  expect_identical(completed[[1L]]$status, "completed")
  expect_s3_class(completed[[1L]]$result, "ad_benchmark_result")
})

test_that("GUI background tasks can be cancelled", {
  registry <- .liber_shared_task_registry()
  .liber_shared_task_start(
    registry, "LibeRtAD", ".ad_gui_background_task",
    args = list(
      case = "rosenbrock", iterations = 100000L, warmups = 0L,
      optimize = TRUE, finite_difference = FALSE
    )
  )
  expect_true(.liber_shared_task_cancel_all(registry))
  expect_false(.liber_shared_task_active(registry))
  completed <- .liber_shared_task_take_completed(registry)
  expect_identical(completed[[1L]]$status, "cancelled")
})

test_that("cancellation addresses a single live request and disconnect retires its scope", {
  disconnect <- NULL
  registry <- .liber_shared_task_registry(list(onSessionEnded = function(callback) {
    disconnect <<- callback
  }))
  scope <- .liber_shared_task_snapshot(registry)$scope
  event <- list(requestScope = scope, selectionRevision = 3)
  expect_true(.liber_shared_task_event_current(registry, event, 3L))
  expect_false(.liber_shared_task_event_current(registry, event, 4L))
  expect_false(.liber_shared_task_event_current(.liber_shared_task_registry(), event, 3L))
  killed <- character()
  add <- function(id) {
    registry$jobs[[id]] <- list(id = id, label = id, started_at = Sys.time(),
      process = list(is_alive = function() TRUE, kill = function() killed <<- c(killed, id)))
  }
  add("old")
  before <- .liber_shared_task_snapshot(registry)
  expect_true(.liber_shared_task_cancel_request(registry, "old"))
  after <- .liber_shared_task_snapshot(registry)
  expect_gt(after$revision, before$revision)
  expect_false(after$running)
  add("new")
  for (id in list("old", "", NULL, NA_character_, c("old", "new"), list("new"))) {
    expect_false(.liber_shared_task_cancel_request(registry, id))
  }
  expect_identical(killed, "old")
  expect_identical(.liber_shared_task_snapshot(registry)$id, "new")
  disconnect()
  expect_false(.liber_shared_task_event_current(registry, event, 3L))
  expect_identical(killed, c("old", "new"))
  expect_length(.liber_shared_task_take_completed(registry), 0L)
  expect_false(identical(scope, .liber_shared_task_snapshot(.liber_shared_task_registry())$scope))
})
