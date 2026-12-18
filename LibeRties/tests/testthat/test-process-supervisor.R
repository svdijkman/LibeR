test_that("process supervisors expose a stable lifecycle contract", {
  process <- processx::process$new(
    file.path(R.home("bin"), "Rscript"),
    c("-e", "cat('supervised output\\n')"),
    stdout = "|", stderr = "|", cleanup = TRUE,
    windows_hide_window = TRUE
  )
  supervisor <- ls_supervise_process(process, "test process")
  expect_s3_class(supervisor, "LibeRProcessSupervisor")
  supervisor$wait(timeout = 10000L)
  expect_false(supervisor$is_alive())
  expect_equal(supervisor$get_exit_status(), 0L)
  expect_match(
    paste(supervisor$read_all_output_lines(), collapse = "\n"),
    "supervised output"
  )
  snapshot <- supervisor$snapshot()
  expect_identical(snapshot$schema, "liber.process-supervisor/1")
  expect_identical(snapshot$status, "completed")
})

test_that("process supervisors cancel live process trees", {
  process <- processx::process$new(
    file.path(R.home("bin"), "Rscript"),
    c("-e", "Sys.sleep(30)"),
    stdout = "|", stderr = "|", cleanup = TRUE,
    windows_hide_window = TRUE
  )
  supervisor <- ls_supervise_process(process, "cancel test")
  on.exit(if (supervisor$is_alive()) supervisor$kill_tree(), add = TRUE)
  expect_true(supervisor$is_alive())
  expect_true(supervisor$cancel(timeout = 5000L))
  expect_false(supervisor$is_alive())
})

test_that("cancellation uses the owned handle when the tree misses the child", {
  for (outcome in c("empty", "error", "partial", "stopped", "unsupported")) {
    alive <- TRUE
    calls <- character()
    process <- list(
      is_alive = function() alive,
      poll_io = function(...) NULL,
      get_exit_status = function() NULL,
      kill = function() {
        calls <<- c(calls, "kill")
        alive <<- FALSE
      },
      wait = function(timeout) calls <<- c(calls, paste("wait", timeout))
    )
    if (outcome != "unsupported") {
      process$kill_tree <- function() {
        calls <<- c(calls, "tree")
        if (outcome == "error") stop("Tree lookup failed")
        if (outcome == "stopped") alive <<- FALSE
        if (outcome == "empty") integer() else 42L
      }
    }
    supervisor <- ls_supervise_process(process)
    expect_true(supervisor$cancel(timeout = 125L), info = outcome)
    expect_false(supervisor$is_alive(), info = outcome)
    expect_identical(calls, c(
      if (outcome != "unsupported") "tree",
      if (outcome != "stopped") "kill",
      "wait 125"
    ), info = outcome)
    before <- calls
    expect_false(supervisor$cancel(), info = outcome)
    expect_identical(calls, before, info = outcome)
  }
})

test_that("cancellation needs confirmation that the child stopped", {
  for (outcome in c("still running", "unknown")) {
    waited <- FALSE
    attempts <- 0L
    supervisor <- ls_supervise_process(list(
      is_alive = function() {
        if (waited && outcome == "unknown") stop("Unable to query status")
        TRUE
      },
      poll_io = function(...) NULL,
      get_exit_status = function() NULL,
      kill_tree = function() integer(),
      kill = function() {
        attempts <<- attempts + 1L
        stop("Unable to stop process")
      },
      wait = function(timeout) waited <<- TRUE
    ))
    expect_false(supervisor$cancel(), info = outcome)
    expect_identical(attempts, 1L)
    expect_true(waited)
  }
})
