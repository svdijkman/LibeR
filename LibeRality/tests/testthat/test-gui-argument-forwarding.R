test_that("trial simulation workers retain the requested seed and previous default", {
  received <- NULL
  testthat::local_mocked_bindings(
    lity_simulate_trials = function(design, n, fit, method, seed = 7301L,
                                    retain_data = TRUE) {
      received <<- list(seed = seed, retain_data = retain_data)
      "simulated"
    },
    .package = "LibeRality"
  )
  arguments <- list(design = "design", n = 2L, fit = FALSE,
                    method = "FOCEI", seed = 9283L)
  expect_identical(.lity_gui_background_task("simulate", arguments), "simulated")
  expect_identical(received$seed, 9283L)
  expect_false(received$retain_data)
  arguments$seed <- NULL
  .lity_gui_background_task("simulate", arguments)
  expect_identical(received$seed, 7301L)
})
