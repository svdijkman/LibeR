test_that("assessment workers retain requested covariate policies", {
  received <- NULL
  testthat::local_mocked_bindings(
    lator_assess = function(patient, model, endpoint, mode, process_scale,
                            covariate_policies = list(), ...) {
      received <<- covariate_policies
      "assessed"
    },
    .package = "LibeRator"
  )
  policies <- list(WT = list(method = "locf", max_age = 48))
  arguments <- list(patient = "patient", model = "model", endpoint = "endpoint",
                    mode = "static", process_scale = 0.1,
                    covariate_policies = policies)
  expect_identical(.lator_gui_background_task("assess", arguments), "assessed")
  expect_identical(received, policies)
  arguments$covariate_policies <- NULL
  .lator_gui_background_task("assess", arguments)
  expect_identical(received, list())
})

test_that("regimen workers retain requested residual variability", {
  received <- NULL
  testthat::local_mocked_bindings(
    lator_regimen_optimise = function(assessment, patient, candidates,
                                     nsim, grid_step, residual = FALSE) {
      received <<- residual
      "compared"
    },
    .package = "LibeRator"
  )
  arguments <- list(assessment = "assessment", patient = "patient",
                    candidates = "candidates", nsim = 2L,
                    grid_step = 1, residual = TRUE)
  expect_identical(.lator_gui_background_task("optimise", arguments), "compared")
  expect_true(received)
  arguments$residual <- FALSE
  .lator_gui_background_task("optimise", arguments)
  expect_false(received)
  arguments$residual <- NULL
  .lator_gui_background_task("optimise", arguments)
  expect_false(received)
})
