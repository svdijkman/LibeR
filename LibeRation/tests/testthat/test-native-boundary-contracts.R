test_that("native column adapters remap each subject before consuming its name", {
  fixture <- estimation_fixture()
  old <- options(LibeRation.subject_data_views = TRUE)
  on.exit(options(old), add = TRUE)
  viewed <- .nm_estimation_context_build(fixture$model, fixture$data, method = "FOCEI")
  options(LibeRation.subject_data_views = FALSE)
  copied <- .nm_estimation_context_build(fixture$model, fixture$data, method = "FOCEI")
  expect_equal(viewed$n_subjects, 3L)
  for (subject in seq_len(viewed$n_subjects)) {
    parameters <- list(theta = fixture$model$THETAS$Value, eta = 0,
                       sigma = fixture$model$SIGMAS$Value, jacobian = TRUE)
    actual <- do.call(viewed$subjects[[subject]]$prediction, parameters)
    expected <- do.call(copied$subjects[[subject]]$prediction, parameters)
    expect_identical(actual, expected)
    expect_identical(viewed$subjects[[subject]]$data_materializations, 0L)
  }
})

test_that("native nonparametric adapters retain result schemas and ordered reductions", {
  loglik <- matrix(log(c(0.8, 0.3, 0.2, 0.7)), 2L, 2L)
  for (solver in list(.liberation_np_weights, .liberation_np_weights_interior)) {
    fitted <- solver(loglik, c(0.5, 0.5), 100L, 1e-8)
    expect_true(all(c("weights", "responsibilities", "log_likelihood",
                      "iterations", "history") %in% names(fitted)))
    expect_equal(dim(fitted$responsibilities), c(2L, 2L))
    expect_equal(rowSums(fitted$responsibilities), c(1, 1), tolerance = 1e-14)
    expect_equal(sum(fitted$weights), 1, tolerance = 1e-14)
    reference <- .liberation_np_responsibilities(loglik, fitted$weights)
    expect_identical(fitted$responsibilities, reference$responsibilities)
    expect_identical(fitted$log_likelihood, reference$log_likelihood)
  }
})

test_that("adaptive GQ cannot bypass native proposal input validation", {
  fixture <- estimation_fixture()
  fixture$model$NUMERICAL_MODE <- "liber_optimized"
  context <- .nm_estimation_context_build(fixture$model, fixture$data, method = "GQ")
  map <- .nm_outer_map(context$model)
  nodes <- .nm_gq_design(context, order = 3L)$normals[[1L]]
  stochastic <- .nm_stochastic_eta_context(context)
  expect_false(is.null(stochastic))
  config <- .nm_bayes_cpp_map_config(context, map)
  invalid_sigma <- config
  invalid_sigma$sigma[[1L]] <- Inf
  wrong_dimension <- config
  wrong_dimension$theta <- c(config$theta, 1)
  for (case in list(
    list(config = invalid_sigma, error = "Persistent stochastic SIGMAs must be finite"),
    list(config = wrong_dimension, error = "Persistent stochastic parameter dimensions changed"))) {
    pointer <- .liberation_gq_context_create(
      stochastic, case$config, nodes, attr(nodes, "log_measure"),
      attr(nodes, "measure_sign"), TRUE, 40L, 1e-7)
    expect_error(.liberation_gq_context_eval(pointer, map$start, TRUE),
                 case$error, fixed = TRUE)
  }
})
