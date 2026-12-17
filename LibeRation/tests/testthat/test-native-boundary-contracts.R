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

test_that("caller-owned support matrices are independent and keep subject order", {
  likelihood <- matrix(c(1, 3, 2, 2, 4, 6), nrow = 3)
  input <- log(likelihood)
  original <- serialize(input, NULL)
  for (solver in list(.liberation_np_weights, .liberation_np_weights_interior)) {
    first <- solver(input, c(0.4, 0.6), 3L)
    saved <- serialize(first, NULL)
    second <- solver(input, c(0.1, 0.9), 1L)
    second$responsibilities[1L, 1L] <- -1
    invisible(gc())
    expect_identical(serialize(input, NULL), original)
    expect_identical(serialize(first, NULL), saved)
    raw <- sweep(likelihood, 2L, first$weights, "*")
    expect_equal(first$responsibilities, raw / rowSums(raw), tolerance = 1e-14)
  }
})

test_that("support blocks preserve each individual row and ordered likelihood", {
  weights <- c(0.1, 0.3, 0.6)
  x <- matrix(sin(seq_len(131 * 3)), 131L)
  fitted <- .liberation_np_responsibilities(x, weights)
  rows <- lapply(seq_len(nrow(x)), function(i) {
    .liberation_np_responsibilities(x[i, , drop = FALSE], weights)
  })
  expect_identical(fitted$responsibilities, do.call(rbind, lapply(rows, `[[`, "responsibilities")))
  total <- 0
  for (row in rows) total <- total + row$log_likelihood
  expect_identical(fitted$log_likelihood, total)
  x[130, ] <- -Inf
  expect_error(.liberation_np_responsibilities(x, weights), "not finite")
})

test_that("BAYES validates iteration counts before allocating and preserves completed draws", {
  fixture <- estimation_fixture(FALSE)
  fixture$model$NUMERICAL_MODE <- "liber_optimized"
  context <- .nm_estimation_context_build(fixture$model, fixture$data, method = "BAYES")
  map <- .nm_outer_map(context$model)
  config <- .nm_bayes_cpp_map_config(context, map)
  stochastic <- .nm_stochastic_eta_context(context)
  sample_chain <- function(burn) .liberation_stochastic_eta_context_bayes(
    stochastic, config, burn, 5L, 2L, 0.03, 0.09, FALSE, "isotropic",
    20L, 10L, 0.23, 0, "random_walk", 5L, 40L, 1e-7, 5, 0, 1, 0.1, FALSE)
  set.seed(123)
  initial <- .Random.seed
  expect_error(sample_chain(.Machine$integer.max), "chain dimensions")
  expect_identical(.Random.seed, initial)
  draws <- sample_chain(1L)
  saved <- serialize(draws$chain, NULL)
  expect_identical(dim(draws$chain), c(5L, 8L))
  expect_true(all(is.finite(draws$chain)))
  expect_identical(draws$chain[5L, 8L], draws$final_log_posterior)
  invisible(sample_chain(1L))
  invisible(gc())
  expect_identical(serialize(draws$chain, NULL), saved)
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
