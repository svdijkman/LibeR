test_that("the public ETA sampler preserves native results and random draws", {
  expect_true("nm_eta_draws" %in% getNamespaceExports("LibeRation"))
  for (covariance in list(diag(c(0.5, 1)), matrix(1, 2, 2), diag(c(1, -1e-16)),
                          matrix(c(2, 0.2, 0.4, 1), 2), diag(2L))) {
    set.seed(48)
    expected <- .liberation_mvn_draws(c(1, 2), covariance, 7L)
    seed <- .Random.seed
    set.seed(48)
    actual <- nm_eta_draws(1:2, covariance, 7)
    expect_identical(actual, expected)
    expect_identical(.Random.seed, seed)
    expect_identical(dim(actual), c(7L, 2L))
    set.seed(48)
    invisible(rnorm(14L))
    expect_identical(.Random.seed, seed)
  }
})

test_that("empty and invalid draws preserve the RNG stream", {
  set.seed(84)
  initial <- .Random.seed
  empty <- matrix(numeric(), 0L, 0L)
  expect_identical(nm_eta_draws(numeric(), empty, 7L), matrix(numeric(), 7L, 0L))
  expect_identical(.liberation_mvn_draws(numeric(), empty, 7L), matrix(numeric(), 7L, 0L))
  for (n in list(0, -1L, NA_real_, Inf, 1.2, 2^31, 1:2, "3", TRUE, NULL)) {
    expect_error(nm_eta_draws(0, diag(1), n), "positive integer")
  }
  for (value in list(NA_real_, NaN, Inf, "x", matrix(0), 1i)) {
    expect_error(nm_eta_draws(value, diag(1), 2), "ETA mean")
  }
  for (value in list(2, NULL, diag(2), matrix(Inf), matrix("x"), matrix(1i))) {
    expect_error(nm_eta_draws(0, value, 2), "ETA covariance")
  }
  expect_error(nm_eta_draws(c(0, 0), diag(c(-0.1, 1)), 2L), "positive semidefinite")
  expect_identical(.Random.seed, initial)
})

test_that("the packaged compatibility fallback tracks package and release versions", {
  current <- jsonlite::fromJSON(
    system.file("ecosystem", "compatibility.json", package = "LibeRation", mustWork = TRUE),
    simplifyVector = FALSE)
  fallback <- .liber_compatibility_fallback()
  expect_identical(fallback$release, current$release)
  expect_identical(fallback$packages, current$packages)
  expect_identical(fallback$contracts, current$contracts)
})
