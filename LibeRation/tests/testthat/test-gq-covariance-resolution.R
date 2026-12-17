test_that("GQ covariance resolves negative information at fixed parameters", {
  # The observations make the conditional derivatives zero at the two ETAs.
  # Fit with fixed parameters, then ask for CL information at that same point.
  fixture <- estimation_fixture()
  model <- fixture$model
  model$ERROR <- "Y=F+F*ERR(1)"
  model$LIK_CONFIG <- nm_lik_config(error = "proportional", sigma_parameterization = "variance")
  model$SIGMAS$Value <- 0.02
  eta <- c(-0.2, 0.2)
  a <- 2.4 * exp(eta)
  u <- (1 + sqrt(1 + 4 * 0.02 * (1 - eta / (0.09 * a)))) / 2
  dv <- 5 * exp(-a) * u
  data <- data.frame(
    ID = rep(1:2, each = 2L), TIME = c(0, 24), EVID = c(1, 0),
    AMT = c(100, 0), MDV = c(1, 0), DV = as.vector(rbind(NA_real_, dv))
  )
  fit <- nm_est(model, data, method = "GQ", gq_order = 3L, maxit = 1L, collect_output = FALSE)
  expect_equal(as.numeric(fit$eta), eta, tolerance = 1e-6)
  fit$model$THETAS$FIX[1L] <- FALSE

  # Independent continuous reference. Integrate over log individual clearance
  # so CL enters only through the Gaussian prior. The marginal Hessian of
  # -2 log likelihood is E[H] - Var[gradient]/2 under the posterior.
  reference <- vapply(seq_along(dv), function(i) {
    moment <- function(k) {
      integrand <- function(x) {
        prediction <- 5 * exp(-2.4 * exp(x))
        x^k * exp(-0.5 * ((dv[i] / prediction - 1)^2 / 0.02 + x^2 / 0.09)) / prediction
      }
      sum(stats::integrate(integrand, -3, eta[i], rel.tol = 1e-10)$value,
          stats::integrate(integrand, eta[i], 3, rel.tol = 1e-10)$value)
    }
    m <- vapply(0:2, moment, numeric(1))
    mean <- m[2L] / m[1L]
    variance <- m[3L] / m[1L] - mean^2
    c(score = mean / 0.09, information = (1 + mean) / (2 * 0.09) - variance / (2 * 0.09^2))
  }, numeric(2))
  information <- sum(reference["information", ])
  expected_se <- sqrt(sum(reference["score", ]^2)) / information
  result <- nm_cov_step(fit)
  audit <- result$marginal_information$refinement
  expect_lt(audit$history$minimum[1L], -10)
  expect_gt(audit$history$minimum[2L], 0)
  expect_gt(result$quadrature_order, audit$history$order[2L])
  expect_lte(tail(audit$history$change, 1L), audit$tolerance)
  expect_identical(result$actual_samples, result$quadrature_order)
  expect_equal(result$regularization, 0)
  expect_equal(as.numeric(result$bread), information, tolerance = 1e-4)
  expect_equal(as.numeric(result$se), expected_se, tolerance = 1e-4)
  expect_equal(as.numeric(nm_cov_step(fit, "r")$se), 1 / sqrt(information), tolerance = 1e-4)
  expect_equal(nm_cov_step(fit, convention = "likelihood")$se, result$se, tolerance = 1e-9)
  expect_identical(fit$diagnostics$quadrature_order, 3L)

  # A single positive rule cannot demonstrate agreement. Never silently go
  # beyond the fit's point budget, or invert an indefinite information matrix.
  fit$diagnostics$quadrature_max_points <- 5L
  expect_error(nm_cov_step(fit), "materially indefinite")
  expect_error(nm_cov_step(fit, "hessian"), "point and order limits")
  auto <- nm_cov_step(fit, "auto")
  expect_identical(auto$type, "opg")
  expect_match(auto$bread_fallback, "materially indefinite")
  expect_equal(auto$se, nm_cov_step(fit, "s")$se)
  expect_identical(auto$quadrature_order, 3L)

  # Two subjects cannot supply a full-rank OPG for three parameters.
  fit$model$THETAS$FIX[2L] <- FALSE
  fit$model$SIGMAS$FIX[1L] <- FALSE
  expect_error(nm_cov_step(fit, "auto"), "subject-score matrix is also unstable")
})

test_that("quadrature agreement measures changes on each parameter scale", {
  original <- diag(c(1e-8, 1e4))
  changed <- original
  changed[1L, 2L] <- changed[2L, 1L] <- 2e-4
  expect_equal(.nm_covariance_grid_change(changed, original), 0.02)
  expect_identical(.nm_covariance_grid_change(original, original * 0), Inf)
})
