test_that("IMP uses the curvature at its returned conditional mode", {
  # Subject 4 from the synthetic IV bolus benchmark. On Rtools45 the last
  # line search fails but the accepted ETA passes the relaxed gradient test.
  t <- c(0.5, 1, 2, 4, 8, 12, 24)
  dv <- c(4.2535160059161328, 3.4593946942752276, 3.7797859027764038,
          2.9627859185029815, 1.4269594315513803, 1.2110811581627563,
          0.24837044671473887)
  data <- data.frame(
    ID = 4L, TIME = c(0, t), EVID = c(1L, rep(0L, 7L)),
    AMT = c(100, rep(0, 7L)), CMT = 1L, DV = c(NA_real_, dv),
    MDV = c(1L, rep(0L, 7L))
  )
  model <- nm_model(
    INPUT = names(data), ADVAN = 1L, TRANS = 2L, DOSECMP = 1L, OBSCMP = 1L,
    PRED = "CL=THETA(1)*exp(ETA(1)); V=THETA(2); S1=V", ERROR = "Y=F+F*ERR(1)",
    THETAS = data.frame(THETA = 1:2, Value = c(1.5, 18), LOWER = c(0.1, 5),
                        UPPER = c(10, 50), FIX = FALSE),
    OMEGAS = data.frame(OMEGA = 1L, Value = 0.1, FIX = FALSE),
    SIGMAS = data.frame(SIGMA = 1L, Value = 0.02, FIX = FALSE),
    LIK_CONFIG = nm_lik_config(error = "proportional", sigma_parameterization = "variance")
  )
  for (policy in c("nonmem_compatibility", "liber_optimized")) {
    ctx <- .nm_estimation_context(.nm_model_with_numerical_mode(model, policy),
                                  data, method = "IMP")
    map <- .nm_outer_map(ctx$model)
    p <- map$decode(map$start)
    mode <- .nm_subject_modes(ctx, p, maxit = 50L, tolerance = 1e-7)[[1L]]
    expect_identical(mode$convergence, 0L)
    evaluator <- ctx$subjects[[1L]]
    fresh <- evaluator$objective_hessian_subset(
      p$theta, mode$par, p$sigma, p$omega, 3L, 3L
    )
    expect_identical(as.numeric(mode$hessian), as.numeric(fresh))

    # Independently differentiate 2 log(F) + (DV/F - 1)^2 / sigma,
    # where F = 100 exp(-a) / V, then add the Gaussian ETA prior.
    a <- t * p$theta[1L] * exp(mode$par) / p$theta[2L]
    u <- dv * p$theta[2L] * exp(a) / 100
    analytic <- 2 / p$omega + sum(
      -2 * a + 2 / p$sigma * ((u * a)^2 + (u - 1) * u * a * (1 + a))
    )
    expect_equal(as.numeric(mode$hessian), as.numeric(analytic), tolerance = 1e-12)
    proposal <- .nm_imp_proposal_from_mode(evaluator, p, matrix(c(-1, 1), 2L), mode)
    expect_equal(as.numeric(proposal$eta), mode$par + c(-1, 1) * sqrt(2 / as.numeric(analytic)),
                 tolerance = 1e-12)
  }
})
