# The independent review found that these initial FOCEI population evaluations
# could exhaust twelve whole-mode restarts. Keep the synthetic seed/design local
# to package tests rather than depending on an ecosystem checkout at test time.
population_retaping_fixture <- function(advan) {
  times <- c(0, 0.5, 1, 2, 4, 8, 12, 24)
  data <- do.call(rbind, lapply(seq_len(20L), function(id) data.frame(
    ID = id, TIME = times, EVID = c(1L, rep(0L, 7L)),
    AMT = c(100, rep(0, 7L)), CMT = 1L,
    DV = NA_real_, MDV = c(1L, rep(0L, 7L))
  )))
  three <- advan == 11L
  values <- if (three) c(1.5, 10, 2, 20, 0.8, 50) else c(0.08, 18)
  model <- nm_model(
    INPUT = names(data), ADVAN = advan, TRANS = if (three) 4L else 1L,
    DOSECMP = 1L, OBSCMP = 1L,
    PRED = if (three) paste(
      "CL=THETA(1)*exp(ETA(1)); V1=THETA(2); Q2=THETA(3);",
      "V2=THETA(4); Q3=THETA(5); V3=THETA(6); S1=V1"
    ) else "K=THETA(1)*exp(ETA(1)); V=THETA(2); S1=V",
    DES = if (advan %in% c(6L, 13L)) "DADT(1)=-K*A(1)" else "",
    ERROR = "Y=F+F*ERR(1)",
    THETAS = data.frame(
      THETA = seq_along(values), Value = values,
      LOWER = if (three) values / 20 else c(0.005, 5),
      UPPER = if (three) values * 20 else c(1, 50), FIX = FALSE
    ),
    OMEGAS = data.frame(OMEGA = 1L, Value = 0.1, FIX = FALSE),
    SIGMAS = data.frame(SIGMA = 1L, Value = 0.02, FIX = FALSE),
    LIK_CONFIG = nm_lik_config(error = "proportional", sigma_parameterization = "variance")
  )
  generated <- nm_simulate(
    model, data, theta = if (three) c(2, 12, 3, 25, 1.2, 60) else c(0.1, 20),
    omega = 0.12, sigma = 0.02, random_effects = TRUE, residual = TRUE,
    seed = 20260713L
  )
  list(model = model, data = as.data.frame(generated[model$INPUT]))
}

test_that("domain errors leave the next conditional and prediction recordings usable", {
  fixture <- population_retaping_fixture(11L)
  data <- fixture$data[fixture$data$ID == 1L, ]
  engine <- nm_compile(fixture$model)
  invalid <- fixture$model$THETAS$Value
  invalid[1L] <- -1
  before <- engine$objective(data)
  expect_error(engine$objective_tape(data, theta = invalid), "positive K10")
  expect_error(engine$prediction_tape(data, theta = invalid), "positive K10")
  after <- engine$objective(data)
  expect_identical(after$value, before$value)
  expect_identical(after$gradient, before$gradient)
  jacobian <- engine$prediction_derivatives(data)$jacobian
  expect_true(length(jacobian) > 0L && all(is.finite(jacobian)))
})

test_that("FOCEI differentiates the recovered three-compartment mode with copied data", {
  old <- options(LibeRation.cpp_population_objective = TRUE,
                 LibeRation.subject_data_views = FALSE)
  on.exit(options(old), add = TRUE)
  fixture <- population_retaping_fixture(11L)
  # The first subject alone reproduces the 0 -> 2 -> 0 restart cycle.
  data <- fixture$data[fixture$data$ID == 1L, ]
  context <- .nm_estimation_context(fixture$model, data, method = "FOCEI")
  map <- .nm_outer_map(context$model)
  fresh <- function() .nm_cpp_population_objective(
    context, map, "focei", eta_maxit = 50L, tolerance = 1e-7
  )$pointer
  pointer <- fresh()
  gradient <- .liberation_population_objective_gradient(pointer, map$start)
  expect_gt(.liberation_population_objective_telemetry(pointer)$tape_retapes, 1L)
  # Cross-check all encoded parameters with independent, cold mode searches.
  # Numerical differences are used only here, never in the estimator.
  at <- function(point) .liberation_population_objective_value(fresh(), point)
  reference <- vapply(seq_along(map$start), function(i) {
    delta <- numeric(length(map$start))
    delta[i] <- 1e-5 * max(1, abs(map$start[i]))
    (at(map$start + delta) - at(map$start - delta)) / (2 * delta[i])
  }, numeric(1))
  expect_equal(gradient, reference, tolerance = 1e-6)
  fit <- nm_est(
    fixture$model, data, method = "FOCEI", maxit = 2L, eta_maxit = 50L,
    tolerance = 1e-7, collect_output = FALSE, covariance = FALSE
  )
  expect_true(is.finite(fit$objective))
  expect_identical(fit$diagnostics$optimizer$objective_backend,
                   "persistent-cpp-population-objective")
  expect_identical(fit$diagnostics$optimizer$gradient_fallbacks, 0L)
})

test_that("FOCEI recovers bounded retape cycles without changing coordinator", {
  old <- options(LibeRation.cpp_population_objective = TRUE)
  on.exit(options(old), add = TRUE)
  for (advan in c(11L, 6L, 13L)) {
    fixture <- population_retaping_fixture(advan)
    for (policy in c("nonmem_compatibility", "liber_optimized")) {
      label <- paste("ADVAN", advan, policy)
      model <- .nm_model_with_numerical_mode(fixture$model, policy)
      context <- .nm_estimation_context(model, fixture$data, method = "FOCEI")
      map <- .nm_outer_map(context$model)
      compiled <- .nm_cpp_population_objective(
        context, map, "focei", eta_maxit = 50L, tolerance = 1e-7
      )
      expect_false(is.null(compiled$pointer), info = paste(label, compiled$reason))
      value <- .liberation_population_objective_value(compiled$pointer, map$start)
      gradient <- .liberation_population_objective_gradient(compiled$pointer, map$start)
      expect_true(is.finite(value), info = label)
      expect_true(all(is.finite(gradient)), info = label)
      state <- .liberation_population_objective_state(compiled$pointer, map$start)
      expect_length(state$modes, 20L)
      expect_true(all(vapply(state$modes, `[[`, integer(1), "convergence") == 0L),
                  info = label)
      expect_identical(
        .liberation_population_objective_value(compiled$pointer, map$start), value,
        info = label
      )
      expect_identical(
        .liberation_population_objective_gradient(compiled$pointer, map$start), gradient,
        info = label
      )
      telemetry <- .liberation_population_objective_telemetry(compiled$pointer)
      expect_true(telemetry$tape_retapes > 0L, info = label)
      if (advan %in% c(6L, 13L)) {
        # The ODE has the exact ADVAN1/TRANS1 exponential solution. Compare
        # native FOCEI values and derivatives using the identical observed data;
        # this independent reference is a test, never a production fallback.
        reference <- population_retaping_fixture(1L)$model
        reference <- .nm_model_with_numerical_mode(reference, policy)
        reference_context <- .nm_estimation_context(
          reference, fixture$data, method = "FOCEI"
        )
        reference_map <- .nm_outer_map(reference_context$model)
        expect_identical(reference_map$start, map$start, info = label)
        reference_compiled <- .nm_cpp_population_objective(
          reference_context, reference_map, "focei", eta_maxit = 50L, tolerance = 1e-7
        )
        expect_false(is.null(reference_compiled$pointer), info = label)
        expect_equal(
          value, .liberation_population_objective_value(
            reference_compiled$pointer, reference_map$start
          ), tolerance = 1e-4, info = label
        )
        expect_equal(
          gradient, .liberation_population_objective_gradient(
            reference_compiled$pointer, reference_map$start
          ), tolerance = 1e-3, info = label
        )
        rm(reference, reference_context, reference_map, reference_compiled)
      }
      rm(context, map, compiled, state)
      invisible(gc())
    }
  }
})
