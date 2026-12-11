# SAEM sufficient-statistic state and exact Robbins-Monro Q recurrence.
# Weighted support is provided by estimation-weighted-support.R. This module
# neither selects iteration schedules nor changes the supported estimator.

.nm_saem_q_state <- function(context, max_support = 0L,
                             prune_tolerance = 0) {
  state <- new.env(parent = emptyenv())
  state$samples <- list()
  state$weights <- numeric()
  state$native <- .nm_weighted_eta_context(
    context, reduced_population_tape = max_support > 0L
  )
  state$native_error <- NULL
  update <- function(eta, gamma) {
    eta <- as.matrix(eta)
    if (!identical(dim(eta), c(context$n_subjects, context$n_eta)) ||
        any(!is.finite(eta)) || !is.finite(gamma) || gamma <= 0 || gamma > 1) {
      .nm_stop("SAEM stochastic-approximation state is invalid.")
    }
    if (!is.null(state$native)) {
      update_error <- tryCatch({
        .liberation_weighted_eta_context_update(
          state$native, eta, gamma, as.integer(max_support),
          as.numeric(prune_tolerance)
        )
        NULL
      }, error = identity)
      if (inherits(update_error, "error")) {
        .nm_stop(
          "Native SAEM stochastic-approximation update failed: ",
          conditionMessage(update_error)
        )
      }
      return(invisible(NULL))
    }
    if (gamma >= 1 - .Machine$double.eps || !length(state$samples)) {
      state$samples <- list(eta)
      state$weights <- 1
    } else {
      state$weights <- (1 - gamma) * state$weights
      state$samples[[length(state$samples) + 1L]] <- eta
      state$weights <- c(state$weights, gamma)
      state$weights <- state$weights / sum(state$weights)
    }
    invisible(NULL)
  }
  mean_eta <- function() {
    if (!is.null(state$native)) {
      return(.liberation_weighted_eta_context_mean(state$native))
    }
    if (!length(state$samples)) {
      return(matrix(0, context$n_subjects, context$n_eta))
    }
    Reduce(`+`, Map(`*`, state$samples, state$weights))
  }
  grids <- function() {
    if (!length(state$samples)) .nm_stop("SAEM Q state is empty.")
    eta <- lapply(seq_len(context$n_subjects), function(subject) {
      do.call(rbind, lapply(state$samples, function(sample) {
        matrix(sample[subject, ], nrow = 1L)
      }))
    })
    list(eta = eta, weights = rep(list(state$weights), context$n_subjects))
  }
  recenter <- function(mu, previous, current) {
    if (!isTRUE(mu$active)) return(invisible(NULL))
    if (!is.null(state$native)) {
      adjustment <- .nm_mu_recenter_eta(
        mu, previous, current,
        matrix(0, context$n_subjects, context$n_eta)
      )
      .liberation_weighted_eta_context_recenter(state$native, adjustment)
      return(invisible(NULL))
    }
    if (!length(state$samples)) return(invisible(NULL))
    state$samples <- lapply(state$samples, function(sample) {
      .nm_mu_recenter_eta(mu, previous, current, sample)
    })
    invisible(NULL)
  }
  list(
    update = update, mean_eta = mean_eta, grids = grids, recenter = recenter,
    count = function() if (!is.null(state$native)) {
      length(.liberation_weighted_eta_context_weights(state$native))
    } else length(state$samples),
    weights = function() if (!is.null(state$native)) {
      as.numeric(.liberation_weighted_eta_context_weights(state$native))
    } else state$weights,
    samples = function() state$samples,
    native = function() state$native,
    sigma = function(parameters) if (!is.null(state$native)) {
      .liberation_weighted_eta_context_sigma(
        state$native, context$engine$pointer, context$data,
        parameters$theta, parameters$sigma
      )
    } else NULL,
    omega = function() if (!is.null(state$native)) {
      .liberation_weighted_eta_context_omega(
        state$native, as.integer(context$model$n_eta),
        as.integer(context$model$LIK_CONFIG$iov),
        as.integer(context$model$OMEGAS$ROW),
        as.integer(context$model$OMEGAS$COL)
      )
    } else NULL,
    telemetry = function() if (!is.null(state$native)) {
      .liberation_weighted_eta_context_telemetry(state$native)
    } else list(backend = "r-retained-support", support = length(state$samples))
  )
}

.nm_saem_q_expectation <- function(context, map, q_state) {
  if (!is.null(q_state$native())) {
    return(.nm_native_weighted_expectation(context, map, q_state$native()))
  }
  grid <- q_state$grids()
  .nm_complete_data_expectation(context, map, grid$eta, grid$weights)
}

.nm_saem_sigma_expectation <- function(context, parameters, q_state) {
  native <- q_state$sigma(parameters)
  if (!is.null(native)) return(native)
  values <- lapply(q_state$samples(), function(eta) {
    .nm_saem_sigma_sufficient(context, parameters, eta)
  })
  if (!length(values) || any(vapply(values, is.null, logical(1)))) return(NULL)
  weights <- q_state$weights()
  matrix_values <- do.call(rbind, values)
  if (!identical(context$model$LIK_CONFIG$sigma_parameterization, "variance")) {
    matrix_values <- matrix_values^2
  }
  sufficient <- colSums(matrix_values * weights)
  if (!identical(context$model$LIK_CONFIG$sigma_parameterization, "variance")) {
    sufficient <- sqrt(pmax(sufficient, 0))
  }
  sufficient
}

.nm_saem_sigma_from_q_gradient <- function(context, parameters,
                                           native_gradient) {
  if (is.null(native_gradient) ||
      !context$model$LIK_CONFIG$error %in%
        c("additive", "proportional", "exponential") ||
      !identical(context$model$LIK_CONFIG$sigma_corr %||% "independent",
                 "independent") ||
      length(context$model$LIK_CONFIG$residual_groups)) {
    return(NULL)
  }
  n_theta <- length(parameters$theta)
  n_sigma <- length(parameters$sigma)
  positions <- n_theta + context$n_eta + seq_len(n_sigma)
  if (length(native_gradient) < max(positions) ||
      any(!is.finite(native_gradient[positions]))) {
    return(NULL)
  }
  observed <- context$data$EVID == 0L & context$data$MDV == 0L &
    is.finite(context$data$DV)
  if (identical(context$model$LIK_CONFIG$error, "exponential")) {
    observed <- observed & context$data$DV > 0
  }
  dvid <- if ("DVID" %in% names(context$data)) {
    pmax(as.integer(context$data$DVID), 1L)
  } else rep(1L, nrow(context$data))
  count <- tabulate(dvid[observed], nbins = n_sigma)
  value <- as.numeric(parameters$sigma)
  variance_parameterization <- identical(
    context$model$LIK_CONFIG$sigma_parameterization, "variance"
  )
  for (response in seq_len(n_sigma)) {
    observations <- count[[response]]
    current <- parameters$sigma[[response]]
    gradient <- native_gradient[[positions[[response]]]]
    if (!observations || !is.finite(current) || current <= 0) next
    # For a simple Gaussian response contribution, the complete-data
    # objective is N log(v) + SSE/v (or 2N log(s) + SSE/s^2).  Solving its
    # exact derivative for SSE/N recovers the same closed-form SAEM update
    # without simulating every retained stochastic-approximation support.
    variance <- if (variance_parameterization) {
      current - gradient * current^2 / observations
    } else {
      current^2 - gradient * current^3 / (2 * observations)
    }
    if (is.finite(variance) && variance > 0) {
      value[[response]] <- if (variance_parameterization) {
        variance
      } else sqrt(variance)
    }
  }
  value
}

.nm_saem_omega_expectation <- function(context, q_state) {
  native <- q_state$omega()
  if (!is.null(native)) return(native)
  values <- lapply(q_state$samples(), function(eta) {
    .nm_saem_omega_sufficient(context, eta)
  })
  if (!length(values)) return(NULL)
  colSums(do.call(rbind, values) * q_state$weights())
}
