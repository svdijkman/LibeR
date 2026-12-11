# Fixed-ETA SAEM objective/value-gradient cache and native M-step adapter.
# Keep compatibility optim coordination distinct from optimized native L-BFGS.

.nm_saem_conditional_gradient <- function(context, map, parameters, eta) {
  native <- .nm_conditional_native_gradient(
    context, parameters, eta, interaction = TRUE
  )
  as.vector(native %*% map$jacobian(parameters))
}

.nm_saem_paired_conditional <- function(context, map, eta) {
  cache <- new.env(parent = emptyenv())
  cache$key <- NULL
  cache$result <- NULL
  cache$evaluations <- 0L
  cache$hits <- 0L
  paired <- is.null(context$parallel) && isTRUE(getOption(
    "LibeRation.saem_paired_value_gradient", TRUE
  ))
  persistent_error <- NULL
  persistent <- NULL
  persistent_requested <- paired && !isTRUE(context$model$USE_ODE) &&
    isTRUE(getOption(
    "LibeRation.saem_persistent_fixed_eta", TRUE
  ))
  if (persistent_requested) {
    persistent <- tryCatch(
      .liberation_saem_fixed_eta_context_create(
        lapply(context$subjects, function(evaluator) {
          evaluator$objective_tape$pointer
        }),
        eta, length(context$model$THETAS$Value),
        length(context$model$SIGMAS$Value),
        length(context$model$OMEGAS$Value)
      ),
      error = function(error) {
        persistent_error <<- conditionMessage(error)
        NULL
      }
    )
  }
  aggregate <- !is.null(persistent) &&
    isTRUE(getOption("LibeRation.saem_native_aggregate", TRUE))
  evaluate <- function(parameters) {
    key <- map$encode(parameters)
    if (!is.null(cache$key) && identical(key, cache$key)) {
      cache$hits <- cache$hits + 1L
      return(cache$result)
    }
    cache$evaluations <- cache$evaluations + 1L
    if (paired) {
      collection <- if (aggregate) {
        .liberation_saem_fixed_eta_context_eval_aggregate(
          persistent, parameters$theta, parameters$sigma, parameters$omega
        )
      } else if (!is.null(persistent)) {
        .liberation_saem_fixed_eta_context_eval(
          persistent, parameters$theta, parameters$sigma, parameters$omega
        )
      } else {
        .nm_objective_collection_value_gradient(
          context$subjects, parameters, eta, interaction = TRUE
        )
      }
      total <- if (aggregate) collection$gradient else
        colSums(collection$gradient)
      n_theta <- length(parameters$theta)
      n_sigma <- length(parameters$sigma)
      n_omega <- length(parameters$omega)
      population_positions <- c(
        seq_len(n_theta),
        n_theta + context$n_eta + seq_len(n_sigma),
        n_theta + context$n_eta + n_sigma + seq_len(n_omega)
      )
      native <- as.numeric(total[population_positions]) +
        .nm_prior_nll_native_gradient(context$model, parameters)
      result <- list(
        value = if (aggregate) collection$value else sum(collection$value),
        gradient = as.vector(native %*% map$jacobian(parameters))
      )
      result$value <- result$value + .nm_prior_nll(context$model, parameters)
    } else {
      result <- list(
        value = .nm_saem_conditional(context, parameters, eta),
        gradient = .nm_saem_conditional_gradient(context, map, parameters, eta)
      )
    }
    cache$key <- key
    cache$result <- result
    result
  }
  list(
    objective = function(parameters) evaluate(parameters)$value,
    gradient = function(parameters) evaluate(parameters)$gradient,
    telemetry = function() list(
      paired = paired, evaluations = cache$evaluations,
      cache_hits = cache$hits, persistent = !is.null(persistent),
      native_aggregate = aggregate,
      persistent_requested = persistent_requested,
      persistent_error = persistent_error
    )
  )
}

.nm_saem_native_mstep <- function(context, parameters, eta, map,
                                  maxit, tolerance, trace,
                                  optimizer_state = NULL) {
  started <- proc.time()[["elapsed"]]
  result <- .liberation_saem_mstep(
    lapply(context$subjects, function(evaluator) {
      evaluator$objective_tape$pointer
    }),
    eta, parameters$theta, parameters$sigma, parameters$omega,
    as.integer(map$theta_free), as.integer(map$sigma_free),
    as.numeric(map$lower), as.numeric(map$upper),
    .nm_cpp_prior_config(context$model), as.integer(maxit),
    as.numeric(tolerance), as.integer(trace), optimizer_state
  )
  result$elapsed_seconds <- unname(proc.time()[["elapsed"]] - started)
  result$objective_backend <- "native-cpp-fixed-eta-population-objective"
  result
}

.nm_native_weighted_mstep <- function(context, parameters, native_context, map,
                                      maxit, tolerance, trace,
                                      optimizer_state = NULL) {
  started <- proc.time()[["elapsed"]]
  result <- .liberation_saem_weighted_mstep(
    native_context, parameters$theta, parameters$sigma, parameters$omega,
    as.integer(map$theta_free), as.integer(map$sigma_free),
    as.numeric(map$lower), as.numeric(map$upper),
    .nm_cpp_prior_config(context$model), as.integer(maxit),
    as.numeric(tolerance), as.integer(trace), optimizer_state
  )
  result$elapsed_seconds <- unname(proc.time()[["elapsed"]] - started)
  result$objective_backend <- "native-cpp-weighted-eta-population-objective"
  result
}

.nm_saem_native_weighted_mstep <- function(context, parameters, q_state, map,
                                            maxit, tolerance, trace,
                                            optimizer_state = NULL) {
  .nm_native_weighted_mstep(
    context, parameters, q_state$native(), map, maxit, tolerance, trace,
    optimizer_state
  )
}

.nm_saem_omega_sufficient <- function(context, eta) {
  iov <- context$model$LIK_CONFIG$iov
  if (isTRUE(getOption("LibeRation.saem_native_sufficient_statistics", TRUE))) {
    return(.liberation_saem_omega_sufficient(
      eta, as.integer(context$model$n_eta), as.integer(iov),
      as.integer(context$model$OMEGAS$ROW),
      as.integer(context$model$OMEGAS$COL)
    ))
  }
  covariance <- matrix(0, context$model$n_eta, context$model$n_eta)
  if (iov == 0L) {
    covariance <- crossprod(eta) / max(nrow(eta), 1L)
  } else {
    between <- context$model$n_eta - iov
    if (between) {
      covariance[seq_len(between), seq_len(between)] <-
        crossprod(eta[, seq_len(between), drop = FALSE]) / max(nrow(eta), 1L)
    }
    occasions <- (ncol(eta) - between) / iov
    occasion_effects <- do.call(rbind, lapply(seq_len(occasions), function(occasion) {
      index <- between + (occasion - 1L) * iov + seq_len(iov)
      eta[, index, drop = FALSE]
    }))
    source <- between + seq_len(iov)
    covariance[source, source] <- crossprod(occasion_effects) / max(nrow(occasion_effects), 1L)
  }
  covariance <- covariance + diag(1e-8, nrow(covariance))
  vapply(seq_len(nrow(context$model$OMEGAS)), function(i) {
    covariance[context$model$OMEGAS$ROW[[i]], context$model$OMEGAS$COL[[i]]]
  }, numeric(1))
}

.nm_saem_sigma_sufficient <- function(context, parameters, eta) {
  error <- context$model$LIK_CONFIG$error
  if (!error %in% c("additive", "proportional", "exponential")) return(NULL)
  if (isTRUE(getOption("LibeRation.saem_native_sufficient_statistics", TRUE))) {
    return(.liberation_saem_sigma_sufficient(
      context$engine$pointer, context$data, parameters$theta, eta,
      parameters$sigma
    ))
  }
  prediction <- context$engine$simulate(
    context$data, theta = parameters$theta, eta = eta,
    sigma = parameters$sigma
  )$IPRED
  observed <- context$data$EVID == 0L & context$data$MDV == 0L &
    is.finite(context$data$DV) & is.finite(prediction)
  if (!any(observed)) return(NULL)
  dvid <- if ("DVID" %in% names(context$data)) {
    pmax(as.integer(context$data$DVID), 1L)
  } else rep(1L, nrow(context$data))
  values <- parameters$sigma
  for (response in unique(dvid[observed])) {
    rows <- observed & dvid == response
    residual <- switch(
      error,
      additive = context$data$DV[rows] - prediction[rows],
      proportional = (context$data$DV[rows] - prediction[rows]) /
        pmax(abs(prediction[rows]), 1e-12),
      exponential = {
        valid <- context$data$DV[rows] > 0 & prediction[rows] > 0
        log(context$data$DV[rows][valid]) - log(prediction[rows][valid])
      }
    )
    variance <- mean(residual^2, na.rm = TRUE)
    if (is.finite(variance) && variance > 0 && response <= length(values)) {
      values[[response]] <- if (
        identical(context$model$LIK_CONFIG$sigma_parameterization, "variance")
      ) variance else sqrt(variance)
    }
  }
  values
}
