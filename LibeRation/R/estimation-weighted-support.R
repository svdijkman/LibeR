# Weighted complete-data expectation port shared by ITS, IMP and SAEM.
# Inputs are ordered ETA supports/probabilities; outputs are objective, gradient,
# native-gradient and telemetry operations. Method schedules own updates.

.nm_weighted_eta_context <- function(context, allow_compatibility = TRUE,
                                     reduced_population_tape = NULL) {
  if ((!isTRUE(allow_compatibility) && !.nm_liber_optimized(context)) ||
      !is.null(context$parallel) ||
      !isTRUE(getOption("LibeRation.weighted_eta_context", TRUE))) {
    return(NULL)
  }
  if (is.null(reduced_population_tape)) {
    reduced_population_tape <- .nm_liber_optimized(context)
  }
  tryCatch(
    .liberation_weighted_eta_context_create(
      context$engine$pointer,
      lapply(context$subjects, function(evaluator) {
        evaluator$objective_tape$pointer
      }),
      lapply(context$subjects, function(evaluator) evaluator$data_input()),
      length(context$model$THETAS$Value), context$n_eta,
      length(context$model$SIGMAS$Value),
      length(context$model$OMEGAS$Value),
      isTRUE(context$model$USE_ODE),
      isTRUE(reduced_population_tape) && .nm_liber_optimized(context),
      as.integer(context$native_subject_threads %||% 1L),
      as.integer(getOption("LibeRation.ode_weighted_tape_limit", 4096L))
    ),
    error = function(error) NULL
  )
}

.nm_complete_data_expectation <- function(context, map, eta, weights,
                                          native_context = NULL) {
  if (length(eta) != context$n_subjects || length(weights) != context$n_subjects) {
    .nm_stop("Complete-data expectation requires one ETA grid and weight vector per subject.")
  }
  for (subject in seq_len(context$n_subjects)) {
    eta[[subject]] <- as.matrix(eta[[subject]])
    weights[[subject]] <- as.numeric(weights[[subject]])
    if (ncol(eta[[subject]]) != context$n_eta ||
        nrow(eta[[subject]]) != length(weights[[subject]]) ||
        any(!is.finite(eta[[subject]])) || any(!is.finite(weights[[subject]])) ||
        any(weights[[subject]] < 0) || sum(weights[[subject]]) <= 0) {
      .nm_stop("Complete-data ETA grids and probability weights are invalid.")
    }
    weights[[subject]] <- weights[[subject]] / sum(weights[[subject]])
  }
  native_error <- NULL
  native_ready <- FALSE
  if (!is.null(native_context)) {
    native_ready <- tryCatch({
      .liberation_weighted_eta_context_set(native_context, eta, weights)
      TRUE
    }, error = function(error) {
      native_error <<- conditionMessage(error)
      FALSE
    })
  }
  cache <- new.env(parent = emptyenv())
  cache$key <- NULL
  cache$result <- NULL
  cache$evaluations <- 0L
  cache$hits <- 0L
  evaluate <- function(parameters) {
    key <- map$encode(parameters)
    if (!is.null(cache$key) && identical(key, cache$key)) {
      cache$hits <- cache$hits + 1L
      return(cache$result)
    }
    if (native_ready) {
      evaluated <- tryCatch(
        .liberation_weighted_eta_context_eval(
          native_context, parameters$theta, parameters$sigma,
          parameters$omega
        ),
        error = identity
      )
      if (inherits(evaluated, "error")) {
        native_error <<- conditionMessage(evaluated)
        native_ready <<- FALSE
      }
    }
    if (native_ready) {
      value <- as.numeric(evaluated$value)
      full_gradient <- as.numeric(evaluated$gradient)
    } else {
      value <- 0
      full_gradient <- numeric(
        length(parameters$theta) + context$n_eta +
          length(parameters$sigma) + length(parameters$omega)
      )
      for (subject in seq_len(context$n_subjects)) {
        evaluated <- context$subjects[[subject]]$objective_eta_batch(
          parameters$theta, eta[[subject]], parameters$sigma, parameters$omega
        )
        value <- value + sum(weights[[subject]] * evaluated$value)
        full_gradient <- full_gradient + colSums(
          evaluated$gradient * weights[[subject]]
        )
      }
    }
    n_theta <- length(parameters$theta)
    n_sigma <- length(parameters$sigma)
    population_positions <- c(
      seq_len(n_theta), n_theta + context$n_eta + seq_len(n_sigma),
      n_theta + context$n_eta + n_sigma + seq_along(parameters$omega)
    )
    native_gradient <- as.numeric(full_gradient[population_positions]) +
      .nm_prior_nll_native_gradient(context$model, parameters)
    cache$result <- list(
      value = value + .nm_prior_nll(context$model, parameters),
      gradient = as.vector(native_gradient %*% map$jacobian(parameters)),
      native_gradient = as.numeric(full_gradient)
    )
    cache$key <- key
    cache$evaluations <- cache$evaluations + 1L
    cache$result
  }
  list(
    objective = function(parameters) evaluate(parameters)$value,
    gradient = function(parameters) evaluate(parameters)$gradient,
    native_gradient = function(parameters) evaluate(parameters)$native_gradient,
    telemetry = function() list(
      evaluations = cache$evaluations, cache_hits = cache$hits,
      native = native_ready,
      native_error = native_error,
      native_context = if (!is.null(native_context)) {
        tryCatch(
          .liberation_weighted_eta_context_telemetry(native_context),
          error = function(error) NULL
        )
      } else NULL
    )
  )
}

.nm_native_weighted_expectation <- function(context, map, native_context) {
  cache <- new.env(parent = emptyenv())
  cache$key <- NULL
  cache$result <- NULL
  cache$evaluations <- 0L
  cache$hits <- 0L
  evaluate <- function(parameters) {
    key <- map$encode(parameters)
    if (!is.null(cache$key) && identical(key, cache$key)) {
      cache$hits <- cache$hits + 1L
      return(cache$result)
    }
    evaluated <- .liberation_weighted_eta_context_eval(
      native_context, parameters$theta, parameters$sigma, parameters$omega
    )
    n_theta <- length(parameters$theta)
    n_sigma <- length(parameters$sigma)
    population_positions <- c(
      seq_len(n_theta), n_theta + context$n_eta + seq_len(n_sigma),
      n_theta + context$n_eta + n_sigma + seq_along(parameters$omega)
    )
    native_gradient <- as.numeric(evaluated$gradient[population_positions]) +
      .nm_prior_nll_native_gradient(context$model, parameters)
    cache$result <- list(
      value = as.numeric(evaluated$value) +
        .nm_prior_nll(context$model, parameters),
      gradient = as.vector(native_gradient %*% map$jacobian(parameters)),
      native_gradient = as.numeric(evaluated$gradient)
    )
    cache$key <- key
    cache$evaluations <- cache$evaluations + 1L
    cache$result
  }
  list(
    objective = function(parameters) evaluate(parameters)$value,
    gradient = function(parameters) evaluate(parameters)$gradient,
    native_gradient = function(parameters) evaluate(parameters)$native_gradient,
    telemetry = function() list(
      paired = TRUE, evaluations = cache$evaluations,
      cache_hits = cache$hits, persistent = TRUE,
      native_aggregate = TRUE, persistent_requested = TRUE,
      persistent_error = NULL,
      weighted_context = .liberation_weighted_eta_context_telemetry(
        native_context
      )
    )
  )
}
