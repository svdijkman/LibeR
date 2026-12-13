# BAYES population state/adaptation contract. Keep this transition-specific
# state separate from SAEM stochastic approximation and convergence schedules.

.nm_bayes_state <- function(map, outer, eta, subject_values = NULL) {
  list(
    outer = outer, parameters = map$decode(outer), eta = eta,
    subject_values = subject_values
  )
}

.nm_bayes_adaptive_state <- function(dimension, initial_scale,
                                     adapt_start, adapt_interval,
                                     target_acceptance) {
  state <- new.env(parent = emptyenv())
  state$dimension <- as.integer(dimension)
  state$n <- 0L
  state$mean <- numeric(dimension)
  state$m2 <- matrix(0, dimension, dimension)
  state$root <- diag(initial_scale, dimension)
  state$covariance <- diag(initial_scale^2, dimension)
  state$log_multiplier <- 0
  state$adapt_start <- as.integer(adapt_start)
  state$adapt_interval <- as.integer(adapt_interval)
  state$target_acceptance <- as.numeric(target_acceptance)
  state$root_updates <- 0L
  state$regularizations <- 0L
  state$update <- function(value, accepted, adapting = TRUE) {
    value <- as.numeric(value)
    state$n <- state$n + 1L
    delta <- value - state$mean
    state$mean <- state$mean + delta / state$n
    state$m2 <- state$m2 + tcrossprod(delta, value - state$mean)
    if (!isTRUE(adapting)) return(invisible(state$root))
    gain <- min(0.02, (state$n + 10)^(-0.6))
    state$log_multiplier <- state$log_multiplier +
      gain * (as.numeric(isTRUE(accepted)) - state$target_acceptance)
    if (state$n < state$adapt_start ||
        state$n %% state$adapt_interval != 0L) {
      return(invisible(state$root))
    }
    empirical <- state$m2 / max(state$n - 1L, 1L)
    optimal <- 2.38^2 / max(state$dimension, 1L)
    ridge <- initial_scale^2 * 1e-3
    candidate <- exp(2 * state$log_multiplier) *
      (optimal * empirical + diag(ridge, state$dimension))
    repaired <- .nm_positive_definite(
      candidate, "adaptive BAYES population proposal"
    )
    state$regularizations <- state$regularizations +
      as.integer((repaired$jitter %||% 0) > 0)
    state$covariance <- repaired$matrix
    state$root <- t(chol(repaired$matrix))
    state$root_updates <- state$root_updates + 1L
    invisible(state$root)
  }
  state
}
