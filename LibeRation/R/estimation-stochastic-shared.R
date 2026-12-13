# Shared stochastic-estimation helpers and method dispatch.
# Split from estimation-stochastic.R as a behaviour-preserving source move.

.nm_log_mean_exp <- function(values) {
  maximum <- max(values)
  maximum + log(mean(exp(values - maximum)))
}

.nm_log_sum_exp <- function(values) {
  maximum <- max(values)
  maximum + log(sum(exp(values - maximum)))
}

.nm_stochastic_phase_timer <- function() {
  state <- new.env(parent = emptyenv())
  state$seconds <- numeric()
  state$calls <- integer()
  time <- function(phase, expression) {
    started <- proc.time()[["elapsed"]]
    on.exit({
      elapsed <- unname(proc.time()[["elapsed"]] - started)
      previous_seconds <- if (phase %in% names(state$seconds)) {
        state$seconds[[phase]]
      } else 0
      previous_calls <- if (phase %in% names(state$calls)) {
        state$calls[[phase]]
      } else 0L
      state$seconds[[phase]] <- previous_seconds + elapsed
      state$calls[[phase]] <- previous_calls + 1L
    }, add = TRUE)
    force(expression)
  }
  list(
    time = time,
    snapshot = function() list(
      seconds = as.list(state$seconds), calls = as.list(state$calls),
      total_seconds = sum(state$seconds)
    )
  )
}

.nm_est_stochastic <- function(context, map, method, maxit, eta_maxit,
                               tolerance, trace, print_every = 0L,
                               optimizer_backend = "auto", initial_eta = NULL, ...) {
  controls <- list(...)
  if (method == "ITS") {
    return(do.call(.nm_est_its, c(list(
      context = context, map = map, maxit = maxit, eta_maxit = eta_maxit,
      tolerance = tolerance, trace = trace, print_every = print_every,
      optimizer_backend = optimizer_backend
    ), controls)))
  }
  if (method == "IMP") {
    return(do.call(.nm_est_imp, c(list(
      context = context, map = map, maxit = maxit, eta_maxit = eta_maxit,
      tolerance = tolerance, trace = trace, print_every = print_every,
      optimizer_backend = optimizer_backend
    ), controls)))
  }
  if (method == "GQ") {
    return(do.call(.nm_est_gq, c(list(
      context = context, map = map, maxit = maxit, eta_maxit = eta_maxit,
      tolerance = tolerance, trace = trace, print_every = print_every,
      optimizer_backend = optimizer_backend
    ), controls)))
  }
  if (method == "SAEM") {
    return(do.call(.nm_est_saem, c(list(
      context = context, map = map, maxit = maxit,
      tolerance = tolerance, trace = trace, print_every = print_every,
      optimizer_backend = optimizer_backend, initial_eta = initial_eta
    ), controls)))
  }
  if (method == "BAYES") {
    return(do.call(.nm_est_bayes, c(list(
      context = context, map = map, tolerance = tolerance,
      print_every = print_every
    ), controls)))
  }
  if (method %in% c("HMC", "NUTS")) {
    return(do.call(.nm_est_hmc, c(list(
      context = context, map = map, method = method,
      print_every = print_every
    ), controls)))
  }
  if (method %in% c("NPML", "NPAG")) {
    return(do.call(.nm_est_nonparametric, c(list(
      context = context, method = method, maxit = maxit,
      tolerance = tolerance, trace = trace, print_every = print_every,
      optimizer_backend = optimizer_backend, eta_maxit = eta_maxit
    ), controls)))
  }
  .nm_stop("Unknown stochastic estimation method: ", method)
}
