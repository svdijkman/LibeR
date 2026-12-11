# Parameter encoding/decoding and prior projection contract. These maps retain
# the existing bounds, OMEGA parameterization and Jacobians; do not replace them
# with the distinct Bayesian change-of-measure mapping.

.nm_outer_map <- function(model) {
  theta_fixed <- model$THETAS$FIX
  theta_free <- which(!theta_fixed)
  sigma_free <- which(!model$SIGMAS$FIX)
  omega_full <- any(model$OMEGAS$ROW != model$OMEGAS$COL)
  if (omega_full && any(model$OMEGAS$FIX) && !all(model$OMEGAS$FIX)) {
    .nm_stop("A correlated OMEGA must currently be either entirely fixed or entirely estimated.")
  }
  omega_free <- if (omega_full && all(model$OMEGAS$FIX)) integer() else {
    which(!model$OMEGAS$FIX)
  }
  omega_encode <- function(values) {
    if (!length(omega_free)) return(numeric())
    if (!omega_full) return(log(values[omega_free]))
    lower <- t(chol(.nm_omega_matrix(model, values)))
    vapply(seq_len(nrow(model$OMEGAS)), function(i) {
      row <- model$OMEGAS$ROW[[i]]
      column <- model$OMEGAS$COL[[i]]
      if (row == column) log(lower[row, column]) else lower[row, column]
    }, numeric(1))
  }
  omega_decode <- function(encoded) {
    if (!length(omega_free)) return(model$OMEGAS$Value)
    if (!omega_full) {
      values <- model$OMEGAS$Value
      values[omega_free] <- exp(encoded)
      return(values)
    }
    lower <- matrix(0, model$n_eta, model$n_eta)
    for (i in seq_len(nrow(model$OMEGAS))) {
      row <- model$OMEGAS$ROW[[i]]
      column <- model$OMEGAS$COL[[i]]
      lower[row, column] <- if (row == column) exp(encoded[[i]]) else encoded[[i]]
    }
    covariance <- lower %*% t(lower)
    vapply(seq_len(nrow(model$OMEGAS)), function(i) {
      covariance[model$OMEGAS$ROW[[i]], model$OMEGAS$COL[[i]]]
    }, numeric(1))
  }
  start <- c(model$THETAS$Value[theta_free],
             log(model$SIGMAS$Value[sigma_free]),
             omega_encode(model$OMEGAS$Value))
  theta_lower <- model$THETAS$LOWER %||% rep(-Inf, nrow(model$THETAS))
  theta_upper <- model$THETAS$UPPER %||% rep(Inf, nrow(model$THETAS))
  omega_parameter_count <- if (omega_full && length(omega_free)) {
    nrow(model$OMEGAS)
  } else length(omega_free)
  lower <- c(theta_lower[theta_free], rep(-Inf, length(sigma_free) + omega_parameter_count))
  upper <- c(theta_upper[theta_free], rep(Inf, length(sigma_free) + omega_parameter_count))
  parameter_names <- c(
    if (length(theta_free)) paste0("THETA", theta_free) else character(),
    if (length(sigma_free)) paste0("log_SIGMA", sigma_free) else character(),
    if (omega_parameter_count) {
      if (omega_full) paste0("OMEGA_CHOL", seq_len(omega_parameter_count))
      else paste0("log_OMEGA", omega_free)
    } else character()
  )
  decode <- function(parameters) {
    cursor <- 0L
    theta <- model$THETAS$Value
    if (length(theta_free)) {
      theta[theta_free] <- parameters[seq_len(length(theta_free))]
      cursor <- length(theta_free)
    }
    sigma <- model$SIGMAS$Value
    if (length(sigma_free)) {
      sigma_index <- cursor + seq_len(length(sigma_free))
      sigma[sigma_free] <- exp(parameters[sigma_index])
      cursor <- cursor + length(sigma_free)
    }
    omega <- model$OMEGAS$Value
    omega_parameter_count <- if (omega_full && length(omega_free)) {
      nrow(model$OMEGAS)
    } else length(omega_free)
    if (omega_parameter_count) {
      omega_index <- cursor + seq_len(omega_parameter_count)
      omega <- omega_decode(parameters[omega_index])
    }
    list(theta = theta, sigma = sigma, omega = omega)
  }
  encode <- function(parameters) c(
    parameters$theta[theta_free],
    log(parameters$sigma[sigma_free]),
    omega_encode(parameters$omega)
  )
  log_jacobian <- function(parameters) {
    value <- sum(log(parameters$sigma[sigma_free]))
    if (!length(omega_free)) return(value)
    if (!omega_full) return(value + sum(log(parameters$omega[omega_free])))
    lower <- t(chol(.nm_omega_matrix(model, parameters$omega)))
    value + model$n_eta * log(2) + sum(
      (model$n_eta + 2L - seq_len(model$n_eta)) * log(diag(lower))
    )
  }
  log_jacobian_gradient <- function(parameters) {
    result <- numeric(length(start))
    cursor <- length(theta_free)
    if (length(sigma_free)) {
      result[cursor + seq_len(length(sigma_free))] <- 1
      cursor <- cursor + length(sigma_free)
    }
    if (!length(omega_free)) return(result)
    if (!omega_full) {
      result[cursor + seq_len(length(omega_free))] <- 1
      return(result)
    }
    for (encoded in seq_len(nrow(model$OMEGAS))) {
      row <- model$OMEGAS$ROW[[encoded]]
      column <- model$OMEGAS$COL[[encoded]]
      if (row == column) {
        result[cursor + encoded] <- model$n_eta + 2L - row
      }
    }
    result
  }
  in_bounds <- function(parameters) {
    length(parameters) == length(lower) &&
      all(parameters >= lower) && all(parameters <= upper)
  }
  jacobian <- function(parameters) {
    n_native <- nrow(model$THETAS) + nrow(model$SIGMAS) + nrow(model$OMEGAS)
    result <- matrix(0, n_native, length(start))
    cursor <- 0L
    for (index in theta_free) {
      cursor <- cursor + 1L
      result[index, cursor] <- 1
    }
    sigma_offset <- nrow(model$THETAS)
    for (index in sigma_free) {
      cursor <- cursor + 1L
      result[sigma_offset + index, cursor] <- parameters$sigma[[index]]
    }
    omega_offset <- sigma_offset + nrow(model$SIGMAS)
    if (!length(omega_free)) return(result)
    if (!omega_full) {
      for (index in omega_free) {
        cursor <- cursor + 1L
        result[omega_offset + index, cursor] <- parameters$omega[[index]]
      }
      return(result)
    }
    covariance <- .nm_omega_matrix(model, parameters$omega)
    lower_cholesky <- t(chol(covariance))
    for (encoded in seq_len(nrow(model$OMEGAS))) {
      cursor <- cursor + 1L
      row <- model$OMEGAS$ROW[[encoded]]
      column <- model$OMEGAS$COL[[encoded]]
      derivative_lower <- matrix(0, model$n_eta, model$n_eta)
      derivative_lower[row, column] <- if (row == column) {
        lower_cholesky[row, column]
      } else 1
      derivative <- derivative_lower %*% t(lower_cholesky) +
        lower_cholesky %*% t(derivative_lower)
      for (native in seq_len(nrow(model$OMEGAS))) {
        result[omega_offset + native, cursor] <- derivative[
          model$OMEGAS$ROW[[native]], model$OMEGAS$COL[[native]]
        ]
      }
    }
    result
  }
  list(start = start, lower = lower, upper = upper, names = parameter_names,
       decode = decode, encode = encode, in_bounds = in_bounds, theta_free = theta_free,
       sigma_free = sigma_free, omega_free = omega_free,
       omega_full = omega_full, log_jacobian = log_jacobian,
       omega_parameterization = if (omega_full) "log_cholesky" else "log_variance",
       log_jacobian_gradient = log_jacobian_gradient, jacobian = jacobian)
}

.nm_cpp_prior_config <- function(model) {
  priors <- model$LIK_CONFIG$priors
  if (is.null(priors) || !nrow(priors)) {
    return(list(
      index = integer(), family = character(), mean = numeric(), sd = numeric(),
      shape = numeric(), rate = numeric()
    ))
  }
  offsets <- c(
    THETA = 0L, SIGMA = nrow(model$THETAS),
    OMEGA = nrow(model$THETAS) + nrow(model$SIGMAS)
  )
  family <- sub("[0-9]+$", "", toupper(priors$parameter))
  index <- as.integer(sub("^[A-Z]+", "", priors$parameter))
  list(
    index = unname(offsets[family]) + index,
    family = as.character(priors$distribution),
    mean = as.numeric(priors$mean), sd = as.numeric(priors$sd),
    shape = as.numeric(priors$shape), rate = as.numeric(priors$rate)
  )
}
