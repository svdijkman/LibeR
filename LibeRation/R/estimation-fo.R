# First-order marginal objective and FO orchestration. The dense/low-rank and
# native/reference choices retain their established numerical policy.

.nm_fo_subject <- function(evaluator, model, theta, sigma, omega) {
  evaluator$fo_objective(theta, sigma, omega)$value
}

.nm_fo_subject_reference <- function(evaluator, model, theta, sigma, omega) {
  eta_columns <- length(theta) + seq_len(evaluator$n_eta)
  prediction <- evaluator$prediction(
    theta, rep(0, evaluator$n_eta), sigma, jacobian = TRUE,
    columns = eta_columns
  )
  observed_data <- evaluator$observation_data()
  observed_rows <- as.integer(attr(observed_data, "rows")) + 1L
  f <- prediction$value[observed_rows]
  dv <- observed_data$DV
  jacobian <- prediction$jacobian[observed_rows, , drop = FALSE]
  if (model$LIK_CONFIG$error == "exponential") {
    if (any(dv <= 0) || any(f <= 0)) return(Inf)
    residual <- log(dv) - log(f)
    jacobian <- jacobian / f
  } else residual <- dv - f
  dvid <- observed_data$DVID %||% rep(1L, length(dv))
  variance <- .nm_residual_variance(model, f, sigma, dvid)
  correlation <- diag(length(f))
  if (model$LIK_CONFIG$sigma_corr == "ar1" && length(f) > 1L) {
    rho <- .nm_ar1_rho(model, theta = theta, sigma = sigma)
    correlation <- outer(seq_along(f), seq_along(f), function(i, j) {
      rho^abs(i - j)
    })
  }
  if (length(model$LIK_CONFIG$residual_groups) && length(f) > 1L) {
    observed_dvid <- observed_data$DVID %||% rep(1L, length(dv))
    for (group in model$LIK_CONFIG$residual_groups) {
      group_correlation <- .nm_residual_group_value(group, theta, sigma)
      for (row in seq_along(dv)) {
        if (!observed_dvid[[row]] %in% group$dvid) next
        for (column in seq_along(dv)) {
          if (row == column || observed_data$.ID_INDEX[[row]] != observed_data$.ID_INDEX[[column]] ||
              observed_data$TIME[[row]] != observed_data$TIME[[column]] ||
              !observed_dvid[[column]] %in% group$dvid) next
          correlation[row, column] <- group_correlation[
            match(observed_dvid[[row]], group$dvid),
            match(observed_dvid[[column]], group$dvid)
          ]
        }
      }
    }
  }
  residual_covariance <- correlation * outer(sqrt(variance), sqrt(variance))
  marginal <- residual_covariance +
    jacobian %*% .nm_effect_covariance_evaluator(
      model, evaluator, omega
    ) %*% t(jacobian)
  pd <- .nm_positive_definite(marginal, "FO marginal covariance")
  as.numeric(pd$logdet + crossprod(residual, solve(pd$matrix, residual)))
}

.nm_fo_objective <- function(context, parameters) {
  if (is.null(context$parallel)) {
    values <- vapply(
      context$subjects, .nm_fo_subject, numeric(1),
      model = context$model, theta = parameters$theta,
      sigma = parameters$sigma, omega = parameters$omega
    )
  } else {
    pieces <- parallel::clusterApply(
      context$parallel$cluster, seq_along(context$parallel$chunks),
      function(index, parameters) {
        namespace <- asNamespace("LibeRation")
        subject_objective <- get(".nm_fo_subject", envir = namespace)
        state <- get(
          ".nm_parallel_worker_state", envir = namespace
        )()
        evaluators <- state$subjects
        model <- state$model
        vapply(
          evaluators, subject_objective, numeric(1), model = model,
          theta = parameters$theta, sigma = parameters$sigma,
          omega = parameters$omega
        )
      }, parameters = parameters
    )
    values <- unlist(pieces, use.names = FALSE)
  }
  sum(values) + .nm_prior_nll(context$model, parameters)
}

.nm_fo_collection_gradient <- function(evaluators, parameters) {
  if (!length(evaluators)) return(matrix(numeric(), 0L, 0L))
  # Shared FO tapes hold subject data as CppAD dynamic parameters. Select each
  # subject immediately before differentiating; collecting duplicate pointers
  # first would leave all rows on the final subject's dynamic values.
  do.call(rbind, lapply(evaluators, function(evaluator) {
    unname(evaluator$fo_objective(
      parameters$theta, parameters$sigma, parameters$omega,
      gradient = TRUE
    )$gradient)
  }))
}

.nm_fo_native_gradient <- function(context, parameters) {
  if (is.null(context$parallel)) {
    total <- colSums(.nm_fo_collection_gradient(context$subjects, parameters))
  } else {
    pieces <- parallel::clusterCall(
      context$parallel$cluster,
      function(parameters) {
        worker_state <- get(
          ".nm_parallel_worker_state", envir = asNamespace("LibeRation")
        )
        evaluators <- worker_state()$subjects
        collection <- get(".nm_fo_collection_gradient", envir = asNamespace("LibeRation"))
        colSums(collection(evaluators, parameters))
      }, parameters = parameters
    )
    total <- Reduce(`+`, pieces)
  }
  as.numeric(total) + .nm_prior_nll_native_gradient(context$model, parameters)
}

.nm_fo_outer_gradient <- function(context, map, parameters) {
  as.vector(.nm_fo_native_gradient(context, parameters) %*% map$jacobian(parameters))
}

.nm_est_fo <- function(context, map, maxit, tolerance, trace, print_every = 0L,
                       optimizer_backend = "auto") {
  if (context$model$LIK_CONFIG$blq_method != "none") {
    .nm_stop("FO does not support a censored Gaussian linearization; use FOCEI or LAPLACE for BLQ data.")
  }
  objective <- function(parameters) {
    .nm_fo_objective(context, parameters)
  }
  gradient <- function(parameters) .nm_fo_outer_gradient(context, map, parameters)
  compiled <- .nm_cpp_population_objective(
    context, map, "fo", eta_maxit = 100L, tolerance = tolerance
  )
  optimizer <- .nm_outer_optim(
    map, objective, maxit, tolerance, trace, print_every, gradient = gradient,
    optimizer_backend = optimizer_backend, compiled_objective = compiled,
    strict_convergence = TRUE
  )
  parameters <- map$decode(optimizer$par)
  modes <- .nm_subject_modes(
    context, parameters, maxit = 100L, tolerance = tolerance,
    exact_hessian = FALSE
  )
  .nm_fit_result(
    context, "FO", parameters, optimizer$value, modes, optimizer,
    diagnostics = list(population_gradient = "exact CppAD FO marginal gradient")
  )
}
