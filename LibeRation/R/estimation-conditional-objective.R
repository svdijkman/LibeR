# Conditional-mode and marginal-curvature service. Modes, implicit sensitivities,
# determinant derivatives and shared-point caches remain coupled intentionally.

.nm_subject_modes <- function(context, parameters, starts = NULL,
                              maxit = 100L, tolerance = 1e-7,
                              interaction = TRUE, exact_hessian = TRUE) {
  if (is.null(starts)) starts <- matrix(0, context$n_subjects, context$n_eta)
  batch_modes <- function(evaluators, starts) {
    if (!length(evaluators)) return(list())
    native_eligible <- all(vapply(evaluators, function(evaluator) {
      tape <- if (isTRUE(interaction)) evaluator$objective_tape else
        evaluator$noninteraction_tape
      !is.null(tape) && !is.null(tape$pointer)
    }, logical(1)))
    if (!native_eligible) {
      return(lapply(seq_along(evaluators), function(subject) {
        evaluators[[subject]]$eta_mode(
          parameters$theta, parameters$sigma, parameters$omega,
          start = starts[subject, ], maxit = maxit, tolerance = tolerance
        )
      }))
    }
    ode_guard <- isTRUE(evaluators[[1L]]$engine$model$USE_ODE)
    if (ode_guard) invisible(Map(function(evaluator, subject) {
      evaluator$ensure_valid_tapes(
        parameters$theta, parameters$sigma, parameters$omega, starts[subject, ]
      )
    }, evaluators, seq_along(evaluators)))
    points <- cbind(
      matrix(parameters$theta, nrow(starts), length(parameters$theta), byrow = TRUE),
      starts,
      matrix(parameters$sigma, nrow(starts), length(parameters$sigma), byrow = TRUE),
      matrix(parameters$omega, nrow(starts), length(parameters$omega), byrow = TRUE)
    )
    tapes <- lapply(evaluators, function(evaluator) {
      if (isTRUE(interaction)) evaluator$objective_tape$pointer else
        evaluator$noninteraction_tape$pointer
    })
    raw <- tryCatch(
      .liberation_objective_tape_eta_modes(
        tapes, points, length(parameters$theta) + seq_len(context$n_eta), starts,
        as.integer(maxit), as.numeric(tolerance), isTRUE(exact_hessian),
        lapply(
          evaluators, .nm_subject_dynamic_input, interaction = interaction
        ),
        isTRUE(.nm_liber_optimized(context))
      ), error = identity
    )
    if (inherits(raw, "error")) {
      if (!grepl("CppAD tape path changed", conditionMessage(raw), fixed = TRUE)) {
        stop(raw)
      }
      return(lapply(seq_along(evaluators), function(subject) {
        evaluators[[subject]]$eta_mode(
          parameters$theta, parameters$sigma, parameters$omega,
          start = starts[subject, ], maxit = maxit, tolerance = tolerance,
          interaction = interaction, exact_hessian = exact_hessian
        )
      }))
    }
    lapply(seq_along(raw), function(subject) {
      mode <- raw[[subject]]
      if (!identical(as.integer(mode$convergence), 0L)) {
        return(evaluators[[subject]]$eta_mode(
          parameters$theta, parameters$sigma, parameters$omega,
          start = starts[subject, ], maxit = maxit, tolerance = tolerance,
          interaction = interaction, exact_hessian = exact_hessian
        ))
      }
      if (ode_guard && evaluators[[subject]]$ensure_valid_tapes(
        parameters$theta, parameters$sigma, parameters$omega, mode$par
      )) {
        return(evaluators[[subject]]$eta_mode(
          parameters$theta, parameters$sigma, parameters$omega,
          start = mode$par, maxit = maxit, tolerance = tolerance,
          interaction = interaction, exact_hessian = exact_hessian
        ))
      }
      curvature <- if (isTRUE(exact_hessian)) {
        .nm_positive_definite(mode$hessian, "Conditional ETA curvature")
      } else list(matrix = matrix(numeric(), 0L, 0L), logdet = 0, jitter = 0)
      list(
        par = as.numeric(mode$par), value = as.numeric(mode$value),
        convergence = 0L, hessian = curvature$matrix,
        logdet = curvature$logdet, jitter = curvature$jitter,
        gradient = as.numeric(mode$gradient),
        iterations = as.integer(mode$iterations),
        evaluations = as.integer(mode$evaluations),
        optimizer_state_reused = isTRUE(mode$optimizer_state_reused),
        backend = "cpp-batch"
      )
    })
  }
  if (!is.null(context$parallel)) {
    chunks <- context$parallel$chunks
    pieces <- parallel::clusterApply(
      context$parallel$cluster, seq_along(chunks),
       function(index, start_chunks, theta, sigma, omega, maxit, tolerance,
                interaction, exact_hessian, optimized) {
        worker_state <- get(
          ".nm_parallel_worker_state", envir = asNamespace("LibeRation")
        )
        evaluators <- worker_state()$subjects
        worker_starts <- start_chunks[[index]]
        context <- list(n_eta = ncol(worker_starts), optimized = optimized)
        parameters <- list(theta = theta, sigma = sigma, omega = omega)
        batch <- get(".nm_subject_modes_batch", envir = asNamespace("LibeRation"))
        batch(evaluators, context, parameters, worker_starts, maxit, tolerance,
              interaction, exact_hessian)
      },
      start_chunks = lapply(chunks, function(rows) starts[rows, , drop = FALSE]),
      theta = parameters$theta, sigma = parameters$sigma,
       omega = parameters$omega, maxit = maxit, tolerance = tolerance,
       interaction = interaction, exact_hessian = exact_hessian,
       optimized = isTRUE(.nm_liber_optimized(context))
    )
    return(unlist(pieces, recursive = FALSE))
  }
  batch_modes(context$subjects, starts)
}

.nm_subject_modes_batch <- function(evaluators, context, parameters, starts,
                                    maxit, tolerance, interaction,
                                    exact_hessian) {
  if (!length(evaluators)) return(list())
  ode_guard <- isTRUE(evaluators[[1L]]$engine$model$USE_ODE)
  if (ode_guard) invisible(Map(function(evaluator, subject) {
    evaluator$ensure_valid_tapes(
      parameters$theta, parameters$sigma, parameters$omega, starts[subject, ]
    )
  }, evaluators, seq_along(evaluators)))
  points <- cbind(
    matrix(parameters$theta, nrow(starts), length(parameters$theta), byrow = TRUE),
    starts,
    matrix(parameters$sigma, nrow(starts), length(parameters$sigma), byrow = TRUE),
    matrix(parameters$omega, nrow(starts), length(parameters$omega), byrow = TRUE)
  )
  tapes <- lapply(evaluators, function(evaluator) {
    if (isTRUE(interaction)) evaluator$objective_tape$pointer else
      evaluator$noninteraction_tape$pointer
  })
  raw <- tryCatch(
    .liberation_objective_tape_eta_modes(
      tapes, points, length(parameters$theta) + seq_len(context$n_eta), starts,
      as.integer(maxit), as.numeric(tolerance), isTRUE(exact_hessian),
      lapply(
        evaluators, .nm_subject_dynamic_input, interaction = interaction
      ),
      isTRUE(context$optimized)
    ), error = identity
  )
  if (inherits(raw, "error")) {
    if (!grepl("CppAD tape path changed", conditionMessage(raw), fixed = TRUE)) {
      stop(raw)
    }
    return(lapply(seq_along(evaluators), function(subject) {
      evaluators[[subject]]$eta_mode(
        parameters$theta, parameters$sigma, parameters$omega,
        start = starts[subject, ], maxit = maxit, tolerance = tolerance,
        interaction = interaction, exact_hessian = exact_hessian
      )
    }))
  }
  lapply(seq_along(raw), function(subject) {
    mode <- raw[[subject]]
    if (!identical(as.integer(mode$convergence), 0L) ||
        (ode_guard && evaluators[[subject]]$ensure_valid_tapes(
          parameters$theta, parameters$sigma, parameters$omega, mode$par
        ))) {
      return(evaluators[[subject]]$eta_mode(
        parameters$theta, parameters$sigma, parameters$omega,
        start = mode$par, maxit = maxit, tolerance = tolerance,
        interaction = interaction, exact_hessian = exact_hessian
      ))
    }
    curvature <- if (isTRUE(exact_hessian)) {
      .nm_positive_definite(mode$hessian, "Conditional ETA curvature")
    } else list(matrix = matrix(numeric(), 0L, 0L), logdet = 0, jitter = 0)
    list(
      par = as.numeric(mode$par), value = as.numeric(mode$value), convergence = 0L,
      hessian = curvature$matrix, logdet = curvature$logdet,
      jitter = curvature$jitter, gradient = as.numeric(mode$gradient),
      iterations = as.integer(mode$iterations), evaluations = as.integer(mode$evaluations),
      optimizer_state_reused = isTRUE(mode$optimizer_state_reused),
      backend = "cpp-batch"
    )
  })
}

.nm_subject_curvature_logdet_reference <- function(
    context, evaluator, parameters, eta, approximation) {
  eta_columns <- length(parameters$theta) + seq_len(context$n_eta)
  if (approximation == "laplace") {
    curvature <- evaluator$objective_hessian_subset(
      parameters$theta, eta, parameters$sigma, parameters$omega,
      rows = eta_columns, columns = eta_columns, interaction = TRUE
    )
    return(.nm_positive_definite(
      curvature, "Laplace conditional curvature"
    )$logdet)
  }
  prediction <- evaluator$prediction(
    parameters$theta, eta, parameters$sigma, jacobian = TRUE,
    columns = eta_columns
  )
  observations <- evaluator$observation_data()
  observed_rows <- as.integer(attr(observations, "rows")) + 1L
  jacobian <- prediction$jacobian[observed_rows, , drop = FALSE]
  f <- prediction$value[observed_rows]
  scale_f <- if (approximation == "foce") {
    evaluator$prediction(
      parameters$theta, rep(0, context$n_eta), parameters$sigma,
      jacobian = FALSE
    )$value[observed_rows]
  } else f
  dvid <- observations$DVID %||% rep(1L, length(observed_rows))
  variance <- .nm_residual_variance(
    context$model, scale_f, parameters$sigma, dvid
  )
  omega_inverse <- solve(.nm_effect_covariance_evaluator_reference(
    context$model, evaluator, parameters$omega
  ))
  curvature <- 2 * crossprod(jacobian / sqrt(variance)) + 2 * omega_inverse
  .nm_positive_definite(
    curvature, paste0(toupper(approximation), " Gauss-Newton curvature")
  )$logdet
}

.nm_subject_curvature_logdet <- function(context, evaluator, parameters, eta,
                                         approximation) {
  result <- evaluator$curvature(
    parameters$theta, eta, parameters$sigma, parameters$omega,
    approximation, gradient = FALSE
  )
  as.numeric(result$value)
}

.nm_conditional_native_gradient <- function(context, parameters, eta,
                                            interaction = TRUE) {
  if (is.null(context$parallel)) {
    gradients <- .nm_objective_collection_gradient(
      context$subjects, parameters, eta, interaction = interaction
    )
    total <- colSums(gradients)
  } else {
    eta_chunks <- lapply(
      context$parallel$chunks, function(rows) eta[rows, , drop = FALSE]
    )
    pieces <- parallel::clusterApply(
      context$parallel$cluster, seq_along(context$parallel$chunks),
      function(index, eta_chunks, parameters, interaction) {
        worker_state <- get(
          ".nm_parallel_worker_state", envir = asNamespace("LibeRation")
        )
        evaluators <- worker_state()$subjects
        collection <- get(
          ".nm_objective_collection_gradient", envir = asNamespace("LibeRation")
        )
        colSums(collection(
          evaluators, parameters, eta_chunks[[index]], interaction = interaction
        ))
      }, eta_chunks = eta_chunks, parameters = parameters,
      interaction = interaction
    )
    total <- Reduce(`+`, pieces)
  }
  n_theta <- length(parameters$theta)
  n_sigma <- length(parameters$sigma)
  n_omega <- length(parameters$omega)
  population_positions <- c(
    seq_len(n_theta),
    n_theta + context$n_eta + seq_len(n_sigma),
    n_theta + context$n_eta + n_sigma + seq_len(n_omega)
  )
  as.numeric(total[population_positions]) +
    .nm_prior_nll_native_gradient(context$model, parameters)
}

.nm_nested_outer_gradient <- function(context, map, objective, parameters,
                                      approximation, relative_step = 1e-5) {
  value <- objective(parameters)
  if (!is.finite(value)) .nm_stop("Cannot differentiate a non-finite objective.")
  state <- attr(objective, "state")
  modes <- state$modes
  if (is.null(modes)) .nm_stop("Conditional modes are unavailable for differentiation.")
  eta <- if (context$n_eta) {
    do.call(rbind, lapply(modes, `[[`, "par"))
  } else matrix(numeric(), context$n_subjects, 0L)
  interaction <- approximation != "foce"
  transform <- map$jacobian(parameters)
  if (approximation == "its" || !context$n_eta || !ncol(transform)) {
    native <- .nm_conditional_native_gradient(
      context, parameters, eta, interaction = interaction
    )
    return(as.vector(native %*% transform))
  }
  if (is.null(context$parallel)) {
    result <- .nm_nested_gradient_batch(
      context$subjects, context$n_eta, parameters, eta, approximation, transform
    )
    gradient <- result$gradient
  } else {
    eta_chunks <- lapply(
      context$parallel$chunks, function(rows) eta[rows, , drop = FALSE]
    )
    pieces <- parallel::clusterApply(
      context$parallel$cluster, seq_along(context$parallel$chunks),
      function(index, eta_chunks, n_eta, parameters, approximation, transform) {
        worker_state <- get(
          ".nm_parallel_worker_state", envir = asNamespace("LibeRation")
        )
        evaluators <- worker_state()$subjects
        batch <- get(".nm_nested_gradient_batch", envir = asNamespace("LibeRation"))
        batch(
          evaluators, n_eta, parameters, eta_chunks[[index]],
          approximation, transform
        )$gradient
      }, eta_chunks = eta_chunks, n_eta = context$n_eta,
      parameters = parameters, approximation = approximation,
      transform = transform
    )
    gradient <- Reduce(`+`, pieces)
  }
  prior <- .nm_prior_nll_native_gradient(context$model, parameters)
  as.numeric(gradient) + as.vector(prior %*% transform)
}

.nm_nested_gradient_batch <- function(evaluators, n_eta, parameters, eta,
                                      approximation, transform) {
  interaction <- approximation != "foce"
  ode_guard <- isTRUE(evaluators[[1L]]$engine$model$USE_ODE)
  invisible(Map(function(evaluator, subject) {
    if (ode_guard) evaluator$ensure_valid_tapes(
      parameters$theta, parameters$sigma, parameters$omega, eta[subject, ]
    )
    evaluator$ensure_curvature_tape(
      parameters$theta, eta[subject, ], parameters$sigma,
      parameters$omega, approximation
    )
  }, evaluators, seq_along(evaluators)))
  points <- cbind(
    matrix(parameters$theta, nrow(eta), length(parameters$theta), byrow = TRUE),
    eta,
    matrix(parameters$sigma, nrow(eta), length(parameters$sigma), byrow = TRUE),
    matrix(parameters$omega, nrow(eta), length(parameters$omega), byrow = TRUE)
  )
  n_theta <- length(parameters$theta)
  n_sigma <- length(parameters$sigma)
  n_omega <- length(parameters$omega)
  population_positions <- c(
    seq_len(n_theta), n_theta + n_eta + seq_len(n_sigma),
    n_theta + n_eta + n_sigma + seq_len(n_omega)
  )
  .liberation_nested_population_gradient(
    lapply(evaluators, function(evaluator) {
      if (interaction) evaluator$objective_tape$pointer else
        evaluator$noninteraction_tape$pointer
    }),
    lapply(evaluators, function(evaluator) {
      evaluator$curvature_tapes[[approximation]]$pointer
    }),
    points, n_theta + seq_len(n_eta), population_positions, transform
  )
}

.nm_nested_objective <- function(context, approximation, eta_maxit, tolerance,
                                 initial_eta = NULL) {
  force(context); force(approximation)
  state <- new.env(parent = emptyenv())
  state$starts <- initial_eta %||% matrix(0, context$n_subjects, context$n_eta)
  state$key <- NULL
  state$value <- NULL
  state$modes <- NULL
  state$objective_calls <- 0L
  state$cache_hits <- 0L
  state$mode_iterations <- 0L
  state$mode_evaluations <- 0L
  objective <- function(parameters) {
    state$objective_calls <- state$objective_calls + 1L
    key <- c(parameters$theta, parameters$sigma, parameters$omega)
    if (!is.null(state$key) && identical(key, state$key)) {
      state$cache_hits <- state$cache_hits + 1L
      return(state$value)
    }
    modes <- .nm_subject_modes(
      context, parameters, starts = state$starts, maxit = eta_maxit,
      tolerance = tolerance, interaction = approximation != "foce",
      exact_hessian = approximation == "laplace"
    )
    if (any(vapply(modes, `[[`, integer(1), "convergence") != 0L)) return(Inf)
    state$mode_iterations <- state$mode_iterations + sum(vapply(
      modes, function(mode) as.integer(mode$iterations %||% 0L), integer(1)
    ))
    state$mode_evaluations <- state$mode_evaluations + sum(vapply(
      modes, function(mode) as.integer(mode$evaluations %||% 0L), integer(1)
    ))
    if (context$n_eta) {
      state$starts <- do.call(rbind, lapply(modes, `[[`, "par"))
    }
    value <- sum(vapply(modes, `[[`, numeric(1), "value"))
    if (approximation == "laplace") {
      value <- value + sum(vapply(modes, `[[`, numeric(1), "logdet"))
    } else if (approximation %in% c("foce", "focei")) {
      for (subject in seq_along(modes)) {
        value <- value + .nm_subject_curvature_logdet(
          context, context$subjects[[subject]], parameters,
          modes[[subject]]$par, approximation
        )
      }
    }
    value <- value + .nm_prior_nll(context$model, parameters)
    state$key <- key
    state$value <- value
    state$modes <- modes
    state$parameters <- parameters
    value
  }
  attr(objective, "state") <- state
  objective
}

.nm_assert_final_conditional_modes <- function(modes, method) {
  convergence <- if (length(modes)) {
    vapply(modes, function(mode) as.integer(mode$convergence %||% 0L), integer(1))
  } else integer()
  failed <- which(is.na(convergence) | convergence != 0L)
  if (length(failed)) {
    .nm_stop(
      method, " did not produce converged final conditional modes for subject",
      if (length(failed) == 1L) " " else "s ",
      paste(failed, collapse = ", "),
      ". The outer estimate has not been accepted because its reported ",
      "objective would otherwise depend on approximate ETA modes."
    )
  }
  invisible(convergence)
}

.nm_est_nested <- function(context, map, method, maxit, eta_maxit, tolerance, trace,
                           print_every = 0L, optimizer_backend = "auto",
                           initial_eta = NULL) {
  approximation <- switch(
    method, FOCE = "foce", FOCEI = "focei", LAPLACE = "laplace", "laplace"
  )
  objective <- .nm_nested_objective(
    context, approximation, eta_maxit, tolerance, initial_eta = initial_eta
  )
  gradient <- function(parameters) .nm_nested_outer_gradient(
    context, map, objective, parameters, approximation
  )
  compiled <- .nm_cpp_population_objective(
    context, map, approximation, eta_maxit, tolerance, initial_eta = initial_eta
  )
  optimizer <- .nm_outer_optim(
    map, objective, maxit, tolerance, trace, print_every,
    gradient = gradient, optimizer_backend = optimizer_backend,
    compiled_objective = compiled
  )
  parameters <- map$decode(optimizer$par)
  cached <- if (!is.null(compiled$pointer)) tryCatch(
    .liberation_population_objective_state(compiled$pointer, optimizer$par),
    error = function(error) NULL
  ) else NULL
  modes <- cached$modes %||% .nm_subject_modes(
    context, parameters, starts = initial_eta,
    maxit = eta_maxit, tolerance = tolerance,
    interaction = approximation != "foce",
    exact_hessian = approximation == "laplace"
  )
  .nm_assert_final_conditional_modes(modes, method)
  work <- optimizer$population_objective
  if (is.null(work)) {
    work <- list(
      value_requests = attr(objective, "state")$objective_calls,
      value_cache_hits = attr(objective, "state")$cache_hits,
      mode_iterations = attr(objective, "state")$mode_iterations,
      mode_evaluations = attr(objective, "state")$mode_evaluations
    )
  }
  .nm_fit_result(
    context, method, parameters, optimizer$value, modes, optimizer,
    diagnostics = list(
      eta_convergence = vapply(modes, `[[`, integer(1), "convergence"),
      eta_jitter = vapply(modes, `[[`, numeric(1), "jitter"),
      approximation = approximation,
      conditional_mode_work = list(
        objective_calls = work$value_requests %||% work$parameter_evaluations,
        cache_hits = sum(
          work$value_cache_hits %||% 0L,
          work$gradient_cache_hits %||% 0L,
          work$shared_state_hits %||% 0L
        ),
        iterations = work$mode_iterations,
        evaluations = work$mode_evaluations
      ),
      population_gradient = "exact CppAD curvature with implicit conditional-mode derivative"
    )
  )
}
