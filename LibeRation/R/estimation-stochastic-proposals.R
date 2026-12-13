# Persistent subject execution and Laplace-proposal adapter shared by stochastic
# estimators. Native/fused eligibility stays explicit; no sampling phase schedule
# is selected here.

.nm_stochastic_eta_context <- function(context,
                                       allow_compatibility = FALSE) {
  if ((!isTRUE(allow_compatibility) && !.nm_liber_optimized(context)) ||
      !is.null(context$parallel) ||
      !isTRUE(getOption(
        "LibeRation.stochastic_persistent_context", TRUE
      ))) {
    return(NULL)
  }
  native_threads <- as.integer(context$native_subject_threads %||% 1L)
  fused_values <- .nm_liber_optimized(context) && isTRUE(getOption(
    "LibeRation.fused_advan_stochastic", TRUE
  )) && (
    native_threads > 1L ||
      isTRUE(getOption("LibeRation.fused_advan_serial", TRUE))
  )
  tryCatch(
    .liberation_stochastic_eta_context_create(
      context$engine$pointer,
      lapply(context$subjects, function(evaluator) {
        evaluator$objective_tape$pointer
      }),
      lapply(context$subjects, function(evaluator) evaluator$data_input()),
      length(context$model$THETAS$Value), context$n_eta,
      length(context$model$SIGMAS$Value),
      length(context$model$OMEGAS$Value), isTRUE(context$model$USE_ODE),
      as.numeric(context$model$THETAS$Value),
      as.numeric(context$model$SIGMAS$Value),
      as.numeric(context$model$OMEGAS$Value),
      as.numeric(getOption("LibeRation.tape_guard_radius", 0.5)),
      fused_values, native_threads
    ),
    error = function(error) {
      warning(
        "Persistent stochastic context unavailable: ",
        conditionMessage(error), call. = FALSE
      )
      NULL
    }
  )
}

.nm_saem_conditional_components <- function(context, parameters, eta,
                                             persistent = NULL) {
  if (!is.null(persistent)) {
    subject <- .liberation_stochastic_eta_context_eval(
      persistent, parameters$theta, eta, parameters$sigma, parameters$omega
    )
  } else if (is.null(context$parallel)) {
    subject <- .nm_objective_collection(context$subjects, parameters, eta)
  } else {
    eta_chunks <- lapply(
      context$parallel$chunks, function(rows) eta[rows, , drop = FALSE]
    )
    pieces <- parallel::clusterApply(
      context$parallel$cluster, seq_along(context$parallel$chunks),
      function(index, eta_chunks, parameters) {
        namespace <- asNamespace("LibeRation")
        evaluators <- get(".nm_parallel_worker_state", envir = namespace)()$subjects
        worker_eta <- eta_chunks[[index]]
        collection <- get(".nm_objective_collection", envir = asNamespace("LibeRation"))
        collection(evaluators, parameters, worker_eta)
      }, eta_chunks = eta_chunks, parameters = parameters
    )
    subject <- unlist(pieces, use.names = FALSE)
  }
  prior <- .nm_prior_nll(context$model, parameters)
  list(
    value = sum(subject) + prior,
    subject = as.numeric(subject),
    prior = prior
  )
}

.nm_saem_conditional <- function(context, parameters, eta,
                                 persistent = NULL) {
  .nm_saem_conditional_components(
    context, parameters, eta, persistent = persistent
  )$value
}

.nm_fsaem_proposal <- function(context, parameters, starts, eta_maxit,
                               tolerance, persistent = NULL) {
  if (!is.null(persistent)) {
    proposal <- .liberation_stochastic_eta_context_laplace_proposal(
      persistent, parameters$theta, starts, parameters$sigma,
      parameters$omega, as.integer(eta_maxit), tolerance
    )
    proposal$anchor <- c(
      parameters$theta, parameters$sigma, parameters$omega
    )
    return(proposal)
  }
  modes <- .nm_subject_modes(
    context, parameters, starts = starts, maxit = eta_maxit,
    tolerance = tolerance, interaction = TRUE, exact_hessian = TRUE
  )
  convergence <- vapply(modes, `[[`, integer(1), "convergence")
  if (any(convergence != 0L)) {
    .nm_stop(
      "Laplace independence proposal failed for ",
      sum(convergence != 0L), " subject(s)."
    )
  }
  proposal <- lapply(modes, function(mode) {
    hessian_state <- .nm_positive_definite(
      mode$hessian, "f-SAEM conditional curvature"
    )
    hessian <- hessian_state$matrix
    covariance_state <- .nm_positive_definite(
      2 * chol2inv(chol(hessian)), "f-SAEM proposal covariance"
    )
    covariance <- covariance_state$matrix
    root <- chol(covariance)
    list(
      root = t(root),
      precision = if ((covariance_state$jitter %||% 0) == 0) {
        hessian / 2
      } else chol2inv(root)
    )
  })
  list(
    modes = do.call(rbind, lapply(modes, `[[`, "par")),
    roots = lapply(proposal, `[[`, "root"),
    precisions = lapply(proposal, `[[`, "precision"),
    mode_iterations = sum(vapply(
      modes, function(mode) as.integer(mode$iterations %||% 0L), integer(1)
    )),
    mode_evaluations = sum(vapply(
      modes, function(mode) as.integer(mode$evaluations %||% 0L), integer(1)
    )),
    anchor = c(parameters$theta, parameters$sigma, parameters$omega),
    backend = "r-coordinated-laplace-proposal"
  )
}

.nm_saem_metropolis_chunk <- function(evaluators, parameters, eta,
                                      proposal_roots, normals, log_uniforms,
                                      mcmc_steps, step_scale,
                                      current_values = NULL) {
  if (!length(evaluators) || !ncol(eta)) {
    return(list(
      eta = eta, value = numeric(nrow(eta)), accepted = 0L, attempted = 0L,
      current_evaluations = 0L, current_cache_hits = 0L,
      candidate_evaluations = 0L
    ))
  }
  initial_eta <- eta
  ode_guard <- isTRUE(evaluators[[1L]]$engine$model$USE_ODE)
  if (ode_guard) invisible(Map(function(evaluator, subject) {
    evaluator$ensure_valid_tapes(
      parameters$theta, parameters$sigma, parameters$omega, eta[subject, ]
    )
  }, evaluators, seq_along(evaluators)))
  make_points <- function(eta) cbind(
    matrix(parameters$theta, nrow(eta), length(parameters$theta), byrow = TRUE),
    eta,
    matrix(parameters$sigma, nrow(eta), length(parameters$sigma), byrow = TRUE),
    matrix(parameters$omega, nrow(eta), length(parameters$omega), byrow = TRUE)
  )
  run <- function(eta, values = current_values) .liberation_objective_tape_eta_metropolis(
    lapply(evaluators, function(evaluator) evaluator$objective_tape$pointer),
    make_points(eta), length(parameters$theta) + seq_len(ncol(eta)), eta,
    proposal_roots, normals, log_uniforms, as.integer(mcmc_steps),
    as.numeric(step_scale), values
  )
  result <- run(initial_eta)
  retaped <- ode_guard && any(vapply(seq_along(evaluators), function(subject) {
    evaluators[[subject]]$ensure_valid_tapes(
      parameters$theta, parameters$sigma, parameters$omega,
      result$eta[subject, ]
    )
  }, logical(1)))
  if (retaped) result <- run(initial_eta, NULL)
  result
}

.nm_saem_independence_chunk <- function(
    evaluators, parameters, eta, proposal_modes, proposal_roots,
    proposal_precisions, normals, log_uniforms, mcmc_steps,
    current_values = NULL, proposal_df = Inf, proposal_scales = NULL) {
  if (!length(evaluators) || !ncol(eta)) {
    return(list(
      eta = eta, value = numeric(nrow(eta)), accepted = 0L, attempted = 0L,
      current_evaluations = 0L, current_cache_hits = 0L,
      candidate_evaluations = 0L, kernel = "laplace-independence"
    ))
  }
  if (nrow(proposal_modes) != length(evaluators) ||
      length(proposal_roots) != length(evaluators) ||
      length(proposal_precisions) != length(evaluators)) {
    .nm_stop("Laplace proposal chunks must contain one entry per subject.")
  }
  student_t <- is.finite(proposal_df)
  if (student_t && (length(proposal_df) != 1L || proposal_df <= 2)) {
    .nm_stop("Student-t Laplace proposals require `proposal_df > 2`.")
  }
  n_draws <- length(evaluators) * mcmc_steps
  proposal_scales <- proposal_scales %||% rep.int(1, n_draws)
  if (length(proposal_scales) != n_draws ||
      any(!is.finite(proposal_scales)) || any(proposal_scales <= 0)) {
    .nm_stop("Laplace proposal scales must contain one positive value per draw.")
  }
  ode_guard <- isTRUE(evaluators[[1L]]$engine$model$USE_ODE)
  evaluate <- function(evaluator, subject_eta) {
    if (ode_guard) evaluator$ensure_valid_tapes(
      parameters$theta, parameters$sigma, parameters$omega, subject_eta
    )
    evaluator$objective(
      parameters$theta, subject_eta, parameters$sigma, parameters$omega,
      gradient = FALSE
    )$value
  }
  values <- if (is.null(current_values)) {
    vapply(seq_along(evaluators), function(subject) {
      evaluate(evaluators[[subject]], eta[subject, ])
    }, numeric(1))
  } else as.numeric(current_values)
  if (length(values) != length(evaluators) || any(!is.finite(values))) {
    .nm_stop("Current f-SAEM subject objectives must be finite.")
  }
  current_evaluations <- if (is.null(current_values)) length(evaluators) else 0L
  current_cache_hits <- if (is.null(current_values)) 0L else length(evaluators)
  accepted <- candidate_evaluations <- 0L
  quadratic <- function(value, center, precision) {
    centered <- value - center
    drop(crossprod(centered, precision %*% centered))
  }
  for (subject in seq_along(evaluators)) {
    mode <- proposal_modes[subject, ]
    root <- proposal_roots[[subject]]
    precision <- proposal_precisions[[subject]]
    current_quad <- quadratic(eta[subject, ], mode, precision)
    for (step in seq_len(mcmc_steps)) {
      draw <- (subject - 1L) * mcmc_steps + step
      candidate <- as.vector(
        mode + proposal_scales[[draw]] * root %*% normals[draw, ]
      )
      candidate_value <- tryCatch(
        evaluate(evaluators[[subject]], candidate), error = function(error) Inf
      )
      candidate_evaluations <- candidate_evaluations + 1L
      candidate_quad <- quadratic(candidate, mode, precision)
      log_proposal_ratio <- if (student_t) {
        0.5 * (proposal_df + ncol(eta)) * (
          log1p(candidate_quad / proposal_df) -
            log1p(current_quad / proposal_df)
        )
      } else 0.5 * (candidate_quad - current_quad)
      log_ratio <- -0.5 * (candidate_value - values[[subject]]) +
        log_proposal_ratio
      if (is.finite(candidate_value) && log_uniforms[[draw]] < log_ratio) {
        eta[subject, ] <- candidate
        values[[subject]] <- candidate_value
        current_quad <- candidate_quad
        accepted <- accepted + 1L
      }
    }
  }
  list(
    eta = eta, value = values, accepted = accepted,
    attempted = length(evaluators) * mcmc_steps,
    current_evaluations = current_evaluations,
    current_cache_hits = current_cache_hits,
    candidate_evaluations = candidate_evaluations,
    kernel = if (student_t) "laplace-student-t-independence" else
      "laplace-independence"
  )
}

.nm_proposal_root_groups <- function(context) {
  if (is.null(context$model$RE_CONFIG)) {
    if (context$model$LIK_CONFIG$iov == 0L) {
      return(rep.int(1L, context$n_subjects))
    }
    return(match(
      vapply(context$subjects, `[[`, integer(1), "n_eta"),
      unique(vapply(context$subjects, `[[`, integer(1), "n_eta"))
    ))
  }
  total_names <- paste0(
    ".RE_TOTAL_", seq_along(context$model$RE_CONFIG$blocks)
  )
  keys <- vapply(context$subjects, function(evaluator) {
    totals <- evaluator$project(total_names, first_only = TRUE)
    paste(
      vapply(total_names, function(name) {
        as.integer(totals[[name]][[1L]])
      }, integer(1)),
      collapse = ":"
    )
  }, character(1))
  match(keys, unique(keys))
}

.nm_proposal_root_cache <- function(context) {
  cache <- new.env(parent = emptyenv())
  cache$omega <- NULL
  cache$roots <- NULL
  cache$groups <- .nm_proposal_root_groups(context)
  cache$hits <- 0L
  cache$misses <- 0L
  cache$factorizations <- 0L
  cache
}

.nm_proposal_roots <- function(context, omega, cache = NULL) {
  # Reusing an exactly identical factorisation is arithmetic-neutral and does
  # not alter proposal ordering or random-number consumption, so it is safe in
  # both numerical policies.
  if (!is.null(cache) && !is.null(cache$omega) &&
      identical(cache$omega, omega)) {
    cache$hits <- cache$hits + 1L
    return(cache$roots)
  }
  groups <- cache$groups %||% .nm_proposal_root_groups(context)
  representatives <- match(unique(groups), groups)
  unique_roots <- lapply(representatives, function(subject) {
    covariance <- .nm_effect_covariance_evaluator(
      context$model, context$subjects[[subject]], omega
    )
    t(chol(covariance))
  })
  roots <- lapply(groups, function(group) unique_roots[[group]])
  if (!is.null(cache)) {
    cache$omega <- omega
    cache$roots <- roots
    cache$misses <- cache$misses + 1L
    cache$factorizations <- cache$factorizations + length(unique_roots)
  }
  roots
}

.nm_saem_metropolis <- function(context, parameters, eta, mcmc_steps,
                                 step_scale, proposal_roots = NULL,
                                 proposal_cache = NULL,
                                 current_values = NULL,
                                 persistent = NULL,
                                 independence = NULL) {
  if (!context$n_eta) {
    return(list(
      eta = eta, value = rep(0, context$n_subjects),
      accepted = 0L, attempted = 0L
    ))
  }
  roots <- if (!is.null(independence)) independence$roots else
    proposal_roots %||% .nm_proposal_roots(
      context, parameters$omega, cache = proposal_cache
    )
  if (length(roots) != context$n_subjects) {
    .nm_stop("`proposal_roots` must contain one covariance root per subject.")
  }
  normals <- matrix(
    stats::rnorm(context$n_subjects * mcmc_steps * context$n_eta),
    context$n_subjects * mcmc_steps, context$n_eta
  )
  log_uniforms <- log(stats::runif(context$n_subjects * mcmc_steps))
  proposal_df <- if (is.null(independence)) Inf else
    as.numeric(independence$df %||% Inf)
  student_t <- !is.null(independence) && is.finite(proposal_df)
  proposal_scales <- if (student_t) {
    sqrt(proposal_df / stats::rchisq(
      context$n_subjects * mcmc_steps, df = proposal_df
    ))
  } else rep.int(1, context$n_subjects * mcmc_steps)
  if (is.null(context$parallel)) {
    if (!is.null(persistent)) {
      if (!is.null(independence)) {
        return(.liberation_stochastic_eta_context_independence(
          persistent, parameters$theta, eta, parameters$sigma,
          parameters$omega, independence$modes, independence$roots,
          independence$precisions, normals, log_uniforms,
          as.integer(mcmc_steps), current_values, proposal_df,
          proposal_scales
        ))
      }
      return(.liberation_stochastic_eta_context_random_walk(
        persistent, parameters$theta, eta, parameters$sigma,
        parameters$omega, roots, normals, log_uniforms,
        as.integer(mcmc_steps), as.numeric(step_scale), current_values
      ))
    }
    if (!is.null(independence)) {
      return(.nm_saem_independence_chunk(
        context$subjects, parameters, eta, independence$modes,
        independence$roots, independence$precisions, normals, log_uniforms,
        mcmc_steps, current_values, proposal_df, proposal_scales
      ))
    }
    return(.nm_saem_metropolis_chunk(
      context$subjects, parameters, eta, roots, normals, log_uniforms,
      mcmc_steps, step_scale, current_values
    ))
  }
  chunks <- context$parallel$chunks
  eta_chunks <- lapply(chunks, function(rows) eta[rows, , drop = FALSE])
  root_chunks <- lapply(chunks, function(rows) roots[rows])
  normal_chunks <- lapply(chunks, function(rows) {
    draws <- unlist(lapply(rows, function(subject) {
      (subject - 1L) * mcmc_steps + seq_len(mcmc_steps)
    }))
    normals[draws, , drop = FALSE]
  })
  uniform_chunks <- lapply(chunks, function(rows) {
    draws <- unlist(lapply(rows, function(subject) {
      (subject - 1L) * mcmc_steps + seq_len(mcmc_steps)
    }))
    log_uniforms[draws]
  })
  scale_chunks <- lapply(chunks, function(rows) {
    draws <- unlist(lapply(rows, function(subject) {
      (subject - 1L) * mcmc_steps + seq_len(mcmc_steps)
    }))
    proposal_scales[draws]
  })
  value_chunks <- if (is.null(current_values)) {
    rep(list(NULL), length(chunks))
  } else lapply(chunks, function(rows) current_values[rows])
  mode_chunks <- if (is.null(independence)) {
    rep(list(NULL), length(chunks))
  } else lapply(chunks, function(rows) {
    independence$modes[rows, , drop = FALSE]
  })
  precision_chunks <- if (is.null(independence)) {
    rep(list(NULL), length(chunks))
  } else lapply(chunks, function(rows) independence$precisions[rows])
  pieces <- parallel::clusterApply(
    context$parallel$cluster, seq_along(chunks),
    function(index, parameters, eta_chunks, root_chunks, normal_chunks,
             uniform_chunks, scale_chunks, value_chunks, mode_chunks,
             precision_chunks, mcmc_steps, step_scale, independent,
             proposal_df) {
      namespace <- asNamespace("LibeRation")
      evaluators <- get(".nm_parallel_worker_state", envir = namespace)()$subjects
      if (isTRUE(independent)) {
        sampler <- get(".nm_saem_independence_chunk", envir = namespace)
        sampler(
          evaluators, parameters, eta_chunks[[index]], mode_chunks[[index]],
          root_chunks[[index]], precision_chunks[[index]],
          normal_chunks[[index]], uniform_chunks[[index]], mcmc_steps,
          value_chunks[[index]], proposal_df, scale_chunks[[index]]
        )
      } else {
        sampler <- get(".nm_saem_metropolis_chunk", envir = namespace)
        sampler(
          evaluators, parameters, eta_chunks[[index]], root_chunks[[index]],
          normal_chunks[[index]], uniform_chunks[[index]], mcmc_steps,
          step_scale, value_chunks[[index]]
        )
      }
    }, parameters = parameters, eta_chunks = eta_chunks,
    root_chunks = root_chunks, normal_chunks = normal_chunks,
    uniform_chunks = uniform_chunks, scale_chunks = scale_chunks,
    value_chunks = value_chunks,
    mode_chunks = mode_chunks, precision_chunks = precision_chunks,
    mcmc_steps = mcmc_steps, step_scale = step_scale,
    independent = !is.null(independence), proposal_df = proposal_df
  )
  list(
    eta = do.call(rbind, lapply(pieces, `[[`, "eta")),
    value = unlist(lapply(pieces, `[[`, "value"), use.names = FALSE),
    accepted = sum(vapply(pieces, `[[`, integer(1), "accepted")),
    attempted = sum(vapply(pieces, `[[`, integer(1), "attempted")),
    current_evaluations = sum(vapply(
      pieces, `[[`, integer(1), "current_evaluations"
    )),
    current_cache_hits = sum(vapply(
      pieces, `[[`, integer(1), "current_cache_hits"
    )),
    candidate_evaluations = sum(vapply(
      pieces, `[[`, integer(1), "candidate_evaluations"
    ))
  )
}
