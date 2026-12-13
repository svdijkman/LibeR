# Stochastic approximation expectation-maximisation (SAEM).
# Split from estimation-stochastic.R as a behaviour-preserving source move.

.nm_saem_stationarity <- function(objective, parameters, burn,
                                  window = 20L, tolerance = 1e-3) {
  completed <- length(objective)
  first_post_burn <- as.integer(burn) + 1L
  available <- completed - first_post_burn + 1L
  required <- max(4L, min(as.integer(window), 10L))
  if (available < required || !ncol(parameters)) {
    return(list(
      ready = FALSE, converged = FALSE, window = max(available, 0L),
      parameter_drift = NA_real_, objective_drift = NA_real_,
      tolerance = tolerance
    ))
  }
  width <- min(as.integer(window), available)
  rows <- seq.int(completed - width + 1L, completed)
  parameter_window <- parameters[rows, , drop = FALSE]
  parameter_scale <- pmax(abs(colMeans(parameter_window)), 1)
  parameter_drift <- max(abs(
    parameter_window[nrow(parameter_window), ] - parameter_window[1L, ]
  ) / parameter_scale)
  objective_window <- objective[rows]
  objective_scale <- max(abs(mean(objective_window)), 1)
  index <- seq_along(objective_window)
  centered_index <- index - mean(index)
  slope <- sum(centered_index * (objective_window - mean(objective_window))) /
    sum(centered_index^2)
  objective_drift <- abs(slope) * max(width - 1L, 1L) / objective_scale
  list(
    ready = TRUE,
    converged = is.finite(parameter_drift) && is.finite(objective_drift) &&
      parameter_drift <= tolerance && objective_drift <= tolerance,
    window = width, parameter_drift = parameter_drift,
    objective_drift = objective_drift, tolerance = tolerance
  )
}

.nm_est_saem_single <- function(context, map, maxit, tolerance, trace,
                         n_iter = 200L, burn = NULL, mcmc_steps = 2L,
                         step_scale = 0.5, sa_power = 0.7,
                         mstep_maxit = 20L, seed = 20260713L,
                         print_every = 0L, adapt_proposal = TRUE,
                         target_acceptance = 0.3, closed_form_sigma = TRUE,
                         optimizer_backend = "auto", initial_eta = NULL,
                         mu_specialization = TRUE,
                         saem_kernel = c("auto", "random_walk", "fsaem"),
                         fsaem_distribution = c("auto", "gaussian", "student_t"),
                         fsaem_df = 7,
                         fsaem_refresh = 25L,
                         fsaem_eta_maxit = 50L,
                         fsaem_rescue_probability = 0.1,
                         fsaem_parameter_refresh = 0.15,
                         fsaem_low_acceptance = 0.1,
                         stationarity_window = 20L,
                         stationarity_tolerance = 1e-3,
                         auto_stop = NULL,
                         auto_stop_consecutive = 3L,
                         auto_stop_min_iterations = NULL,
                         saem_support_max = 0L,
                         saem_support_prune = 0,
                         saem_mstep_interval_burn = NULL,
                         saem_mstep_interval = NULL,
                         saem_parameter_averaging = c("auto", "none", "polyak"),
                         saem_average_start = NULL) {
  n_iter <- as.integer(n_iter)
  burn <- as.integer(burn %||% floor(n_iter / 3))
  mcmc_steps <- as.integer(mcmc_steps)
  saem_kernel <- match.arg(saem_kernel)
  fsaem_distribution <- match.arg(fsaem_distribution)
  saem_parameter_averaging <- match.arg(saem_parameter_averaging)
  fsaem_df <- as.numeric(fsaem_df)
  fsaem_refresh <- as.integer(fsaem_refresh)
  fsaem_eta_maxit <- as.integer(fsaem_eta_maxit)
  stationarity_window <- as.integer(stationarity_window)
  auto_stop_consecutive <- as.integer(auto_stop_consecutive)
  auto_stop_min_iterations <- as.integer(
    auto_stop_min_iterations %||% max(burn + stationarity_window, burn + 10L)
  )
  auto_stop <- isTRUE(auto_stop %||% .nm_liber_optimized(context))
  if (!.nm_liber_optimized(context)) auto_stop <- FALSE
  saem_support_max <- as.integer(saem_support_max)
  saem_support_prune <- as.numeric(saem_support_prune)
  saem_mstep_interval_burn <- as.integer(
    saem_mstep_interval_burn %||% if (.nm_liber_optimized(context)) 4L else 1L
  )
  saem_mstep_interval <- as.integer(
    saem_mstep_interval %||% if (.nm_liber_optimized(context)) 2L else 1L
  )
  if (!.nm_liber_optimized(context)) {
    saem_mstep_interval_burn <- 1L
    saem_mstep_interval <- 1L
  }
  resolved_parameter_averaging <- if (saem_parameter_averaging == "auto") {
    if (.nm_liber_optimized(context)) "polyak" else "none"
  } else saem_parameter_averaging
  if (!.nm_liber_optimized(context)) resolved_parameter_averaging <- "none"
  saem_average_start <- as.integer(saem_average_start %||% (burn + 1L))
  if (n_iter < 2L || burn < 0L || burn >= n_iter || mcmc_steps < 1L) {
    .nm_stop("SAEM requires n_iter >= 2, 0 <= burn < n_iter, and mcmc_steps >= 1.")
  }
  if (!is.finite(step_scale) || step_scale <= 0 ||
      !is.finite(target_acceptance) || target_acceptance <= 0 ||
      target_acceptance >= 1) {
    .nm_stop("SAEM proposal scale must be positive and target acceptance must lie in (0, 1).")
  }
  if (is.na(fsaem_refresh) || fsaem_refresh < 1L ||
      is.na(fsaem_eta_maxit) || fsaem_eta_maxit < 1L) {
    .nm_stop(
      "f-SAEM refresh and ETA-mode iteration controls must be positive integers."
    )
  }
  if (length(fsaem_df) != 1L || !is.finite(fsaem_df) || fsaem_df <= 2 ||
      !is.finite(fsaem_rescue_probability) ||
      fsaem_rescue_probability < 0 || fsaem_rescue_probability >= 1 ||
      !is.finite(fsaem_parameter_refresh) || fsaem_parameter_refresh <= 0 ||
      !is.finite(fsaem_low_acceptance) || fsaem_low_acceptance < 0 ||
      fsaem_low_acceptance >= 1) {
    .nm_stop(
      "f-SAEM rescue probability and low-acceptance threshold must lie in ",
      "[0, 1), and the parameter-refresh threshold must be positive."
    )
  }
  if (is.na(stationarity_window) || stationarity_window < 4L ||
      !is.finite(stationarity_tolerance) || stationarity_tolerance <= 0 ||
      is.na(auto_stop_consecutive) || auto_stop_consecutive < 1L ||
      is.na(auto_stop_min_iterations) || auto_stop_min_iterations < 2L ||
      is.na(saem_support_max) || saem_support_max < 0L ||
      length(saem_support_prune) != 1L || !is.finite(saem_support_prune) ||
      saem_support_prune < 0 || saem_support_prune >= 1 ||
      is.na(saem_mstep_interval_burn) || saem_mstep_interval_burn < 1L ||
      is.na(saem_mstep_interval) || saem_mstep_interval < 1L ||
      is.na(saem_average_start) || saem_average_start < 1L ||
      saem_average_start > n_iter) {
    .nm_stop(
      "SAEM stationarity requires a window >= 4, a positive tolerance, ",
      "positive consecutive count, and minimum iterations >= 2."
    )
  }
  fsaem_eligible <- .nm_liber_optimized(context) && context$n_eta > 0L
  resolved_kernel <- if (saem_kernel == "auto") {
    if (fsaem_eligible) "fsaem" else "random_walk"
  } else saem_kernel
  resolved_fsaem_distribution <- if (fsaem_distribution == "auto") {
    if (resolved_kernel == "fsaem") "student_t" else "gaussian"
  } else fsaem_distribution
  if (resolved_kernel == "fsaem" && !fsaem_eligible) {
    .nm_stop(
      "The f-SAEM Laplace-independence kernel requires liber_optimized ",
      "and at least one random effect."
    )
  }
  set.seed(seed)
  parameters <- map$decode(map$start)
  eta <- initial_eta %||% matrix(0, context$n_subjects, context$n_eta)
  accepted <- attempted <- 0L
  objective_trace <- numeric(n_iter)
  acceptance_trace <- numeric(n_iter)
  step_scale_trace <- numeric(n_iter)
  parameter_trace <- matrix(NA_real_, n_iter, length(map$start))
  colnames(parameter_trace) <- map$names
  completed_iterations <- 0L
  stationary_iterations <- 0L
  stationarity <- .nm_saem_stationarity(
    numeric(), parameter_trace[FALSE, , drop = FALSE], burn,
    stationarity_window, stationarity_tolerance
  )
  mstep_objective_evaluations <- 0L
  mstep_gradient_evaluations <- 0L
  mstep_iterations <- 0L
  mstep_elapsed <- 0
  mstep_backend <- "unknown"
  mu <- .nm_mu_specialization(context, map, enabled = mu_specialization)
  mu_updates <- 0L
  mu_fallbacks <- 0L
  mu_closed_form_only_iterations <- 0L
  proposal_cache <- .nm_proposal_root_cache(context)
  stochastic_context <- .nm_stochastic_eta_context(
    context, allow_compatibility = TRUE
  )
  phases <- .nm_stochastic_phase_timer()
  fsaem_proposal <- NULL
  fsaem_refreshes <- 0L
  fsaem_refresh_failures <- 0L
  fsaem_fallback_iterations <- 0L
  fsaem_mode_iterations <- 0L
  fsaem_mode_evaluations <- 0L
  fsaem_last_error <- NULL
  fsaem_force_refresh <- FALSE
  fsaem_rescue_iterations <- 0L
  fsaem_acceptance_refreshes <- 0L
  fsaem_parameter_refreshes <- 0L
  current_subject_values <- NULL
  eta_current_evaluations <- 0L
  eta_current_cache_hits <- 0L
  eta_candidate_evaluations <- 0L
  saem_priors <- context$model$LIK_CONFIG$priors
  saem_sigma_prior <- !is.null(saem_priors) && nrow(saem_priors) &&
    any(startsWith(toupper(saem_priors$parameter), "SIGMA"))
  simple_sigma <- isTRUE(closed_form_sigma) && !saem_sigma_prior &&
    context$model$LIK_CONFIG$error %in%
      c("additive", "proportional", "exponential") &&
    identical(context$model$LIK_CONFIG$sigma_corr %||% "independent",
              "independent") &&
    !length(context$model$LIK_CONFIG$residual_groups)
  native_mstep_model <- context$model
  native_mstep_model$THETAS$Value <- parameters$theta
  native_mstep_model$SIGMAS$Value <- parameters$sigma
  native_mstep_model$OMEGAS$Value <- parameters$omega
  if (length(map$omega_free)) native_mstep_model$OMEGAS$FIX[] <- TRUE
  if (simple_sigma && length(map$sigma_free)) {
    native_mstep_model$SIGMAS$FIX[] <- TRUE
  }
  native_mstep_map <- .nm_outer_map(native_mstep_model)
  native_mstep_enabled <- isTRUE(getOption(
    "LibeRation.saem_native_mstep", TRUE
  )) && .nm_liber_optimized(context) && is.null(context$parallel) &&
    optimizer_backend %in% c("auto", "native") &&
    !isTRUE(mu$active)
  native_mstep_attempts <- 0L
  native_mstep_successes <- 0L
  native_mstep_fallbacks <- 0L
  native_mstep_fallback_reason <- NULL
  native_mstep_state <- NULL
  sigma_gradient_updates <- 0L
  sigma_expectation_fallbacks <- 0L
  paired_objective_evaluations <- 0L
  paired_objective_cache_hits <- 0L
  paired_objective_iterations <- 0L
  persistent_objective_iterations <- 0L
  persistent_objective_fallbacks <- 0L
  persistent_objective_fallback_reason <- NULL
  q_state <- .nm_saem_q_state(
    context,
    max_support = if (.nm_liber_optimized(context)) saem_support_max else 0L,
    prune_tolerance = if (.nm_liber_optimized(context)) {
      saem_support_prune
    } else 0
  )
  mstep_performed_trace <- logical(n_iter)
  parameter_average <- numeric(length(map$start))
  parameter_average_count <- 0L
  update_parameter_average <- function(iteration, parameters) {
    if (resolved_parameter_averaging != "polyak" ||
        iteration < saem_average_start || !length(parameter_average)) {
      return(invisible(NULL))
    }
    parameter_average_count <<- parameter_average_count + 1L
    point <- map$encode(parameters)
    parameter_average <<- parameter_average +
      (point - parameter_average) / parameter_average_count
    invisible(NULL)
  }
  for (iteration in seq_len(n_iter)) {
    previous_parameters <- parameters
    if (context$n_eta) {
      independence <- NULL
      parameter_refresh <- FALSE
      if (resolved_kernel == "fsaem" && !is.null(fsaem_proposal)) {
        current_anchor <- c(
          parameters$theta, parameters$sigma, parameters$omega
        )
        parameter_refresh <- max(
          abs(current_anchor - fsaem_proposal$anchor) /
            (1 + abs(fsaem_proposal$anchor))
        ) > fsaem_parameter_refresh
      }
      if (resolved_kernel == "fsaem" &&
          (is.null(fsaem_proposal) || fsaem_force_refresh ||
           parameter_refresh ||
           (iteration - 1L) %% fsaem_refresh == 0L)) {
        if (parameter_refresh) {
          fsaem_parameter_refreshes <- fsaem_parameter_refreshes + 1L
        }
        refreshed <- tryCatch(
          .nm_fsaem_proposal(
            context, parameters,
            if (is.null(fsaem_proposal)) eta else fsaem_proposal$modes,
            fsaem_eta_maxit, tolerance, persistent = stochastic_context
          ),
          error = identity
        )
        if (inherits(refreshed, "error")) {
          fsaem_refresh_failures <- fsaem_refresh_failures + 1L
          fsaem_last_error <- conditionMessage(refreshed)
        } else {
          fsaem_proposal <- refreshed
          fsaem_refreshes <- fsaem_refreshes + 1L
          fsaem_mode_iterations <- fsaem_mode_iterations +
            refreshed$mode_iterations
          fsaem_mode_evaluations <- fsaem_mode_evaluations +
            refreshed$mode_evaluations
          fsaem_force_refresh <- FALSE
        }
      }
      if (resolved_kernel == "fsaem") {
        independence <- fsaem_proposal
        if (!is.null(independence)) {
          independence$df <- if (resolved_fsaem_distribution == "student_t") {
            fsaem_df
          } else Inf
        }
        if (is.null(independence)) {
          fsaem_fallback_iterations <- fsaem_fallback_iterations + 1L
        } else if (fsaem_rescue_probability > 0 &&
                   stats::runif(1) < fsaem_rescue_probability) {
          # A random-walk rescue kernel is individually invariant for the
          # conditional target. Randomly mixing it with the Laplace
          # independence kernel therefore preserves the exact target while
          # improving tail and secondary-mode exploration.
          independence <- NULL
          fsaem_rescue_iterations <- fsaem_rescue_iterations + 1L
        }
      }
      sampled <- phases$time("eta_sampling", {
        .nm_saem_metropolis(
          context, parameters, eta, mcmc_steps, step_scale,
          proposal_cache = proposal_cache,
          current_values = current_subject_values,
          persistent = stochastic_context,
          independence = independence
        )
      })
      eta <- sampled$eta
      current_subject_values <- NULL
      accepted <- accepted + sampled$accepted
      attempted <- attempted + sampled$attempted
      eta_current_evaluations <- eta_current_evaluations +
        as.integer(sampled$current_evaluations %||% 0L)
      eta_current_cache_hits <- eta_current_cache_hits +
        as.integer(sampled$current_cache_hits %||% 0L)
      eta_candidate_evaluations <- eta_candidate_evaluations +
        as.integer(sampled$candidate_evaluations %||% 0L)
      acceptance_trace[[iteration]] <- sampled$accepted / max(sampled$attempted, 1L)
      if (resolved_kernel == "fsaem" && !is.null(independence) &&
          acceptance_trace[[iteration]] < fsaem_low_acceptance) {
        fsaem_force_refresh <- TRUE
        fsaem_acceptance_refreshes <- fsaem_acceptance_refreshes + 1L
      }
      if (isTRUE(adapt_proposal) && iteration <= burn &&
          is.null(independence)) {
        gain <- min(0.1, 1 / sqrt(iteration))
        step_scale <- step_scale * exp(
          gain * (acceptance_trace[[iteration]] - target_acceptance)
        )
      }
    }
    step_scale_trace[[iteration]] <- step_scale
    gamma <- if (iteration <= burn) 1 else (iteration - burn)^(-sa_power)
    phases$time("stochastic_approximation", q_state$update(eta, gamma))
    mstep_interval_current <- if (iteration <= burn) {
      saem_mstep_interval_burn
    } else saem_mstep_interval
    mstep_due <- !.nm_liber_optimized(context) || iteration == 1L ||
      iteration == n_iter || iteration %% mstep_interval_current == 0L
    mstep_performed_trace[[iteration]] <- mstep_due
    if (!mstep_due) {
      objective_state <- .nm_saem_conditional_components(
        context, parameters, eta, persistent = stochastic_context
      )
      objective_trace[[iteration]] <- objective_state$value
      if (length(map$start)) {
        parameter_trace[iteration, ] <- map$encode(parameters)
      }
      completed_iterations <- iteration
      current_subject_values <- objective_state$subject
      update_parameter_average(iteration, parameters)
      next
    }
    mstep_model <- context$model
    mstep_model$THETAS$Value <- parameters$theta
    mstep_model$SIGMAS$Value <- parameters$sigma
    mstep_model$OMEGAS$Value <- parameters$omega
    if (length(map$omega_free)) mstep_model$OMEGAS$FIX[] <- TRUE
    if (simple_sigma && length(map$sigma_free)) mstep_model$SIGMAS$FIX[] <- TRUE
    eta_mstep <- q_state$mean_eta()
    mu_iteration_active <- FALSE
    if (isTRUE(mu$saem_eligible) && isTRUE(mu$active)) {
      mu_update <- .nm_mu_gls_update(mu, context, parameters, eta_mstep)
      if (isTRUE(mu_update$valid)) {
        mstep_model$THETAS$Value <- mu_update$parameters$theta
        mstep_model$THETAS$FIX[mu$theta] <- TRUE
        eta_mstep <- mu_update$eta
        mu_updates <- mu_updates + 1L
        mu_iteration_active <- TRUE
      } else {
        mu_fallbacks <- mu_fallbacks + 1L
        mu$runtime_reason <- mu_update$reason %||% "MU GLS update unavailable"
      }
    }
    paired_conditional <- NULL
    use_native_mstep <- native_mstep_enabled && !mu_iteration_active &&
      !is.null(q_state$native())
    native_result <- NULL
    if (use_native_mstep && length(native_mstep_map$start)) {
      native_mstep_attempts <- native_mstep_attempts + 1L
      native_result <- phases$time("mstep", tryCatch(
          .nm_saem_native_weighted_mstep(
            context, parameters, q_state, native_mstep_map,
            min(as.integer(mstep_maxit), as.integer(maxit)), tolerance,
            if (trace > 1L) trace else 0L, native_mstep_state
          ),
          error = identity
        ))
      if (inherits(native_result, "error") ||
          !is.finite(native_result$value %||% NA_real_) ||
          any(!is.finite(native_result$theta %||% NA_real_)) ||
          any(!is.finite(native_result$sigma %||% NA_real_))) {
        native_mstep_fallbacks <- native_mstep_fallbacks + 1L
        native_mstep_fallback_reason <- if (inherits(native_result, "error")) {
          conditionMessage(native_result)
        } else {
          "native SAEM M-step returned non-finite values"
        }
        native_result <- NULL
        native_mstep_enabled <- FALSE
      } else {
        native_mstep_successes <- native_mstep_successes + 1L
        native_mstep_state <- native_result$optimizer_state
        native_result$optimizer_state <- NULL
      }
    }
    iteration_map <- NULL
    if (!is.null(native_result)) {
      maximized <- native_result
      candidate <- list(
        theta = as.numeric(native_result$theta),
        sigma = as.numeric(native_result$sigma),
        omega = as.numeric(native_result$omega)
      )
    } else {
      iteration_map <- .nm_outer_map(mstep_model)
    }
    if (is.null(native_result) && !length(iteration_map$start)) {
      maximized <- list(
        par = numeric(), value = NA_real_, convergence = 0L,
        message = "All SAEM M-step parameters used closed-form updates",
        counts = c(`function` = 0L, gradient = 0L),
        iterations = 0L, objective_evaluations = 0L,
        gradient_evaluations = 0L, elapsed_seconds = 0,
        backend = "saem-closed-form"
      )
      if (mu_iteration_active) {
        mu_closed_form_only_iterations <- mu_closed_form_only_iterations + 1L
      }
      candidate <- iteration_map$decode(maximized$par)
    } else if (is.null(native_result)) {
      paired_conditional <- if (!is.null(q_state$native())) {
        .nm_saem_q_expectation(context, iteration_map, q_state)
      } else if (q_state$count() == 1L) {
        .nm_saem_paired_conditional(context, iteration_map, eta_mstep)
      } else {
        .nm_saem_q_expectation(context, iteration_map, q_state)
      }
      maximized <- phases$time("mstep", {
        .nm_outer_optim(
          iteration_map, paired_conditional$objective,
          min(as.integer(mstep_maxit), as.integer(maxit)),
          tolerance, if (trace > 1L) trace else 0L,
          gradient = paired_conditional$gradient,
          optimizer_backend = optimizer_backend
        )
      })
      paired_telemetry <- paired_conditional$telemetry()
      paired_objective_evaluations <- paired_objective_evaluations +
        as.integer(paired_telemetry$evaluations)
      paired_objective_cache_hits <- paired_objective_cache_hits +
        as.integer(paired_telemetry$cache_hits)
      paired_objective_iterations <- paired_objective_iterations +
        as.integer(isTRUE(paired_telemetry$paired %||% FALSE))
      persistent_objective_iterations <- persistent_objective_iterations +
        as.integer(isTRUE(paired_telemetry$persistent %||% FALSE))
      if (isTRUE(paired_telemetry$persistent_requested %||% FALSE) &&
          !isTRUE(paired_telemetry$persistent)) {
        persistent_objective_fallbacks <- persistent_objective_fallbacks + 1L
        persistent_objective_fallback_reason <-
          paired_telemetry$persistent_error %||%
          persistent_objective_fallback_reason
      }
      candidate <- iteration_map$decode(maximized$par)
    }
    mstep_objective_evaluations <- mstep_objective_evaluations +
      as.integer(maximized$objective_evaluations %||% 0L)
    mstep_gradient_evaluations <- mstep_gradient_evaluations +
      as.integer(maximized$gradient_evaluations %||% 0L)
    mstep_iterations <- mstep_iterations + as.integer(maximized$iterations %||% 0L)
    mstep_elapsed <- mstep_elapsed + as.numeric(maximized$elapsed_seconds %||% 0)
    mstep_backend <- maximized$backend %||% mstep_backend
    # Q_k already contains the Robbins--Monro stochastic approximation. The
    # M-step must maximize that accumulated auxiliary function; applying gamma
    # a second time to the resulting parameter estimate is not canonical SAEM.
    parameters$theta[map$theta_free] <- candidate$theta[map$theta_free]
    if (mu_iteration_active) {
      eta <- .nm_mu_recenter_eta(
        mu, previous_parameters, parameters, eta
      )
      q_state$recenter(mu, previous_parameters, parameters)
    }
    sigma_parameters <- candidate
    sigma_parameters$theta <- parameters$theta
    sigma_sufficient <- if (simple_sigma) {
      phases$time("sigma_sufficient", {
        # The native weighted M-step has already evaluated the complete Q
        # gradient at its accepted point. Reuse that exact Reverse(1) result
        # rather than replaying every retained ETA support solely to recover
        # the closed-form residual-variance update.
        gradient_sufficient <- if (!is.null(native_result)) {
          .nm_saem_sigma_from_q_gradient(
            context, sigma_parameters, native_result$native_gradient
          )
        } else NULL
        if (!is.null(q_state$native())) {
          if (is.null(gradient_sufficient)) {
            q_expectation <- paired_conditional
            if (is.null(q_expectation)) {
              gradient_map <- iteration_map %||% native_mstep_map
              q_expectation <- .nm_saem_q_expectation(
                context, gradient_map, q_state
              )
            }
            q_gradient <- tryCatch(
              q_expectation$native_gradient(sigma_parameters),
              error = function(error) NULL
            )
            gradient_sufficient <- .nm_saem_sigma_from_q_gradient(
              context, sigma_parameters, q_gradient
            )
          }
        }
        if (!is.null(gradient_sufficient)) {
          sigma_gradient_updates <- sigma_gradient_updates + 1L
          gradient_sufficient
        } else {
          sigma_expectation_fallbacks <- sigma_expectation_fallbacks + 1L
          .nm_saem_sigma_expectation(context, sigma_parameters, q_state)
        }
      })
    } else NULL
    if (!is.null(sigma_sufficient) && length(map$sigma_free)) {
      candidate$sigma[map$sigma_free] <- sigma_sufficient[map$sigma_free]
    }
    parameters$sigma[map$sigma_free] <- candidate$sigma[map$sigma_free]
    if (length(map$omega_free) && context$n_eta) {
      omega_sufficient <- phases$time("omega_sufficient", {
        .nm_saem_omega_expectation(context, q_state)
      })
      parameters$omega[map$omega_free] <- omega_sufficient[map$omega_free]
    }
    objective_state <- .nm_saem_conditional_components(
      context, parameters, eta, persistent = stochastic_context
    )
    objective_trace[[iteration]] <- objective_state$value
    if (length(map$start)) parameter_trace[iteration, ] <- map$encode(parameters)
    completed_iterations <- iteration
    current_subject_values <- objective_state$subject
    update_parameter_average(iteration, parameters)
    if (print_every > 0L && iteration %% print_every == 0L && length(map$start)) {
      point <- map$encode(parameters)
      objective_at <- function(value) .nm_saem_conditional(
        context, map$decode(value), eta, persistent = stochastic_context
      )
      gradient_at <- function(value) {
        .nm_saem_conditional_gradient(context, map, map$decode(value), eta)
      }
      .nm_log_gradient(
        iteration, objective_at, point, map, objective_trace[[iteration]],
        gradient_function = gradient_at
      )
    }
    stationarity <- .nm_saem_stationarity(
      objective_trace[seq_len(iteration)],
      parameter_trace[seq_len(iteration), , drop = FALSE], burn,
      stationarity_window, stationarity_tolerance
    )
    stationary_iterations <- if (isTRUE(stationarity$converged)) {
      stationary_iterations + 1L
    } else 0L
    if (isTRUE(auto_stop) && iteration >= auto_stop_min_iterations &&
        stationary_iterations >= auto_stop_consecutive) break
  }
  used <- seq_len(completed_iterations)
  objective_trace <- objective_trace[used]
  acceptance_trace <- acceptance_trace[used]
  step_scale_trace <- step_scale_trace[used]
  parameter_trace <- parameter_trace[used, , drop = FALSE]
  parameter_average_applied <- resolved_parameter_averaging == "polyak" &&
    parameter_average_count > 0L && length(parameter_average)
  if (parameter_average_applied) {
    parameters <- map$decode(parameter_average)
  }
  final_objective_state <- .nm_saem_conditional_components(
    context, parameters, eta, persistent = stochastic_context
  )
  modes <- lapply(seq_len(context$n_subjects), function(subject) {
    list(par = eta[subject, ], convergence = 0L, jitter = 0)
  })
  optimizer <- list(
    convergence = 0L,
    message = if (completed_iterations < n_iter) {
      "SAEM stationarity criterion reached"
    } else "SAEM iterations completed",
    counts = c(`function` = mstep_objective_evaluations,
               gradient = mstep_gradient_evaluations),
    iterations = completed_iterations,
    objective_evaluations = mstep_objective_evaluations,
    gradient_evaluations = mstep_gradient_evaluations,
    mstep_iterations = mstep_iterations, elapsed_seconds = mstep_elapsed,
    backend = paste0("saem+", mstep_backend),
    objective_backend = if (native_mstep_successes > 0L) {
      if (native_mstep_fallbacks > 0L) {
        "native-cpp-fixed-eta-population-objective-with-r-fallback"
      } else {
        "native-cpp-fixed-eta-population-objective"
      }
    } else {
      if (paired_objective_iterations > 0L) {
        "r-optimizer+native-paired-value-gradient"
      } else {
        "r-orchestrated-population-objective"
      }
    }
  )
  support_approximation <- .nm_liber_optimized(context) &&
    (saem_support_max > 0L || saem_support_prune > 0)
  accelerated_variant <- .nm_liber_optimized(context) &&
    (resolved_kernel == "fsaem" || saem_mstep_interval_burn > 1L ||
       saem_mstep_interval > 1L || resolved_parameter_averaging == "polyak")
  estimator_variant <- if (support_approximation) {
    "support-pruned approximate accelerated SAEM"
  } else if (accelerated_variant && resolved_kernel == "fsaem") {
    "accelerated f-SAEM"
  } else if (accelerated_variant) {
    "accelerated SAEM"
  } else {
    "canonical SAEM"
  }
  fit <- .nm_fit_result(
    context, "SAEM", parameters, final_objective_state$value, modes, optimizer,
    diagnostics = list(
      objective_trace = objective_trace, acceptance = accepted / max(attempted, 1L),
      acceptance_trace = acceptance_trace, step_scale_trace = step_scale_trace,
      parameter_trace = parameter_trace,
      estimator_identity = paste0(
        estimator_variant,
        " auxiliary-function stochastic approximation with ",
        if (resolved_kernel == "fsaem") "f-SAEM independence MH" else
          "random-walk MH"
      ),
      estimator_variant = estimator_variant,
      finite_iteration_schedule = list(
        mstep_every_iteration = saem_mstep_interval_burn == 1L &&
          saem_mstep_interval == 1L,
        parameter_averaging = resolved_parameter_averaging,
        support_approximation = support_approximation
      ),
      stochastic_approximation = list(
        state = "complete-data auxiliary function Q_k",
        retained_latent_support = q_state$count(),
        retained_weights = q_state$weights(),
        gain_power = sa_power,
        burn = burn,
        support_max = if (.nm_liber_optimized(context)) {
          saem_support_max
        } else 0L,
        support_prune_tolerance = if (.nm_liber_optimized(context)) {
          saem_support_prune
        } else 0,
        backend = q_state$telemetry()
      ),
      phase_timing = phases$snapshot(),
      stationarity = c(stationarity, list(
        auto_stop = isTRUE(auto_stop),
        stopped_early = completed_iterations < n_iter,
        consecutive_confirmations = stationary_iterations,
        required_confirmations = auto_stop_consecutive,
        minimum_iterations = auto_stop_min_iterations
      )),
      final_step_scale = step_scale, target_acceptance = target_acceptance,
      adaptive_proposal = isTRUE(adapt_proposal),
      eta_sampler = list(
        requested_kernel = saem_kernel,
        resolved_kernel = resolved_kernel,
        backend = if (!is.null(stochastic_context)) {
          "persistent cached conditional-subject C++ Metropolis"
        } else "cached batched conditional-subject C++ Metropolis",
        current_evaluations = eta_current_evaluations,
        current_cache_hits = eta_current_cache_hits,
        candidate_evaluations = eta_candidate_evaluations,
        proposal_root_cache_hits = as.integer(proposal_cache$hits),
        proposal_root_cache_misses = as.integer(proposal_cache$misses),
        proposal_root_factorizations = as.integer(
          proposal_cache$factorizations
        ),
        proposal_root_groups = length(unique(proposal_cache$groups)),
        fsaem = list(
          proposal = paste(
            "Laplace", resolved_fsaem_distribution,
            "independent Metropolis-Hastings"
          ),
          distribution = resolved_fsaem_distribution,
          degrees_of_freedom = if (
            resolved_fsaem_distribution == "student_t"
          ) fsaem_df else Inf,
          refresh_every = fsaem_refresh,
          refreshes = fsaem_refreshes,
          refresh_failures = fsaem_refresh_failures,
          fallback_iterations = fsaem_fallback_iterations,
          mode_iterations = fsaem_mode_iterations,
          mode_evaluations = fsaem_mode_evaluations,
          rescue_probability = fsaem_rescue_probability,
          rescue_iterations = fsaem_rescue_iterations,
          parameter_refresh_threshold = fsaem_parameter_refresh,
          parameter_triggered_refreshes = fsaem_parameter_refreshes,
          low_acceptance_threshold = fsaem_low_acceptance,
          acceptance_triggered_refreshes = fsaem_acceptance_refreshes,
          last_error = fsaem_last_error
        ),
        persistent_context = if (!is.null(stochastic_context)) {
          .liberation_stochastic_eta_context_telemetry(stochastic_context)
        } else NULL
      ),
      closed_form_sigma = simple_sigma,
      sigma_sufficient_statistics = list(
        gradient_recovery_updates = sigma_gradient_updates,
        simulation_fallbacks = sigma_expectation_fallbacks,
        backend = if (sigma_gradient_updates > 0L) {
          "exact-complete-data-gradient"
        } else if (simple_sigma) {
          "weighted-simulation"
        } else "not-applicable"
      ),
      closed_form_omega = length(map$omega_free) > 0L,
      native_sufficient_statistics = isTRUE(getOption(
        "LibeRation.saem_native_sufficient_statistics", TRUE
      )),
      paired_value_gradient = list(
        iterations = paired_objective_iterations,
        evaluations = paired_objective_evaluations,
        cache_hits = paired_objective_cache_hits,
        persistent_iterations = persistent_objective_iterations,
        persistent_fallbacks = persistent_objective_fallbacks,
        persistent_fallback_reason = persistent_objective_fallback_reason
      ),
      native_mstep = list(
        eligible = isTRUE(getOption("LibeRation.saem_native_mstep", TRUE)) &&
          .nm_liber_optimized(context) && is.null(context$parallel) &&
          optimizer_backend %in% c("auto", "native") && !isTRUE(mu$active),
        attempts = native_mstep_attempts,
        successes = native_mstep_successes,
        fallbacks = native_mstep_fallbacks,
        fallback_reason = native_mstep_fallback_reason,
        objective_backend = if (native_mstep_successes) {
          if (isTRUE(context$model$USE_ODE)) {
            "native-cpp-weighted-eta-ode-population-objective"
          } else {
            "native-cpp-weighted-eta-population-objective"
          }
        } else {
          if (paired_objective_iterations > 0L) {
            "r-optimizer+native-paired-value-gradient"
          } else {
            "r-orchestrated-population-objective"
          }
        }
      ),
      mu_specialization = c(
        .nm_mu_diagnostic(mu),
        list(
          closed_form_updates = mu_updates,
          closed_form_only_iterations = mu_closed_form_only_iterations,
          runtime_fallbacks = mu_fallbacks,
          runtime_reason = mu$runtime_reason %||% NULL
        )
      ),
      n_iter = completed_iterations, requested_n_iter = n_iter,
      mstep_schedule = list(
        burn_interval = saem_mstep_interval_burn,
        post_burn_interval = saem_mstep_interval,
        performed = mstep_performed_trace[used],
        count = sum(mstep_performed_trace[used])
      ),
      parameter_averaging = list(
        requested = saem_parameter_averaging,
        resolved = resolved_parameter_averaging,
        start_iteration = saem_average_start,
        samples = parameter_average_count,
        applied = parameter_average_applied
      ),
      burn = burn, seed = seed,
      population_gradient = "exact conditional CppAD gradient"
    )
  )
  fit
}

.nm_est_saem <- function(context, map, maxit, tolerance, trace,
                         n_replicates = 1L,
                         replicate_seed_stride = 100003L,
                         parallel_replicates = FALSE,
                         replicate_score_samples = 200L,
                         replicate_score_seed = 20260811L,
                         replicate_score_eta_maxit = 100L, ...) {
  n_replicates <- as.integer(n_replicates)
  replicate_seed_stride <- as.integer(replicate_seed_stride)
  replicate_score_samples <- as.integer(replicate_score_samples)
  replicate_score_seed <- as.integer(replicate_score_seed)
  replicate_score_eta_maxit <- as.integer(replicate_score_eta_maxit)
  if (is.na(n_replicates) || n_replicates < 1L ||
      is.na(replicate_seed_stride) || replicate_seed_stride < 1L) {
    .nm_stop("SAEM replicate count and seed stride must be positive integers.")
  }
  if (is.na(replicate_score_samples) || replicate_score_samples < 5L ||
      is.na(replicate_score_seed) ||
      is.na(replicate_score_eta_maxit) || replicate_score_eta_maxit < 1L) {
    .nm_stop(
      "SAEM replicate scoring requires at least five importance samples, ",
      "one integer seed, and a positive ETA-mode iteration limit."
    )
  }
  if (isTRUE(parallel_replicates) && n_replicates > 1L) {
    warning(
      "SAEM replicates are sequenced in this R session because compiled tape ",
      "contexts are not shared across processes. Submit independently seeded ",
      "jobs to a LibeR queue for replicate-level parallelism.", call. = FALSE
    )
  }
  controls <- list(...)
  base_seed <- as.integer(controls$seed %||% 20260713L)
  controls$seed <- NULL
  fits <- lapply(seq_len(n_replicates), function(replicate) {
    do.call(.nm_est_saem_single, c(list(
      context = context, map = map, maxit = maxit,
      tolerance = tolerance, trace = trace,
      seed = base_seed + (replicate - 1L) * replicate_seed_stride
    ), controls))
  })
  conditional_objectives <- vapply(fits, `[[`, numeric(1), "objective")
  selection_scores <- rep(Inf, n_replicates)
  selection_metric <- paste0(
    "common-random-number antithetic importance marginal objective (",
    replicate_score_samples, " samples per subject)"
  )
  score_errors <- rep(NA_character_, n_replicates)
  # All replicates are scored with the same base-normal draws. Each fit still
  # constructs its own correctly normalized conditional proposal, making the
  # resulting values comparable finite-sample marginal likelihood estimates
  # rather than last-ETA complete-data objectives. The single-replicate case
  # uses the same calculation so the public SAEM objective has clear likelihood
  # semantics too.
  score_normals <- .nm_imp_normals(
    context, replicate_score_samples, replicate_score_seed,
    sampling = "antithetic", proposal = "gaussian"
  )
  selection_scores <- vapply(seq_along(fits), function(index) {
    fit <- fits[[index]]
    parameters <- list(
      theta = fit$theta, sigma = fit$sigma, omega = fit$omega
    )
    score <- tryCatch(
      .nm_imp_evaluate(
        context, parameters, score_normals,
        replicate_score_eta_maxit, tolerance, gradient = FALSE,
        initial_eta = fit$eta
      )$value,
      error = identity
    )
    if (inherits(score, "error")) {
      score_errors[[index]] <<- conditionMessage(score)
      return(Inf)
    }
    as.numeric(score)
  }, numeric(1))
  best <- which.min(ifelse(is.finite(selection_scores), selection_scores, Inf))
  if (!length(best) || !is.finite(selection_scores[[best]])) {
    warning(
      "All independent SAEM replicate marginal scores failed; selecting the ",
      "replicate with the smallest reported conditional objective. Inspect ",
      "`diagnostics$replicates$score_errors`.", call. = FALSE
    )
    best <- which.min(ifelse(
      is.finite(conditional_objectives), conditional_objectives, Inf
    ))
    if (!length(best) || !is.finite(conditional_objectives[[best]])) best <- 1L
    selection_metric <- "conditional objective fallback after failed marginal scoring"
  }
  result <- fits[[best]]
  marginal_score_available <- is.finite(selection_scores[[best]]) &&
    !grepl("fallback", selection_metric, fixed = TRUE)
  if (marginal_score_available) {
    result$objective <- selection_scores[[best]]
    result$objective_type <-
      "negative_twice_importance_sampled_marginal_log_likelihood"
    result$objective_comparable <- TRUE
    result$diagnostics$objective_semantics <- list(
      type = result$objective_type,
      likelihood_comparable = TRUE,
      reported_point = "selected SAEM population estimate",
      Monte_Carlo_samples_per_subject = replicate_score_samples,
      Monte_Carlo_seed = replicate_score_seed
    )
  } else {
    result$objective_type <-
      "negative_twice_complete_data_objective_at_final_latent_state"
    result$objective_comparable <- FALSE
    result$diagnostics$objective_semantics <- list(
      type = result$objective_type,
      likelihood_comparable = FALSE,
      recommendation = "Repeat marginal scoring before likelihood comparison."
    )
  }
  estimates <- do.call(rbind, lapply(fits, function(value) {
    c(value$theta, value$sigma, value$omega)
  }))
  colnames(estimates) <- .nm_parameter_names(
    result$theta, result$sigma, result$omega
  )
  result$diagnostics$replicates <- list(
    count = n_replicates,
    selected = best,
    seeds = base_seed + (seq_len(n_replicates) - 1L) * replicate_seed_stride,
    objectives = conditional_objectives,
    conditional_objectives = conditional_objectives,
    selection_metric = selection_metric,
    selection_scores = selection_scores,
    score_samples = replicate_score_samples,
    score_seed = replicate_score_seed,
    score_errors = score_errors,
    estimates = estimates,
    between_replicate_sd = if (n_replicates > 1L) {
      apply(estimates, 2L, stats::sd)
    } else stats::setNames(rep(NA_real_, ncol(estimates)), colnames(estimates)),
    stationarity = lapply(fits, function(value) {
      value$diagnostics$stationarity
    })
  )
  result
}

