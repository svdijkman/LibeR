# R-to-native population objective construction adapter. Resolve controls at
# the original call point, retain data/tapes, and report eligibility/fallback and
# initialization timing without selecting an optimizer or changing an estimator.

.nm_cpp_population_objective <- function(context, map, approximation,
                                          eta_maxit, tolerance,
                                          initial_eta = NULL) {
  started <- proc.time()[["elapsed"]]
  finish <- function(result) {
    result$initialization_seconds <- unname(
      proc.time()[["elapsed"]] - started
    )
    result
  }
  if (!isTRUE(getOption("LibeRation.cpp_population_objective", TRUE))) {
    return(finish(list(pointer = NULL, reason = "disabled by option")))
  }
  if (!is.null(context$parallel)) {
    return(finish(list(
      pointer = NULL, reason = "PSOCK workers require R coordination"
    )))
  }
  approximation <- match.arg(
    tolower(approximation), c("fo", "its", "foce", "focei", "laplace")
  )
  parameters <- map$decode(map$start)
  mu <- if (.nm_liber_optimized(context) && approximation != "fo" &&
            context$n_eta > 0L) {
    .nm_mu_specialization(context, map, enabled = TRUE)
  } else NULL
  primary <- curvature <- list()
  # Adaptive ODE tapes are owned and retaped by the C++ population object.
  # Analytical models retain the already-recorded subject tapes, including
  # structurally shared prediction tapes used to construct curvature tapes.
  if (!isTRUE(context$model$USE_ODE)) {
    if (approximation == "fo") {
      fo_pool <- new.env(parent = emptyenv())
      invisible(lapply(context$subjects, function(evaluator) {
        .nm_fo_pool_tape(
          fo_pool, evaluator, parameters$theta, parameters$sigma, parameters$omega
        )
      }))
      primary <- lapply(context$subjects, function(evaluator) evaluator$fo_tape$pointer)
    } else {
      interaction <- approximation != "foce"
      primary <- lapply(context$subjects, function(evaluator) {
        if (interaction) evaluator$objective_tape$pointer else
          evaluator$noninteraction_tape$pointer
      })
      if (approximation %in% c("foce", "focei", "laplace")) {
        curvature_anchors <- if (approximation == "laplace" && context$n_eta) {
          initial_modes <- .nm_subject_modes(
            context, parameters, starts = initial_eta,
            maxit = eta_maxit, tolerance = tolerance,
            interaction = TRUE, exact_hessian = TRUE
          )
          if (any(vapply(initial_modes, `[[`, integer(1), "convergence") != 0L)) {
            .nm_stop("Initial conditional modes did not converge for the compiled Laplace objective.")
          }
          lapply(initial_modes, `[[`, "par")
        } else {
          if (is.null(initial_eta)) {
            rep(list(rep(0, context$n_eta)), context$n_subjects)
          } else {
            lapply(seq_len(context$n_subjects), function(subject) initial_eta[subject, ])
          }
        }
        invisible(Map(function(evaluator, eta) {
          evaluator$ensure_curvature_tape(
            parameters$theta, eta, parameters$sigma,
            parameters$omega, approximation
          )
        }, context$subjects, curvature_anchors))
        curvature <- lapply(context$subjects, function(evaluator) {
          evaluator$curvature_tapes[[approximation]]$pointer
        })
      }
    }
  }
  priors <- .nm_cpp_prior_config(context$model)
  config <- list(
    approximation = approximation,
    theta = parameters$theta, sigma = parameters$sigma, omega = parameters$omega,
    theta_free = map$theta_free, sigma_free = map$sigma_free,
    omega_free = map$omega_free, omega_full = map$omega_full,
    omega_rows = context$model$OMEGAS$ROW,
    omega_cols = context$model$OMEGAS$COL,
    n_eta = context$n_eta, n_eta_base = context$model$n_eta,
    eta_maxit = as.integer(eta_maxit), tolerance = as.numeric(tolerance),
    use_ode = isTRUE(context$model$USE_ODE),
    guard_radius = as.numeric(getOption("LibeRation.tape_guard_radius", 0.5)),
    start = map$start,
    eta_start = initial_eta %||% matrix(0, context$n_subjects, context$n_eta),
    prior_index = priors$index, prior_family = priors$family,
    prior_mean = priors$mean, prior_sd = priors$sd,
    prior_shape = priors$shape, prior_rate = priors$rate,
    mu = if (isTRUE(mu$active) && length(mu$theta)) list(
      active = TRUE, theta = as.integer(mu$theta),
      links = unname(mu$links[as.character(mu$theta)]),
      design_columns = unname(mu$design_columns)
    ) else list(active = FALSE),
    fo_population_batch = isTRUE(getOption("LibeRation.fo_population_batch", TRUE)),
    fo_population_scalar = isTRUE(getOption(
      "LibeRation.fo_population_scalar", TRUE
    )),
    fo_low_rank = isTRUE(getOption("LibeRation.fo_low_rank", TRUE)),
    fo_low_rank_tolerance = as.numeric(getOption(
      "LibeRation.fo_low_rank_tolerance", 1e-9
    )),
    fo_low_rank_condition_tolerance = as.numeric(getOption(
      "LibeRation.fo_low_rank_condition_tolerance", 1e-12
    )),
    fo_population_max_operations = as.numeric(getOption(
      "LibeRation.fo_population_max_operations", 2e6
    )),
    subject_materializer = NULL,
    subject_store = if (is.null(context$subject_store)) NULL else
      context$subject_store$pointer
  )
  subject_inputs <- lapply(context$subjects, function(evaluator) {
    if (is.null(context$subject_store)) return(evaluator$data_frame())
    if (approximation == "fo") return(evaluator$fo_dynamic %||% numeric())
    if (approximation == "foce") evaluator$noninteraction_dynamic %||% numeric() else
      evaluator$objective_dynamic %||% numeric()
  })
  finish(tryCatch(
    list(
      pointer = .liberation_population_objective_create(
        context$engine$pointer,
        subject_inputs,
        primary, curvature, config
      ),
      reason = NULL
    ),
    error = function(error) list(
      pointer = NULL,
      reason = paste("compiled population initialization failed:", conditionMessage(error))
    )
  ))
}
