# Fit-result assembly contract shared by all estimators. Projects accepted
# numerical state and telemetry into the stable nm_fit schema; does not fit,
# change method semantics, select backends, or recalculate conditional modes.

.nm_fit_result <- function(context, method, parameters, objective, modes,
                           optimizer, diagnostics = list()) {
  eta <- if (context$n_eta) {
    do.call(rbind, lapply(modes, `[[`, "par"))
  } else matrix(numeric(), context$n_subjects, 0L)
  colnames(eta) <- if (context$n_eta) paste0("ETA", seq_len(context$n_eta)) else NULL
  iterations <- suppressWarnings(as.integer(optimizer$iterations %||% NA_integer_))
  if (!length(iterations) || is.na(iterations)) {
    iterations <- suppressWarnings(as.integer(optimizer$counts[["gradient"]] %||% NA_integer_))
  }
  if (!length(iterations) || is.na(iterations)) {
    iterations <- suppressWarnings(as.integer(optimizer$counts[["function"]] %||% NA_integer_))
  }
  objective_evaluations <- suppressWarnings(as.integer(
    optimizer$objective_evaluations %||% optimizer$counts[["function"]] %||% NA_integer_
  ))
  eta_iterations <- if (length(modes)) {
    sum(vapply(modes, function(mode) as.integer(mode$iterations %||% 0L), integer(1)))
  } else 0L
  eta_evaluations <- if (length(modes)) {
    sum(vapply(modes, function(mode) as.integer(mode$evaluations %||% 0L), integer(1)))
  } else 0L
  population_work <- optimizer$population_objective %||% list()
  if (eta_iterations == 0L && !is.null(population_work$mode_iterations)) {
    eta_iterations <- as.integer(population_work$mode_iterations)
  }
  if (eta_evaluations == 0L && !is.null(population_work$mode_evaluations)) {
    eta_evaluations <- as.integer(population_work$mode_evaluations)
  }
  tape <- lapply(context$subjects, function(evaluator) evaluator$tape_telemetry())
  diagnostics$optimizer <- list(
    backend = optimizer$backend %||% "unknown",
    coordinator = optimizer$coordinator %||% "r-callback",
    objective_backend = optimizer$objective_backend %||%
      "r-orchestrated-population-objective",
    elapsed_seconds = optimizer$elapsed_seconds %||% NA_real_,
    objective_initialization_seconds =
      optimizer$objective_initialization_seconds %||% 0,
    objective_evaluations = objective_evaluations,
    gradient_evaluations = optimizer$gradient_evaluations %||% NA_integer_,
    gradient_fallbacks = optimizer$gradient_fallbacks %||% 0L,
    gradient_fallback_evaluations =
      optimizer$gradient_fallback_evaluations %||% 0L,
    trace = optimizer$telemetry %||% NULL,
    population_objective = optimizer$population_objective %||% NULL
  )
  diagnostics$conditional_modes <- list(
    iterations = eta_iterations, evaluations = eta_evaluations,
    backends = table(vapply(modes, function(mode) mode$backend %||% "unknown", character(1)))
  )
  diagnostics$data_layout <- list(
    storage = context$subject_data_layout %||% "copied",
    subjects = context$n_subjects,
    persistent_subject_frames = sum(vapply(
      context$subjects, function(evaluator) !is.null(evaluator$data), logical(1)
    )),
    subject_frame_materializations = sum(vapply(
      context$subjects, function(evaluator) evaluator$data_materializations,
      integer(1)
    )),
    minimal_projections = sum(vapply(
      context$subjects, function(evaluator) evaluator$data_projections,
      integer(1)
    )),
    shared_rows = nrow(context$data)
  )
  diagnostics$tapes <- list(
    unique_structures = length(unique(vapply(tape, `[[`, character(1), "signature"))),
    subjects = length(tape),
    shared_prediction_tapes = max(
      0L, length(tape) - length(unique(vapply(tape, `[[`, character(1), "signature")))
    ),
    records = sum(vapply(tape, `[[`, integer(1), "records")) +
      as.integer(population_work$tape_records %||% 0L),
    retapes = sum(vapply(tape, `[[`, integer(1), "retapes")) +
      as.integer(population_work$tape_retapes %||% 0L),
    validity_checks = sum(vapply(tape, `[[`, integer(1), "validity_checks"))
  )
  objective_semantics <- diagnostics$objective_semantics %||% list(
    type = "negative_twice_estimator_objective",
    likelihood_comparable = !method %in% c("BAYES", "HMC", "NUTS")
  )
  objective_type <- as.character(
    objective_semantics$type %||% "negative_twice_estimator_objective"
  )[[1L]]
  objective_comparable <- isTRUE(
    objective_semantics$likelihood_comparable %||% FALSE
  )
  diagnostics$objective_semantics <- utils::modifyList(
    objective_semantics,
    list(type = objective_type, likelihood_comparable = objective_comparable)
  )
  structure(
    list(
      version = 1L, method = method, objective = as.numeric(objective),
      objective_type = objective_type,
      objective_comparable = objective_comparable,
      theta = parameters$theta, omega = parameters$omega,
      sigma = parameters$sigma, eta = eta,
      convergence = optimizer$convergence, message = optimizer$message,
      iterations = iterations,
      objective_evaluations = objective_evaluations,
      evaluations = optimizer$counts, model = context$model,
      data = context$data, diagnostics = diagnostics
    ),
    class = "nm_fit"
  )
}
