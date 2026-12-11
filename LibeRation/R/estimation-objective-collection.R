# Ordered subject-objective operations over existing evaluator/data leases.
# This service is shared by deterministic and stochastic callers; reduction order
# and interaction semantics are part of its numerical contract.

.nm_objective_collection <- function(evaluators, parameters, eta,
                                     interaction = TRUE) {
  eta <- as.matrix(eta)
  if (!length(evaluators)) return(numeric())
  if (nrow(eta) != length(evaluators)) {
    .nm_stop("ETA rows must match the number of subject evaluators.")
  }
  if (isTRUE(evaluators[[1L]]$engine$model$USE_ODE)) {
    invisible(Map(function(evaluator, subject) {
      evaluator$ensure_valid_tapes(
        parameters$theta, parameters$sigma, parameters$omega, eta[subject, ]
      )
    }, evaluators, seq_along(evaluators)))
  }
  points <- cbind(
    matrix(parameters$theta, nrow(eta), length(parameters$theta), byrow = TRUE),
    eta,
    matrix(parameters$sigma, nrow(eta), length(parameters$sigma), byrow = TRUE),
    matrix(parameters$omega, nrow(eta), length(parameters$omega), byrow = TRUE)
  )
  tapes <- lapply(evaluators, function(evaluator) {
    if (isTRUE(interaction)) evaluator$objective_tape$pointer else
      evaluator$noninteraction_tape$pointer
  })
  .liberation_objective_tape_collection_values(
    tapes, points, lapply(
      evaluators, .nm_subject_dynamic_input, interaction = interaction
    )
  )
}

.nm_objective_collection_gradient <- function(evaluators, parameters, eta,
                                              interaction = TRUE) {
  eta <- as.matrix(eta)
  if (!length(evaluators)) return(matrix(numeric(), 0L, 0L))
  if (nrow(eta) != length(evaluators)) {
    .nm_stop("ETA rows must match the number of subject evaluators.")
  }
  if (isTRUE(evaluators[[1L]]$engine$model$USE_ODE)) {
    invisible(Map(function(evaluator, subject) {
      evaluator$ensure_valid_tapes(
        parameters$theta, parameters$sigma, parameters$omega, eta[subject, ]
      )
    }, evaluators, seq_along(evaluators)))
  }
  points <- cbind(
    matrix(parameters$theta, nrow(eta), length(parameters$theta), byrow = TRUE),
    eta,
    matrix(parameters$sigma, nrow(eta), length(parameters$sigma), byrow = TRUE),
    matrix(parameters$omega, nrow(eta), length(parameters$omega), byrow = TRUE)
  )
  tapes <- lapply(evaluators, function(evaluator) {
    if (isTRUE(interaction)) evaluator$objective_tape$pointer else
      evaluator$noninteraction_tape$pointer
  })
  .liberation_objective_tape_collection_gradients(
    tapes, points, lapply(
      evaluators, .nm_subject_dynamic_input, interaction = interaction
    )
  )
}

.nm_objective_collection_value_gradient <- function(
    evaluators, parameters, eta, interaction = TRUE) {
  eta <- as.matrix(eta)
  if (!length(evaluators)) {
    return(list(value = numeric(), gradient = matrix(numeric(), 0L, 0L)))
  }
  if (nrow(eta) != length(evaluators)) {
    .nm_stop("ETA rows must match the number of subject evaluators.")
  }
  if (isTRUE(evaluators[[1L]]$engine$model$USE_ODE)) {
    invisible(Map(function(evaluator, subject) {
      evaluator$ensure_valid_tapes(
        parameters$theta, parameters$sigma, parameters$omega, eta[subject, ]
      )
    }, evaluators, seq_along(evaluators)))
  }
  points <- cbind(
    matrix(parameters$theta, nrow(eta), length(parameters$theta), byrow = TRUE),
    eta,
    matrix(parameters$sigma, nrow(eta), length(parameters$sigma), byrow = TRUE),
    matrix(parameters$omega, nrow(eta), length(parameters$omega), byrow = TRUE)
  )
  tapes <- lapply(evaluators, function(evaluator) {
    if (isTRUE(interaction)) evaluator$objective_tape$pointer else
      evaluator$noninteraction_tape$pointer
  })
  .liberation_objective_tape_collection_value_gradients(
    tapes, points, lapply(
      evaluators, .nm_subject_dynamic_input, interaction = interaction
    )
  )
}
