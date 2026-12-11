# Subject tape lifecycle and structural sharing contract. Own recording,
# dynamic refresh, path guards, retaping, anchors and cache telemetry together.
# Callers request evaluator operations; they do not reconstruct data frames.

.nm_prediction_dynamic_columns <- function(model, data) {
  inputs <- unique(c(
    model$pred_ir$input_names %||% character(),
    model$des_ir$input_names %||% character()
  ))
  structural <- c(
    "ID", "TIME", "AMT", "RATE", "II", "ADDL", "EVID", "CMT",
    "SS", "MIXNUM", "DVID", "DV", "MDV", "LLOQ", "BLQ", "CENS",
    ".ID_INDEX", ".OCC_INDEX", "F", "T"
  )
  parameter <- grepl("^(THETA|ETA|SIGMA|ERR|A)_", inputs)
  data_names <- if (inherits(data, "nm_subject_view")) {
    data$metadata$columns
  } else names(data)
  intersect(inputs[!parameter & !inputs %in% structural], data_names)
}

.nm_structure_key <- function(value) {
  digest::digest(value, algo = "sha256", serialize = TRUE)
}

.nm_prediction_structure <- function(model, data) {
  dynamic <- .nm_prediction_dynamic_columns(model, data)
  ignored <- c(
    "DV", "MDV", "LLOQ", "BLQ", "CENS", ".source_row", ".generated",
    ".sort_priority", ".ID_INDEX", dynamic
  )
  source <- paste(model$PRED %||% "", model$DES %||% "")
  if (!grepl("\\bID\\b", source, perl = TRUE)) ignored <- c(ignored, "ID")
  if (inherits(data, "nm_subject_view")) {
    key <- .liberation_subject_view_signature(
      data, unique(ignored), include_fo_layout = FALSE
    )
    return(list(
      key = key,
      value = list(
        signature = key, dynamic_columns = dynamic,
        rows = as.integer(data$rows), storage = "native-row-view"
      )
    ))
  }
  columns <- setdiff(names(data), ignored)
  structural <- list(
    dynamic_columns = dynamic,
    structural_data = as.data.frame(data[columns], stringsAsFactors = FALSE),
    rows = nrow(data)
  )
  key <- .nm_structure_key(structural)
  list(
    key = key,
    value = list(signature = key, dynamic_columns = dynamic, rows = nrow(data))
  )
}

.nm_prediction_pool_tape <- function(pool, engine, data, theta, sigma, n_eta) {
  structure <- .nm_prediction_structure(engine$model, data)
  bucket <- pool[[structure$key]] %||% list()
  if (length(bucket)) {
    for (entry in bucket) {
      if (identical(entry$structure, structure$value)) return(entry$tape)
    }
  }
  tape <- engine$prediction_tape(
    data, theta = theta, eta = matrix(0, 1L, n_eta), sigma = sigma
  )
  pool[[structure$key]] <- c(
    bucket, list(list(structure = structure$value, tape = tape))
  )
  tape
}

.nm_fo_structure <- function(model, data) {
  prediction <- .nm_prediction_structure(model, data)
  if (inherits(data, "nm_subject_view")) {
    dynamic <- .nm_prediction_dynamic_columns(model, data)
    ignored <- c(
      "DV", "MDV", "LLOQ", "BLQ", "CENS", ".source_row", ".generated",
      ".sort_priority", ".ID_INDEX", dynamic
    )
    source <- paste(model$PRED %||% "", model$DES %||% "")
    if (!grepl("\\bID\\b", source, perl = TRUE)) ignored <- c(ignored, "ID")
    key <- .liberation_subject_view_signature(
      data, unique(ignored), include_fo_layout = TRUE
    )
    return(list(
      key = key,
      value = list(
        signature = key, prediction_signature = prediction$key,
        rows = as.integer(data$rows), storage = "native-row-view"
      )
    ))
  }
  observed <- data$EVID == 0L & data$MDV == 0L & is.finite(data$DV)
  value <- list(
    prediction_signature = prediction$key,
    observed = as.logical(observed),
    dvid = if ("DVID" %in% names(data)) as.integer(data$DVID) else rep.int(1L, nrow(data))
  )
  list(key = .nm_structure_key(value), value = value)
}

.nm_fo_pool_tape <- function(pool, evaluator, theta, sigma, omega) {
  data <- evaluator$data_input()
  structure <- .nm_fo_structure(evaluator$engine$model, data)
  bucket <- pool[[structure$key]] %||% list()
  if (length(bucket)) {
    for (entry in bucket) {
      if (identical(entry$structure, structure$value)) {
        evaluator$fo_tape <- entry$tape
        evaluator$fo_dynamic <- .liberation_fo_tape_new_dynamic(
          entry$tape$pointer, data
        )
        return(invisible(entry$tape))
      }
    }
  }
  evaluator$ensure_fo_tape(theta, sigma, omega)
  pool[[structure$key]] <- c(
    bucket, list(list(structure = structure$value, tape = evaluator$fo_tape))
  )
  invisible(evaluator$fo_tape)
}

.nm_shared_fo_objective_eligible <- function(model) {
  likelihood <- model$LIK_CONFIG %||% list()
  !isTRUE(model$USE_ODE) &&
    !identical(likelihood$error, "likelihood") &&
    identical(likelihood$sigma_corr %||% "independent", "independent") &&
    identical(likelihood$blq_method %||% "none", "none") &&
    identical(as.integer(likelihood$iov %||% 0L), 0L) &&
    !length(likelihood$residual_groups %||% list()) &&
    !length(model$MIXTURE %||% list()) &&
    is.null(model$RE_CONFIG)
}

.nm_objective_pool_tape <- function(pool, engine, data, theta, sigma, omega,
                                    n_eta, prediction_tape) {
  structure <- .nm_fo_structure(engine$model, data)
  bucket <- pool[[structure$key]] %||% list()
  if (length(bucket)) {
    for (entry in bucket) {
      if (identical(entry$structure, structure$value)) {
        return(list(tape = entry$tape, recorded = FALSE))
      }
    }
  }
  tape <- list(pointer = .liberation_shared_fo_objective_tape_create(
    engine$pointer, prediction_tape$pointer, data, as.numeric(theta),
    matrix(0, 1L, n_eta), as.numeric(sigma), as.numeric(omega)
  ))
  pool[[structure$key]] <- c(
    bucket, list(list(structure = structure$value, tape = tape))
  )
  list(tape = tape, recorded = TRUE)
}

.NMSubjectEvaluator <- R6::R6Class(
  ".NMSubjectEvaluator",
  public = list(
    engine = NULL,
    data = NULL,
    data_store = NULL,
    data_subject = NA_integer_,
    objective_tape = NULL,
    noninteraction_tape = NULL,
    prediction_tape = NULL,
    fo_tape = NULL,
    curvature_tapes = NULL,
    prediction_dynamic = NULL,
    objective_dynamic = NULL,
    noninteraction_dynamic = NULL,
    fo_dynamic = NULL,
    tape_anchor = NULL,
    tape_signature = NULL,
    tape_records = 0L,
    tape_retapes = 0L,
    tape_checks = 0L,
    data_materializations = 0L,
    data_projections = 0L,
    tape_profile = "full",
    n_theta = 0L,
    n_eta = 0L,
    n_sigma = 0L,

    initialize = function(engine, data, theta, sigma, omega, n_eta = NULL,
                          prediction_tape = NULL,
                          objective_tape = NULL,
                          objective_tape_recorded = TRUE,
                          data_store = NULL, data_subject = NA_integer_,
                          tape_profile = c("full", "fo")) {
      self$tape_profile <- match.arg(tape_profile)
      self$engine <- engine
      normalized_data <- if (inherits(data, "nm_subject_view")) data else
        .nm_engine_data(engine$model, data)
      self$data_store <- data_store
      self$data_subject <- as.integer(data_subject)
      self$data <- if (is.null(data_store)) normalized_data else NULL
      self$n_theta <- length(theta)
      self$n_eta <- as.integer(n_eta %||% .nm_eta_columns(engine$model, normalized_data))
      self$n_sigma <- length(sigma)
      self$tape_signature <- .nm_prediction_structure(engine$model, normalized_data)$key
      self$record_tapes(
        theta, sigma, omega, rep(0, self$n_eta),
        prediction_tape = prediction_tape, objective_tape = objective_tape,
        objective_tape_recorded = objective_tape_recorded,
        recording_data = normalized_data
      )
    },

    data_frame = function() {
      if (!is.null(self$data)) return(self$data)
      self$data_materializations <- self$data_materializations + 1L
      .nm_subject_store_data(self$data_store, self$data_subject)
    },

    data_input = function() {
      if (!is.null(self$data)) return(self$data)
      .nm_subject_store_view(self$data_store, self$data_subject)
    },

    project = function(columns, observed_only = FALSE, first_only = FALSE) {
      columns <- unique(as.character(columns))
      self$data_projections <- self$data_projections + 1L
      if (!is.null(self$data)) {
        rows <- seq_len(nrow(self$data))
        if (isTRUE(observed_only)) {
          rows <- rows[
            self$data$EVID[rows] == 0L & self$data$MDV[rows] == 0L &
              is.finite(self$data$DV[rows])
          ]
        }
        if (isTRUE(first_only) && length(rows)) rows <- rows[[1L]]
        result <- lapply(columns, function(column) {
          if (column %in% names(self$data)) self$data[[column]][rows] else NULL
        })
        names(result) <- columns
        attr(result, "rows") <- as.integer(rows - 1L)
        return(result)
      }
      .nm_subject_view_project(
        self$data_input(), columns, observed_only = observed_only,
        first_only = first_only
      )
    },

    observation_data = function(columns = character()) {
      self$project(
        unique(c("DV", "DVID", "TIME", ".ID_INDEX", columns)),
        observed_only = TRUE
      )
    },

    observation_count = function() {
      .liberation_subject_observation_count(self$data_input())
    },

    record_tapes = function(theta, sigma, omega, eta = rep(0, self$n_eta),
                            retape = FALSE, prediction_tape = NULL,
                            objective_tape = NULL,
                            objective_tape_recorded = TRUE,
                            recording_data = NULL) {
      data <- recording_data %||% self$data_input()
      self$curvature_tapes <- list()
      self$fo_tape <- NULL
      self$fo_dynamic <- NULL
      eta <- matrix(as.numeric(eta), 1L, self$n_eta)
      self$prediction_tape <- prediction_tape %||% self$engine$prediction_tape(
        data, theta = theta, eta = eta, sigma = sigma
      )
      self$prediction_dynamic <- .liberation_prediction_tape_new_dynamic(
        self$prediction_tape$pointer, data
      )
      self$objective_tape <- objective_tape %||% self$engine$objective_tape(
        data, theta = theta, eta = eta, sigma = sigma, omega = omega
      )
      self$objective_dynamic <- .liberation_objective_tape_new_dynamic(
        self$objective_tape$pointer, data
      )
      self$noninteraction_tape <- if (identical(self$tape_profile, "fo")) NULL else
        self$engine$objective_tape(
          data, theta = theta, eta = eta, sigma = sigma, omega = omega,
          interaction = FALSE
        )
      self$noninteraction_dynamic <- if (is.null(self$noninteraction_tape)) NULL else
        .liberation_objective_tape_new_dynamic(
          self$noninteraction_tape$pointer, data
        )
      self$tape_anchor <- c(theta, as.numeric(eta), sigma, omega)
      self$tape_records <- self$tape_records +
        as.integer(is.null(objective_tape) || isTRUE(objective_tape_recorded))
      if (isTRUE(retape)) self$tape_retapes <- self$tape_retapes + 1L
      invisible(self)
    },

    ensure_valid_tapes = function(theta, sigma, omega,
                                  eta = rep(0, self$n_eta)) {
      self$tape_checks <- self$tape_checks + 1L
      # CppAD conditional expressions remain valid without retaping. Adaptive
      # ODE solvers, however, record one accepted-step trajectory, so a
      # materially different population/ETA point is deliberately retaped.
      if (!isTRUE(self$engine$model$USE_ODE)) return(FALSE)
      point <- c(theta, as.numeric(eta), sigma, omega)
      anchor <- self$tape_anchor
      radius <- getOption("LibeRation.tape_guard_radius", 0.5)
      distance <- max(abs(point - anchor) / pmax(abs(anchor), 1), na.rm = TRUE)
      if (is.finite(distance) && distance > radius) {
        self$record_tapes(theta, sigma, omega, eta, retape = TRUE)
        return(TRUE)
      }
      FALSE
    },

    tape_telemetry = function() list(
      signature = self$tape_signature, records = self$tape_records,
      retapes = self$tape_retapes, validity_checks = self$tape_checks
    ),

    objective_point = function(theta, eta, sigma, omega) {
      c(theta, eta, sigma, omega)
    },

    activate_objective_tape = function(tape = self$objective_tape,
                                       dynamic = self$objective_dynamic) {
      if (!is.null(tape)) {
        if (is.null(dynamic)) {
          dynamic <- .liberation_objective_tape_new_dynamic(
            tape$pointer, self$data_input()
          )
        } else {
          .liberation_objective_tape_set_dynamic(tape$pointer, dynamic)
        }
      }
      invisible(tape)
    },

    prediction_point = function(theta, eta, sigma) c(theta, eta, sigma),

    fo_point = function(theta, sigma, omega) c(theta, sigma, omega),

    ensure_fo_tape = function(theta, sigma, omega) {
      if (isTRUE(self$engine$model$USE_ODE)) {
        self$ensure_valid_tapes(theta, sigma, omega)
      }
      if (is.null(self$fo_tape)) {
        data <- self$data_input()
        .liberation_prediction_tape_set_dynamic(
          self$prediction_tape$pointer, self$prediction_dynamic
        )
        self$fo_tape <- list(
          pointer = .liberation_fo_tape_create(
            self$engine$pointer, self$prediction_tape$pointer, data,
            as.numeric(theta), as.numeric(sigma), as.numeric(omega),
            isTRUE(getOption("LibeRation.fo_low_rank", TRUE)),
            as.numeric(getOption("LibeRation.fo_low_rank_tolerance", 1e-9)),
            as.numeric(getOption(
              "LibeRation.fo_low_rank_condition_tolerance", 1e-12
            ))
          )
        )
        self$fo_dynamic <- .liberation_fo_tape_new_dynamic(
          self$fo_tape$pointer, data
        )
      }
      .liberation_objective_tape_set_dynamic(
        self$fo_tape$pointer, self$fo_dynamic
      )
      invisible(self$fo_tape)
    },

    fo_objective = function(theta, sigma, omega,
                            gradient = FALSE, hessian = FALSE) {
      private$with_retape(
        function() {
          self$ensure_fo_tape(theta, sigma, omega)
          .liberation_objective_tape_eval(
            self$fo_tape$pointer, self$fo_point(theta, sigma, omega),
            gradient, hessian
          )
        }, theta, sigma, omega, rep(0, self$n_eta)
      )
    },

    ensure_curvature_tape = function(theta, eta, sigma, omega, approximation) {
      if (isTRUE(self$engine$model$USE_ODE)) {
        self$ensure_valid_tapes(theta, sigma, omega, eta)
      }
      approximation <- match.arg(approximation, c("foce", "focei", "laplace"))
      if (is.null(self$curvature_tapes[[approximation]])) {
        # Validate the primary tape at the curvature anchor first. A changed
        # pivot or adaptive trajectory is retaped by objective() before the
        # nested base2ad curvature tape is recorded.
        self$objective(
          theta, eta, sigma, omega, gradient = FALSE,
          interaction = TRUE
        )
        data <- self$data_input()
        .liberation_prediction_tape_set_dynamic(
          self$prediction_tape$pointer, self$prediction_dynamic
        )
        self$curvature_tapes[[approximation]] <- list(
          pointer = .liberation_curvature_tape_create(
            self$engine$pointer, self$prediction_tape$pointer,
            self$objective_tape$pointer, data, as.numeric(theta),
            as.numeric(eta), as.numeric(sigma), as.numeric(omega),
            approximation
          ),
          anchor = as.numeric(eta)
        )
        self$curvature_tapes[[approximation]]$dynamic <-
          .liberation_objective_tape_new_dynamic(
            self$curvature_tapes[[approximation]]$pointer, data
          )
      }
      invisible(self$curvature_tapes[[approximation]])
    },

    curvature = function(theta, eta, sigma, omega, approximation,
                         gradient = TRUE) {
      private$with_retape(
        function() {
          self$ensure_curvature_tape(theta, eta, sigma, omega, approximation)
          self$activate_objective_tape(
            self$curvature_tapes[[approximation]],
            self$curvature_tapes[[approximation]]$dynamic
          )
          .liberation_objective_tape_eval(
            self$curvature_tapes[[approximation]]$pointer,
            self$objective_point(theta, eta, sigma, omega),
            isTRUE(gradient), FALSE
          )
        }, theta, sigma, omega, eta
      )
    },

    objective = function(theta, eta, sigma, omega,
                         gradient = FALSE, hessian = FALSE,
                         interaction = TRUE) {
      if (isTRUE(self$engine$model$USE_ODE)) {
        self$ensure_valid_tapes(theta, sigma, omega, eta)
      }
      private$with_retape(
        function() {
          self$activate_objective_tape(
            if (isTRUE(interaction)) self$objective_tape else self$noninteraction_tape,
            if (isTRUE(interaction)) self$objective_dynamic else
              self$noninteraction_dynamic
          )
          .liberation_objective_tape_eval(
            if (isTRUE(interaction)) self$objective_tape$pointer else self$noninteraction_tape$pointer,
            self$objective_point(theta, eta, sigma, omega),
            gradient, hessian
          )
        }, theta, sigma, omega, eta
      )
    },

    objective_eta_values = function(theta, eta, sigma, omega,
                                    interaction = TRUE) {
      eta <- as.matrix(eta)
      if (ncol(eta) != self$n_eta) {
        .nm_stop("ETA samples have the wrong number of columns.")
      }
      if (isTRUE(self$engine$model$USE_ODE)) {
        # Adaptive ODE trajectories may differ between proposal points.  A
        # single batched tape cannot safely represent all such paths, so let
        # the scalar evaluator validate/retape at every ETA point.
        return(vapply(seq_len(nrow(eta)), function(row) {
          self$objective(
            theta, eta[row, ], sigma, omega, gradient = FALSE,
            interaction = interaction
          )$value
        }, numeric(1)))
      }
      private$with_retape(
        function() {
          tape <- if (isTRUE(interaction)) self$objective_tape else self$noninteraction_tape
          self$activate_objective_tape(
            tape, if (isTRUE(interaction)) self$objective_dynamic else
              self$noninteraction_dynamic
          )
          .liberation_objective_tape_eta_values(
            tape$pointer,
            self$objective_point(theta, rep(0, self$n_eta), sigma, omega),
            self$n_theta + seq_len(self$n_eta), eta
          )
        }, theta, sigma, omega, eta[1L, ]
      )
    },

    objective_eta_batch = function(theta, eta, sigma, omega,
                                   interaction = TRUE) {
      eta <- as.matrix(eta)
      if (ncol(eta) != self$n_eta) {
        .nm_stop("ETA samples have the wrong number of columns.")
      }
      if (isTRUE(self$engine$model$USE_ODE)) {
        evaluated <- lapply(seq_len(nrow(eta)), function(row) {
          self$objective(
            theta, eta[row, ], sigma, omega, gradient = TRUE,
            interaction = interaction
          )
        })
        return(list(
          value = vapply(evaluated, `[[`, numeric(1), "value"),
          gradient = do.call(rbind, lapply(evaluated, `[[`, "gradient"))
        ))
      }
      points <- cbind(
        matrix(theta, nrow(eta), length(theta), byrow = TRUE), eta,
        matrix(sigma, nrow(eta), length(sigma), byrow = TRUE),
        matrix(omega, nrow(eta), length(omega), byrow = TRUE)
      )
      private$with_retape(
        function() {
          tape <- if (isTRUE(interaction)) self$objective_tape else self$noninteraction_tape
          self$activate_objective_tape(
            tape, if (isTRUE(interaction)) self$objective_dynamic else
              self$noninteraction_dynamic
          )
          .liberation_objective_tape_point_gradients(tape$pointer, points)
        }, theta, sigma, omega, eta[1L, ]
      )
    },

    objective_hessian_subset = function(theta, eta, sigma, omega,
                                        rows, columns,
                                        interaction = TRUE) {
      if (isTRUE(self$engine$model$USE_ODE)) {
        self$ensure_valid_tapes(theta, sigma, omega, eta)
      }
      private$with_retape(
        function() {
          tape <- if (isTRUE(interaction)) self$objective_tape else self$noninteraction_tape
          self$activate_objective_tape(
            tape, if (isTRUE(interaction)) self$objective_dynamic else
              self$noninteraction_dynamic
          )
          .liberation_objective_tape_hessian_subset(
            tape$pointer, self$objective_point(theta, eta, sigma, omega),
            as.integer(rows), as.integer(columns)
          )
        }, theta, sigma, omega, eta
      )
    },

    prediction = function(theta, eta, sigma, jacobian = FALSE, columns = NULL) {
      omega_offset <- length(theta) + self$n_eta + length(sigma)
      omega <- self$tape_anchor[omega_offset + seq_len(
        length(self$tape_anchor) - omega_offset
      )]
      if (isTRUE(self$engine$model$USE_ODE)) {
        self$ensure_valid_tapes(theta, sigma, omega, eta)
      }
      private$with_retape(
        function() {
          .liberation_prediction_tape_set_dynamic(
            self$prediction_tape$pointer, self$prediction_dynamic
          )
          point <- self$prediction_point(theta, eta, sigma)
          if (isTRUE(jacobian) && !is.null(columns)) {
            return(.liberation_prediction_tape_eval_subset(
              self$prediction_tape$pointer, point, as.integer(columns)
            ))
          }
          .liberation_prediction_tape_eval(
            self$prediction_tape$pointer, point, jacobian
          )
        }, theta, sigma, omega, eta
      )
    },

    eta_mode = function(theta, sigma, omega, start = rep(0, self$n_eta),
                         maxit = 100L, tolerance = 1e-7,
                         interaction = TRUE, exact_hessian = TRUE,
                         prior_mean = NULL, base_precision = NULL,
                         prior_precision = NULL) {
      if (isTRUE(self$engine$model$USE_ODE)) {
        self$ensure_valid_tapes(theta, sigma, omega, start)
      }
      if (self$n_eta == 0L) {
        value <- self$objective(theta, numeric(), sigma, omega)$value
        return(list(par = numeric(), value = value, convergence = 0L,
                    hessian = matrix(numeric(), 0, 0), jitter = 0))
      }
      eta_positions <- self$n_theta + seq_len(self$n_eta)
      tape <- if (isTRUE(interaction)) self$objective_tape else self$noninteraction_tape
      self$activate_objective_tape(
        tape, if (isTRUE(interaction)) self$objective_dynamic else
          self$noninteraction_dynamic
      )
      custom_prior <- !is.null(prior_mean) || !is.null(base_precision) ||
        !is.null(prior_precision)
      if (custom_prior &&
          (is.null(prior_mean) || is.null(base_precision) ||
           is.null(prior_precision))) {
        .nm_stop(
          "Custom ETA mode fitting requires prior mean, population precision, ",
          "and replacement prior precision."
        )
      }
      native <- tryCatch(
        if (custom_prior) {
          .liberation_objective_tape_eta_mode_prior(
            tape$pointer,
            self$objective_point(theta, start, sigma, omega),
            eta_positions, as.numeric(start), as.numeric(prior_mean),
            as.matrix(base_precision), as.matrix(prior_precision),
            as.integer(maxit), as.numeric(tolerance), isTRUE(exact_hessian)
          )
        } else {
          .liberation_objective_tape_eta_mode(
            tape$pointer,
            self$objective_point(theta, start, sigma, omega),
            eta_positions, as.numeric(start), as.integer(maxit),
            as.numeric(tolerance), isTRUE(exact_hessian)
          )
        },
        error = identity
      )
      if (!inherits(native, "error") && identical(as.integer(native$convergence), 0L)) {
        curvature <- if (isTRUE(exact_hessian)) {
          .nm_positive_definite(native$hessian, "Conditional ETA curvature")
        } else list(
          matrix = matrix(numeric(), 0L, 0L), logdet = 0, jitter = 0
        )
        return(list(
          par = as.numeric(native$par), value = as.numeric(native$value),
          convergence = 0L, hessian = curvature$matrix,
          logdet = curvature$logdet, jitter = curvature$jitter,
          gradient = as.numeric(native$gradient),
          iterations = as.integer(native$iterations),
          evaluations = as.integer(native$evaluations), backend = "cpp"
        ))
      }
      fn <- function(eta) {
        value <- tryCatch(
          self$objective(theta, eta, sigma, omega, gradient = FALSE,
                         interaction = interaction)$value,
          error = function(e) Inf
        )
        if (custom_prior && is.finite(value)) {
          centered <- eta - prior_mean
          value <- value - drop(crossprod(eta, base_precision %*% eta)) +
            drop(crossprod(centered, prior_precision %*% centered))
        }
        if (is.finite(value)) value else .Machine$double.xmax / 1e100
      }
      gr <- function(eta) {
        result <- self$objective(theta, eta, sigma, omega, gradient = TRUE,
                                 interaction = interaction)
        value <- unname(result$gradient[eta_positions])
        if (custom_prior) {
          value <- value - 2 * as.numeric(base_precision %*% eta) +
            2 * as.numeric(prior_precision %*% (eta - prior_mean))
        }
        value
      }
      fit <- stats::optim(
        as.numeric(start), fn, gr, method = "BFGS",
        control = list(maxit = as.integer(maxit), reltol = tolerance)
      )
      at_mode <- self$objective(
        theta, fit$par, sigma, omega, gradient = TRUE,
        hessian = isTRUE(exact_hessian), interaction = interaction
      )
      if (custom_prior) {
        centered <- fit$par - prior_mean
        at_mode$value <- at_mode$value -
          drop(crossprod(fit$par, base_precision %*% fit$par)) +
          drop(crossprod(centered, prior_precision %*% centered))
        at_mode$gradient[eta_positions] <-
          at_mode$gradient[eta_positions] -
          2 * as.numeric(base_precision %*% fit$par) +
          2 * as.numeric(prior_precision %*% centered)
        if (isTRUE(exact_hessian)) {
          at_mode$hessian[eta_positions, eta_positions] <-
            at_mode$hessian[eta_positions, eta_positions, drop = FALSE] -
            2 * base_precision + 2 * prior_precision
        }
      }
      curvature <- if (isTRUE(exact_hessian)) {
        .nm_positive_definite(
          at_mode$hessian[eta_positions, eta_positions, drop = FALSE],
          "Conditional ETA curvature"
        )
      } else list(
        matrix = matrix(numeric(), 0L, 0L), logdet = 0, jitter = 0
      )
      list(
        par = fit$par, value = at_mode$value,
        convergence = fit$convergence, hessian = curvature$matrix,
        logdet = curvature$logdet, jitter = curvature$jitter,
        gradient = at_mode$gradient[eta_positions],
        iterations = as.integer(fit$counts[["gradient"]]),
        evaluations = as.integer(fit$counts[["function"]]), backend = "r-fallback"
      )
    }
  ),
  private = list(
    with_retape = function(fun, theta, sigma, omega,
                           eta = rep(0, self$n_eta)) {
      tryCatch(
        fun(),
        error = function(error) {
          if (!grepl("CppAD tape path changed", conditionMessage(error),
                     fixed = TRUE)) stop(error)
          self$record_tapes(
            theta, sigma, omega, eta = eta, retape = TRUE
          )
          fun()
        }
      )
    }
  )
)
