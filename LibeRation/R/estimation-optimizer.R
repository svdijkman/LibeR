# Outer parameter maps, objectives, optimizers, and conditional modes.
# Split from estimation.R as a behaviour-preserving source move.

.nm_log_gradient <- function(iteration, objective, parameters, map, value = NULL,
                             gradient_function = NULL) {
  baseline <- value %||% objective(parameters)
  gradient <- if (is.function(gradient_function)) {
    as.numeric(gradient_function(parameters))
  } else {
    result <- numeric(length(parameters))
    for (index in seq_along(parameters)) {
      step <- 1e-5 * max(abs(parameters[[index]]), 1)
      low <- high <- parameters
      low[[index]] <- max(map$lower[[index]], parameters[[index]] - step)
      high[[index]] <- min(map$upper[[index]], parameters[[index]] + step)
      low_value <- if (low[[index]] < parameters[[index]]) objective(low) else baseline
      high_value <- if (high[[index]] > parameters[[index]]) objective(high) else baseline
      width <- high[[index]] - low[[index]]
      result[[index]] <- if (width > 0 && is.finite(low_value) && is.finite(high_value)) {
        (high_value - low_value) / width
      } else NA_real_
    }
    result
  }
  names(gradient) <- map$names
  cat(sprintf(
    "[LibeRation] OUTER EVALUATION %d OFV %.10g SCALED GRADIENT %s\n",
    as.integer(iteration), as.numeric(baseline),
    paste(sprintf("%s=%.6g", names(gradient), gradient), collapse = " ")
  ))
  try(flush(stdout()), silent = TRUE)
  invisible(gradient)
}

.nm_outer_optim <- function(map, objective, maxit, tolerance, trace = 0L,
                            print_every = 0L, gradient = NULL,
                            optimizer_backend = c("auto", "native", "r"),
                            compiled_objective = NULL,
                            strict_convergence = FALSE,
                            allow_fd_gradient = getOption(
                              "LibeRation.allow_fd_gradient", FALSE
                            )) {
  optimizer_backend <- match.arg(optimizer_backend)
  if (optimizer_backend == "auto") optimizer_backend <- "r"
  compiled_pointer <- compiled_objective$pointer %||% NULL
  compiled <- !is.null(compiled_pointer)
  objective_initialization_seconds <- as.numeric(
    compiled_objective$initialization_seconds %||% 0
  )
  started <- proc.time()[["elapsed"]]
  print_every <- as.integer(print_every)
  evaluations <- 0L
  gradient_evaluations <- 0L
  gradient_fallbacks <- 0L
  gradient_fallback_evaluations <- 0L
  fd_warning_emitted <- FALSE
  pending_log <- NULL
  objective_scale <- 1
  raw <- function(parameters) {
    if (!map$in_bounds(parameters)) return(1e100)
    value <- tryCatch(
      if (compiled) {
        .liberation_population_objective_value(compiled_pointer, parameters)
      } else objective(map$decode(parameters)),
      error = function(e) Inf
    )
    if (length(value) != 1L || !is.finite(value)) 1e100 else value
  }
  safe <- function(parameters) {
    evaluations <<- evaluations + 1L
    value <- raw(parameters)
    if (print_every > 0L &&
        (evaluations == 1L || evaluations %% print_every == 0L)) {
      if (is.function(gradient) || compiled) {
        pending_log <<- list(
          iteration = evaluations, parameters = parameters, value = value
        )
      } else {
        .nm_log_gradient(evaluations, raw, parameters, map, value)
      }
    }
    value
  }
  finite_difference_gradient <- function(parameters, baseline = NULL) {
    baseline <- baseline %||% raw(parameters)
    valid <- function(value) {
      length(value) == 1L && is.finite(value) && value < 1e99
    }
    result <- rep(NA_real_, length(parameters))
    for (index in seq_along(parameters)) {
      step <- 1e-5 * max(abs(parameters[[index]]), 1)
      low <- high <- parameters
      low[[index]] <- max(map$lower[[index]], parameters[[index]] - step)
      high[[index]] <- min(map$upper[[index]], parameters[[index]] + step)
      low_value <- if (low[[index]] < parameters[[index]]) {
        gradient_fallback_evaluations <<- gradient_fallback_evaluations + 1L
        raw(low)
      } else baseline
      high_value <- if (high[[index]] > parameters[[index]]) {
        gradient_fallback_evaluations <<- gradient_fallback_evaluations + 1L
        raw(high)
      } else baseline
      result[[index]] <- if (
        low[[index]] < parameters[[index]] &&
          high[[index]] > parameters[[index]] &&
          valid(low_value) && valid(high_value)
      ) {
        (high_value - low_value) / (high[[index]] - low[[index]])
      } else if (
        high[[index]] > parameters[[index]] &&
          valid(baseline) && valid(high_value)
      ) {
        (high_value - baseline) / (high[[index]] - parameters[[index]])
      } else if (
        low[[index]] < parameters[[index]] &&
          valid(baseline) && valid(low_value)
      ) {
        (baseline - low_value) / (parameters[[index]] - low[[index]])
      } else NA_real_
    }
    result
  }
  safe_gradient <- if (is.function(gradient) || compiled) function(parameters) {
    gradient_evaluations <<- gradient_evaluations + 1L
    value <- tryCatch(
      if (compiled) {
        as.numeric(.liberation_population_objective_gradient(
          compiled_pointer, parameters
        ))
      } else as.numeric(gradient(map$decode(parameters))),
      error = function(error) rep(NA_real_, length(parameters))
    )
    if (length(value) != length(parameters) || any(!is.finite(value))) {
      # L-BFGS-B evaluates the gradient at its generalized Cauchy point before
      # line-searching back. A large likelihood gradient can put that point on
      # a numerically invalid boundary even when the starting point is sound.
      # Return a finite inward barrier direction there; retain the hard error
      # for a non-finite derivative at a finite objective value.
      point_value <- raw(parameters)
      if (is.finite(point_value) && point_value >= 1e99) {
        parameter_scale <- pmax(abs(map$start), 1)
        inward <- (parameters - map$start) / parameter_scale
        largest <- max(abs(inward))
        if (is.finite(largest) && largest > 0) {
          return(objective_scale * inward / largest)
        }
      }
      if (!isTRUE(allow_fd_gradient)) {
        .nm_stop(
          "The population objective gradient is not finite. Automatic finite-",
          "difference substitution is disabled because it changes the estimator's ",
          "derivative contract. Resolve the tape/path failure or rerun with ",
          "`allow_fd_gradient = TRUE` and inspect `gradient_fallbacks`."
        )
      }
      fallback <- finite_difference_gradient(parameters, point_value)
      if (length(fallback) == length(parameters) &&
          all(is.finite(fallback))) {
        gradient_fallbacks <<- gradient_fallbacks + 1L
        if (!fd_warning_emitted) {
          warning(
            "Using an explicitly enabled finite-difference population-gradient fallback; ",
            "the completed fit must be reviewed via `diagnostics$gradient_fallbacks`.",
            call. = FALSE
          )
          fd_warning_emitted <<- TRUE
        }
        value <- fallback
      } else {
        .nm_stop("The population objective gradient is not finite.")
      }
    }
    if (!is.null(pending_log) &&
        identical(as.numeric(parameters), as.numeric(pending_log$parameters))) {
      .nm_log_gradient(
        pending_log$iteration, raw, parameters, map, pending_log$value,
        gradient_function = function(ignored) value
      )
      pending_log <<- NULL
    }
    value
  } else NULL
  if (!length(map$start)) {
    result <- list(
      par = numeric(), value = safe(numeric()), convergence = 0L,
      counts = c(`function` = 1L, gradient = NA_integer_),
      iterations = 0L, objective_evaluations = 1L,
      gradient_evaluations = 0L, backend = "fixed-parameters",
      gradient_fallbacks = 0L, gradient_fallback_evaluations = 0L,
      elapsed_seconds = unname(proc.time()[["elapsed"]] - started),
      objective_initialization_seconds = objective_initialization_seconds,
      message = NULL,
      objective_backend = if (compiled) "persistent-cpp-population-objective" else
        "r-orchestrated-population-objective",
      population_objective = if (compiled) {
        .liberation_population_objective_telemetry(compiled_pointer)
      } else NULL
    )
    if (compiled) {
      result$objective_backend <- result$population_objective$backend %||%
        result$objective_backend
    }
    return(result)
  }
  if (optimizer_backend == "native" && compiled) {
    result <- .liberation_population_objective_native_optimizer(
      compiled_pointer, map$start, map$lower, map$upper,
      as.integer(maxit), as.numeric(tolerance), as.integer(trace)
    )
    result$backend <- "native-bfgs"
    result$coordinator <- "direct-cpp-population-objective"
    result$objective_backend <- "persistent-cpp-population-objective"
    result$population_objective <-
      .liberation_population_objective_telemetry(compiled_pointer)
    result$objective_backend <- result$population_objective$backend %||%
      result$objective_backend
    result$elapsed_seconds <- unname(proc.time()[["elapsed"]] - started)
    result$objective_initialization_seconds <- objective_initialization_seconds
    result$gradient_fallbacks <- 0L
    result$gradient_fallback_evaluations <- 0L
    return(result)
  }
  if (optimizer_backend == "native" && is.function(safe_gradient)) {
    result <- .liberation_native_optimizer(
      safe, safe_gradient, map$start, map$lower, map$upper,
      as.integer(maxit), as.numeric(tolerance), as.integer(trace)
    )
    result$backend <- "native-bfgs-r-callback"
    result$objective_backend <- if (compiled) {
      "persistent-cpp-population-objective"
    } else "r-orchestrated-population-objective"
    result$population_objective <- if (compiled) {
      .liberation_population_objective_telemetry(compiled_pointer)
    } else NULL
    if (compiled) {
      result$objective_backend <- result$population_objective$backend %||%
        result$objective_backend
    }
    result$elapsed_seconds <- unname(proc.time()[["elapsed"]] - started)
    result$objective_initialization_seconds <- objective_initialization_seconds
    result$gradient_fallbacks <- as.integer(gradient_fallbacks)
    result$gradient_fallback_evaluations <- as.integer(
      gradient_fallback_evaluations
    )
    return(result)
  }
  bounded <- any(is.finite(map$lower)) || any(is.finite(map$upper))
  initial_value <- raw(map$start)
  if (is.finite(initial_value) && initial_value < 1e99) {
    objective_scale <- max(abs(initial_value), 1)
  }
  arguments <- list(
    par = map$start, fn = safe,
    method = if (bounded) "L-BFGS-B" else if (is.function(safe_gradient) ||
      length(map$start) == 1L) "BFGS" else "Nelder-Mead",
    control = list(
      maxit = as.integer(maxit), reltol = tolerance, trace = trace,
      fnscale = objective_scale
    )
  )
  if (is.function(safe_gradient)) arguments$gr <- safe_gradient
  if (bounded) {
    arguments$lower <- map$lower
    arguments$upper <- map$upper
    if (isTRUE(strict_convergence)) {
      # Exact FO gradients can be very large at the initial point. A loose
      # function-reduction test stopped before OMEGA reached the same solution
      # under mathematically equivalent summation orders. Keep the function
      # test at machine accuracy and use a squared scaled-gradient target.
      arguments$control$factr <- 1
      arguments$control$pgtol <- tolerance^2
    } else {
      arguments$control$factr <- max(tolerance / .Machine$double.eps, 1)
    }
    arguments$control$reltol <- NULL
  }
  result <- do.call(stats::optim, arguments)
  iterations <- suppressWarnings(as.integer(result$counts[["gradient"]]))
  if (!length(iterations) || is.na(iterations)) {
    iterations <- suppressWarnings(as.integer(result$counts[["function"]]))
  }
  result$iterations <- if (!length(iterations) || is.na(iterations)) {
    as.integer(evaluations)
  } else iterations
  result$objective_evaluations <- as.integer(evaluations)
  result$gradient_evaluations <- as.integer(gradient_evaluations)
  result$gradient_fallbacks <- as.integer(gradient_fallbacks)
  result$gradient_fallback_evaluations <- as.integer(
    gradient_fallback_evaluations
  )
  result$backend <- if (compiled) {
    paste0("r-", tolower(arguments$method), "-cpp-objective")
  } else if (is.function(safe_gradient)) "r-optim-gradient" else "r-optim"
  result$population_objective <- if (compiled) {
    .liberation_population_objective_telemetry(compiled_pointer)
  } else NULL
  result$objective_backend <- if (compiled) {
    result$population_objective$backend %||% "persistent-cpp-population-objective"
  } else "r-orchestrated-population-objective"
  result$objective_scale <- objective_scale
  result$elapsed_seconds <- unname(proc.time()[["elapsed"]] - started)
  result$objective_initialization_seconds <- objective_initialization_seconds
  result
}

