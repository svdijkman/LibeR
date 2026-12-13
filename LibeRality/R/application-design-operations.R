# Calculation lifecycle: immutable request arguments, executor submission and
# revision-aware result acceptance; no Shiny or process implementation here.
.lity_design_operation_service <- function(state, executor, queue = NULL,
                                           notify_error = function(message) invisible(NULL)) {
  handle <- function(action, event) {
    if (action == "evaluate") {
      executor$start(
        "LibeRality", ".lity_execute_operation",
    args = list(
      operation = "evaluate",
      arguments = list(
        design = state$design, criterion = state$criterion
      )
    ),
    label = "Design evaluation",
    metadata = list(
      operation = "evaluate", revision = state$revision
    )
      )
      executor$signal()
      executor$notify()
    } else if (action == "optimise") {
      method <- as.character(event$method %||% "auto")
      maxit <- as.integer(event$maxit %||% 40L)
      executor$start(
        "LibeRality", ".lity_execute_operation",
    args = list(
      operation = "optimise",
      arguments = list(
        design = state$design, criterion = state$criterion,
        method = method,
        control = list(
          maxit = maxit,
          particles = min(
            30L, max(12L, 3L * length(state$design$variables))
          )
        )
      )
    ),
    label = paste(method, "design optimisation"),
    metadata = list(
      operation = "optimise", revision = state$revision
    )
      )
      executor$signal()
      executor$notify()
    } else if (action == "simulate") {
      n <- as.integer(event$n %||% 20L); fit <- isTRUE(event$fit)
      seed <- as.integer(event$seed %||% 7301L)
      executor$start(
        "LibeRality", ".lity_execute_operation",
    args = list(
      operation = "simulate",
      arguments = list(
        design = state$design, n = n, fit = fit,
        method = as.character(event$method %||% "FOCEI"),
        seed = seed
      )
    ),
    label = paste(n, "trial simulations"),
    metadata = list(
      operation = "simulate", revision = state$revision, n = n
    )
      )
      executor$signal()
      executor$notify()
    } else if (action == "queue") {
      if (is.null(queue)) .lity_stop("No queue was supplied to liberality_gui().")
      job <- lity_job(state$design, state$criterion,
                  operation = as.character(event$operation %||% "optimise"),
                  arguments = list(method = as.character(event$method %||% "auto")))
      id <- queue$submit(job)
      state$status <- list(level = "success", text = paste("Submitted optimal-design job", id))
    } else if (action == "report") {
      path <- as.character(event$path %||% executor$report_path())
      source <- state$optimisation %||% state$evaluation %||% state$design
      executor$start(
        "LibeRality", ".lity_execute_operation",
    args = list(
      operation = "report",
      arguments = list(source = source, path = path)
    ),
    label = "Design report",
    metadata = list(
      operation = "report", revision = state$revision, path = path
    )
      )
      executor$signal()
      executor$notify()
    } else if (action == "cancel_task") {
      if (executor$cancel()) {
    state$status <- list(
      level = "warning", text = "Background calculation cancelled"
    )
    executor$notify()
      }
    }
    invisible(NULL)
  }
  accept <- function(job) {
    if (identical(job$status, "failed")) {
      state$status <- list(level = "error", text = job$error)
      notify_error(job$error)
      return(invisible(NULL))
    }
    if (!identical(job$status, "completed")) return(invisible(NULL))
    operation <- job$metadata$operation
    if (!identical(operation, "report") &&
        !identical(job$metadata$revision, state$revision)) {
      state$status <- list(
        level = "warning",
        text = "The design changed; the stale background result was discarded"
      )
      return(invisible(NULL))
    }
    if (identical(operation, "evaluate")) {
      state$evaluation <- job$result
      state$optimisation <- NULL
      state$status <- list(
        level = "success",
        text = paste(
          "Evaluation completed in",
          round(state$evaluation$elapsed_seconds, 2), "seconds"
        )
      )
    } else if (identical(operation, "optimise")) {
      state$optimisation <- job$result
      state$design <- state$optimisation$design
      state$evaluation <- state$optimisation$evaluation
      state$revision <- state$revision + 1L
      state$status <- list(
        level = "success",
        text = paste(
          "Optimisation completed after",
          state$optimisation$evaluations, "evaluations"
        )
      )
    } else if (identical(operation, "simulate")) {
      state$simulation <- job$result
      state$status <- list(
        level = "success",
        text = paste(job$metadata$n, "trial simulations completed")
      )
    } else if (identical(operation, "report")) {
      state$status <- list(
        level = "success",
        text = paste("Report written to", job$result)
      )
    }
    invisible(NULL)
  }
  list(handle = handle, accept = accept)
}
