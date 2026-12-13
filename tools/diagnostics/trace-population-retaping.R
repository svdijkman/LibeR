# Disposable-process diagnostic for the three known FOCEI retaping failures.
# This does not modify package sources, installed files, controls or gradients.
# Namespace instrumentation is restored on ordinary exit and affects only this
# R process. Run through run-retaping-diagnostic.ps1 for hard resource limits.

main <- function() {
  args <- commandArgs(trailingOnly = TRUE)
  usage <- paste(
    "Usage: Rscript --vanilla tools/diagnostics/trace-population-retaping.R",
    "--library=<isolated-library> --output=<new-result.rds>",
    "[--root=<source-root>] [--scenario=three-compartment|advan6|advan13]",
    "[--policy=nonmem_compatibility|liber_optimized]",
    "[--coordinator=native|r] [--subjects=20]",
    "Use the PowerShell supervisor to bound wall time/memory and suppress crash dialogs.",
    sep = "\n"
  )
  if (identical(args, "--help")) { cat(usage, "\n"); return(0L) }
  if (!length(args) || any(!grepl("^--[^=]+=.+$", args))) stop(usage, call. = FALSE)
  keys <- sub("^--([^=]+)=.*$", "\\1", args)
  values <- sub("^--[^=]+=", "", args)
  allowed <- c("library", "output", "root", "scenario", "policy", "coordinator", "subjects")
  if (anyDuplicated(keys) || any(!keys %in% allowed)) stop(usage, call. = FALSE)
  config <- as.list(stats::setNames(values, keys))
  if (is.null(config$library) || is.null(config$output)) stop(usage, call. = FALSE)
  root <- normalizePath(if (is.null(config$root)) getwd() else config$root,
                        winslash = "/", mustWork = TRUE)
  library <- normalizePath(config$library, winslash = "/", mustWork = TRUE)
  if (file.exists(config$output)) stop("Refusing to overwrite existing diagnostic evidence.")
  output_directory <- normalizePath(dirname(config$output), winslash = "/", mustWork = TRUE)
  output <- file.path(output_directory, basename(config$output))
  scenario <- if (is.null(config$scenario)) "three-compartment" else config$scenario
  policy <- if (is.null(config$policy)) "nonmem_compatibility" else config$policy
  coordinator <- if (is.null(config$coordinator)) "native" else config$coordinator
  subjects <- if (is.null(config$subjects)) 20L else suppressWarnings(as.integer(config$subjects))
  if (!scenario %in% c("three-compartment", "advan6", "advan13") ||
      !policy %in% c("nonmem_compatibility", "liber_optimized") ||
      !coordinator %in% c("native", "r") || length(subjects) != 1L ||
      is.na(subjects) || subjects < 1L || subjects > 20L) stop(usage, call. = FALSE)
  .libPaths(unique(c(library, .libPaths())))
  for (package in c("LibeRtAD", "LibeRation")) {
    namespace <- loadNamespace(package, lib.loc = library)
    actual <- normalizePath(getNamespaceInfo(namespace, "path"), winslash = "/")
    expected <- normalizePath(file.path(library, package), winslash = "/", mustWork = TRUE)
    if (!identical(actual, expected)) stop("Wrong installed diagnostic package: ", package)
  }
  prior_options <- options(LibeRation.cpp_population_objective = identical(coordinator, "native"))
  on.exit(options(prior_options), add = TRUE)
  source(file.path(root, "validation/benchmark/scenarios.R"), local = TRUE)
  namespace <- asNamespace("LibeRation")
  originals <- list()
  on.exit(for (name in names(originals)) {
    unlockBinding(name, namespace)
    assign(name, originals[[name]], namespace)
    lockBinding(name, namespace)
  }, add = TRUE)
  events <- list()
  event_count <- 0L
  record <- function(label, arguments, error = NULL, result = NULL) {
    # Avoid unbounded logging and do not reevaluate the objective to obtain
    # telemetry: its existing counter-only accessor does not change fit state.
    event_count <<- event_count + 1L
    if (length(events) >= 100L) return(invisible(NULL))
    event <- list(operation = label, error = error)
    if (length(arguments) >= 2L && is.numeric(arguments[[2L]])) {
      event$encoded_point <- arguments[[2L]]
    }
    if (length(arguments) && typeof(arguments[[1L]]) == "externalptr") {
      event$telemetry <- tryCatch(
        get(".liberation_population_objective_telemetry", namespace)(arguments[[1L]]),
        error = function(e) list(telemetry_error = conditionMessage(e)))
    }
    if (is.numeric(result)) event$result <- result
    events[[length(events) + 1L]] <<- event
    if (!is.null(error)) message(label, ": ", error)
    invisible(NULL)
  }
  for (name in c(".liberation_population_objective_value",
                 ".liberation_population_objective_gradient")) {
    original <- get(name, namespace)
    originals[[name]] <- original
    replacement <- local({
      fn <- original; label <- name
      function(...) {
        arguments <- list(...)
        result <- tryCatch(fn(...), error = function(e) {
          record(label, arguments, error = conditionMessage(e))
          stop(e)
        })
        record(label, arguments, result = result)
        result
      }
    })
    unlockBinding(name, namespace)
    assign(name, replacement, namespace)
    lockBinding(name, namespace)
  }
  started <- proc.time()[["elapsed"]]
  model <- benchmark_scenario(scenario, subjects, c(0.5, 1, 2, 4, 8, 12, 24), 20260713L)
  fit <- tryCatch(LibeRation::nm_est(
    model$model, model$data, method = "FOCEI", numerical_mode = policy,
    maxit = 2L, eta_maxit = 50L, tolerance = 1e-7,
    collect_output = FALSE, n_cores = 1L, covariance = FALSE
  ), error = identity)
  failed <- inherits(fit, "error")
  evidence <- list(
    schema = "liber-retaping-diagnostic-v1", scenario = scenario, policy = policy,
    coordinator = coordinator, subjects = subjects, library = library,
    elapsed_seconds = proc.time()[["elapsed"]] - started,
    error = if (failed) conditionMessage(fit) else NULL,
    objective = if (!failed) fit$objective else NULL, events = events,
    events_observed = event_count, events_retained = length(events),
    session = utils::sessionInfo()
  )
  saveRDS(evidence, output)
  message(if (failed) "Observed fit failure; " else "Fit completed; ", "evidence: ", output)
  if (failed) 2L else 0L
}
quit(status = main(), save = "no")
