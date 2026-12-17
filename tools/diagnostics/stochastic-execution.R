# Compare the complete native return, RNG position and execution counters
# across separate processes. Run from the repository root with two isolated
# LibeRtAD + LibeRation libraries. No external data or service is used.
capture_stochastic <- function(lib) {
  .libPaths(c(lib, .libPaths()))
  loadNamespace("LibeRtAD", lib.loc = lib)
  library(LibeRation, lib.loc = lib)
  source("tools/refactor-validation.R", local = TRUE)
  for (pkg in c("LibeRation", "LibeRtAD")) .liber_refactor_assert_library(pkg, lib)
  source("LibeRation/tests/testthat/helper-fixtures.R", local = TRUE)
  run <- function(route, kernel) {
    ode <- route == "advan13"
    fixture <- if (ode) .weighted_ode_fixture(13) else estimation_fixture(FALSE)
    fixture$model$NUMERICAL_MODE <- "liber_optimized"
    options(LibeRation.fused_advan_stochastic = route != "tape",
            LibeRation.tape_guard_radius = 0.02)
    context <- LibeRation:::.nm_estimation_context_build(fixture$model, fixture$data, method = "BAYES")
    context$native_subject_threads <- if (route == "threaded") 2L else 1L
    map <- LibeRation:::.nm_outer_map(context$model)
    config <- LibeRation:::.nm_bayes_cpp_map_config(context, map)
    stochastic <- LibeRation:::.nm_stochastic_eta_context(context)
    rm(context)
    invisible(gc())
    set.seed(20260713L)
    result <- LibeRation:::.liberation_stochastic_eta_context_bayes(
      stochastic, config, 2L, if (ode) 4L else 20L, 1L, 0.03, 0.09, TRUE,
      "adaptive_metropolis", 2L, 1L, 0.23, 0.4, kernel, 3L, 40L, 1e-7, 5, 0.1, 1, 0.1, FALSE)
    telemetry <- LibeRation:::.liberation_stochastic_eta_context_telemetry(stochastic)
    stopifnot(if (ode) telemetry$tape_retapes > 0 else
                telemetry$fused_advan_enabled == (route != "tape"))
    if (route == "threaded") stopifnot(telemetry$native_subject_threads == 2L)
    list(result = result, seed = .Random.seed, telemetry = telemetry)
  }
  routes <- c("tape", "direct", "threaded", "advan13")
  kernels <- c("random_walk", "laplace", "student_t")
  lapply(stats::setNames(routes, routes), function(route) {
    lapply(stats::setNames(kernels, kernels), function(kernel) run(route, kernel))
  })
}

if (sys.nframe() == 0L) {
  args <- commandArgs(TRUE)
  if (length(args) != 2L) stop("Usage: Rscript tools/diagnostics/stochastic-execution.R BASE CANDIDATE")
  libraries <- normalizePath(args, winslash = "/", mustWork = TRUE)
  stopifnot(!anyDuplicated(libraries))
  captures <- lapply(libraries, function(lib) {
    callr::r(capture_stochastic, args = list(lib), timeout = 180)
  })
  for (route in names(captures[[1L]])) {
    for (kernel in names(captures[[1L]][[route]])) {
      bytes <- lapply(captures, function(x) serialize(x[[route]][[kernel]], NULL))
      if (!identical(bytes[[1L]], bytes[[2L]])) stop("Mismatch for ", route, " / ", kernel)
      cat(route, kernel, "matched with", captures[[1L]][[route]][[kernel]]$telemetry$tape_retapes,
          "retapes\n")
    }
  }
}
