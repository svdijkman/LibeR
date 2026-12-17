# Run from the repository root with Rscript --vanilla tools/diagnostics/tape-lifetime.R <library>
# CppAD counts are for all slots in this LibeRation library. They exclude other
# allocators. Cached bytes are reusable and are separate from in-use bytes.
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 1L)
lib <- normalizePath(args[[1L]], mustWork = TRUE)
.libPaths(c(lib, .libPaths()))
for (package in c("LibeRtAD", "LibeRation")) loadNamespace(package, lib.loc = lib)
scope <- new.env(parent = asNamespace("LibeRation"))
sys.source("LibeRation/tests/testthat/helper-fixtures.R", scope)
options(LibeRation.profile_tape_roots = TRUE, LibeRation.tape_guard_radius = 0.5,
        LibeRation.ode_weighted_tape_limit = 4L)

profile <- function(advan) {
  fixture <- .weighted_ode_fixture(advan)
  model <- fixture$model
  context <- .nm_estimation_context_build(model, fixture$data, n_cores = 2L, method = "IMP")
  counter <- new.env(parent = emptyenv())
  counter$live <- context$n_subjects
  # The finalizer must not capture the context or any observed pointer.
  callback <- eval(quote(function(x) counter$live <- counter$live - 1L),
                   list2env(list(counter = counter), parent = baseenv()))
  for (i in seq_along(context$subjects)) {
    reg.finalizer(context$subjects[[i]]$objective_tape$pointer, callback)
  }
  stochastic <- .nm_stochastic_eta_context(context)
  weighted <- .nm_weighted_eta_context(context)
  theta <- model$THETAS$Value
  sigma <- model$SIGMAS$Value
  omega <- model$OMEGAS$Value
  evaluate <- function(a, b, variance = omega) {
    .liberation_stochastic_eta_context_eval(
      stochastic, theta, matrix(c(a, b), 2L), sigma, variance)
  }
  support <- function(counts) {
    grids <- lapply(counts, function(n) matrix(c(0.01, -0.02, 0.03)[seq_len(n)], ncol = 1L))
    .liberation_weighted_eta_context_set(weighted, grids, lapply(counts, function(n) rep(1/n, n)))
    .liberation_weighted_eta_context_eval(weighted, theta, sigma, omega)[c("value", "gradient")]
  }
  sample <- function(phase) {
    for (i in 1:3) invisible(gc())
    info <- .liberation_weighted_eta_context_telemetry(weighted)
    w <- info$tape_profile
    s <- if (!is.null(stochastic)) {
      .liberation_stochastic_eta_context_telemetry(stochastic)$tape_profile
    } else list(borrowed_slots = 0, owned_tapes = 0)
    stopifnot(!is.null(w), !is.null(s), info$native_subject_threads == 2L)
    data.frame(advan, phase, live_seeds = counter$live, stochastic_roots = s$borrowed_slots,
               stochastic_owned = s$owned_tapes, weighted_roots = w$borrowed_slots,
               active = w$active_points, slots = w$ode_support_slots, recorded = w$owned_tapes,
               dispatches = info$cppad_subject_dispatches,
               inuse_bytes = w$cppad_inuse_bytes, cached_bytes = w$cppad_cached_bytes)
  }
  # Deliberately retain one independent reference per seed. Dropping one after
  # each replacement changes no numerical state and isolates the old tape's
  # contribution to CppAD in-use bytes from the cost of recording a new graph.
  retained <- lapply(context$subjects, function(s) s$objective_tape$pointer)
  rows <- list(sample("R evaluators alive"))
  context <- NULL
  rows[[2L]] <- sample("R evaluators released")
  error <- tryCatch(evaluate(0.7, 0, -1), error = conditionMessage)
  stopifnot(is.character(error), grepl("positive definite", error))
  rows[[3L]] <- sample("failed recording")
  evaluate(0.7, 0)
  rows[[4L]] <- sample("first replaced")
  retained[1L] <- list(NULL)
  rows[[5L]] <- sample("first external owner dropped")
  evaluate(0.7, 0.7)
  rows[[6L]] <- sample("both replaced")
  retained <- NULL
  rows[[7L]] <- sample("second external owner dropped")
  stochastic <- NULL
  rows[[8L]] <- sample("only weighted")
  left <- support(c(3, 1))
  rows[[9L]] <- sample("support 3+1")
  support(c(1, 1))
  rows[[10L]] <- sample("support 1+1")
  support(c(1, 3))
  rows[[11L]] <- sample("support 1+3")
  stopifnot(identical(left, support(c(3, 1))))
  rows[[12L]] <- sample("support 3+1 again")
  do.call(rbind, rows)
}
environment(profile) <- scope
write.csv(do.call(rbind, lapply(c(6L, 13L), profile)), stdout(), row.names = FALSE)
