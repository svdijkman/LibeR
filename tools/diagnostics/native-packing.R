# Run from the source root, once per isolated LibeRtAD + LibeRation build.
# Each real native call runs in a new child. RSS includes allocator caches.
# Stop sampling before serializing the result for the exact comparison.
profile_worker <- function(library_path, workload, ready, done) {
  source("tools/refactor-validation.R", local = TRUE)
  .libPaths(c(library_path, .libPaths()))
  loadNamespace("LibeRtAD", lib.loc = library_path)
  library(LibeRation, lib.loc = library_path)
  for (name in c("LibeRtAD", "LibeRation")) {
    .liber_refactor_assert_library(name, library_path)
  }
  set.seed(20260713L)
  if (workload == "posterior") {
    helpers <- new.env()
    sys.source("LibeRation/tests/testthat/helper-fixtures.R", envir = helpers)
    fixture <- helpers$estimation_fixture(FALSE)
    fixture$model$NUMERICAL_MODE <- "liber_optimized"
    context <- LibeRation:::.nm_estimation_context(fixture$model, fixture$data, method = "BAYES")
    map <- LibeRation:::.nm_outer_map(context$model)
    stochastic <- LibeRation:::.nm_stochastic_eta_context(context)
    mu <- LibeRation:::.nm_mu_specialization(context, map, enabled = FALSE)
    config <- LibeRation:::.nm_bayes_cpp_map_config(context, map, mu)
    run <- function() LibeRation:::.liberation_stochastic_eta_context_bayes(
      stochastic, config, 1L, 524288L, 1L, 0.03, 0.09, FALSE, "isotropic",
      20L, 10L, 0.23, 0, "random_walk", 5L, 40L, 1e-7, 5, 0, 1, 0.1, FALSE)
  } else {
    n <- if (workload == "interior") 65536L else 8192L
    x <- matrix(stats::rnorm(4194304L), nrow = n)
    weights <- rep(1 / ncol(x), ncol(x))
    run <- switch(workload,
      support = function() LibeRation:::.liberation_np_responsibilities(x, weights),
      em = function() LibeRation:::.liberation_np_weights(x, weights, 2L),
      interior = function() LibeRation:::.liberation_np_weights_interior(x, weights, 2L))
  }
  invisible(gc())
  memory <- ps::ps_memory_info()
  start <- memory[["rss"]]
  high_before <- unname(memory["peak_wset"])
  file.create(ready)
  before <- proc.time()[["elapsed"]]
  result <- run()
  elapsed <- proc.time()[["elapsed"]] - before
  memory <- ps::ps_memory_info()
  final <- memory[["rss"]]
  high_after <- unname(memory["peak_wset"])
  file.create(done)
  output <- if (workload == "posterior") result$chain else result$responsibilities
  stopifnot(is.matrix(output), length(output) == 4194304L, all(is.finite(output)))
  data.frame(workload, elapsed, start, final, high_before, high_after,
             hash = digest::digest(list(result, .Random.seed), algo = "sha256"))
}

profile_packing <- function(library_path, output) {
  library_path <- normalizePath(library_path, mustWork = TRUE)
  if (!dir.create(output, showWarnings = FALSE)) stop("Supply a new output directory.")
  out <- function(name) file.path(normalizePath(output), name)
  measure <- function(workload) {
    ready <- out(paste0(workload, ".ready"))
    done <- out(paste0(workload, ".done"))
    child <- callr::r_bg(profile_worker, args = list(library_path, workload, ready, done),
                         stdout = out(paste0(workload, ".log")),
                         stderr = out(paste0(workload, ".err")), supervise = TRUE)
    on.exit(if (child$is_alive()) child$kill())
    handle <- ps::ps_handle(child$get_pid())
    peak <- 0
    deadline <- Sys.time() + 300
    while (child$is_alive()) {
      if (Sys.time() > deadline) stop("Timed out measuring ", workload)
      if (file.exists(ready) && !file.exists(done)) {
        rss <- tryCatch(ps::ps_memory_info(handle)[["rss"]], error = function(e) 0)
        if (!file.exists(done)) peak <- max(peak, rss)
      }
      child$wait(5L)
    }
    row <- child$get_result()
    # Windows reports a process high-water mark. A new high during the call
    # also captures transient copies that may fall between sampling intervals.
    if (isTRUE(row$high_after > row$high_before)) peak <- max(peak, row$high_after)
    row$peak <- max(peak, row$start, row$final)
    row$growth_mib <- (row$peak - row$start) / 1024^2
    print(row)
    row
  }
  rows <- lapply(c("support", "em", "interior", "posterior"), measure)
  write.csv(do.call(rbind, rows), out("profile.csv"), row.names = FALSE)
}

if (sys.nframe() == 0L) {
  args <- commandArgs(TRUE)
  if (length(args) != 2L) stop("Usage: Rscript tools/diagnostics/native-packing.R LIBRARY OUTPUT")
  profile_packing(args[1L], args[2L])
}
