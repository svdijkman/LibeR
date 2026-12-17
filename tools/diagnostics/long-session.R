# Opt-in I05 diagnostic. Run from the repository root against an isolated build.
# All fits share ONE disposable R process. No retries or release-gate verdict.
# RSS includes allocator caches. These samples alone cannot diagnose a leak.

stress_worker <- function(config) {
  for (file in c("refactor-validation.R", "refactor-extended-validation.R",
                 "refactor-extended-cases.R")) source(file.path("tools", file), local = TRUE)
  for (package in c("LibeRtAD", "LibeRation")) {
    loadNamespace(package, lib.loc = config$library)
    .liber_refactor_assert_library(package, config$library)
  }
  cases <- .liber_extended_cases(getwd())
  seed <- 20260713L
  build <- .liber_extended_provenance(config$library, "long-session")
  saveRDS(list(pid = Sys.getpid(), seed = seed, config = config, build = build),
          file.path(config$output, "inputs.rds"))

  # Enable forced collections only during each fixture, not during comparison.
  # Interleave ODE fits with a full covariance, random effects on different
  # occasions and a change of policy, dimensions and sampling algorithm.
  ids <- c("scenario/advan13/IMP/liber_optimized",
           "scenario/advan13/FOCEI/liber_optimized")
  if (identical(config$workload, "mixed")) {
    ids <- c(ids[1], "covariance/GQ/nonmem_compatibility",
             "scenario/iov/SAEM/liber_optimized", ids[2],
             "scenario/full-omega/IMP/nonmem_compatibility",
             "parallel2/FOCEI/liber_optimized")
  }
  reference <- NULL
  if (!is.null(config$reference)) {
    .liber_extended_assert_evidence_path(config$reference)
    gold <- readRDS(config$reference)
    .liber_extended_validate(gold, .liber_extended_manifest(getwd(), names(cases)))
    stopifnot(!length(gold$integrity_failures), is.null(gold$active_case),
              identical(gold$provenance$environment, build$environment),
              all(ids %in% names(gold$records)))
    reference <- gold$records[ids]
    rm(gold)
  }
  run <- function(id) {
    parts <- strsplit(id, "/", fixed = TRUE)[[1L]]
    policy <- tail(parts, 1L)
    method <- parts[length(parts) - 1L]
    warnings <- list()
    set.seed(seed)
    if (config$gc_step) gctorture2(config$gc_step)
    fit <- tryCatch(withCallingHandlers(cases[[id]](), warning = function(w) {
      warnings[[length(warnings) + 1L]] <<- list(class = class(w), message = conditionMessage(w))
      invokeRestart("muffleWarning")
    }), finally = if (config$gc_step) gctorture(FALSE))
    stopifnot(inherits(fit, "nm_fit"), identical(fit$method, method),
              identical(fit$numerical_mode, policy), length(fit$objective) == 1L)
    for (field in c("objective", "theta", "sigma", "omega", "eta")) {
      x <- fit[[field]]
      stopifnot(is.numeric(x), length(x) > 0L, all(is.finite(x)))
    }
    if (identical(id, "scenario/advan13/IMP/liber_optimized")) {
      m <- fit$diagnostics$native_weighted_mstep
      stopifnot(isTRUE(m$successes == 2L), isTRUE(m$fallbacks == 0L),
                isTRUE(m$persistent_optimizer_state))
    } else if (identical(id, "scenario/advan13/FOCEI/liber_optimized")) {
      o <- fit$diagnostics$optimizer
      eta <- fit$diagnostics$eta_convergence
      stopifnot(identical(o$objective_backend, "persistent-cpp-population-objective"),
                isTRUE(o$gradient_fallbacks == 0L), isTRUE(o$population_objective$tape_retapes > 0L),
                length(eta) == 20L, all(eta == 0L))
    }
    .liber_extended_record(id, "ok", .liber_extended_encode(fit), warnings = warnings)
  }

  first <- list()
  for (cycle in seq_len(config$cycles)) for (id in ids) {
    key <- if (length(ids) == 2L) strsplit(id, "/", fixed = TRUE)[[1L]][3L] else
      gsub("/", "-", id, fixed = TRUE)
    label <- sprintf("%02d-%s", cycle, key)
    message("START ", label, " pid=", Sys.getpid())
    started <- proc.time()[["elapsed"]]
    record <- run(id)
    elapsed <- proc.time()[["elapsed"]] - started
    if (cycle == 1L) first[[id]] <- record
    difference <- .liber_extended_first_difference(first[[id]], record)
    saveRDS(record, file.path(config$output, paste0(label, ".rds")))
    if (!is.null(reference) && !identical(record, reference[[id]]))
      stop("Frozen reference mismatch for ", label, " at ",
           .liber_extended_first_difference(reference[[id]], record))
    rm(record)
    # Only the first canonical records remain live, never fits or native state.
    heap <- gc(full = TRUE)
    rss <- ps::ps_memory_info()[["rss"]]
    message("DONE ", label, " seconds=", elapsed, " post_gc_rss_bytes=", rss,
            " R_heap_MB=", sum(heap[, 2L]), " difference=", if (nzchar(difference)) difference else "none")
    if (nzchar(difference)) stop("Same-session output changed for ", label, " at ", difference)
  }
  stopifnot(identical(build, .liber_extended_provenance(config$library, "long-session")))
  TRUE
}

supervise <- function(config, worker = stress_worker) {
  out <- function(name) file.path(config$output, name)
  start <- proc.time()[["elapsed"]]
  elapsed <- function() proc.time()[["elapsed"]] - start
  child <- callr::r_bg(worker, args = list(config), libpath = unique(c(config$library, .libPaths())),
                       stdout = out("stdout.log"), stderr = out("progress.log"),
                       user_profile = FALSE, system_profile = FALSE, supervise = TRUE)
  on.exit(if (child$is_alive()) child$kill())
  peak <- 0
  reason <- NULL
  while (child$is_alive()) {
    rss <- tryCatch(child$get_memory_info()[["rss"]], error = function(e) {
      if (child$is_alive()) stop(e)
      0
    })
    peak <- max(peak, rss)
    if (elapsed() >= config$seconds) reason <- "time-limit"
    if (rss > config$memory_mb * 1024^2) reason <- "memory-limit"
    if (!is.null(reason)) {
      child$kill()
      break
    }
    child$wait(250)
  }
  child$wait()
  if (is.null(reason)) {
    result <- tryCatch(child$get_result(), error = identity)
    reason <- if (inherits(result, "error")) conditionMessage(result) else
      if (isTRUE(result) && child$get_exit_status() == 0L) "completed" else "abnormal exit"
  }
  report <- list(reason = reason, pid = child$get_pid(), exit_code = child$get_exit_status(),
                 seconds = elapsed(), sampled_peak_rss_bytes = peak, config = config)
  saveRDS(report, out("supervisor.rds"))
  print(report)
  if (!identical(reason, "completed")) stop("Diagnostic failed. See ", out("progress.log"), call. = FALSE)
}

main <- function(args) {
  usage <- paste("Rscript --vanilla tools/diagnostics/long-session.R",
                 "--library=<isolated-library> --output=<new-directory>",
                 "[--cycles=2] [--gc-step=0] [--seconds=600] [--memory-mb=8192]",
                 "[--workload=advan13|mixed] [--reference=<extended-reference.rds>]")
  if (identical(args, "--help")) return(cat(usage,
    "\nEach cycle runs optimized ADVAN13 IMP and FOCEI in the same worker.",
    "\nUse --gc-step=100 for forced collection every 100 allocations during fits.",
    "\nSee progress.log for post-GC memory and supervisor.rds for sampled peak RSS and exit.\n"))
  keys <- sub("^--([^=]+)=.*$", "\\1", args)
  if (any(!grepl("^--[^=]+=.+$", args)) || anyDuplicated(keys) ||
      !all(c("library", "output") %in% keys) ||
      !all(keys %in% c("library", "output", "cycles", "gc-step", "seconds", "memory-mb",
                       "workload", "reference"))) {
    stop(usage, call. = FALSE)
  }
  opts <- as.list(setNames(sub("^--[^=]+=", "", args), keys))
  limit <- function(key, default, low, high) {
    x <- opts[[key]]
    if (is.null(x)) return(default)
    if (!grepl("^[0-9]+$", x) || as.numeric(x) < low || as.numeric(x) > high)
      stop("--", key, " must be an integer in ", low, "..", high)
    as.integer(x)
  }
  workload <- if (is.null(opts$workload)) "advan13" else opts$workload
  if (!workload %in% c("advan13", "mixed")) stop("Unknown workload.")
  config <- list(library = normalizePath(opts$library, mustWork = TRUE), workload = workload,
                 reference = if (!is.null(opts$reference)) normalizePath(opts$reference, mustWork = TRUE),
                 cycles = limit("cycles", 2L, 2L, 20L), gc_step = limit("gc-step", 0L, 0L, 100000L),
                 seconds = limit("seconds", 600L, 1L, 7200L),
                 memory_mb = limit("memory-mb", 8192L, 128L, 32768L))
  if (config$gc_step > 0L && config$gc_step < 100L) stop("Use --gc-step=0 or 100..100000.")
  if (!dir.create(opts$output, showWarnings = FALSE)) stop("Supply a new, writable output directory.")
  config$output <- normalizePath(opts$output, mustWork = TRUE)
  supervise(config)
}

if (sys.nframe() == 0L) main(commandArgs(TRUE))
