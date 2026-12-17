# Run from the repository root in a fresh R session for each isolated build.
# Rscript --vanilla tools/diagnostics/subject-inputs.R LIBRARY
# Compare SHA-256 results exactly. The other columns are diagnostic. Rprofmem
# counts allocations at least as large as one logical parent column in one
# pass. The final GC delta measures retained R vector storage across repeats,
# excluding native heaps, and can include interpreter/allocator noise.
profile_subject_inputs <- function(lib) {
  lib <- normalizePath(lib, mustWork = TRUE)
  source("tools/refactor-validation.R", local = TRUE)
  loadNamespace("LibeRtAD", lib.loc = lib)
  library(LibeRation, lib.loc = lib)
  for (name in c("LibeRtAD", "LibeRation")) {
    .liber_refactor_assert_library(name, lib)
  }
  stopifnot(isTRUE(capabilities("profmem")))
  source("LibeRation/tests/testthat/helper-fixtures.R", local = TRUE)
  model <- estimation_fixture(FALSE)$model
  time <- rep(0:29, 80L)
  data <- data.frame(
    ID = rep(1:80, each = 30L), TIME = time, EVID = as.integer(time == 0),
    AMT = 100 * (time == 0), MDV = as.integer(time %% 5L == 0),
    DV = ifelse(time %% 7L == 0, NA_real_, 5 * exp(-0.1 * time)),
    FLAG = rep(c(TRUE, FALSE, NA), 800L)
  )
  old <- options(LibeRation.subject_data_views = TRUE)
  on.exit(options(old), add = TRUE)
  context <- LibeRation:::.nm_estimation_context_build(model, data, method = "FOCEI")
  views <- lapply(context$subjects, function(x) x$data_input())
  threshold <- 4 * nrow(data)
  measure <- function(operation, repeats, run) {
    expected <- run()
    path <- tempfile()
    on.exit(unlink(path))
    utils::Rprofmem(path, threshold = threshold - 1L)
    actual <- tryCatch(run(), finally = utils::Rprofmem(NULL))
    stopifnot(identical(expected, actual))
    sizes <- suppressWarnings(as.numeric(sub(" .*", "", readLines(path))))
    sizes <- sizes[!is.na(sizes) & sizes >= threshold]
    before <- gc()["Vcells", "used"]
    elapsed <- system.time(for (i in seq_len(repeats)) run(), gcFirst = FALSE)
    retained <- 8 * (gc()["Vcells", "used"] - before)
    stopifnot(identical(expected, run()), context$subject_store$materializations == 0L)
    data.frame(operation, repeats, seconds = unname(elapsed[["elapsed"]]),
               large_allocations = length(sizes), large_bytes = sum(sizes),
               retained_bytes = retained, sha256 = digest::digest(expected, algo = "sha256"))
  }
  rbind(
    measure("FO layout", 5L, function() lapply(
      views, LibeRation:::.liberation_subject_view_signature,
      ignored_columns = c(".generated", ".ID_INDEX", "MDV", "DV"), include_fo_layout = TRUE
    )),
    measure("counts", 100L, function() LibeRation:::.nm_context_observation_counts(context)),
    measure("projection", 10L, function() lapply(
      views, LibeRation:::.nm_subject_view_project, c("TIME", "DV", "FLAG"), TRUE
    )),
    measure("prediction", 3L, function() lapply(context$subjects, function(x) {
      x$prediction(model$THETAS$Value, 0, model$SIGMAS$Value, jacobian = TRUE)
    }))
  )
}

if (sys.nframe() == 0L) {
  args <- commandArgs(TRUE)
  if (length(args) != 1L) stop("Supply one isolated library path.")
  write.csv(profile_subject_inputs(args[[1L]]), row.names = FALSE)
}
