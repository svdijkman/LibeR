# Focused installed-package contracts for the migrated architecture. Full CI
# remains necessary; this runner makes the early feedback loop reproducible.
args <- commandArgs(trailingOnly = TRUE)
library_arg <- args[startsWith(args, "--library=")]
if (length(library_arg) != 1L) {
  stop("Supply --library=<exact installed verification library>.", call. = FALSE)
}
library <- normalizePath(sub("--library=", "", library_arg, fixed = TRUE),
                         winslash = "/", mustWork = TRUE)
source(file.path("tools", "refactor-validation.R"), local = TRUE)
.libPaths(unique(c(library, .libPaths())))
for (package in c("LibeRtAD", "LibeRation", "LibeRties", "LibeRality", "LibeRator")) {
  loadNamespace(package, lib.loc = library)
  .liber_refactor_assert_library(package, library)
}
filters <- list(
  LibeRtAD = "program-boundary|installed-headers",
  LibeRation = paste(c("application-run", "native-context-lifetime", "workspace",
                       "stochastic-native-optimization", "^gui$", "gui-async"),
                     collapse = "|"),
  LibeRties = paste(c("executor-runtime", "job-repository", "scheduler", "systemd",
                      "local-worker", "security", "process-supervisor"), collapse = "|"),
  LibeRality = "gui-argument-forwarding",
  LibeRator = "gui-argument-forwarding|gui-regimen-reconciliation"
)
for (package in names(filters)) {
  message("Architecture contracts: ", package)
  testthat::test_local(package, filter = filters[[package]],
                       load_package = "installed", reporter = "summary",
                       stop_on_failure = TRUE)
}
message("Installed architectural contract regressions passed.")
