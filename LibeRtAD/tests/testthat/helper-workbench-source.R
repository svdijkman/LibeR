# Static assertions inspect authored modules, not bundler formatting.
# tools/frontend also checks generated-bundle equality and runtime contracts.
.workbench_source_lines <- function(package) {
  directory <- system.file("workbench-src", package = package)
  stopifnot(nzchar(directory), dir.exists(directory))
  files <- sort(list.files(directory, pattern = "[.]js$", recursive = TRUE, full.names = TRUE))
  unlist(lapply(files, readLines, warn = FALSE), use.names = FALSE)
}
