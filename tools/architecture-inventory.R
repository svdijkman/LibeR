# Reproducible descriptive inventory. Counts are evidence, not design targets.
# Usage: Rscript tools/architecture-inventory.R [output.json]
args <- commandArgs(trailingOnly = TRUE)
root <- normalizePath(getwd(), winslash = "/", mustWork = TRUE)
packages <- c("LibeRtAD", "LibeRation", "LibeRties", "LibeRality", "LibeRator", "LibeRary")
output <- if (length(args)) args[[1L]] else file.path(root, "releases", "local-only", "architecture-inventory.json")
namespace_references <- function(expression) {
  result <- character()
  walk <- function(node) {
    if (!is.call(node) && !is.expression(node) && !is.pairlist(node)) return(invisible(NULL))
    if (is.call(node) && is.symbol(node[[1L]]) &&
        as.character(node[[1L]]) %in% c("::", ":::")) {
      result <<- c(result, paste0(as.character(node[[2L]]), as.character(node[[1L]]), as.character(node[[3L]])))
    }
    for (i in seq_along(node)) {
      if (identical(node[[i]], quote(expr = ))) next
      walk(node[[i]])
    }
  }
  walk(expression)
  sort(unique(result))
}
records <- lapply(packages, function(package) {
  base <- file.path(root, package)
  description <- read.dcf(file.path(base, "DESCRIPTION"))
  roots <- c("R", "src", "inst/htmlwidgets", "inst/workbench-src")
  if (identical(package, "LibeRtAD")) roots <- c(roots, "inst/include/LibeRtAD")
  files <- sort(unique(unlist(lapply(file.path(base, roots), function(path) {
    if (!dir.exists(path)) return(character())
    list.files(path, pattern = "\\.(R|cpp|h|hpp|js|css)$", recursive = TRUE, full.names = TRUE)
  }))))
  files <- files[!grepl("RcppExports|/vendor/|/lib/", files)]
  sources <- lapply(files, function(path) {
    lines <- readLines(path, warn = FALSE)
    list(path = substring(path, nchar(root) + 2L), lines = length(lines),
         bytes = unname(file.info(path)$size),
         references = if (grepl("\\.R$", path)) namespace_references(parse(path)) else
           grep("^\\s*#include", lines, value = TRUE))
  })
  list(package = package, version = unname(description[1L, "Version"]),
       dependencies = as.list(description[1L, intersect(c("Depends", "Imports", "LinkingTo", "Suggests"), colnames(description))]),
       sources = sources)
})
dir.create(dirname(output), recursive = TRUE, showWarnings = FALSE)
jsonlite::write_json(list(schema = "liber.architecture-inventory/1", packages = records),
                     output, pretty = TRUE, auto_unbox = TRUE)
message("Architecture inventory written: ", output)
