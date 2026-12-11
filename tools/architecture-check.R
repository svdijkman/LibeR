# Enforced dependency rules for migrated boundaries. This is not a complete
# dependency analyzer: native compilation and workflow tests complement it.
root <- normalizePath(getwd(), winslash = "/", mustWork = TRUE)
calls_in <- function(expression) {
  result <- character()
  walk <- function(node) {
    if (!is.call(node) && !is.expression(node) && !is.pairlist(node)) return(invisible(NULL))
    if (is.call(node)) {
      head <- node[[1L]]
      if (is.symbol(head) && as.character(head) %in% c("::", ":::")) {
        result <<- c(result, paste0(as.character(node[[2L]]), "::", as.character(node[[3L]])))
      } else if (is.symbol(head)) result <<- c(result, as.character(head))
      else if (is.call(head) && is.symbol(head[[1L]]) &&
               as.character(head[[1L]]) %in% c("::", ":::")) {
        result <<- c(result, paste0(as.character(head[[2L]]), "::", as.character(head[[3L]])))
      }
    }
    for (i in seq_along(node)) {
      if (identical(node[[i]], quote(expr = ))) next
      walk(node[[i]])
    }
  }
  walk(expression)
  unique(result)
}
# Guard the guard: strings/comments must not create dependencies; qualified and
# nested calls must still be detected.
stopifnot(
  all(c("shiny::reactive", "readRDS") %in% calls_in(parse(text = "f <- function() shiny::reactive(readRDS('x'))"))),
  "shiny::reactive" %in% calls_in(parse(text = "factory <- shiny::reactive; factory(1)")),
  !"shiny::reactive" %in% calls_in(parse(text = "x <- 'shiny::reactive()' # shiny::reactive()"))
)
check_r <- function(path, forbidden_namespaces, forbidden_calls) {
  full <- file.path(root, path)
  if (!file.exists(full)) stop("Missing architectural boundary: ", path, call. = FALSE)
  calls <- calls_in(parse(full))
  bare <- sub("^.*::", "", calls)
  namespaces <- sub("::.*$", "", calls[grepl("::", calls, fixed = TRUE)])
  bad <- unique(c(intersect(namespaces, forbidden_namespaces), intersect(bare, forbidden_calls)))
  if (length(bad)) stop("Forbidden dependency in ", path, ": ", paste(bad, collapse = ", "), call. = FALSE)
}
ui <- c("shiny", "reactR", "htmlwidgets", "htmltools")
reactive <- c("reactive", "reactiveValues", "observe", "observeEvent", "reactiveVal", "renderUI", "renderReact")
check_r("LibeRation/R/application-run-submission.R",
        c(ui, "callr", "httr", "plumber"),
        c(reactive, "readRDS", "saveRDS", "readLines", "writeLines", "file", "file.create", "unlink", "system", "system2", "getFromNamespace"))
check_r("LibeRation/R/application-submission-repository.R", ui, reactive)
check_r("LibeRties/R/job-repository.R",
        c(ui, "callr", "processx", "httr", "plumber"),
        c(reactive, "system", "system2", ".ls_launch_worker"))

native <- file.path(root, "LibeRtAD/inst/include/LibeRtAD/program_native.hpp")
lines <- readLines(native, warn = FALSE)
includes <- grep("^\\s*#\\s*include", lines, value = TRUE)
if (any(grepl("Rcpp|Rinternals|Rembedded|cppad_r_output|program_r[.]hpp", includes))) {
  stop("Native program imports the R adapter.", call. = FALSE)
}
message("Migrated architecture dependency rules passed.")
