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
check_r("LibeRation/R/application-run-reconciliation.R",
        c(ui, "callr", "httr", "plumber"),
        c(reactive, "readRDS", "saveRDS", "readLines", "writeLines", "file", "file.create", "unlink", "system", "system2", "getFromNamespace"))
check_r("LibeRation/R/application-run-repository.R", ui, reactive)
check_r("LibeRties/R/job-repository.R",
        c(ui, "callr", "processx", "httr", "plumber"),
        c(reactive, "system", "system2", ".ls_launch_worker"))
check_r("LibeRties/R/queue.R", ui,
        c(reactive, "r_bg", ".ls_systemd_start", ".ls_scheduler_start",
          ".ls_executor_process", ".ls_process_resource_usage"))
check_r("LibeRties/R/executor-runtime.R", c(ui, "httr", "plumber"),
        c(reactive, ".ls_write_meta", ".ls_write_meta_fields", ".ls_update_meta",
          ".ls_job_repository"))

native <- file.path(root, "LibeRtAD/inst/include/LibeRtAD/program_native.hpp")
lines <- readLines(native, warn = FALSE)
includes <- grep("^\\s*#\\s*include", lines, value = TRUE)
if (any(grepl("Rcpp|Rinternals|Rembedded|cppad_r_output|program_r[.]hpp", includes))) {
  stop("Native program imports the R adapter.", call. = FALSE)
}
for (name in c("pk_engine_stochastic_eta_context.h", "pk_engine_weighted_eta_context.h",
               "pk_engine_saem_context.h")) {
  context <- readLines(file.path(root, "LibeRation/src", name), warn = FALSE)
  if (any(grepl("\\bR_(Preserve|Release)Object\\s*\\(", context))) {
    stop("Persistent context bypasses its execution-input ownership lease: ", name,
         call. = FALSE)
  }
  if (!grepl("private:\\s*RSubjectExecutionLease subject_lease_;",
             paste(context, collapse = "\n"), perl = TRUE) ||
      (name != "pk_engine_saem_context.h" &&
       !any(grepl("subject_pool_.reset();", context, fixed = TRUE)))) {
    stop("Persistent context must release its input lease last and join its workers: ",
         name, call. = FALSE)
  }
}
engine <- readLines(file.path(root, "LibeRation/src/pk_engine.cpp"), warn = FALSE)
lease_include <- grep('^#include "r_subject_execution_lease.h"', engine)
engine_namespace <- grep("^namespace liberation", engine)
if (length(lease_include) != 1L || !length(engine_namespace) ||
    lease_include >= engine_namespace[[1L]]) {
  stop("The self-contained R lease must be included outside the textual-include namespace.",
       call. = FALSE)
}
message("Migrated architecture dependency rules passed.")
