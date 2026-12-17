# Enforced dependency rules for migrated boundaries. This is not a complete
# dependency analyzer: native compilation and workflow tests complement it.
root <- normalizePath(getwd(), winslash = "/", mustWork = TRUE)
source(file.path(root, "tools", "architecture-r-contracts.R"), local = TRUE)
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

source(file.path(root, "tools", "native-contracts.R"), local = TRUE)
native_manifest <- liber_native_contracts(root)
native_contracts <- liber_validate_native_contracts(native_manifest, root)
for (path in native_contracts) {
  code <- paste(readLines(file.path(root, path), warn = FALSE), collapse = "\n")
  code <- gsub("(?s)/\\*.*?\\*/|//[^\\n]*", "", code, perl = TRUE)
  if (grepl("Rcpp::|\\bSEXP\\b|\\bR_xlen_t\\b|\\bR::|\\bRf_|\\bR_(Preserve|Release)Object", code, perl = TRUE) ||
      grepl('#\\s*include[^\\n]*(Rcpp|Rinternals|cppad_r_output|program_r[.]hpp|LibeRtAD/eigen[.]hpp)', code, perl = TRUE)) {
    stop("Native component/member violates its direct R-call policy: ", path, call. = FALSE)
  }
}
# A manifest entry cannot silently bypass its acceptance source. This negative
# fixture is in-memory and does not alter a production header or test.
invalid_manifest <- native_manifest
invalid_manifest$standalone$stochastic$headers <- c(
  invalid_manifest$standalone$stochastic$headers,
  "pk_engine_stochastic_eta_context.h" = "LibeRation/src/pk_engine_stochastic_eta_context.h")
if (!inherits(tryCatch(liber_validate_native_contracts(invalid_manifest, root),
                      error = identity), "error")) {
  stop("Native-contract coverage guard failed its negative test.", call. = FALSE)
}
first_cpp_data_member <- function(lines, class_name) {
  # Inspect class-level declarations, not method bodies/prototypes. A lease
  # must precede every data member, regardless of where methods are declared.
  text <- paste(lines, collapse = "\n")
  text <- gsub("(?s)/\\*.*?\\*/|//[^\\n]*", "", text, perl = TRUE)
  text <- gsub('"(?:[^"\\\\]|\\\\.)*"', '""', text, perl = TRUE)
  begin <- regexpr(paste0("class\\s+", class_name, "\\b[^;{]*\\{"), text, perl = TRUE)
  if (begin[[1L]] < 0L) return(NA_character_)
  text <- substring(text, begin[[1L]] + attr(begin, "match.length"))
  depth <- 1L
  statement <- ""
  for (character in strsplit(text, "", fixed = TRUE)[[1L]]) {
    if (character == "{") { depth <- depth + 1L; next }
    if (character == "}") {
      depth <- depth - 1L
      if (depth == 0L) break
      if (depth == 1L) statement <- ""
      next
    }
    if (depth != 1L) next
    statement <- paste0(statement, character)
    if (character != ";") next
    declaration <- trimws(gsub("\\b(public|private|protected)\\s*:", "", statement, perl = TRUE))
    statement <- ""
    if (!nzchar(declaration) || declaration == ";" ||
        grepl("^(using|typedef|friend|static_assert)\\b", declaration)) next
    without_templates <- declaration
    while (grepl("<[^<>]*>", without_templates)) {
      without_templates <- gsub("<[^<>]*>", "", without_templates)
    }
    # Ignore regular method declarations, including deleted copy operators.
    # Function-pointer fields are deliberately not treated as methods.
    if (grepl("\\(", without_templates) &&
        !grepl("\\(\\s*[*&]", without_templates, perl = TRUE)) next
    return(declaration)
  }
  NA_character_
}
for (name in c("pk_engine_stochastic_eta_context.h", "pk_engine_weighted_eta_context.h",
               "pk_engine_saem_context.h")) {
  context <- readLines(file.path(root, "LibeRation/src", name), warn = FALSE)
  if (any(grepl("\\bR_(Preserve|Release)Object\\s*\\(", context))) {
    stop("Persistent context bypasses its execution-input ownership lease: ", name,
         call. = FALSE)
  }
  class_name <- switch(name,
    "pk_engine_stochastic_eta_context.h" = "StochasticEtaCollection",
    "pk_engine_weighted_eta_context.h" = "WeightedEtaCollection",
    "pk_engine_saem_context.h" = "SaemFixedEtaCollection")
  shutdown <- switch(class_name,
    StochasticEtaCollection = {
      native <- readLines(file.path(root, "LibeRation/src/pk_engine_stochastic_context_native.h"),
                          warn = FALSE)
      any(grepl("~StochasticEtaCollection() { native_.reset(); }", context, fixed = TRUE)) &&
        any(grepl("~NativeStochasticContext() { subject_pool_.reset(); }", native, fixed = TRUE))
    },
    WeightedEtaCollection = any(grepl("subject_pool_.reset();", context, fixed = TRUE)),
    SaemFixedEtaCollection = TRUE)
  if (!identical(first_cpp_data_member(context, class_name),
                 "RSubjectExecutionLease subject_lease_;") || !shutdown) {
    stop("Persistent context must release its input lease last and join its workers: ",
         name, call. = FALSE)
  }
}
engine <- readLines(file.path(root, "LibeRation/src/pk_engine.cpp"), warn = FALSE)
exports <- regmatches(paste(engine, collapse = "\n"),
  gregexpr("(?s)\\[\\[Rcpp::export[^]]*\\]\\].*?\\{[^}]*\\}",
           paste(engine, collapse = "\n"), perl = TRUE))[[1L]]
for (export in exports) {
  body <- sub("(?s)^.*?\\{(.*)\\}$", "\\1", export, perl = TRUE)
  if (!grepl("^\\s*return liberation::r_api_[[:alnum:]_]+\\([^;]*\\);\\s*$", body, perl = TRUE)) {
    stop("A PK engine export bypasses its grouped implementation boundary.", call. = FALSE)
  }
}
if (length(exports) != sum(grepl("[[Rcpp::export", engine, fixed = TRUE))) {
  stop("A PK engine export was not inspected by the architecture gate.", call. = FALSE)
}
lease_include <- grep('^#include "r_subject_execution_lease.h"', engine)
engine_namespace <- grep("^namespace liberation", engine)
if (length(lease_include) != 1L || !length(engine_namespace) ||
    lease_include >= engine_namespace[[1L]]) {
  stop("The self-contained R lease must be included outside the textual-include namespace.",
       call. = FALSE)
}
message("Migrated architecture dependency rules passed.")
