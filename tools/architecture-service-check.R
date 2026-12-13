# Dependency gates for the LibeRties and LibeRary service migrations.
# Run from the ecosystem root. Reuse the existing parsed-R scanner rather than
# maintaining a second dependency scanner or rerunning unrelated native gates.
root <- normalizePath(getwd(), winslash = "/", mustWork = TRUE)
source(file.path(root, "tools", "architecture-r-contracts.R"), local = TRUE)

ui <- c("shiny", "reactR", "htmlwidgets", "htmltools", "DT")
transport <- c("httr", "httr2", "curl", "plumber", "httpuv")
process <- c("callr", "processx", "parallel")
reactive <- c("reactive", "reactiveValues", "observe", "observeEvent",
              "reactiveVal", "renderUI", "renderReact")
launch <- c("system", "system2", "r_bg", "r_process", "mcparallel")
storage <- c("readRDS", "saveRDS", "readLines", "writeLines", "readBin",
             "writeBin", "file", "file.create", "file.copy", "file.rename",
             "unlink", "dir.create", "read_json", "write_json", "fromJSON",
             ".ls_read_rds", ".ls_atomic_save_rds", ".library_atomic_write")
providers <- c("library_llm_chat", ".library_structured_chat",
               "ingest_dual_extract", "ingest_document_bundle")

parse_boundary <- function(path) {
  full <- file.path(root, path)
  if (!file.exists(full)) stop("Missing architectural boundary: ", path, call. = FALSE)
  parse(full)
}

# Function-local gates cover pure decisions/projections that deliberately share
# a file with their query facade. This finds top-level definitions only; it does
# not evaluate package code or confuse documentation strings with dependencies.
function_expression <- function(expressions, name) {
  matches <- Filter(function(node) {
    is.call(node) && identical(node[[1L]], as.name("<-")) &&
      is.symbol(node[[2L]]) && identical(as.character(node[[2L]]), name) &&
      is.call(node[[3L]]) && identical(node[[3L]][[1L]], as.name("function"))
  }, as.list(expressions))
  if (length(matches) != 1L) stop("Expected one function definition: ", name, call. = FALSE)
  matches[[1L]][[3L]]
}

check_expression <- function(expression, label, forbidden_namespaces = character(),
                             forbidden_calls = character(), required = character()) {
  calls <- calls_in(expression)
  namespaces <- sub("::.*$", "", calls[grepl("::", calls, fixed = TRUE)])
  bare <- sub("^.*::", "", calls)
  bad <- unique(c(intersect(namespaces, forbidden_namespaces),
                  intersect(bare, forbidden_calls)))
  if (length(bad)) stop("Forbidden dependency in ", label, ": ",
                        paste(bad, collapse = ", "), call. = FALSE)
  missing <- setdiff(required, calls)
  if (length(missing)) stop("Missing architectural delegation in ", label, ": ",
                            paste(missing, collapse = ", "), call. = FALSE)
}

check_function <- function(path, name, forbidden_namespaces, forbidden_calls,
                           required = character()) {
  check_expression(function_expression(parse_boundary(path), name),
                   paste0(path, "::", name), forbidden_namespaces,
                   forbidden_calls, required)
}

require_calls <- function(path, required) {
  check_expression(parse_boundary(path), path, required = required)
}

# Guard the service gate: comments/strings must not trigger it, but direct and
# qualified dependencies and missing delegation must fail deterministically.
check_expression(parse(text = "x <- 'shiny::reactive()' # saveRDS(x, 'x')"),
                 "scanner literal test", "shiny", "saveRDS")
stopifnot(
  inherits(tryCatch({
    check_expression(parse(text = "f <- function() base::saveRDS(1, 'x')"),
                     "scanner write test", forbidden_calls = "saveRDS")
    NULL
  }, error = identity), "error"),
  inherits(tryCatch({
    check_expression(parse(text = "f <- function() 1"), "missing port test",
                     required = ".missing_port")
    NULL
  }, error = identity), "error")
)

# LibeRties: registry storage, snapshot authorization, transport, guarded
# lifecycle and admin presentation each have one explicit responsibility.
check_r("LibeRties/R/identity-repository.R", c(ui, transport, process),
        c(reactive, launch, ".ls_authorize", ".ls_launch_worker"))
check_r("LibeRties/R/identity-users.R", c(ui, transport, process),
        c(reactive, launch, ".ls_registry_load", ".ls_registry_save",
          ".ls_with_registry_lock"))
require_calls("LibeRties/R/identity-users.R", ".ls_identity_repository")
check_r("LibeRties/R/server.R", c(ui, "httr", "httr2", "plumber"),
        c(reactive, ".ls_registry_load", ".ls_registry_save", ".ls_with_registry_lock"))
check_function("LibeRties/R/identity-policy.R", ".ls_authorization_decision",
               c(ui, transport, process),
               c(reactive, launch, storage, ".ls_identity_repository",
                 ".ls_registry_load", ".ls_registry_save"),
               ".ls_constant_time_equal")
check_r("LibeRties/R/remote.R", c(ui, "plumber", "httpuv"),
        c(reactive, "ls_api", ".ls_http_request_policy"))
check_r("LibeRties/R/http-server.R", c(ui, "httr", "httr2", "curl"),
        c(reactive, ".ls_remote_call"))
require_calls("LibeRties/R/http-server.R", ".ls_http_request_policy")
check_r("LibeRties/R/http-request-policy.R", c(ui, transport, process),
        c(reactive, launch, storage, ".ls_registry_load", ".ls_registry_save"))
check_r("LibeRties/R/job-lifecycle.R", c(ui, transport, process),
        c(reactive, launch, ".ls_launch_worker", ".ls_scheduler_start",
          ".ls_systemd_start", ".ls_write_meta", ".ls_write_meta_fields"))
require_calls("LibeRties/R/job-lifecycle.R", ".ls_update_meta")
for (path in c("LibeRties/R/queue.R", "LibeRties/R/worker.R")) {
  check_r(path, ui, c(reactive, ".ls_update_meta", ".ls_write_meta_fields"))
  require_calls(path, ".ls_job_lifecycle")
}
check_r("LibeRties/R/admin-service.R", c(ui, transport, process),
        c(reactive, launch, ".ls_registry_load", ".ls_registry_save"))
check_r("LibeRties/R/admin.R", character(),
        c("ls_user_create", "ls_user_update", "ls_user_delete",
          "ls_user_rotate_token", ".ls_admin_jobs", ".ls_update_meta"))
require_calls("LibeRties/R/admin.R", ".ls_admin_service")

# LibeRary: command/session orchestration is headless; providers cannot leak
# into pure evidence transformations or persistence adapters. The process
# adapter intentionally retains callr and the public LibeRties supervisor.
check_r("LibeRary/R/ingest-command-service.R", c(ui, transport, process),
        c(reactive, launch, storage))
check_r("LibeRary/R/ingest-session-service.R", c(ui, transport), reactive)
require_calls("LibeRary/R/ingest-gui-job.R",
              c(".library_ingest_command", ".library_execute_ingest"))
check_r("LibeRary/R/ingest-article-service.R", c(ui, transport, process),
        c(reactive, launch, storage))
check_r("LibeRary/R/ingest-process.R", c(ui, transport, process),
        c(reactive, launch, "ingest_dual_extract", "ingest_document_bundle",
          "ingest_publish_catalog_entry"))
require_calls("LibeRary/R/ingest-process.R", ".library_process_article")
for (path in c("LibeRary/R/ingest-artifact-repository.R",
               "LibeRary/R/ingest-stage-repository.R",
               "LibeRary/R/catalog-revision-repository.R")) {
  check_r(path, c(ui, transport, process), c(reactive, launch, providers))
}
check_r("LibeRary/R/ingest-evidence-ledger.R", c(ui, transport, process),
        c(reactive, launch, storage, providers, "file.exists", "dir.exists",
          "list.files", ".library_stage_artifacts", ".library_catalog_repository"))
check_r("LibeRary/R/ingest-stage-runner.R", c(ui, transport, process),
        c(reactive, launch, storage, "file.exists", "dir.create"))
require_calls("LibeRary/R/ingest-stage-runner.R", ".library_stage_artifacts")
check_r("LibeRary/R/ingest-deliberative.R", c(ui, transport, process),
        c(reactive, launch, "read_json", "fromJSON", ".library_investigation_cache_path"))
check_r("LibeRary/R/ingest-model-conversion.R", c(ui, transport, process),
        c(reactive, launch, storage, providers, ".library_catalog_repository",
          ".library_with_lock", ".library_swap_catalog_entry"))
for (path in c("LibeRary/R/ingest-catalog.R",
               "LibeRary/R/clinical-qualification.R", "LibeRary/R/library-api.R")) {
  check_r(path, character(), c(".library_with_lock", ".library_swap_catalog_entry"))
  require_calls(path, ".library_catalog_repository")
}
check_function("LibeRary/R/library-detail-service.R",
               ".library_entry_detail_projection", c(ui, transport, process),
               c(reactive, launch, storage, providers, "library_model",
                 "file.exists", ".library_read_manifest", ".library_catalog_repository"))
check_function("LibeRary/R/library-shiny-detail.R", ".library_entry_detail_ui",
               c(transport, process), c(storage, "library_model", "file.exists"),
               ".library_entry_detail_query")

# Static gates complement (not replace) runtime authorization, lock ordering,
# transition, rollback, progress and fault-injection tests. Dynamic dispatch and
# transitive helper dependencies are deliberately outside this check's claims.
message("LibeRties/LibeRary service architecture dependency rules passed.")
