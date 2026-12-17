# Application boundaries own command/revision decisions, not reactive lifecycle,
# durable storage, network transport or process launch. Explicit lazy ports join
# those responsibilities in each GUI composition root. This parsed-source gate
# complements headless workflow tests; it is not a dynamic call-graph proof.
root <- normalizePath(getwd(), winslash = "/", mustWork = TRUE)
source(file.path(root, "tools", "architecture-r-contracts.R"), local = TRUE)

ui_namespaces <- c("shiny", "reactR", "htmlwidgets", "htmltools")
transport_namespaces <- c("callr", "processx", "httr", "httr2", "curl", "plumber")
reactive_calls <- c("reactive", "reactiveValues", "reactiveVal", "observe",
                    "observeEvent", "eventReactive", "renderUI", "renderReact",
                    "invalidateLater", "reactivePoll", "req", "isolate")
effect_calls <- c("readRDS", "saveRDS", "readLines", "writeLines", "readBin",
                  "writeBin", "file", "file.create", "file.remove", "file.copy",
                  "file.rename", "dir.create", "unlink", "download.file",
                  "system", "system2", "system.file", "getFromNamespace",
                  "socketConnection", "url", "dyn.load")
storage_calls <- c("nm_workspace", "nm_project_list", "nm_project_load",
                   "nm_project_create", "nm_project_save", "nm_project_save_run",
                   "nm_project_delete", "nm_project_delete_snapshot",
                   "nm_project_load_diagnostics", "nm_project_save_diagnostics",
                   "nm_report_design_load", "nm_report_design_save",
                   "lator_patient_get", "lator_patient_list", "lator_patient_save",
                   "lator_patient_delete", "lator_model_register",
                   "lator_model_selection_save", ".lator_audit_append",
                   "lity_design_history", "lity_design_version_save",
                   "lity_design_version_load")

services <- c(
  paste0("LibeRation/R/", c(
    "application-model.R", "application-selection.R", "application-diagnostic.R",
    "application-report.R", "application-report-evidence.R",
    "application-result-acceptance.R", "application-comparison-execution.R",
    "application-run-submission.R", "application-run-reconciliation.R")),
  paste0("LibeRality/R/", c(
    "application-design-session.R", "application-model-selection.R",
    "application-design-operations.R")),
  paste0("LibeRator/R/", c(
    "application-therapy.R", "application-evidence.R", "application-workflow.R"))
)
for (path in services) {
  check_r(path, c(ui_namespaces, transport_namespaces),
          c(reactive_calls, effect_calls, storage_calls))
}

# Repository/execution adapters may access storage/engines but cannot acquire a
# GUI session or run a second reactive lifecycle behind the application ports.
adapters <- c(
  paste0("LibeRation/R/", c(
    "application-project-repository.R", "application-file-adapters.R",
    "application-run-repository.R", "application-submission-repository.R",
    "application-job-journal.R",
    "application-execute.R", "application-diagnostic-execution.R")),
  paste0("LibeRality/R/", c("application-repository.R", "application-execute.R",
                            "model-catalogue-repository.R")),
  paste0("LibeRator/R/", c("application-repository.R", "application-execute.R",
                           "patient-repository.R", "endpoint-repository.R"))
)
for (path in adapters) check_r(path, ui_namespaces, reactive_calls)

# Pure projections and editor/domain transformations take values, never query a
# workspace implicitly. Installed documentation access belongs to ai-knowledge,
# not to report-evidence assembly; native calculations remain engine-owned.
value_files <- c(
  paste0("LibeRation/R/", c("presentation-data.R", "presentation-result.R",
                            "model-editor-commands.R")),
  paste0("LibeRality/R/", c("design-commands.R", "design-model-edit.R",
                            "design-model-compatibility.R")),
  paste0("LibeRator/R/", c("workbench-projection.R", "patient.R", "endpoints.R",
                           "endpoint-evaluation.R", "endpoint-outcomes.R",
                           "endpoint-catalogue.R", "endpoint-editor.R",
                           "model-template-commands.R"))
)
for (path in value_files) {
  check_r(path, c(ui_namespaces, transport_namespaces),
          c(reactive_calls, effect_calls, storage_calls))
}
# Existing pure design-template conversion keeps its historical private name;
# every other GUI implementation must be supplied through a presentation port.
for (path in c(services, adapters, value_files)) {
  calls <- calls_in(parse(file.path(root, path)))
  gui_calls <- grep("^[.]liber_gui_|^[.]lity_gui_|^[.]lator_gui_", calls, value = TRUE)
  gui_calls <- setdiff(gui_calls, ".lity_gui_apply_design_template")
  if (length(gui_calls)) {
    stop("GUI implementation leaked into ", path, ": ",
         paste(gui_calls, collapse = ", "), call. = FALSE)
  }
}
message("Application/repository/projection dependency rules passed (",
        length(services) + length(adapters) + length(value_files), " files).")
