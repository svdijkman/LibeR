# Lazy adapters over existing project/run/report storage and import/export APIs.
# All durable schemas, locks, audit bundles and validation remain owned there.
.liber_project_repository <- function(workspace) {
  resolved <- NULL
  prepare <- function() {
    if (is.null(resolved)) {
      resolved <<- if (inherits(workspace, "nm_workspace")) workspace else nm_workspace(workspace)
    }
    invisible(resolved)
  }
  current <- function() { prepare(); resolved }
  saved_report <- function(project_id) {
    if (is.null(project_id) || !length(project_id) ||
        !nzchar(as.character(project_id)[[1L]])) return(NULL)
    metadata <- tryCatch(nm_report_design_load(current(), project_id),
                         error = function(error) NULL)
    if (is.null(metadata) || !nrow(metadata)) return(NULL)
    tryCatch(nm_report_design_load(current(), project_id, metadata$id[[1L]]),
             error = function(error) NULL)
  }
  list(
    available = function() !is.null(workspace), prepare = prepare,
    path = function() workspace$path,
    list = function(project = NULL) nm_project_list(current(), project),
    load = function(project, snapshot = "latest") nm_project_load(current(), project, snapshot),
    create = function(...) nm_project_create(current(), ...),
    save = function(project, ...) nm_project_save(current(), project, ...),
    save_run = function(project, ...) nm_project_save_run(current(), project, ...),
    delete = function(project) nm_project_delete(current(), project),
    delete_snapshot = function(project, snapshot) nm_project_delete_snapshot(current(), project, snapshot),
    load_diagnostics = function(project, run) nm_project_load_diagnostics(current(), project, run),
    save_diagnostics = function(project, run, diagnostics) nm_project_save_diagnostics(current(), project, run, diagnostics),
    saved_report = saved_report,
    save_report_design = function(project, design) nm_report_design_save(current(), project, design),
    default_report_directory = function(project) .liber_report_default_directory(workspace, project),
    report_directory = function() if (is.null(workspace)) tempdir() else file.path(workspace$path, "reports"),
    expand_path = path.expand,
    uploaded_text = .liber_report_uploaded_text,
    read_dataset = .liber_read_dataset_command,
    control_read = function(text) nm_control_read(text, strict = TRUE),
    require_library = function() {
      if (!requireNamespace("LibeRary", quietly = TRUE)) .nm_stop("Install LibeRary to import catalogue models.")
      invisible(TRUE)
    },
    library_import = function(id, project, label) {
      LibeRary::library_use_in_workspace(id, project = project, workspace = current(), version_label = label)
    },
    control_export = function(model, name, data) {
      directory <- file.path(workspace$path, "exports")
      if (!dir.exists(directory) && !dir.create(directory, recursive = TRUE, showWarnings = FALSE)) {
        .nm_stop("Unable to create the workspace exports directory.")
      }
      name <- gsub("[^A-Za-z0-9_.-]+", "_", as.character(name %||% "model.ctl"))
      if (!grepl("[.]ctl$", name, ignore.case = TRUE)) name <- paste0(name, ".ctl")
      path <- file.path(directory, basename(name))
      nm_control_write(model, path, data = as.character(data %||% "data.csv"))
      normalizePath(path, winslash = "/", mustWork = TRUE)
    }
  )
}

.liber_evidence_knowledge <- function() {
  list(guide = .liber_ai_fit_quality_guide,
       documentation = .liber_ai_documentation_context,
       fit_quality = .liber_ai_fit_quality_summary)
}
