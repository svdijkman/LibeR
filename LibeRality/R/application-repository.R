# Lazy adapters over the existing immutable design store and model sources.
.lity_application_repository <- function(workspace, library_root = NULL) {
  list(
    history = function() lity_design_history(workspace),
    save_version = function(design, ...) lity_design_version_save(design, workspace = workspace, ...),
    load_version = function(series, version) lity_design_version_load(workspace, series, version),
    file_path = function(path) normalizePath(path, winslash = "/", mustWork = FALSE),
    save_file = function(design, path) saveRDS(design, path, version = 3),
    load_file = function(path) .lity_design_upgrade(readRDS(path)),
    resolve = function(record) .lity_resolve_model_record(record, workspace, library_root),
    control_path = function(path) normalizePath(path.expand(as.character(path %||% "")[[1L]]),
                                              winslash = "/", mustWork = TRUE),
    read_control = function(path) LibeRation::nm_control_read(path, strict = TRUE)
  )
}
