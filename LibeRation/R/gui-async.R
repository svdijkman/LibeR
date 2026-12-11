# Compatibility entry points for saved worker requests and existing callers.
.liber_gui_background_diagnostics <- function(fit, options) .liber_execute_diagnostics(fit, options)
.liber_gui_background_uncertainty <- function(fit, options) .liber_execute_uncertainty(fit, options)
.liber_gui_background_scm <- function(fit, options) .liber_execute_scm(fit, options)
.liber_gui_compare_runs <- function(workspace_path, project, ids) {
  .liber_compare_runs(.liber_project_repository(workspace_path), project, ids,
                      view = list(result = .liber_gui_result))
}
.liber_gui_background_task <- function(operation, arguments) {
  .liber_execute_operation(operation, arguments)
}
