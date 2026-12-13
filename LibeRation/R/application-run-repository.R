# Workspace adapter for completed-run import. The application service chooses
# which job/model/data to import; this adapter retains the existing project
# locking, object-store, run metadata and serialization implementations.
.liber_run_repository <- function(workspace) {
  list(
    list = function(project) nm_project_list(workspace, project),
    load_version = function(project, version) {
      nm_project_load(workspace, project, snapshot = version)
    },
    save_run = function(project, version, result, label, model, data,
                        queue_id, queue_job_id) {
      nm_project_save_run(
        workspace, project, version, result, label = label,
        model = model, data = data, queue_id = queue_id,
        queue_job_id = queue_job_id
      )
    }
  )
}
