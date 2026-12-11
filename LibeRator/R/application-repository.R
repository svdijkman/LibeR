# Lazy ports over the encrypted repositories. The workspace getter is called
# only for an operation, allowing locked and ephemeral session construction.
.lator_application_repository <- function(workspace) {
  list(
    patient_get = function(id) lator_patient_get(workspace(), id),
    patient_list = function() lator_patient_list(workspace()),
    patient_save = function(patient, ...) lator_patient_save(workspace(), patient, ...),
    patient_delete = function(id, ...) lator_patient_delete(workspace(), id, ...),
    registered_models = function() .lator_registered_models(workspace()),
    registered_endpoints = function() .lator_registered_endpoints(workspace()),
    model_register = function(model, ...) lator_model_register(workspace(), model, ...),
    selection_save = function(patient, selection, ...) lator_model_selection_save(workspace(), patient, selection, ...),
    audit = function(...) .lator_audit_append(workspace(), ...)
  )
}
