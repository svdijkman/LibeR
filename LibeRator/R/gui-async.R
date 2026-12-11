# Legacy callr handler-name facade; current consumers are test-gui-async.R and
# test-gui-argument-forwarding.R (including a real callr bootstrap by name).
# Retire after old GUI sessions/tasks are drained at the next compatibility-
# breaking release and the bootstrap/test callers use the execute service.
# See docs/architecture/COMPATIBILITY-FACADES.md in the ecosystem repository.
.lator_gui_background_task <- function(operation, arguments) {
  .lator_execute_operation(operation, arguments)
}
