# Legacy callr handler-name facade; current consumers are test-gui-async.R and
# test-gui-argument-forwarding.R. Retire after old GUI sessions/tasks are drained
# at the next compatibility-breaking release and those tests use the execute
# service. See docs/architecture/COMPATIBILITY-FACADES.md in the ecosystem repo.
.lity_gui_background_task <- function(operation, arguments) {
  .lity_execute_operation(operation, arguments)
}
