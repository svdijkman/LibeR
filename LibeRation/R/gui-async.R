# Compatibility for the handler name serialized by pre-refactor GUI callr tasks.
# Current consumer: test-gui-async.R; old sessions may still submit this name.
# Retirement: next compatibility-breaking release, after old sessions/tasks are
# drained and this test targets .liber_execute_operation. These are transient
# callr bootstrap arguments, not durable LibeRties job records. See
# docs/architecture/COMPATIBILITY-FACADES.md in the ecosystem repository.
.liber_gui_background_task <- function(operation, arguments) {
  .liber_execute_operation(operation, arguments)
}
