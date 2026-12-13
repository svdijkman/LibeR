# Remaining private compatibility facades

This inventory follows independent-review R06. It distinguishes a transient
worker-handler name from a durable job protocol; neither private R names nor
their wrappers are a second implementation of application logic.

| Facade | Current repository consumers | Historical compatibility consumer | Retirement criterion |
| --- | --- | --- | --- |
| `LibeRation:::.liber_gui_background_task` | `test-gui-async.R` | Pre-refactor GUI callr bootstrap resolves this name in the installed namespace | At the next compatibility-breaking package release: require GUI/session restart, drain old tasks, migrate the test to `.liber_execute_operation`, and repeat the real-worker bootstrap check |
| `LibeRality:::.lity_gui_background_task` | `test-gui-async.R`, `test-gui-argument-forwarding.R` | Pre-refactor GUI callr bootstrap | Same transition, with tests targeting `.lity_execute_operation` |
| `LibeRator:::.lator_gui_background_task` | `test-gui-async.R` (including a real child-process lookup), `test-gui-argument-forwarding.R` | Pre-refactor GUI callr bootstrap | Same transition, including migrating the name passed by the real child-process test to `.lator_execute_operation` |

Current GUI callers submit the execute-service names. The canonical
`tools/shared/liber-async.R` passes `package`, `fun` and `args` as serialized
`callr::r_bg` bootstrap arguments, then resolves `fun` in the worker namespace.
The registry holds the name and process handle only in session memory. No
durable LibeRties request-schema field was found that names these three facades;
do not claim a persistent request-format migration is necessary without evidence
of such a consumer. Unknown external uses of private `:::` functions are not
part of the supported public API.

Removed in this follow-up:

- All 18 LibeRality editor forwarding wrappers. Four had test-only callers,
  which now target their design-domain functions; 14 had no in-repository
  callers. The now-empty GUI editor files were removed.
- Four LibeRation async helper wrappers (diagnostics, uncertainty, SCM and
  comparison). Baseline `4d2173d` used them only inside the old background
  dispatcher, not as submitted worker-handler names. The retained dispatcher
  now delegates to the execute service, so these helpers have no remaining
  consumer.

Before retiring the three remaining handler names, repeat a text/string lookup
across all packages and tools and inspect the shared bootstrap contract. Keep
the existing argument-forwarding and worker failure/cleanup assertions when
migrating their test callers.
