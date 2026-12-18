# Authored source migration inventory

Line counts compare the captured architectural baseline with reviewed commit
`2790413` (not subsequent follow-up edits). They are an inventory, not a quality metric. Generated widget
bundles, generated exports, vendor headers and tests are excluded from the tables.
The unchanged numerical bodies are validated separately.

## Native-boundary qualification at the time of review (R03)

For the subsequent standalone compilation and execution checks, see
[I18](IMPROVEMENT-BACKLOG.md#stochastic-execution).

The growth from 19 to 42 textual fragments improves responsibility-based source
navigation but does not eliminate include-order dependency. That dependency is
remaining architectural debt, not itself a correctness failure or an achieved
standalone architecture.

`tools/native-contracts.R` classifies and compile-enforces the R-independent
components. `pk_engine_bayes_coordinator.h`, `pk_engine_laplace_proposal.h`,
`pk_engine_stochastic_transitions.h` and `pk_engine_quadrature_kernel.h` are
out-of-line members of `StochasticEtaCollection`, which retains R owners and
R-side binding/retaping. Their local no-R-call scan is not proof of standalone
compilation or an R-free transitive execution path. The subject-pool header is
now included in the standalone compilation/runtime acceptance tests.

## LibeRtAD

| Source | Before | After |
| --- | ---: | ---: |
| [inst/include/LibeRtAD/program_r.hpp](../../LibeRtAD/inst/include/LibeRtAD/program_r.hpp) | 86 | 67 |
| [inst/include/LibeRtAD/tape_native.hpp](../../LibeRtAD/inst/include/LibeRtAD/tape_native.hpp) | new | 242 |
| [inst/workbench-src/components/primitives.js](../../LibeRtAD/inst/workbench-src/components/primitives.js) | new | 12 |
| [inst/workbench-src/configuration/ecosystem.js](../../LibeRtAD/inst/workbench-src/configuration/ecosystem.js) | new | 14 |
| [inst/workbench-src/configuration/native.js](../../LibeRtAD/inst/workbench-src/configuration/native.js) | new | 15 |
| [inst/workbench-src/core/theme.js](../../LibeRtAD/inst/workbench-src/core/theme.js) | new | 11 |
| [inst/workbench-src/core/values.js](../../LibeRtAD/inst/workbench-src/core/values.js) | new | 10 |
| [inst/workbench-src/host.js](../../LibeRtAD/inst/workbench-src/host.js) | new | 3 |
| [inst/workbench-src/index.js](../../LibeRtAD/inst/workbench-src/index.js) | new | 15 |
| [inst/workbench-src/results/ecosystem.js](../../LibeRtAD/inst/workbench-src/results/ecosystem.js) | new | 12 |
| [inst/workbench-src/results/log.js](../../LibeRtAD/inst/workbench-src/results/log.js) | new | 11 |
| [inst/workbench-src/results/native.js](../../LibeRtAD/inst/workbench-src/results/native.js) | new | 50 |
| [inst/workbench-src/shell.js](../../LibeRtAD/inst/workbench-src/shell.js) | new | 54 |
| [inst/workbench-src/transport/shiny.js](../../LibeRtAD/inst/workbench-src/transport/shiny.js) | new | 10 |
| [src/ad_engine.cpp](../../LibeRtAD/src/ad_engine.cpp) | 923 | 765 |

## LibeRation

| Source | Before | After |
| --- | ---: | ---: |
| [R/ai-knowledge.R](../../LibeRation/R/ai-knowledge.R) | new | 148 |
| [R/application-comparison-execution.R](../../LibeRation/R/application-comparison-execution.R) | new | 121 |
| [R/application-diagnostic-execution.R](../../LibeRation/R/application-diagnostic-execution.R) | new | 169 |
| [R/application-diagnostic.R](../../LibeRation/R/application-diagnostic.R) | new | 149 |
| [R/application-execute.R](../../LibeRation/R/application-execute.R) | new | 77 |
| [R/application-file-adapters.R](../../LibeRation/R/application-file-adapters.R) | new | 36 |
| [R/application-model.R](../../LibeRation/R/application-model.R) | new | 222 |
| [R/application-project-repository.R](../../LibeRation/R/application-project-repository.R) | new | 66 |
| [R/application-report-evidence.R](../../LibeRation/R/application-report-evidence.R) | new | 254 |
| [R/application-report.R](../../LibeRation/R/application-report.R) | new | 234 |
| [R/application-result-acceptance.R](../../LibeRation/R/application-result-acceptance.R) | new | 124 |
| [R/application-run-reconciliation.R](../../LibeRation/R/application-run-reconciliation.R) | new | 118 |
| [R/application-run-repository.R](../../LibeRation/R/application-run-repository.R) | new | 19 |
| [R/application-selection.R](../../LibeRation/R/application-selection.R) | new | 406 |
| [R/estimation-bayes-state.R](../../LibeRation/R/estimation-bayes-state.R) | new | 57 |
| [R/estimation-bayes.R](../../LibeRation/R/estimation-bayes.R) | 849 | 768 |
| [R/estimation-conditional-objective.R](../../LibeRation/R/estimation-conditional-objective.R) | new | 499 |
| [R/estimation-context.R](../../LibeRation/R/estimation-context.R) | 1253 | 268 |
| [R/estimation-data.R](../../LibeRation/R/estimation-data.R) | new | 131 |
| [R/estimation-fit-result.R](../../LibeRation/R/estimation-fit-result.R) | new | 112 |
| [R/estimation-fit.R](../../LibeRation/R/estimation-fit.R) | 581 | 382 |
| [R/estimation-fo.R](../../LibeRation/R/estimation-fo.R) | new | 153 |
| [R/estimation-importance-design.R](../../LibeRation/R/estimation-importance-design.R) | new | 141 |
| [R/estimation-objective-collection.R](../../LibeRation/R/estimation-objective-collection.R) | new | 98 |
| [R/estimation-optimizer.R](../../LibeRation/R/estimation-optimizer.R) | 1191 | 305 |
| [R/estimation-parameter-map.R](../../LibeRation/R/estimation-parameter-map.R) | new | 194 |
| [R/estimation-population-adapter.R](../../LibeRation/R/estimation-population-adapter.R) | new | 140 |
| [R/estimation-quadrature-design.R](../../LibeRation/R/estimation-quadrature-design.R) | new | 61 |
| [R/estimation-residual-policy.R](../../LibeRation/R/estimation-residual-policy.R) | new | 47 |
| [R/estimation-saem-objective.R](../../LibeRation/R/estimation-saem-objective.R) | new | 221 |
| [R/estimation-saem-state.R](../../LibeRation/R/estimation-saem-state.R) | new | 199 |
| [R/estimation-saem.R](../../LibeRation/R/estimation-saem.R) | 1829 | 939 |
| [R/estimation-stochastic-map.R](../../LibeRation/R/estimation-stochastic-map.R) | new | 28 |
| [R/estimation-stochastic-proposals.R](../../LibeRation/R/estimation-stochastic-proposals.R) | new | 478 |
| [R/estimation-stochastic-shared.R](../../LibeRation/R/estimation-stochastic-shared.R) | 475 | 94 |
| [R/estimation-tape-lifecycle.R](../../LibeRation/R/estimation-tape-lifecycle.R) | new | 719 |
| [R/estimation-weighted-support.R](../../LibeRation/R/estimation-weighted-support.R) | new | 186 |
| [R/gui-async.R](../../LibeRation/R/gui-async.R) | 365 | 11 |
| [R/gui.R](../../LibeRation/R/gui.R) | 2552 | 1288 |
| [R/model-editor-commands.R](../../LibeRation/R/model-editor-commands.R) | new | 245 |
| [R/model-template-commands.R](../../LibeRation/R/model-template-commands.R) | new | 395 |
| [R/presentation-data.R](../../LibeRation/R/presentation-data.R) | new | 22 |
| [R/presentation-result.R](../../LibeRation/R/presentation-result.R) | new | 226 |
| [R/workspace.R](../../LibeRation/R/workspace.R) | 944 | 967 |
| [R/zzz-gui-app.R](../../LibeRation/R/zzz-gui-app.R) | 3004 | 1834 |
| [inst/workbench-src/ai/context.js](../../LibeRation/inst/workbench-src/ai/context.js) | new | 74 |
| [inst/workbench-src/ai/help.js](../../LibeRation/inst/workbench-src/ai/help.js) | new | 95 |
| [inst/workbench-src/ai/ollama.js](../../LibeRation/inst/workbench-src/ai/ollama.js) | new | 79 |
| [inst/workbench-src/ai/provider.js](../../LibeRation/inst/workbench-src/ai/provider.js) | new | 23 |
| [inst/workbench-src/ai/settings.js](../../LibeRation/inst/workbench-src/ai/settings.js) | new | 99 |
| [inst/workbench-src/ai/webllm.js](../../LibeRation/inst/workbench-src/ai/webllm.js) | new | 152 |
| [inst/workbench-src/components/charts.js](../../LibeRation/inst/workbench-src/components/charts.js) | new | 172 |
| [inst/workbench-src/components/log.js](../../LibeRation/inst/workbench-src/components/log.js) | new | 17 |
| [inst/workbench-src/components/primitives.js](../../LibeRation/inst/workbench-src/components/primitives.js) | new | 55 |
| [inst/workbench-src/core/hooks.js](../../LibeRation/inst/workbench-src/core/hooks.js) | new | 40 |
| [inst/workbench-src/core/theme.js](../../LibeRation/inst/workbench-src/core/theme.js) | new | 11 |
| [inst/workbench-src/core/values.js](../../LibeRation/inst/workbench-src/core/values.js) | new | 20 |
| [inst/workbench-src/data/summary.js](../../LibeRation/inst/workbench-src/data/summary.js) | new | 56 |
| [inst/workbench-src/diagnostics/views.js](../../LibeRation/inst/workbench-src/diagnostics/views.js) | new | 182 |
| [inst/workbench-src/editor/code.js](../../LibeRation/inst/workbench-src/editor/code.js) | new | 51 |
| [inst/workbench-src/editor/diagram.js](../../LibeRation/inst/workbench-src/editor/diagram.js) | new | 79 |
| [inst/workbench-src/editor/model.js](../../LibeRation/inst/workbench-src/editor/model.js) | new | 215 |
| [inst/workbench-src/host.js](../../LibeRation/inst/workbench-src/host.js) | new | 3 |
| [inst/workbench-src/index.js](../../LibeRation/inst/workbench-src/index.js) | new | 31 |
| [inst/workbench-src/pages/data.js](../../LibeRation/inst/workbench-src/pages/data.js) | new | 108 |
| [inst/workbench-src/pages/home.js](../../LibeRation/inst/workbench-src/pages/home.js) | new | 79 |
| [inst/workbench-src/pages/jobs.js](../../LibeRation/inst/workbench-src/pages/jobs.js) | new | 180 |
| [inst/workbench-src/projects/tree.js](../../LibeRation/inst/workbench-src/projects/tree.js) | new | 183 |
| [inst/workbench-src/reports/designer.js](../../LibeRation/inst/workbench-src/reports/designer.js) | new | 100 |
| [inst/workbench-src/results/panel.js](../../LibeRation/inst/workbench-src/results/panel.js) | new | 47 |
| [inst/workbench-src/shell.js](../../LibeRation/inst/workbench-src/shell.js) | new | 46 |
| [inst/workbench-src/state/workbench-patch.js](../../LibeRation/inst/workbench-src/state/workbench-patch.js) | new | 32 |
| [inst/workbench-src/transport/shiny.js](../../LibeRation/inst/workbench-src/transport/shiny.js) | new | 14 |
| [inst/workbench-src/transport/workbench-patch.js](../../LibeRation/inst/workbench-src/transport/workbench-patch.js) | new | 24 |
| [src/native_event_column.h](../../LibeRation/src/native_event_column.h) | new | 55 |
| [src/native_numeric_view.h](../../LibeRation/src/native_numeric_view.h) | new | 32 |
| [src/native_optimizer.cpp](../../LibeRation/src/native_optimizer.cpp) | 233 | 80 |
| [src/native_optimizer_api.h](../../LibeRation/src/native_optimizer_api.h) | 25 | 21 |
| [src/native_optimizer_core.cpp](../../LibeRation/src/native_optimizer_core.cpp) | new | 187 |
| [src/native_optimizer_core.h](../../LibeRation/src/native_optimizer_core.h) | new | 38 |
| [src/pk_engine.cpp](../../LibeRation/src/pk_engine.cpp) | 2824 | 877 |
| [src/pk_engine_bayes_coordinator.h](../../LibeRation/src/pk_engine_bayes_coordinator.h) | new | 638 |
| [src/pk_engine_data_r.h](../../LibeRation/src/pk_engine_data_r.h) | new | 368 |
| [src/pk_engine_diagnostics_r.h](../../LibeRation/src/pk_engine_diagnostics_r.h) | new | 100 |
| [src/pk_engine_eta_optimizer.h](../../LibeRation/src/pk_engine_eta_optimizer.h) | new | 327 |
| [src/pk_engine_eta_optimizer_r.h](../../LibeRation/src/pk_engine_eta_optimizer_r.h) | new | 26 |
| [src/pk_engine_event_data.h](../../LibeRation/src/pk_engine_event_data.h) | 451 | 440 |
| [src/pk_engine_laplace_proposal.h](../../LibeRation/src/pk_engine_laplace_proposal.h) | new | 175 |
| [src/pk_engine_model_engine.h](../../LibeRation/src/pk_engine_model_engine.h) | 770 | 220 |
| [src/pk_engine_model_r.h](../../LibeRation/src/pk_engine_model_r.h) | new | 567 |
| [src/pk_engine_nonparametric.h](../../LibeRation/src/pk_engine_nonparametric.h) | new | 278 |
| [src/pk_engine_nonparametric_r.h](../../LibeRation/src/pk_engine_nonparametric_r.h) | new | 60 |
| [src/pk_engine_objective_r.h](../../LibeRation/src/pk_engine_objective_r.h) | new | 1197 |
| [src/pk_engine_objective_tape.h](../../LibeRation/src/pk_engine_objective_tape.h) | 340 | 268 |
| [src/pk_engine_population.h](../../LibeRation/src/pk_engine_population.h) | 2075 | 1577 |
| [src/pk_engine_population_config_r.h](../../LibeRation/src/pk_engine_population_config_r.h) | new | 127 |
| [src/pk_engine_population_contract.h](../../LibeRation/src/pk_engine_population_contract.h) | new | 85 |
| [src/pk_engine_population_r.h](../../LibeRation/src/pk_engine_population_r.h) | new | 74 |
| [src/pk_engine_quadrature.h](../../LibeRation/src/pk_engine_quadrature.h) | 367 | 364 |
| [src/pk_engine_quadrature_kernel.h](../../LibeRation/src/pk_engine_quadrature_kernel.h) | new | 152 |
| [src/pk_engine_r_api.h](../../LibeRation/src/pk_engine_r_api.h) | new | 454 |
| [src/pk_engine_saem_context.h](../../LibeRation/src/pk_engine_saem_context.h) | 167 | 169 |
| [src/pk_engine_simulation_r.h](../../LibeRation/src/pk_engine_simulation_r.h) | new | 124 |
| [src/pk_engine_state_space.h](../../LibeRation/src/pk_engine_state_space.h) | 902 | 829 |
| [src/pk_engine_stochastic_config_r.h](../../LibeRation/src/pk_engine_stochastic_config_r.h) | new | 95 |
| [src/pk_engine_stochastic_eta_context.h](../../LibeRation/src/pk_engine_stochastic_eta_context.h) | 2011 | 991 |
| [src/pk_engine_stochastic_r.h](../../LibeRation/src/pk_engine_stochastic_r.h) | new | 551 |
| [src/pk_engine_stochastic_support.h](../../LibeRation/src/pk_engine_stochastic_support.h) | 715 | 508 |
| [src/pk_engine_stochastic_transitions.h](../../LibeRation/src/pk_engine_stochastic_transitions.h) | new | 280 |
| [src/pk_engine_subject_pool.h](../../LibeRation/src/pk_engine_subject_pool.h) | new | 165 |
| [src/pk_engine_tape_state.h](../../LibeRation/src/pk_engine_tape_state.h) | new | 75 |
| [src/pk_engine_weighted_eta_context.h](../../LibeRation/src/pk_engine_weighted_eta_context.h) | 1347 | 1045 |
| [src/pk_engine_weighted_support.h](../../LibeRation/src/pk_engine_weighted_support.h) | new | 379 |
| [src/r_subject_execution_lease.h](../../LibeRation/src/r_subject_execution_lease.h) | new | 44 |

## LibeRties

| Source | Before | After |
| --- | ---: | ---: |
| [R/admin-service.R](../../LibeRties/R/admin-service.R) | new | 79 |
| [R/admin.R](../../LibeRties/R/admin.R) | 601 | 559 |
| [R/executor-runtime.R](../../LibeRties/R/executor-runtime.R) | new | 117 |
| [R/http-request-policy.R](../../LibeRties/R/http-request-policy.R) | new | 117 |
| [R/http-server.R](../../LibeRties/R/http-server.R) | new | 146 |
| [R/identity-policy.R](../../LibeRties/R/identity-policy.R) | new | 119 |
| [R/identity-repository.R](../../LibeRties/R/identity-repository.R) | new | 46 |
| [R/identity-users.R](../../LibeRties/R/identity-users.R) | new | 185 |
| [R/job-lifecycle.R](../../LibeRties/R/job-lifecycle.R) | new | 36 |
| [R/job-repository.R](../../LibeRties/R/job-repository.R) | 166 | 173 |
| [R/queue.R](../../LibeRties/R/queue.R) | 598 | 538 |
| [R/remote.R](../../LibeRties/R/remote.R) | 400 | 149 |
| [R/server.R](../../LibeRties/R/server.R) | 514 | 178 |
| [R/worker.R](../../LibeRties/R/worker.R) | 101 | 100 |

## LibeRality

| Source | Before | After |
| --- | ---: | ---: |
| [R/application-design-operations.R](../../LibeRality/R/application-design-operations.R) | new | 153 |
| [R/application-design-session.R](../../LibeRality/R/application-design-session.R) | new | 274 |
| [R/application-execute.R](../../LibeRality/R/application-execute.R) | new | 27 |
| [R/application-model-selection.R](../../LibeRality/R/application-model-selection.R) | new | 76 |
| [R/application-repository.R](../../LibeRality/R/application-repository.R) | new | 15 |
| [R/design-commands.R](../../LibeRality/R/design-commands.R) | new | 256 |
| [R/design-model-compatibility.R](../../LibeRality/R/design-model-compatibility.R) | new | 146 |
| [R/design-model-edit.R](../../LibeRality/R/design-model-edit.R) | new | 133 |
| [R/gui-async.R](../../LibeRality/R/gui-async.R) | 25 | 3 |
| `R/gui-design-editors.R` (removed in R06 follow-up) | 255 | 15 |
| `R/gui-model-editor.R` (removed in R06 follow-up) | 132 | 5 |
| [R/gui.R](../../LibeRality/R/gui.R) | 599 | 190 |
| [R/model-browser.R](../../LibeRality/R/model-browser.R) | 540 | 201 |
| [R/model-catalogue-repository.R](../../LibeRality/R/model-catalogue-repository.R) | new | 194 |
| [inst/workbench-src/components/charts.js](../../LibeRality/inst/workbench-src/components/charts.js) | new | 54 |
| [inst/workbench-src/components/primitives.js](../../LibeRality/inst/workbench-src/components/primitives.js) | new | 47 |
| [inst/workbench-src/constraints/details.js](../../LibeRality/inst/workbench-src/constraints/details.js) | new | 15 |
| [inst/workbench-src/core/hooks.js](../../LibeRality/inst/workbench-src/core/hooks.js) | new | 44 |
| [inst/workbench-src/core/theme.js](../../LibeRality/inst/workbench-src/core/theme.js) | new | 11 |
| [inst/workbench-src/core/values.js](../../LibeRality/inst/workbench-src/core/values.js) | new | 16 |
| [inst/workbench-src/design/editors.js](../../LibeRality/inst/workbench-src/design/editors.js) | new | 244 |
| [inst/workbench-src/design/versions.js](../../LibeRality/inst/workbench-src/design/versions.js) | new | 220 |
| [inst/workbench-src/execution/dialogs.js](../../LibeRality/inst/workbench-src/execution/dialogs.js) | new | 54 |
| [inst/workbench-src/host.js](../../LibeRality/inst/workbench-src/host.js) | new | 3 |
| [inst/workbench-src/index.js](../../LibeRality/inst/workbench-src/index.js) | new | 22 |
| [inst/workbench-src/legacy-shell.js](../../LibeRality/inst/workbench-src/legacy-shell.js) | new | 63 |
| [inst/workbench-src/models/browser.js](../../LibeRality/inst/workbench-src/models/browser.js) | new | 251 |
| [inst/workbench-src/objectives/criterion.js](../../LibeRality/inst/workbench-src/objectives/criterion.js) | new | 42 |
| [inst/workbench-src/shell.js](../../LibeRality/inst/workbench-src/shell.js) | new | 292 |
| [inst/workbench-src/transport/shiny.js](../../LibeRality/inst/workbench-src/transport/shiny.js) | new | 17 |

## LibeRator

| Source | Before | After |
| --- | ---: | ---: |
| [R/application-evidence.R](../../LibeRator/R/application-evidence.R) | new | 265 |
| [R/application-execute.R](../../LibeRator/R/application-execute.R) | new | 39 |
| [R/application-repository.R](../../LibeRator/R/application-repository.R) | new | 15 |
| [R/application-therapy.R](../../LibeRator/R/application-therapy.R) | new | 767 |
| [R/application-workflow.R](../../LibeRator/R/application-workflow.R) | new | 291 |
| [R/endpoint-catalogue.R](../../LibeRator/R/endpoint-catalogue.R) | new | 150 |
| [R/endpoint-editor.R](../../LibeRator/R/endpoint-editor.R) | new | 441 |
| [R/endpoint-evaluation.R](../../LibeRator/R/endpoint-evaluation.R) | new | 410 |
| [R/endpoint-outcomes.R](../../LibeRator/R/endpoint-outcomes.R) | new | 157 |
| [R/endpoint-repository.R](../../LibeRator/R/endpoint-repository.R) | new | 74 |
| [R/endpoints.R](../../LibeRator/R/endpoints.R) | 1816 | 584 |
| [R/gui-async.R](../../LibeRator/R/gui-async.R) | 36 | 3 |
| [R/gui-model-library.R](../../LibeRator/R/gui-model-library.R) | 134 | 92 |
| [R/gui-widget.R](../../LibeRator/R/gui-widget.R) | 591 | 114 |
| [R/gui.R](../../LibeRator/R/gui.R) | 1578 | 351 |
| [R/model-template-commands.R](../../LibeRator/R/model-template-commands.R) | new | 42 |
| [R/patient-repository.R](../../LibeRator/R/patient-repository.R) | new | 318 |
| [R/patient.R](../../LibeRator/R/patient.R) | 836 | 531 |
| [R/workbench-projection.R](../../LibeRator/R/workbench-projection.R) | new | 522 |
| [inst/workbench-src/assessment/dialogs.js](../../LibeRator/inst/workbench-src/assessment/dialogs.js) | new | 42 |
| [inst/workbench-src/components/primitives.js](../../LibeRator/inst/workbench-src/components/primitives.js) | new | 38 |
| [inst/workbench-src/components/readiness.js](../../LibeRator/inst/workbench-src/components/readiness.js) | new | 40 |
| [inst/workbench-src/components/sidebar.js](../../LibeRator/inst/workbench-src/components/sidebar.js) | new | 20 |
| [inst/workbench-src/core/hooks.js](../../LibeRator/inst/workbench-src/core/hooks.js) | new | 26 |
| [inst/workbench-src/core/theme.js](../../LibeRator/inst/workbench-src/core/theme.js) | new | 11 |
| [inst/workbench-src/core/values.js](../../LibeRator/inst/workbench-src/core/values.js) | new | 11 |
| [inst/workbench-src/endpoints/dialogs.js](../../LibeRator/inst/workbench-src/endpoints/dialogs.js) | new | 88 |
| [inst/workbench-src/evidence/dialogs.js](../../LibeRator/inst/workbench-src/evidence/dialogs.js) | new | 59 |
| [inst/workbench-src/evidence/views.js](../../LibeRator/inst/workbench-src/evidence/views.js) | new | 39 |
| [inst/workbench-src/host.js](../../LibeRator/inst/workbench-src/host.js) | new | 3 |
| [inst/workbench-src/index.js](../../LibeRator/inst/workbench-src/index.js) | new | 22 |
| [inst/workbench-src/individualisation/views.js](../../LibeRator/inst/workbench-src/individualisation/views.js) | new | 78 |
| [inst/workbench-src/models/dialogs.js](../../LibeRator/inst/workbench-src/models/dialogs.js) | new | 63 |
| [inst/workbench-src/patient/dialogs.js](../../LibeRator/inst/workbench-src/patient/dialogs.js) | new | 36 |
| [inst/workbench-src/prediction/views.js](../../LibeRator/inst/workbench-src/prediction/views.js) | new | 96 |
| [inst/workbench-src/regimens/views.js](../../LibeRator/inst/workbench-src/regimens/views.js) | new | 35 |
| [inst/workbench-src/shell.js](../../LibeRator/inst/workbench-src/shell.js) | new | 52 |
| [inst/workbench-src/transport/shiny.js](../../LibeRator/inst/workbench-src/transport/shiny.js) | new | 10 |

## LibeRary

| Source | Before | After |
| --- | ---: | ---: |
| [R/catalog-revision-repository.R](../../LibeRary/R/catalog-revision-repository.R) | new | 122 |
| [R/ingest-article-service.R](../../LibeRary/R/ingest-article-service.R) | new | 154 |
| [R/ingest-artifact-repository.R](../../LibeRary/R/ingest-artifact-repository.R) | new | 28 |
| [R/ingest-catalog.R](../../LibeRary/R/ingest-catalog.R) | 631 | 210 |
| [R/ingest-command-service.R](../../LibeRary/R/ingest-command-service.R) | new | 140 |
| [R/ingest-deliberative.R](../../LibeRary/R/ingest-deliberative.R) | 1111 | 685 |
| [R/ingest-evidence-ledger.R](../../LibeRary/R/ingest-evidence-ledger.R) | new | 350 |
| [R/ingest-gui-job.R](../../LibeRary/R/ingest-gui-job.R) | 240 | 124 |
| [R/ingest-model-conversion.R](../../LibeRary/R/ingest-model-conversion.R) | new | 322 |
| [R/ingest-process.R](../../LibeRary/R/ingest-process.R) | 219 | 85 |
| [R/ingest-session-service.R](../../LibeRary/R/ingest-session-service.R) | new | 106 |
| [R/ingest-stage-repository.R](../../LibeRary/R/ingest-stage-repository.R) | new | 23 |
| [R/ingest-stage-runner.R](../../LibeRary/R/ingest-stage-runner.R) | new | 73 |
| [R/library-detail-service.R](../../LibeRary/R/library-detail-service.R) | new | 37 |
| [R/library-shiny-detail.R](../../LibeRary/R/library-shiny-detail.R) | 218 | 209 |

## Native textual include order

These fragments are evaluated in this order inside `namespace liberation`.
The standalone native/R ownership headers included before the namespace retain
their independent header conventions.

| Position | Fragment |
| ---: | --- |
| 1 | [pk_engine_support.h](../../LibeRation/src/pk_engine_support.h) |
| 2 | [pk_engine_advan_topology.h](../../LibeRation/src/pk_engine_advan_topology.h) |
| 3 | [pk_engine_model_engine.h](../../LibeRation/src/pk_engine_model_engine.h) |
| 4 | [pk_engine_model_r.h](../../LibeRation/src/pk_engine_model_r.h) |
| 5 | [pk_engine_event_data.h](../../LibeRation/src/pk_engine_event_data.h) |
| 6 | [pk_engine_model_evaluation.h](../../LibeRation/src/pk_engine_model_evaluation.h) |
| 7 | [pk_engine_differential_systems.h](../../LibeRation/src/pk_engine_differential_systems.h) |
| 8 | [pk_engine_ad_propagation.h](../../LibeRation/src/pk_engine_ad_propagation.h) |
| 9 | [pk_engine_tape_state.h](../../LibeRation/src/pk_engine_tape_state.h) |
| 10 | [pk_engine_objective_tape.h](../../LibeRation/src/pk_engine_objective_tape.h) |
| 11 | [pk_engine_residual_models.h](../../LibeRation/src/pk_engine_residual_models.h) |
| 12 | [pk_engine_fo_marginal.h](../../LibeRation/src/pk_engine_fo_marginal.h) |
| 13 | [pk_engine_conditional.h](../../LibeRation/src/pk_engine_conditional.h) |
| 14 | [pk_engine_eta_optimizer.h](../../LibeRation/src/pk_engine_eta_optimizer.h) |
| 15 | [pk_engine_eta_optimizer_r.h](../../LibeRation/src/pk_engine_eta_optimizer_r.h) |
| 16 | [pk_engine_population_contract.h](../../LibeRation/src/pk_engine_population_contract.h) |
| 17 | [pk_engine_population_config_r.h](../../LibeRation/src/pk_engine_population_config_r.h) |
| 18 | [pk_engine_population.h](../../LibeRation/src/pk_engine_population.h) |
| 19 | [pk_engine_stochastic_support.h](../../LibeRation/src/pk_engine_stochastic_support.h) |
| 20 | [pk_engine_stochastic_config_r.h](../../LibeRation/src/pk_engine_stochastic_config_r.h) |
| 21 | [pk_engine_subject_pool.h](../../LibeRation/src/pk_engine_subject_pool.h) |
| 22 | [pk_engine_stochastic_eta_context.h](../../LibeRation/src/pk_engine_stochastic_eta_context.h) |
| 23 | [pk_engine_stochastic_transitions.h](../../LibeRation/src/pk_engine_stochastic_transitions.h) |
| 24 | [pk_engine_laplace_proposal.h](../../LibeRation/src/pk_engine_laplace_proposal.h) |
| 25 | [pk_engine_bayes_coordinator.h](../../LibeRation/src/pk_engine_bayes_coordinator.h) |
| 26 | [pk_engine_quadrature_kernel.h](../../LibeRation/src/pk_engine_quadrature_kernel.h) |
| 27 | [pk_engine_quadrature.h](../../LibeRation/src/pk_engine_quadrature.h) |
| 28 | [pk_engine_saem_context.h](../../LibeRation/src/pk_engine_saem_context.h) |
| 29 | [pk_engine_weighted_support.h](../../LibeRation/src/pk_engine_weighted_support.h) |
| 30 | [pk_engine_weighted_eta_context.h](../../LibeRation/src/pk_engine_weighted_eta_context.h) |
| 31 | [pk_engine_saem.h](../../LibeRation/src/pk_engine_saem.h) |
| 32 | [pk_engine_state_space.h](../../LibeRation/src/pk_engine_state_space.h) |
| 33 | [hmc_sampler.h](../../LibeRation/src/hmc_sampler.h) |
| 34 | [pk_engine_population_r.h](../../LibeRation/src/pk_engine_population_r.h) |
| 35 | [pk_engine_r_api.h](../../LibeRation/src/pk_engine_r_api.h) |
| 36 | [pk_engine_data_r.h](../../LibeRation/src/pk_engine_data_r.h) |
| 37 | [pk_engine_simulation_r.h](../../LibeRation/src/pk_engine_simulation_r.h) |
| 38 | [pk_engine_objective_r.h](../../LibeRation/src/pk_engine_objective_r.h) |
| 39 | [pk_engine_stochastic_r.h](../../LibeRation/src/pk_engine_stochastic_r.h) |
| 40 | [pk_engine_nonparametric.h](../../LibeRation/src/pk_engine_nonparametric.h) |
| 41 | [pk_engine_nonparametric_r.h](../../LibeRation/src/pk_engine_nonparametric_r.h) |
| 42 | [pk_engine_diagnostics_r.h](../../LibeRation/src/pk_engine_diagnostics_r.h) |
