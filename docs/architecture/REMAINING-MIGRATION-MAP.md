# Migration map (initially remaining; implemented in continuation)

This records the concrete continuation of the target architecture, based on
source inspection rather than file length. The rows below were outstanding after
the initial tranche and are now implemented; see `CONTINUATION-REPORT.md` for
ownership and deliberate retained coupling, and `IMPLEMENTATION-STATUS.md` for
verification status. Existing algorithms, schemas and public functions remain
the contract. The original target/acceptance wording is retained for traceability.

## Numerical foundations and estimation

| Existing source | Target responsibility | Required acceptance evidence |
| --- | --- | --- |
| `LibeRation/src/pk_engine_model_engine.h`, `pk_engine_model_evaluation.h` | Validated native compiled-model configuration versus R model parsing/input binding | Model-contract and PRED-mode round trips, all ADVANs, unchanged defaults/indexing/output bindings |
| `pk_engine_event_data.h`, `execution_contract.h`, `R/estimation-context.R` | Read-only native column/range contract, distinct R-backed and owned-native adapters | No-copy view parity, NA/integer/logical/ALTREP cases, ADDL and ID remapping, real parallel evaluation |
| `pk_engine_objective_tape.h`, population/FO/conditional recorders; `LibeRtAD/src/ad_engine.cpp` | Tape lifecycle and derivative execution versus R pointer conversion/result formatting | Domain/lifetime, retaping/path guards, sparse-cache invalidation, value/gradient/Hessian parity |
| `pk_engine_population.h`, native optimizer/population API, `R/estimation-optimizer.R`, `estimation-fit.R` | Typed objective/configuration/state contract; optimizer adapters; fit-result assembly | Both-policy bit identity, covariance, boundary/warm-start tests; unchanged core-time boundary |
| `pk_engine_weighted_eta_context.h`, `pk_engine_saem.h`, R stochastic shared/SAEM helpers | Native weighted support installation, expectation and sufficient-statistic service, separate from method schedules | Exact support ordering and reductions, IMP/ITS/SAEM fidelity, reduced-tape invalidation and ODE fallback |
| `pk_engine_stochastic_eta_context.h`, `pk_engine_stochastic_support.h`, quadrature/HMC code | Native proposal/transition operations versus method-specific adaptation and R formatting | Seeded transition traces; MU/IOV/correlated ETA/ODE; fused/threaded/reference parity |
| `pk_engine.cpp`, population API currently at end of `pk_engine_state_space.h` | Thin entrypoints grouped by stable implementation interface; move misplaced population API out of state-space ownership | Unchanged exports/generated registration, installed integration, retain one heavy template translation unit initially |

Retain algorithmic couplings: event ordering with propagation, conditional modes
with curvature chain-rule logic, support storage with cache invalidation, and
complete fused sampler transitions. Do not introduce per-subject R callbacks or
merge estimators merely because they use similar buffers. `PopulationObjective`
already retains R owners through its creation API's `keepers` attribute; preserve
that protection. Extend lifetime tests to nested GQ/population handles and actual
parallel/ODE-retaping paths rather than assuming identical ownership everywhere.

## LibeRation application and frontend

Original target (now implemented; retained here as the acceptance contract):

The submission and result-import services are migrated. Next isolate model-edit,
diagnostic, report-evidence and selection operations from `zzz-gui-app.R`, with
explicit session-revision and persistence ports. Saved data/plot laziness and
Open-run/recovery behavior are acceptance criteria, not optional UI polish.

`inst/htmlwidgets/liberWorkbench.js` should become reproducibly built source
modules with explicit imports. Useful module groups are:

- transport and patch reduction (including run identity and cleanup);
- shared display primitives and modal/focus lifecycle;
- model editor and diagram domain operations;
- project/run tree and job/remote-configuration views;
- diagnostics/chart views and data-exploration transformations;
- AI provider lifecycle, prompt budgeting, help and report composition.

Keep the widget name, Shiny event protocol, CSS classes, global design-system
contract and consent/network restrictions unchanged. Define tests for reducers,
mount/unmount cleanup, source-build reproducibility and payload equivalence before
migrating components. A list of concatenated files sharing one unrestricted scope
does not satisfy this target. The browser harness remains excluded until its
hangs are addressed separately.

## LibeRality

| Existing source | Target responsibility | Acceptance |
| --- | --- | --- |
| `R/gui.R`, `gui-design-editors.R` | Design-session edit/save/switch service over existing version repository | Dirty/save/discard safeguards, criterion restoration, revision/hash invariants |
| `model-browser.R`, `gui-model-editor.R`, model GUI branches | Model-selection/application service with catalogue/resolution ports | Built-in/LibeRation/LibeRary/control-stream inputs, preview/apply, scenario/FIM invalidation and provenance |
| Calculation branches and `gui-async.R` | Request preparation, execution and revision-aware result acceptance | Every argument forwarded, stale-result rejection, cancellation and numerical equivalence |

Reuse LibeRation's model-update functionality; do not create a second model
compiler/editor domain. The simulation seed omission is separately fixed as E07.

## LibeRator

| Existing source | Target responsibility | Acceptance |
| --- | --- | --- |
| Therapy/endpoint/model branches in `R/gui.R`, `model-selection.R` | Patient-therapy application service; scoring remains domain logic | Patient/drug isolation, endpoint history, exact model version/hash, acknowledgement and no-suitable-model behavior |
| Evidence branches in `gui.R`, ledger functions in `patient.R` | Evidence-command service over existing immutable ledger operations | Medication/analyte restrictions, SS validation, correction lineage, audit/save ordering and revision conflicts |
| Assessment/regimen/prediction branches and `gui-async.R` | Clinical-workflow request/acceptance contract keyed by patient, drug, evidence revision and assessment | Argument forwarding, stale result rejection, multi-drug identity, persistence before display |
| `endpoints.R` | Endpoint validation/evaluation domain, preset catalogue, editor mapping and encrypted registry adapter | Identical scoring; editable template round trips; immutable patient-specific versions |
| Persistence/archive functions in `patient.R` | Patient repository distinct from pure evidence/medication transformations | Encryption/integrity, optimistic revision checks, archive hydration and deletion/audit behavior |
| `gui-widget.R` | Workspace query/read model versus pure presentation projection | Serialized payload equivalence, medication-scoped history/readiness, no hidden I/O during pure projection |

Preserve security and current research-use notices. This architecture work does
not establish clinical validation. E08-E10 are narrow existing workflow defects,
not changes to pharmacometric algorithms or therapeutic-target policies.

## LibeRary

| Existing source | Target responsibility | Acceptance |
| --- | --- | --- |
| `inst/shiny-ingest/app.R`, `R/ingest-gui-job.R` | Immutable ingest command/configuration and job-session service | Source/installed bootstrap, one-running-job restriction, stop acknowledgement, two progress bars, completion/catalogue refresh and credential privacy |
| `ingest-process.R::process_one`, `ingest-docling.R`, `ingest-dual.R` | Article preparation/extraction/decision/publication contract and artifact repository; batch coordinator above it | Source/pipeline fingerprints, resume eligibility, triage order, unavailable lane versus no-model decision, continue-on-error and publication fault injection |
| `ingest-deliberative.R`, `llm-provider.R` | Pure evidence-ledger/binding transformations; provider/cache stage runner | Claim IDs, unresolved questions, synthesis binding, cache invalidation, remote-content consent and extraction-model independence |
| `library-catalog.R`, `ingest-catalog.R`, `clinical-qualification.R`, both catalogue GUIs | Conversion versus revision publication repository; shared entry-detail read model | Units/variance conversion, archives/upgrades, exact qualification bindings, lock/rollback behavior and public LibeRation imports |

Do not combine extraction with prompt/model changes. Fault-inject decision-written
but publication-failed recovery before changing resume semantics. The inspected
cross-package calls already mostly use public APIs; package-internal
`getFromNamespace` use is not evidence of a private cross-package dependency.

## LibeRties

| Existing source | Target responsibility | Acceptance |
| --- | --- | --- |
| Registry/authentication part of `R/server.R`, `audit.R`, `security.R` | Root-bound identity repository versus authorization decisions | Token hashes/constant-time compare/expiry/scopes, rotation, quotas, lock order and audit events |
| `remote.R`, `wire.R` | HTTP server adapter, HTTP client adapter and request policy around shared immutable wire codecs | Existing v1 routes and wire v2 schemas, typed non-executable payloads, size/depth limits, 17-digit numbers, idempotency and TLS/isolation preflight |
| `queue.R`, `worker.R` | Explicit guarded claim/start/publish/cancel/account/recover lifecycle operations | Queue/worker races, PID identity, pending/unknown scheduler state, quotas and completed-result authority |
| `admin.R` | Admin operation/read-model service versus Shiny authentication/session and presentation | Auth before mutations, throttle/idle logout, bounded logs, active-tab polling and selection consistency |

Listing currently polls/starts work; do not silently make it read-only. Executor
acceptance-to-provenance crash recovery needs its own idempotency/fault-injection
design. Do not claim exactly-once external launch from the new runtime port.

## Cross-package implementation rules

Canonical runtime sources remain `tools/shared/liber-durability.R`,
`liber-paths.R`, `liber-async.R`, and GUI assets under `tools/shared/gui/`.
Generated copies must be regenerated, not edited independently. A new shared
runtime package is a separate dependency/deployment decision, not an automatic
consequence of seeing duplicate generated files.

For each migration: characterize the complete workflow, introduce one owned
interface, migrate callers, test stale/failure/cleanup behavior, preserve seeded
numerics, then remove the old implementation. Keep defect corrections and
optional optimizations separately recorded.
