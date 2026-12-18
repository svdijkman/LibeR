# Target architecture and migration

## Goals and dependency direction

Preserve the public six-package ecosystem, persisted formats, numerical methods
and both `nonmem_compatibility` and `liber_optimized` paths. Introduce enforceable
internal boundaries instead of dividing large files by length.

1. **Contracts:** validated model/parameter/event/data representations, typed
   commands and versioned result/job records; no UI or transport concerns.
2. **Numerical foundations:** IR evaluation, AD, linear algebra, propagation and
   solvers. R parsing/object retention belongs in adapters, not pure evaluation.
3. **Objective services:** likelihoods, conditional modes, tape lifetime,
   weighted support, proposal/evaluation operations and derivatives.
4. **Estimator orchestration:** explicit method identity and numerical policy;
   reuse shared kernels without merging distinct estimators into one algorithm.
5. **Application services:** project/model/run/diagnostic/report/patient/design
   operations using explicit repository and execution interfaces.
6. **Infrastructure adapters:** durable repositories, executors, HTTP/SSH and R
   interoperability. Preserve authentication, tenant isolation, checksums,
   idempotency, lock ordering and recovery semantics.
7. **Presentation adapters:** React components, Shiny bindings and view models;
   invoke application operations rather than owning their implementations.

Layers describe responsibilities, not necessarily separate R packages or runtime
objects. No per-observation virtual dispatch or extra data copies are introduced
to satisfy an aesthetic layering rule. Template implementations may share a
translation unit when beneficial. An adapter may depend on a service; a service
must not import its adapter. Avoid generic `common`/`manager` dumping grounds.

## Ownership and state

- Model/compiled-program definitions are immutable once validated.
- Each fit owns mutable estimator state; each concurrent evaluation owns its
  permitted tape/work buffers. No shared mutable tape is made thread-safe by
  merely moving it to another file.
- Application selection state belongs to the session. Durable run state belongs
  to the repository. Workers own execution state; UI patches are projections.
- Submission identity survives an ambiguous response and is persisted before
  sending. Retries reuse the original key and immutable job envelope.
- Async results need explicit request/selection revision and cleanup rules.
  Migration preserves the existing protocol until a versioned change is tested.

## Initial implementation slices

These slices can be migrated independently after baseline capture; they do not
pretend to complete every area in the ecosystem.

| Slice | Boundary introduced | Preserved behavior | Acceptance |
| --- | --- | --- | --- |
| Native program | Native IR/evaluator versus R conversion/tape interoperability | Existing header facade, R API, arithmetic and AD behavior | Standalone native compile, adapter tests, estimator bit identity |
| Run submission | Headless submission service with repository/state/clock ports versus Shiny controller | Write-before-send, idempotency, retries, acknowledgement and event protocol | Contract tests and existing GUI/recovery tests without a browser |
| Job persistence | Root-bound job repository versus queue lifecycle/executor coordinator | Tenant validation, locks, quotas, claims and verified results | Headless repository tests, queue parity and integration |

## Subsequent migrations (tracked, not implicitly complete)

1. Extend native ownership boundaries to subject-data stores, tape pools and
   immutable compiled model configuration. Separate policy selection from work
   storage while retaining fused execution.
2. Migrate objective/estimator services one complete path at a time: deterministic
   objectives, then shared weighted support and stochastic proposal operations.
   Keep method-specific transition logic recognizable and policy-tested.
3. Extract model editing, diagnostic generation, report/AI evidence and selection
   application services. Establish authoritative session state and async revision
   rules before replacing the broad controller.
4. Introduce reproducibly built frontend source modules with explicit imports,
   components, state reducers and transport/AI adapters. Merely concatenating
   fragments with unrestricted shared scope is not the target architecture.
5. Extract durable job-state transitions and executor protocols; separate HTTP
   client/server/authentication and admin presentation without weakening policy.
6. Apply proven patterns to LibeRality, LibeRator and LibeRary. Introduce a shared
   runtime package only if dependency direction and independent installation
   justify it; retain checked canonical generated sources otherwise.

## Migration rules and completion gates

- Public/internal compatibility facades are temporary migration aids, not a
  permanent second implementation. State their consumers and retirement criteria.
- Preserve operation order for pure refactors. Require bit identity on the
  captured fixed-toolchain fixtures; separately test derivatives, events,
  covariance, numerical policy, recovery and error behavior as applicable.
- Broaden fixture coverage before changing solver/objective/estimator semantics.
  Do not reinterpret a regression pass as external validation.
- Keep clear defect fixes separately identified with a failing regression test.
  Defer optional performance/features to `IMPROVEMENT-BACKLOG.md`.
- Check package load/build/tests, inter-package workers, architecture dependency
  rules and generated assets. Do not run browser-based checks without a reliable
  replacement for the previously hanging harness.
- Measure performance before claiming speed gains; avoid replacing established
  statistical algorithms in the name of architectural simplification.
- A slice is complete only when callers use the new boundary, its contracts are
  independently tested, behavior is checked, and old implementation duplication
  is removed (or a named compatibility facade is deliberately retained).

Progress and exact evidence are recorded in `IMPLEMENTATION-STATUS.md`.
The implemented file/ownership map is in `MIGRATED-BOUNDARIES.md`.
The complete source-to-service migration map across all six packages is in
`REMAINING-MIGRATION-MAP.md`. The original application and native boundaries
are summarized in `CONTINUATION-REPORT.md`. Independent review follow-ups
are tracked in `REVIEW-FOLLOWUP-2026-12-11.md`. See
[the improvement register](IMPROVEMENT-BACKLOG.md) for the current
stochastic execution boundary and other subsequent changes.

## Reproducible checks

- `Rscript tools/architecture-inventory.R [output.json]` inventories owned source
  files, package dependencies and explicit namespace/include references. Dynamic
  R lookup and implicit textual-include dependencies still require review.
- `Rscript tools/architecture-check.R` rejects forbidden adapter dependencies in
  migrated services/repositories and reverse native-to-R includes.
- `Rscript tools/architecture-service-check.R` enforces library/server boundaries;
  `Rscript tools/architecture-application-check.R` enforces application,
  repository and pure-projection dependencies. They share a parsed-R scanner.
- `npm ci --ignore-scripts`, `npm run check` and `npm test` in `tools/frontend`
  verify locked workbench builds and headless source/render/transport contracts.
  Node is a development requirement only; package users load committed bundles.
- `Rscript tools/native-program-check.R` builds two standalone C++17 executables
  using LibeRtAD's include tree and LibeRation's native source interfaces, without
  R/Rcpp include or link flags. Compiler dependency files enforce coverage of
  all 15 claimed independent files. Tests cover evaluation, derivatives, input
  validation and native subject-pool execution; `-O2 -pthread` is used without
  `-DNDEBUG`, so acceptance assertions remain active.
- `Rscript tools/refactor-gate-check.R` tests the verifier itself against incomplete
  and corrupted evidence and wrong-library selection.
- `Rscript tools/architecture-regression-check.R --library=<exact-library>` runs
  focused installed service/repository/lifetime and existing queue/GUI contracts
  without browser automation. It does not replace full CI.
- `Rscript tools/refactor-bit-identity.R --action=compare --library=<exact-library>
  --baseline=<captured-file>` compares all 22 results with the original baseline.
  Both LibeRtAD and LibeRation must be installed in that verification library;
  namespace paths are checked to reject accidentally preloaded versions.
- `Rscript tools/ci-check.R` includes the architecture guards, generated-source
  checks and full six-package CRAN-style checks. Browser tests remain opt-in.
  An explicit `--packages=LibeRation` (or comma-separated known package names)
  reruns those same gates for a selected subset after a local correction; it is
  clearly reported as a partial check and does not replace ecosystem CI.
- `Rscript tools/integration-check.R` exercises cross-package contracts and a
  real worker, not only mocks.

The static guards deliberately cover migrated boundaries, not the entire legacy
implementation. Expand the guards with each migration rather than grandfathering
new violations into an ever-growing allowlist.
