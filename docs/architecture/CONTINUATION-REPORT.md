# Ecosystem architecture migration — completion report

## Scope and preservation contract

This continuation implements the remaining map across the six tracked packages.
It is an incremental migration, not a rewrite. Public R functions, widget names,
Shiny event payloads, durable schemas, defaults, numerical policies and the
separate NONMEM-compatible/LibeR-optimised paths remain the compatibility contract.
The initial tranche and its evidence remain recorded in `IMPLEMENTATION-STATUS.md`.
Installed C++ header/source compatibility does not promise an independent binary
ABI for unrecompiled consumers: rebuild native dependants normally with the
updated headers when preparing the next release.

## Implemented boundaries

| Area | New ownership and active callers |
| --- | --- |
| LibeRtAD native execution | `program_native.hpp` and `tape_native.hpp` own R-independent evaluation, recording and derivatives; `program_r.hpp` and entrypoints convert R objects and results |
| Compiled model and subject data | Native model configuration is separate from `pk_engine_model_r.h`; read-only native column/numeric views are separate from R-backed event binding and input-root ownership |
| Objective and optimisation | Native tape state, population/control contracts, conditional-mode optimisation and BFGS result/observer contracts are separate from parsing/packing adapters |
| Weighted and stochastic estimation | Native weighted-support installation/invalidation, Laplace proposals, stochastic transitions and BAYES coordination have explicit typed inputs/results; RNG and interrupt calls are supplied through a runtime port |
| Numerical entrypoints | Grouped data/simulation/objective/stochastic/nonparametric/diagnostic R adapters implement the thin exported wrappers; misplaced population/HMC ownership is no longer under state-space |
| R estimation | Data binding, parameter maps, tape lifecycle, population adapters, conditional/FO objectives, method state/proposals, weighted support and result assembly are in responsibility-specific files; original function bodies/order are characterized |
| LibeRation application | Model edits, selection/version operations, diagnostics, report evidence, comparison execution and result acceptance are headless services using lazy repository/compiler/view ports; Shiny retains session/transport concerns |
| LibeRality | Design-session edits/save/switch, model selection, calculation requests/execution and revision-aware result acceptance have explicit services and repositories; shared LibeRation model editing is retained |
| LibeRator | Therapy, immutable evidence and clinical workflow services are separate from patient/endpoint persistence; endpoint validation/scoring, catalogue/editor mapping and pure workbench projections have distinct ownership |
| LibeRties | Identity repository/authorization, HTTP server/client/request policy, guarded job lifecycle and capability-checked admin operations are separate from presentation and executor adapters |
| LibeRary | Ingest commands/session, per-article orchestration/artifacts, evidence transformations/provider-cache execution, conversion/catalogue publication and shared detail projections have explicit boundaries |
| Frontends | Four workbenches use explicit, acyclic ES modules under `inst/workbench-src`; locked development-only tooling generates the existing installed widget scripts. Host React/reactR, CSS classes and consent restrictions are retained |

The original detailed migration map remains the row-by-row contract. Every row
now has an active implementation boundary, not merely a renamed source file.
`SOURCE-MIGRATION-INVENTORY.md` lists authored-file line counts and all 42 native
textual-include positions.

## Deliberately retained coupling

- The heavy CppAD/Eigen engine remains one translation unit. Internal textual
  include fragments remain inside `namespace liberation`, without their own
  include guards/namespaces. Their dependency order remains explicit in
  `pk_engine.cpp`; self-contained native interface headers are a separate category.
- Event order/propagation, conditional modes/curvature derivatives, support/cache
  invalidation and complete fused sampler transitions remain together where
  separation would damage numerical correctness or reintroduce R callbacks.
- R-backed data and tape external pointers retain explicit leases. Read-only
  native views do not imply ownership or eliminate required lifetime protection.
- Existing Shiny lifecycle, polling, native file dialogs and transport remain
  adapters. Services preserve original session mutation and persistence order.
- Private compatibility facades remain where existing callers/tests use them;
  they delegate rather than maintaining a second implementation. The historical
  `.lity_gui_apply_design_template` name denotes an already-pure domain helper.
- Synchronous and asynchronous comparison payloads remain distinct existing
  contracts. This refactor does not silently replace one with the other.
- Generated shared runtime/design-system copies retain their canonical sources.
  No new shared runtime package or dependency-cycle change was introduced.

## Defects and opportunities

Confirmed original defects are listed separately in `ERRORS-FIXED.md` (E01–E12).
The continuation adds pre-login admin authorization and missing-publication
article-resume repairs. The same log distinguishes refactor-induced issues caught
and corrected during verification from defects in the original software.

`IMPROVEMENT-BACKLOG.md` retains optional performance/quality work. No speed gain,
clinical qualification, exactly-once external scheduler launch or completely
transactional article publication is claimed by this structural migration.

## Verification

The final installed numerical, package, integration and architecture gates pass.
Evidence is retained under `releases/local-only/architecture-2026-12-11/`; the
original 22-fit numerical baseline was not overwritten. All 22 estimator/policy
fits are bit-identical for objective and every THETA/OMEGA/SIGMA value. Both
R-independent native executables, the six-package architecture suite, real-worker
integration and 43 frontend tests pass.

All six packages pass their CRAN-style checks, with no remaining check errors,
warnings or unexplained NOTEs. The two pre-existing allowlisted compiler NOTEs
remain. The full-run log retains the obsolete LibeRator private-helper test
failure; `continuation-ci-liberator-final.log` is the successful corrected recheck.
`IMPLEMENTATION-STATUS.md` identifies final evidence per package and skipped
optional/platform-specific tests. No NOTE allowlist was broadened.

Frontend evidence includes preserved-declaration fingerprints, explicit-import
and cycle checks, strict-mode checks, legacy render fingerprints, run-scoped
patch replay, deferred Shiny messages and mount/unmount/remount cleanup. The
headless harness is not a claim of real-browser layout or full React DOM coverage.

## Delivery boundaries

Normal user R libraries, patient/catalogue workspaces and unrelated user projects
are not changed. Package versions, release assets, GitHub and shinyapps.io are
not updated by this refactor task. Release rebuilding/publication remains a
separate operation after review of the verified source changes.
