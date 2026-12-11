# Architectural migration status

## 11 December 2026

- Architectural baseline and target design established before implementation.
- Baseline captured: 22 fixed-seed estimator/policy fits under the local toolchain.
- Native program boundary implemented: `program_native.hpp` owns validated
  evaluation, `program_r.hpp` owns R conversion and tape interoperability, and
  `program.hpp` is a compatibility facade. No evaluator arithmetic changed.
- Headless application submission boundary implemented: Shiny supplies lazy
  context-store/repository/clock/notification ports to the submission service.
- Durable queue repository boundary implemented: the queue delegates locked
  persistence and verified reads while retaining lifecycle/executor decisions.
- Architecture dependency guards, native compilation test, source inventory and
  hardened baseline verifier are wired into CI.
- First three slices checkpointed locally as `714e02a` on
  `codex/architecture-boundaries-20261211`; no publication performed.
- Second migration group implemented: explicit native execution-input ownership,
  completed-result reconciliation/import, and executor-runtime port. A separate
  locked import-idempotency correction accompanies the result service.
- Wider inspection produced four narrow GUI workflow fixes in LibeRality and
  LibeRator. They are identified separately as E07-E10, not described as pure
  moves or numerical optimizations.

## Verification evidence

Evidence directory: `releases/local-only/architecture-2026-12-11/`.

| Check | Result |
| --- | --- |
| Full six-package install in `.tmp/architecture-library` | Passed; normal user library untouched |
| Before/after estimator/policy gate | All 22 fits bit-identical (objective, THETA, OMEGA, SIGMA) |
| Standalone native program | Passed double evaluation, invalid-input checks, and CppAD value/gradient/Hessian without R/Rcpp include/link flags |
| Headless submission tests | 49 passed, no failures/warnings/skips |
| Durable repository tests | 50 passed, no failures/warnings/skips |
| Completed-result service tests | 53 assertions passed |
| Native input/tape lifetime tests | 32 assertions passed; safe old-binary failures recorded separately |
| Atomic queued-result import tests | 18 assertions passed, including deterministic interleaving and integrity/validation |
| Executor-runtime tests | 79 assertions passed, including bootstrap outside the package lexical scope |
| GUI argument forwarding / multi-drug result acceptance | 19 assertions passed |
| Final installed architecture regression runner | Passed across five affected packages; one platform-inapplicable existing isolation test skipped |
| Cross-package serialization and real worker | Passed |
| Refactor verifier negative tests | Passed; incomplete/corrupt baseline and wrong library are rejected |
| LibeRation package tests in initial CRAN-style check | 2,587 passed, no failures/warnings, 9 optional skips |
| Final LibeRation CRAN-style/NOTE-gated recheck | Passed after all ownership corrections; full test suite/vignettes/compiled-code checks pass, only the pre-existing compiler NOTE |
| Full six-package CRAN-style/NOTE-gated CI, initial three slices | Passed; zero errors/warnings and only the two existing allowlisted compiler NOTEs |
| Final six-package coverage | Passed across the full run plus corrected LibeRation/LibeRties reruns; no outstanding errors, warnings or unexplained NOTEs |

The CRAN-style run reports unavailable optional `loo`, `ncar`, `NonCompart`,
`PFIM` and `PopED` comparators. Browser/external-engine tests are not claimed as executed. Existing
Eigen pragma and Windows big-object compiler NOTEs are explicitly allowlisted;
new unexplained NOTEs remain failures.

An intermediate package check rejected the new internal `src/*.hpp` filename.
It was renamed to `.h` without changing the self-contained header's semantics;
the full LibeRation check was repeated and passed, not waived or allowlisted. The
existing compiler NOTE allowlist is unchanged.

Moving the worker bootstrap into a plain function also exposed an own-namespace
lookup NOTE. The bootstrap now resolves its private worker explicitly in the
fresh process's package namespace; real-worker integration and bootstrap tests
pass. The full server check was rerun and passed without adding a NOTE exemption.

The intermediate `ci-final.log` deliberately retains these two discoveries; it
is not the final status for the corrected packages. Authoritative final records:

| Package | Final log | Result |
| --- | --- | --- |
| LibeRtAD | `ci-final.log` | Pass; pre-existing Eigen pragma NOTE |
| LibeRation | `ci-liberation-final.log` | Pass; pre-existing Windows big-object NOTE |
| LibeRary | `ci-final.log` | Pass, status OK |
| LibeRator | `ci-final.log` | Pass, status OK |
| LibeRality | `ci-final.log` | Pass, status OK |
| LibeRties | `ci-liberties-final.log` | Pass, status OK |

`numerical-final.log` records the final 22/22 byte-identity comparison;
`integration-final.log` records the final real-worker check. The focused suite
is in `architecture-regressions-final.log`, with the subsequently clarified
bootstrap's 79 assertions in `executor-runtime-final.log`.

Defects fixed are E01-E10 in `ERRORS-FIXED.md`. No performance improvement is
claimed; candidate optimizations remain in `IMPROVEMENT-BACKLOG.md`.

The target design lists subsequent migrations explicitly. The initial slices do
not constitute completion of the full ecosystem redesign.

Code slices and corrections have separate local commits following the initial
baseline checkpoint, on `codex/architecture-boundaries-20261211`. Unrelated
pre-existing `.gitignore`, `Python/`, `pkpd-shiny/` and user documents were left
untouched and uncommitted by this work.

## Next implementation sequence

1. Native subject-data/configuration and shared weighted-support interfaces,
   retaining the now-explicit ownership, fused kernels and estimator policies.
2. Diagnostic/model-editing and report-evidence application services.
3. Explicit frontend source modules and request/revision/lifecycle contracts.
4. Durable queue state transitions and HTTP/admin separation, building on the
   repository and executor-runtime ports.
5. Equivalent application boundaries in the design, individualisation and
   catalogue GUIs, followed by removal of obsolete compatibility facades.

`MIGRATED-BOUNDARIES.md` documents implemented responsibilities and source files;
`REMAINING-MIGRATION-MAP.md` maps the still-outstanding work to concrete sources,
contracts and acceptance tests across all six packages.

Package versions and released binaries have not been changed or published during
this migration. Future release work must bump the affected package versions.
