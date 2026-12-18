# Architectural migration status

## Deferred work on the beta.22 branch

The [improvement register](IMPROVEMENT-BACKLOG.md) records the five phases,
including the standalone stochastic context and its remaining R callbacks.
The December review below describes the earlier implementation.

## Reviewed continuation — 11 December 2026, commit `2790413`

The six-package source/application migration is delivered, but four extracted
native member kernels retain R-coupled ownership/retaping. Do not interpret
their source split as complete R-independent extraction. The 42 textual include
fragments (up from 19) retain load-bearing include-order debt. See
`CONTINUATION-REPORT.md` for ownership and deliberately retained coupling, and
`SOURCE-MIGRATION-INVENTORY.md` for line counts and native include order.
Current independent-review dispositions and evidence are recorded separately in
`REVIEW-FOLLOWUP-2026-12-11.md`; the following table is historical verification
of the reviewed commit, not a claim that no residual issues were found.

The initial expanded run identified an abnormal worker exit and six FOCEI
failures. See the [numerical repair report](NUMERICAL-REPAIR-2026-12-11.md)
for the causes, regression tests and comparison with the original baseline.

| Final-source check | Result / evidence |
| --- | --- |
| Exact-source isolated installation | Passed; normal user libraries untouched |
| Numerical baseline comparison | 22/22 bit-identical; `continuation-numerical-final.log` |
| Standalone R-independent native foundations | Passed both executables; `continuation-native-standalone.log` |
| Installed architecture suite across six packages | Passed, including expanded optimized/stochastic, ownership, GUI, queue and service tests; one existing platform-inapplicable isolation test skipped; `continuation-architecture-final.log` |
| Cross-package real-worker integration | Passed; `continuation-integration-final.log` |
| Frontend reproducibility and headless contracts | 43 tests passed; `continuation-frontend-tests.log` |
| Full six-package CRAN-style / NOTE gate | Passed across the full run and corrected LibeRator recheck; no outstanding errors, warnings or unexplained NOTEs |

Each numerical comparison is against that policy's own original baseline, not
an assertion that different policies produce the same estimator output.

| Estimator | NONMEM-compatible | LibeR-optimised |
| --- | --- | --- |
| FO | Bit-identical | Bit-identical |
| FOCE | Bit-identical | Bit-identical |
| FOCEI | Bit-identical | Bit-identical |
| LAPLACE | Bit-identical | Bit-identical |
| ITS | Bit-identical | Bit-identical |
| GQ | Bit-identical | Bit-identical |
| IMP | Bit-identical | Bit-identical |
| SAEM | Bit-identical | Bit-identical |
| BAYES | Bit-identical | Bit-identical |
| NPML | Bit-identical | Bit-identical |
| NPAG | Bit-identical | Bit-identical |

The fixed-seed 100-subject gate compares objective and every THETA/OMEGA/SIGMA
value byte-for-byte. Broader method/solver/covariance and malformed-input cases
are covered by package tests, not asserted to be part of that 22-fit fixture.
No new external NONMEM/nlmixr2 benchmark or real-browser layout run is claimed.

Final package-check evidence:

| Package | Authoritative log | Result |
| --- | --- | --- |
| LibeRtAD | `continuation-ci-final.log` | Pass; existing Eigen pragma NOTE; 492 test assertions passed |
| LibeRation | `continuation-ci-final.log` | Pass; existing Windows big-object NOTE; 2,745 test assertions passed |
| LibeRary | `continuation-ci-final.log` | Pass, status OK; 390 test assertions passed |
| LibeRator | `continuation-ci-liberator-final.log` | Pass, status OK; 637 test assertions passed |
| LibeRality | `continuation-ci-final.log` | Pass, status OK; 284 test assertions passed |
| LibeRties | `continuation-ci-final.log` | Pass, status OK; full package tests passed |

The full-run log intentionally retains its initial LibeRator failure: one test
still called a removed server-local helper. The corrected test uses the real
`select_patient` GUI event and preserves the model-restoration assertions. The
complete LibeRator check then exited successfully; no production code or
acceptance assertion was removed to make that test pass.

Optional external comparators and browser tests remain explicitly skipped.
CRAN-excluded tests are not counted as executed by the package checks; the
separate installed architecture suite exercises the expanded optimized/stochastic
tests outside CRAN mode. The compiler NOTE allowlist is unchanged.
Final source cleanup removed only extra blank lines at EOF. The implementation
session reported rerunning frontend builds and 43 headless tests afterwards, but
that output was not retained in the evidence directory. This is an audit-trail gap;
the independently repeated checks and subsequent follow-up runs have saved logs.

## Initial tranche — historical checkpoint evidence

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

At this checkpoint the initial slices did not constitute completion of the full
migration. The continuation above implements the subsequent mapped boundaries.

Code slices and corrections have separate local commits following the initial
baseline checkpoint, on `codex/architecture-boundaries-20261211`. Unrelated
pre-existing `.gitignore`, `Python/`, `pkpd-shiny/` and user documents were left
untouched and uncommitted by this work.

## Original continuation sequence (now implemented)

1. Native subject-data/configuration and shared weighted-support interfaces,
   retaining the now-explicit ownership, fused kernels and estimator policies.
2. Diagnostic/model-editing and report-evidence application services.
3. Explicit frontend source modules and request/revision/lifecycle contracts.
4. Durable queue state transitions and HTTP/admin separation, building on the
   repository and executor-runtime ports.
5. Equivalent application boundaries in the design, individualisation and
   catalogue GUIs, followed by removal of obsolete compatibility facades.

`MIGRATED-BOUNDARIES.md` documents implemented responsibilities and source files;
`REMAINING-MIGRATION-MAP.md` retains the original continuation contracts and
acceptance criteria across all six packages; `CONTINUATION-REPORT.md` records
their implementation.

Package versions and released binaries have not been changed or published during
this migration. Future release work must bump the affected package versions.
