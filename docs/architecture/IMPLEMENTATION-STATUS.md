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

## Verification evidence

Evidence directory: `releases/local-only/architecture-2026-12-11/`.

| Check | Result |
| --- | --- |
| Full six-package install in `.tmp/architecture-library` | Passed; normal user library untouched |
| Before/after estimator/policy gate | All 22 fits bit-identical (objective, THETA, OMEGA, SIGMA) |
| Standalone native program | Passed double evaluation, invalid-input checks, and CppAD value/gradient/Hessian without R/Rcpp include/link flags |
| Headless submission tests | 49 passed, no failures/warnings/skips |
| Durable repository tests | 50 passed, no failures/warnings/skips |
| Cross-package serialization and real worker | Passed |
| Refactor verifier negative tests | Passed; incomplete/corrupt baseline and wrong library are rejected |
| LibeRation package tests in CRAN-style check | 2,587 passed, no failures/warnings, 9 optional skips |
| Full six-package CRAN-style/NOTE-gated CI, initial three slices | Passed; zero errors/warnings and only the two existing allowlisted compiler NOTEs |

The CRAN-style run reports unavailable optional `loo`, `ncar` and `NonCompart`
comparators. Browser/external-engine tests are not claimed as executed. Existing
Eigen pragma and Windows big-object compiler NOTEs are explicitly allowlisted;
new unexplained NOTEs remain failures.

Defects fixed are E01-E03 in `ERRORS-FIXED.md`. No performance improvement is
claimed; candidate optimizations remain in `IMPROVEMENT-BACKLOG.md`.

The target design lists subsequent migrations explicitly. The initial slices do
not constitute completion of the full ecosystem redesign.

## Next implementation sequence

1. Subject-data/tape ownership and shared weighted-support interfaces, retaining
   fused kernels and separate estimator policy transitions.
2. Completed-result import and diagnostic/model-editing application services.
3. Explicit frontend source modules and request/revision/lifecycle contracts.
4. Queue state transitions/executor interfaces and HTTP/admin separation.
5. Equivalent application boundaries in the design, individualisation and
   catalogue GUIs, followed by removal of obsolete compatibility facades.

Package versions and released binaries have not been changed or published during
this migration. Future release work must bump the affected package versions.
