# Errors fixed during architectural migration

This log distinguishes confirmed defects from structural changes and speculative
opportunities. No numerical defect is assumed merely because code is large.

| ID | Confirmed error | Correction | Regression evidence |
| --- | --- | --- | --- |
| E01 | Replaying an idempotent submission after loss of `metadata.rds` ignored a recoverable `metadata.rds.previous` and could reset an already completed job to queued | The durable repository treats either metadata record as an existing job and uses the established recovery/validation reader; invalid records still fail closed | Reproduced against the original `queue.R` from baseline HEAD: complete keyed job, move primary metadata to `.previous`, replay the same key; old status became queued. New test in `LibeRties/tests/testthat/test-job-repository.R` requires completed status and same job identity |
| E02 | Replaying a submission when only the idempotency claim's `.previous` record survived ignored the existing claim and created a duplicate job | Recover the existing claim through the established durable reader when either primary or recovery copy exists | Original queue produced two job IDs; new regression requires the same ID, one job and continued rejection of a different payload for that key |
| E03 | The numerical refactor gate could silently skip missing mode/method records because it iterated over `names(NULL)`, falsely reporting bit identity | Validate the exact mode/method/field structure and byte/value consistency before running comparisons | `tools/refactor-gate-check.R` rejects missing modes, estimators, fields, empty objectives, inconsistent bytes, duplicate keys and non-finite evidence |
| E04 | Completed-job import checked for an existing run before taking the project write lock; two sessions with stale observations could each save a run for the same queue/job | Recheck complete queue provenance inside the existing project lock, verify the saved record before acknowledging it, and reject attempts to move that identity to a different model version | Original installed code failed the replay and deterministic interleaved-writer tests in `test-workspace-queued-import.R`; fixed implementation must retain one run without changing its label or consuming a new random ID |
| E05 | Weighted/stochastic context constructors manually preserved R objects before operations that can throw, but class destructors do not run after a failed constructor | A shared RAII execution-input lease releases roots during stack unwinding; worker pools still join before inputs are released | Safe finalizer tests against original binaries reproduced a retained engine after weighted failure and retained engine/data after stochastic failure; no freed pointer was evaluated |
| E06 | Persistent weighted/stochastic and fixed-ETA SAEM contexts borrowed objective-tape pointers without retaining the R external-pointer owners | The same lease retains the original tape list for the complete context lifetime, without copying data or tapes; the fixed-ETA context uses the tape-only constructor | Original binaries allowed all three original tape owners (one in aliased cases) to finalize while the native context remained alive; guarded tests skip evaluation if premature finalization is observed |
| E07 | LibeRality's simulation GUI prepared a requested seed but its worker dispatcher omitted it, silently using the engine default | Forward the requested seed, retaining `7301L` when absent | Installed-baseline argument-forwarding test failed; current wrapper forwards the requested seed and preserves the old absent-value default |
| E08 | LibeRator's assessment GUI prepared covariate policies but its worker dispatcher dropped them | Forward the exact policy list, retaining an empty list when absent | Mocked worker contract test reproduces the missing LOCF/max-age policy on the installed baseline and verifies forwarding/defaults |
| E09 | LibeRator's regimen GUI prepared the residual-variability choice but its worker dispatcher always used the default | Forward the choice, retaining `FALSE` when absent | Baseline loses `TRUE`; regression checks requested TRUE, FALSE and absent values |
| E10 | LibeRator submitted regimen work for the selected drug's latest assessment but compared completion against the latest assessment across every drug, discarding a valid result when another drug was assessed more recently | Use one drug-aware latest-assessment helper for submission and completion | Headless `testServer` regression reproduces rejection of a valid Drug A result after a Drug B assessment; the fix accepts it while continuing to reject a newer assessment for Drug A |
| E11 | LibeRties admin mutation observers relied on hidden controls rather than checking authentication; forged Shiny inputs could reach user creation/update/token rotation/deletion or job cancellation before login | A headless admin service checks authorization for its operations and sensitive renderers are gated. This original fix missed a cached edit-form read path; E13 completes that coverage rather than claiming E11 guarded every GUI read | `test-service-boundaries.R` denies service operations without authorization and exercises a forged pre-login creation input through `shiny::testServer`; independent review R01 found the remaining route |
| E12 | LibeRary wrote a positive terminal article decision before catalogue publication; after publication failed, resume could reuse that decision without ever publishing the model | A positive decision is reusable only when its source fingerprint has a matching published manifest and model artifact; otherwise retry the pipeline using existing stage caches | `test-application-services.R` injects publication failure. The old workflow failed four assertions (publication count, reused state and missing model ID); repaired workflow retries publication and then permits ordinary resume |
| E13 | The admin GUI read the user registry before authentication and unguarded selection observers sent cached profile/quota fields to an unauthenticated browser; forged refreshes could end that client session through uncaught authorization errors | Start with empty caches, load users only after login, guard selections/form updates, clear sensitive state on logout/idle expiry, and catch errors across operations and follow-up refreshes. Preserve lazy job listing and existing throttle/idle policies | Independent R01 probe: existing username previously produced 11 pre-login messages; now both existing/unknown usernames produce 0, refreshes do not close the session, and authenticated control still produces 11. Expanded headless regressions fail against the old build and pass after the fix; logs under `releases/local-only/review-followup-2026-12-11/` |
| E14 | R could finalise the new L-BFGS state during a fixed or weighted M-step. Optimised ADVAN13/IMP later read through the cleared address. | Keep a checked external pointer alive until the returned list owns the state. | Symbolised access violation in `SaemLbfgsState::prepare`, forced collection and cleared-pointer tests in `test-native-mstep-lifetime.R` |
| E15 | FOCEI could alternate between clipped starting points until the comparison-path restart limit. The outer optimiser reported a non-finite gradient. | Detect repeated anchors and preserve the line search and BFGS history while retaping individual trials. | `test-population-retaping.R` and `tests/native/numerical-boundaries.cpp` cover both policies, independent derivative checks and failed trials. |
| E16 | After rejecting the last conditional trial, the optimiser could report the accepted ETA with the rejected trial's Hessian. The relaxed gradient test could return success for this combination. | Restore the accepted zero-order state before the convergence decision whenever an exact Hessian or trial retaping requires it. | A convex quartic in `tests/native/numerical-boundaries.cpp` gave seven times the analytical curvature on the original build. `test-eta-mode-curvature.R` checks both policies against an independent IV bolus formula and a fresh derivative evaluation. |

## Refactor-induced issues caught and corrected before completion

These are not pre-existing product defects and are not counted as improvements
to the original algorithms.

- A native event-column adapter initially evaluated a subject-ID test and
  `std::move(name)` in the same argument list. C++ argument ordering could move
  the name first and disable subject-ID remapping. Compute the flag before the
  move. The standard multi-subject estimation fixture exposed the error.
- The first generated JavaScript bundles omitted the original IIFE's strict-mode
  directive. The build now emits `"use strict";`; each workbench has a runtime
  regression test for strict semantics as well as source/render equivalence.
- Newly direct native GQ/Laplace proposal calls initially bypassed validation
  previously performed by the R adapter. Dimensions and finite inputs are now
  checked at the shared native service entry, preserving the original errors.
  Malformed fixed-SIGMA and extra-THETA tests protect this boundary.
- The standalone native optimizer initially imported an Eigen convenience header
  that transitively depended on R. The R-independent compile gate caught it;
  the double-only core now includes pure Eigen headers with the same licence
  restriction, while R/AD adapters retain their established header order.
- A LibeRator GUI regression test called a server-local model-restoration helper
  after that operation moved into the therapy service. The test now sends the
  actual `select_patient` workbench command and retains its persisted-model
  restoration assertions; no production behavior was changed to accommodate it.

Implementation entries will be added only when a defect is reproduced or its
cause is established. Dependency extraction alone is not logged as a bug fix.
