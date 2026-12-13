# Independent-review follow-up — 11 December 2026

> [Subsequent numerical repairs](NUMERICAL-REPAIR-2026-12-11.md) document
> the IMP crash and six FOCEI failures. This report retains the original
> findings and verification results for the earlier build.

Reviewed reference: `27904131bb23e9cc60542f02104c39581ca9074a`.
Original numerical baseline: `4d2173d170a3ba0cba23aec88d36385ae37dbff7`.
The reviewed history is retained. Follow-up fixes/tooling are separate commits;
no rewritten history, remote publication, deployment or user-library replacement
is part of this work.

Evidence directory: `releases/local-only/review-followup-2026-12-11/`.
The independent review is retained unchanged; corrections to its counts or
interpretation are recorded here rather than editing the reviewer's report.

| Finding | Disposition | Verification/status |
| --- | --- | --- |
| R01 | Fixed as E13: authenticated read/selection boundary, cache clearing, contained refresh errors; job listing remains lazy | Failing old-build regressions, independent pre-login/positive-control probe, full installed LibeRties test suite and CRAN-style recheck pass |
| R02 | Hardened extended identity gate, with fixed manifest, explicit exclusions and distinct preservation/qualification outcomes | 92 verifier and 34 wrapper assertions pass. All 177 completed successful outputs are bit-identical, with five matching expected rejections and six matching known failures; one candidate process failure makes both full preservation and qualification fail |
| R03 | Correct classification rather than a cosmetic further numerical rewrite; standalone components compile-enforced, four member fragments explicitly R-coupled | All 15 claimed independent files compiled/executed, including native subject-pool value/gradient/thread/exception tests |
| R04 | Declaration hashes archived as historical evidence; documented render updater and inspectable snapshots; protocol/lifecycle tests retained | 45 frontend tests pass; baseline updater reports zero existing render changes |
| R05 | Preserve reviewed SHA; separate follow-up commits and save final verification logs | No history rewrite; original E11/E12 mapping remains in error log |
| R06 | Removed 18 LibeRality editor wrappers and four unused LibeRation internal helper wrappers; inventory three retained legacy worker-handler names | Four test consumers migrated (review said one); focused editor/browser/async/forwarding tests and application architecture guard pass |
| R07 | Separate native-crash and known-gradient-failure investigation; bounded diagnostics and persistent failure evidence | Candidate optimized ADVAN13/IMP exit reproduced as Windows access violation 0xC0000005, while baseline succeeds. Root cause remains unresolved; no numerical fallback or speculative repair |

## Interpretation of numerical evidence

The independent saved comparator reproduces 178 identical captured numeric
outputs and 11 identical errors, not 189 successful validations. Five errors are
expected compatibility restrictions; six are known non-finite-gradient failures
to investigate separately. The reviewer scripts are useful exploratory evidence
but are not copied unchanged into a release gate: incomplete case sets, broad
field exclusions, lost numeric shape/type and retries after native crashes must
not create a passing qualification result.

Fresh follow-up evidence is more restrictive than the independent review's
saved matrix: the new candidate capture had an abnormal worker exit. The full
comparison exits 1 for both requested verdicts; it is not a 189-case pass. All
177 successful candidate outputs match the baseline, including 32,483 numeric
leaves, types/shapes/attributes, warnings and status fields. The baseline itself
finished with 178 successes, five expected rejections and six known failures.

The exact first-generation follow-up harness is archived under the evidence
directory's `harness-h1/`, together with its fixture/helper dependencies. Final
fixture and installed-library fingerprints match the initial capture metadata
(`h1-end-fingerprints.log`). These inputs were coordinated and frozen throughout
the run; H1 did not yet enforce per-worker fingerprint checks automatically.
Subsequent guard-only tooling changes add those checks and richer process-exit
evidence. Their focused/synthetic tests are reported separately, not represented
as another complete 189-case run. No package numerical code changes accompany
those harness revisions.

The schema-2 (H2) diagnostic pair selects default compatibility-mode SAEM and
optimized ADVAN13/IMP. Both baseline cases succeed. Candidate SAEM matches exactly
(288 numeric leaves), but candidate ADVAN13/IMP again exits abnormally, after
47.1 seconds versus the baseline's successful 58.8 seconds. The recorded child
status is `-1073741819` / Windows `0xC0000005` (access violation), not a timeout.
All input-integrity checks pass. This repeats H1's failure at a similar elapsed
stage; it does not establish the offending native operation or prove whether
the issue originated in the refactor. `harness-h2/` preserves that exact harness.

## Native independence and retained coupling

There are three categories: compiler-proven R-independent components; native
member kernels owned by an R-coupled context; and R binding/lifetime/conversion
adapters. The four stochastic member fragments can reach R during serial
retaping. This is explicitly retained coupling, not a completed R-free core.
Further core/context extraction is architectural work, not needed to relabel a
regex result honestly and not bundled into this corrective pass.

## Evidence retention and history

The earlier implementation session reported a post-whitespace frontend rerun,
but its output was not retained locally. The documentation now distinguishes
that reported execution from retained evidence. Subsequent check output is saved
in the directory above. E11 and E12
were separately documented but combined with structural changes in `2790413`;
follow-up fixes are individually committed without invalidating the reviewed SHA.

This deliberately differs from R05's proposed retrospective history split. E11
and E12 remain at their reviewed commit; they have not been relabelled as pure
moves or claimed to have newly separate historical commits. New follow-up commits
separate the security correction, frontend tooling, unused-facade removal and
native contract enforcement.

## Known numerical failures and crash investigation

The six known FOCEI failures cover three-compartment, ADVAN6 and ADVAN13 fixtures,
in both numerical policies. The reviewed candidate fails at the initial
population point: the underlying native exception reports a changed conditional
tape path, with 12 retapes and zero recorded mode-iteration telemetry. That
counter is accumulated only after a conditional-mode search returns successfully;
it does not establish whether an aborted search accepted internal steps. The
outer wrapper reports the generic non-finite-gradient error. This is not evidence that
increasing the outer iteration limit will solve the problem.

Source inspection did not establish a missing anchor-coordinate propagation or
guard reset. Restarting the entire conditional-mode search after a path change
during line search is a plausible cause of repeated retaping, not a proven
diagnosis. The explicit R-coordinator comparison completed for the
three-compartment case, but an ADVAN6 comparison grew beyond 7 GB and was stopped.
No automatic R/finite-difference fallback or numerical-policy change is added.

The three historical access violations occurred in the pre-refactor baseline's
stripped native DLL. Available offsets do not identify the offending object or
prove that the ownership corrections repaired them. The new frozen candidate
capture also observed an abnormal subprocess exit in optimized ADVAN13/IMP
(case 127), after approximately 49 seconds, below its 300-second limit. The H1
capture retains the `callr_status_error` class/message but not the child's exit
code; Windows recorded no corresponding APPCRASH event, so an exact native
exception or external-kill cause cannot be established. No orphan worker remained.
This is a failed capture, not a successful numerical comparison, and is not
overwritten or retried into a pass.
The subsequent separately retained H2 diagnostic establishes an access violation
for the repeated candidate failure, as detailed above; H1's own missing exit-code
evidence is not retrospectively filled in or altered.

A subsequent read-only cache/ABI check found no support for a stale compiled-model
explanation: the fixture constructs a fresh model/engine in each process; IMP
does not use the FO-only reusable context cache; native program/tape objects are
owned by LibeRation rather than transferred as LibeRtAD handles across DLLs. The
build log uses the intended isolated headers, whose authored files match their
source revisions except one trailing blank line. Installed DLL/R artifact hashes
show no drift. The gate does not itself fingerprint build-time headers, and these
checks do not rule out internal pointer/lifetime corruption. See `cache-abi-*.log`.

New tools under
`tools/diagnostics/` retain original errors and existing telemetry, refuse to
overwrite evidence, and provide bounded isolated Windows diagnostics without
machine-wide registry changes. `RETAPING-INVESTIGATION.txt` documents the next
isolated-debug tracepoints; neither the six numerical failures nor the native
crash root cause is marked fixed.

## Final verification index

All logs below are in the evidence directory named above. None is a browser run.

| Check | Result / evidence |
| --- | --- |
| Original 100-subject numerical gate | 22/22 estimator-policy fits bit-identical; `official22-final.log` |
| Full expanded H1 comparison | Failed due to candidate worker exit; all 177 successful outputs match; `extended-comparison.rds`, `h1-archived-comparison.log` |
| H1 frozen-input verification | Pass; `h1-end-fingerprints.log` |
| H2 verifier / wrapper negative tests | 92 and 34 assertions pass; `extended-h2-selftests.log`, `extended-h2-wrapper-selftests.log` |
| Bounded retaping-runner smoke | Reproduces the known ordinary FOCEI error in 0.59 seconds, exit 2, not a native crash; `retaping-smoke-final.log` |
| Standalone native coverage | All 15 independent files compile; two native executables pass; `final-native-program-check.R.log` |
| Frontend reproducibility / headless tests | Four bundles reproduce; 45 tests pass; `frontend-check-final.log`, `frontend-tests-final.log` |
| Cross-package real-worker integration | Pass; `integration-final.log` |
| Installed architecture suite, six packages | Pass; `architecture-regressions-final.log`; existing platform-inapplicable isolation test skipped |
| CRAN-style six-package / NOTE gate | All six packages pass across two invocations: LibeRtAD in the first run, then the other five in the scoped recheck (exit 0). The first run's missing-temporary-path build failure is retained in `review-ci-final.log`; successful recheck in `review-ci-recheck.log` |

The package check is not a substitute for the failing expanded numerical gate.
No new external-engine benchmark, Linux/macOS run, real-browser test, release
publication or clinical qualification is claimed.

The first CI invocation stopped after LibeRation compiled and linked, when
byte-compilation could not open a temporary path. Its exact cause is unknown;
it was not reported as an access violation. The five-package recheck used the
same sources, isolated library, R version and Rtools45, with a verified
workspace scratch parent for `TMPDIR`/`TMP`/`TEMP`. It completed without a repeat
of that failure. See `review-ci-temp-investigation.txt` for the limits of that
diagnosis. No build or test result was overwritten.

| Package | Retained package-test summary | Check status |
| --- | --- | --- |
| LibeRtAD | 492 pass, 0 fail, 0 warnings, 1 skip | Passed existing Eigen pragma NOTE policy in first run |
| LibeRation | 2,745 pass, 0 fail, 1 warning, 9 skips | Passed existing `-Wa,-mbig-obj` NOTE policy in recheck |
| LibeRary | 390 pass, 0 fail, 0 warnings, 1 skip | OK |
| LibeRator | 637 pass, 0 fail, 1 warning, 1 skip | OK |
| LibeRality | 284 pass, 0 fail, 0 warnings, 2 skips | OK |
| LibeRties | `testthat.R` completed successfully in 126 seconds; assertion count not retained | OK |

Detailed test/check logs were copied for the first five packages. LibeRties'
temporary check directory was cleaned on process exit before its detailed test
output could be copied; the retained main recheck log records its successful
test execution and final check status. No assertion count or absence of
test-reporter warnings is inferred for that run.

The LibeRation recheck reports `PASS 2745 / FAIL 0 / WARN 1 / SKIP 9`, and
LibeRator reports `PASS 637 / FAIL 0 / WARN 1 / SKIP 1`. Their retained test output
contains no detail for those test-reporter warnings, and no separate structured
test-result artifact was left behind. A startup warning also
states that the installed `testthat` was built under R 4.6.1 while this run uses
R 4.6.0, but the evidence does not establish that it explains the reporter count.
Those warning counts are therefore unresolved caveats, not called warning-free.
Rtools45 was used throughout; no R/toolchain version change or NOTE exemption was
introduced to obtain a passing package-check status.

## Follow-up commit map

- `f19e6c2`: R01 admin authorization regression fix (E13).
- `bbfe836`: R04 maintainable frontend render baselines.
- `cf2418c`: R06 unused facades removed; retained worker compatibility documented.
- `0e5edbb`: R03 compile-enforced native contracts and D05 concurrency correction.
- `0b3cef9`: R07 bounded diagnostic tools, without numerical fallbacks.
- `e8c8480`: R02 strict expanded preservation and release-qualification gates.

These are local follow-up commits; none has been pushed or deployed as part of
this task. The report and documentation corrections form a separate final
documentation commit.

## Required next numerical work

1. Capture a native failing stack for the reproducible optimized ADVAN13/IMP
   fixture using a separate symbol-enabled build with the same optimisation
   policy and Rtools45. Keep the user's installed library untouched. The fixture
   is defined centrally in `tools/refactor-extended-cases.R`; do not simplify its
   inputs or change kernels while establishing the failing operation.
2. Establish the precise invalid access and add a targeted regression before
   changing ownership, indexing or numerical logic. The diagnostic timings above
   identify a failure stage; they are not speed-benchmark results.
3. Independently trace the FOCEI retaping/line-search interaction and repair the
   demonstrated cause without removing path guards or silently substituting
   finite differences/R coordination.
4. After intentional, separately documented fixes, rerun the original and full
   expanded matrices under both numerical policies. Retain the current failed
   captures as historical evidence rather than replacing them with successful
   repeats. A legitimate error-to-success correction will intentionally differ
   from the old baseline; review that change and its regression evidence before
   establishing a corrected baseline, rather than weakening the identity check.
   Release qualification remains blocked until those issues are resolved.
