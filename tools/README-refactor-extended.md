# Extended numerical preservation and qualification gate

This gate promotes the independent review's 189-case matrix into maintained
tooling. It supplements, rather than replaces, the original 22-fit gate. The
short runs exercise algorithm paths; they do not demonstrate convergence,
scientific validity, NONMEM agreement, performance or clinical qualification.

## What is captured

`refactor-extended-cases.R` defines the fixed cases: estimator defaults,
HMC/NUTS, BAYES/f-SAEM variants, native optimisation, covariance, parallel
workers, twelve benchmark model/event families, derivatives, simulation and
diagnostics. The benchmark inputs and controls are shared between builds.

The capture records a complete ordered case manifest; SHA-256 hashes of fixture
sources and installed package DESCRIPTION/R/native-library artifacts; a declared
revision label; R/platform, RNG, BLAS and thread settings; and an execution journal.
The revision label describes the build supplied by the operator; it is not an
attestation that an installed binary was built from that commit. Artifact hashes
identify the actual installed code. Both LibeRtAD and LibeRation namespace paths
are checked in every case process.

Schema 2 rehashes fixture sources (including the original shared validation
helper) and installed artifacts at capture start, before each worker, inside
each worker before loading packages, after each worker, and at completion.
A detected change is saved as a sticky input-integrity failure before stopping;
even a complete, otherwise matching capture then fails both verdicts. Restoring
the files does not clear that failure or allow that capture to resume. These
checks detect accidental changes across a long run, not malicious tampering or
a file changed and restored entirely between checks.
The durable `<capture>.input-integrity-failed` marker is created before rotating
checkpoints; it also blocks recovery from a formerly clean `.previous` file if
the poisoned primary file is subsequently lost. Keep this marker with the
capture and logs. Compare and resume both reject either generation when it is
present; it must not be deleted to make a result appear successful.

Canonical output trees retain atomic storage types, raw numeric bits (including
signed zero and NA/NaN), length, list ordering, names, dimensions, dimnames,
classes and attributes. There is no silent depth cutoff; unsupported structures
or excessive nesting fail explicitly. Character fields and diagnostic counters
are compared too. Only the exact telemetry paths listed in
`.liber_extended_timing_paths` have numerical values ignored; their presence,
shape and type remain checked. Model TIME/time columns, cache-hit flags and
schema versions are not timing exclusions.

Execution-only environments, external pointers and function objects are recorded
as opaque type/class markers, with their paths reported in each capture. Their
private internals are not output-equivalence claims. Warnings are retained and
compared by class/message. Error classes/messages are compared without unstable
stack traces or source line numbers.

## Two distinct verdicts

- **Preservation** requires matching outputs/status/warnings for every selected
  case and rejects missing, extra, corrupted or unexpected-error evidence.
- **Qualification** additionally requires the entire 189-case matrix and no
  known numerical failures, process failures or failed output checks.

Five explicitly named NONMEM-compatibility restrictions are legitimate negative
tests. Six explicitly named pre-existing non-finite-gradient cases are separate
known failures: reproducing them can preserve baseline behavior but does not
qualify that matrix. Their exact messages and case identities are pinned in
`.liber_extended_expected_errors`; other matching errors do not pass.

Numerical-preservation success therefore must not be reported as “189 models
validated.” Report the separate counts of matching successful outputs, expected
rejections and known failures. Short-run non-convergence is not silently treated
as a converged fit; the convergence status is compared but these fixtures are not
designed as convergence validation.

## Commands

Run from the repository root using the same R/toolchain for both builds. On this
Windows development machine use R 4.6.x and Rtools45. Keep package installations
isolated; never overwrite the user's usual R library for this gate.

```powershell
Rscript --vanilla tools/refactor-extended-gate-check.R
Rscript --vanilla tools/refactor-extended-identity.R --action=manifest

# Sequentially, never concurrently: these include PSOCK subject-worker cases.
Rscript --vanilla tools/refactor-extended-identity.R --action=capture --library="<baseline-library>" --revision=4d2173d170a3ba0cba23aec88d36385ae37dbff7 --output="<evidence>/extended-base.rds"
Rscript --vanilla tools/refactor-extended-identity.R --action=capture --library="<candidate-library>" --revision="<candidate-build-label>" --output="<evidence>/extended-candidate.rds"

Rscript --vanilla tools/refactor-extended-identity.R --action=compare --baseline="<evidence>/extended-base.rds" --candidate="<evidence>/extended-candidate.rds" --check=preservation --report="<evidence>/extended-comparison.rds"
Rscript --vanilla tools/refactor-extended-identity.R --action=compare --baseline="<evidence>/extended-base.rds" --candidate="<evidence>/extended-candidate.rds" --check=qualification
```

`--root=...` selects the shared fixture source tree. `--cases=prefix1,prefix2`
permits a focused developer capture, visibly marked as partial; a partial
capture cannot pass full qualification. The default per-case timeout is 300
seconds, adjustable with `--timeout=...` (1–3600).

Both compare modes print both verdicts. Exit codes: 0 means the requested check
passed; 1 means invalid evidence, a preservation failure or capture process/error
failure; 2 means preservation passed but strict qualification remains blocked.
Capture exit 0 means the capture finished without unexpected process/errors,
not that the build is qualified. Complete numerical evidence must be compared.

## Crash and resume policy

Every case runs in a fresh, supervised child process, one at a time. Output and
stderr are retained in `<capture>.logs/`. Native crashes, child-launch failures
and timeouts are `process_failure`, never ordinary expected errors. There are
no automatic retries. Completed records, including failures, are not rerun on
resume and cannot be overwritten through this tool.

Process-failure records retain callr's exit status, timeout classification and
signal when available. Each child writes its PID before loading packages, so it
can also be retained after a native exit. Unavailable fields remain `NA`; a
generic callr failure is not automatically labelled a confirmed native crash.

A checkpoint is written before each case and after its result, retaining a
`.previous` recovery copy. Resume requires the exact manifest, build artifact
hashes, environment and selection. A parent interruption leaves an active-case
marker: the next invocation records it as a failed interruption and stops so
the operator can check for surviving processes. A subsequent resume may finish
other cases, but the interruption remains a failing part of the capture.

Diagnostic retries belong in a separately named capture. Preserve and report
the failed capture; a successful retry does not erase the original reliability
finding. The validator rejects overwritten/duplicated execution journals.

Fresh-process cases do not exercise accumulation across a long-lived session.
They must not be presented as proof that intermittent multi-fit crashes or
memory-retention problems have been resolved; use separate bounded stress
diagnostics for those questions.

For Windows unattended runs, launch R from a process with error mode `0x8003`
and restore the launcher's previous mode afterwards, as in
`tools/diagnostics/run-retaping-diagnostic.ps1`. This suppresses inherited OS
crash dialogs without changing the registry or machine-wide WER configuration.
It does not suppress exit codes, captured errors or the gate's crash verdict.

## Maintaining the gate

Fixture, timing-policy or serializer changes alter the manifest and require
fresh captures from **both** revisions. Never update a baseline merely to make a
candidate pass. A deliberate defect correction can legitimately fail strict
preservation; document it separately and add its own regression evidence.

The fast verifier self-test covers type/shape/name/deep-value changes, timing
exclusions, incomplete and corrupted captures, wrong environments, unexpected
matching errors, matching native crashes, missing expected rejections and the
distinction between preservation and qualification. Run it in ordinary CI;
run the actual baseline/candidate matrix for refactor/release qualification.
It also tests source/artifact mutation, sticky integrity failures and a harmless
child exit with status 7; none of these tests loads a LibeR package or runs a fit.

The December 11 full capture used the earlier schema-1 (H1) harness. Its exact
scripts and required fixture/helper sources are retained beside that local
evidence in `harness-h1/`; run that archived driver's `--root` against the same
archive to reproduce its comparison. H1 startup and separately recorded final
fingerprints matched, but it did not have schema-2's automatic in-flight guards.
Later focused schema-2 diagnostics are separate evidence, not replacements for
or retroactive strengthening of the full H1 run. In particular, successful
diagnostic reruns cannot clear a process failure retained by H1.

## Release entry point

`tools/ci-check.R` invokes both fast verifier self-tests and the synthetic
process-level wrapper tests in `release-qualification-gate-check.R`. The explicit release
entry point below additionally runs the original 22-fit gate and both full
189-case captures, sequentially, followed by strict qualification:

```powershell
Rscript --vanilla tools/release-qualification-check.R --baseline-library="<baseline-library>" --candidate-library="<candidate-library>" --baseline-revision="<baseline-build-label>" --candidate-revision="<candidate-build-label>" --evidence="<fresh-evidence-directory>"
```

It installs nothing, requires a new/empty evidence directory and records the
installed artifact hashes, exact step arguments, exit statuses and each step's
log. Add `--plan=true` to inspect its commands without creating artifacts.
The two libraries must be distinct. Fixture and installed artifact hashes are
rechecked before and after each step. Whole-step time limits also cover the
original in-process gate: verifier checks get at most 60 seconds, the original
fit gate 300 seconds, comparison 120 seconds, and each full extended capture
3600 seconds by default. `--step-timeout=...` changes the overall step ceiling
(1–21600 seconds); `--timeout=...` remains the extended per-case limit.
It does not silently retry failed cases. Exit 2 means preservation passed but
known numerical failures still block qualification; other failures exit 1.
An input change or step timeout stops further steps. Retain the failed evidence
and check for surviving processes before starting a new qualification run.
An ordinary CI pass is not a substitute for this release numerical check.
