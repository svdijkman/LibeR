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
- **Qualification** requires all 189 cases and a candidate with no known
  numerical failures, process failures or failed output checks. Strict
  preservation is the default. A reviewed comparison may accept specific
  error-to-success corrections as described below.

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

## Intentional defect corrections

Correcting an error into a successful fit changes the recorded outcome.
By default the gate rejects that transition.
For a reviewed correction, comparison accepts an optional
`--approvals=<approval.json>` document. Capture never creates approvals or
waives failures. The report still prints `Preservation: FAIL`, while separately
identifying an approved defect transition and its qualification basis.

An approval may cover only individually named **known-failure → success** or
**process-failure → success** transitions. It cannot approve a compatibility
restriction disappearing, unexpected errors, changed successful results,
unresolved errors/crashes, input-integrity failures, or wildcard case patterns.
Every unaffected case must remain bit-identical. A partial matrix still cannot
qualify. The installed R or native code artifacts must differ between builds. A
retry of the same failing build cannot authorize its own success.

Replace the placeholders below with reviewed values before using this format.

```json
{
  "schema": 1,
  "approval_id": "ISSUE-identifier-reviewed-fix",
  "approved_by": "Named reviewer or recorded review authority",
  "approved_at": "2026-12-11T00:00:00Z",
  "rationale": "Why this precise behavioral change corrects the documented defect",
  "manifest_sha256": "SHA256 of the exact fixture manifest",
  "baseline_build_sha256": "SHA256 of baseline capture provenance",
  "candidate_build_sha256": "SHA256 of candidate capture provenance",
  "transitions": [
    {
      "case": "One exact case name",
      "from": "known-failure",
      "to": "success",
      "baseline_record_sha256": "Baseline record sha256 field",
      "candidate_record_sha256": "Candidate record sha256 field",
      "issue_id": "Documented defect identifier",
      "rationale": "Why this specific result change is intended",
      "evidence": [
        {"kind": "source-change", "path": "reviewed-source-change.patch", "sha256": "File SHA256"},
        {"kind": "regression-result", "path": "bounded-regression-test.log", "sha256": "File SHA256"},
        {"kind": "historical-failure", "path": "preserved-failed-capture.rds", "sha256": "File SHA256"}
      ]
    }
  ]
}
```

Calculate manifest/provenance hashes with `.liber_extended_hash()` from the
captured objects, record hashes from their existing `sha256` fields, and evidence
file hashes with `.liber_extended_file_hash()`. At least one source-change file
and one separate regression-result file are required; historical-failure
references are optional additional evidence. Evidence paths resolve relative to
`--root` unless absolute. Missing/empty/changed evidence and mismatched document,
build or record identities are rejected. The approval document and its evidence
are fingerprinted again before the comparison report is published.

Freeze the harness, capture both builds and inspect the unapproved comparison.
Review the precise source correction and independent regression results before
writing the approval. Compare again with `--check=qualification --approvals=...`
and a fresh report path. Never reuse the path of a capture, its recovery copy,
an approval document or a supporting file as a report destination.
Keep every previous failed capture/log and identify the
fix separating the builds. A later successful run does not erase an earlier
crash, and this tool cannot discover undisclosed attempts or prove that an
evidence document's scientific argument is sound. Approval records provide
review provenance, not cryptographic proof of a person's identity or clinical
validation. Changed successful numerical results require separate review and
are deliberately outside this mechanism.

## Commands

Use the [current numerical reference](../docs/architecture/NUMERICAL-REFERENCE-2026-12-13.md#current-reference)
and its matching installed build for the baseline. The reference history
records the separate review of changes to successful results. Start each
new comparison in strict mode.

Run from the repository root using the same R/toolchain for both builds. On this
Windows development machine use R 4.6.x and Rtools45. Keep package installations
isolated; never overwrite the user's usual R library for this gate.

```powershell
Rscript --vanilla tools/refactor-extended-gate-check.R
Rscript --vanilla tools/refactor-extended-identity.R --action=manifest

# Sequentially, never concurrently: these include PSOCK subject-worker cases.
Rscript --vanilla tools/refactor-extended-identity.R --action=capture --library="<baseline-library>" --revision="<baseline-build-label>" --output="<evidence>/extended-base.rds"
Rscript --vanilla tools/refactor-extended-identity.R --action=capture --library="<candidate-library>" --revision="<candidate-build-label>" --output="<evidence>/extended-candidate.rds"

Rscript --vanilla tools/refactor-extended-identity.R --action=compare --baseline="<evidence>/extended-base.rds" --candidate="<evidence>/extended-candidate.rds" --check=preservation --report="<evidence>/extended-comparison.rds"
Rscript --vanilla tools/refactor-extended-identity.R --action=compare --baseline="<evidence>/extended-base.rds" --candidate="<evidence>/extended-candidate.rds" --check=qualification
```

`--root=...` selects the shared fixture source tree. `--cases=prefix1,prefix2`
permits a focused developer capture, visibly marked as partial; a partial
capture cannot pass full qualification. The default per-case timeout is 300
seconds, adjustable with `--timeout=...` (1–3600).

Both compare modes print the strict-preservation and qualification verdicts,
plus the explicit-transition comparison status when relevant. Exit codes: 0 means the requested check
passed; 1 means invalid evidence, a preservation failure or capture process/error
failure; 2 means preservation passed but strict qualification remains blocked.
With an explicit valid approval, qualification may exit 0 while strict
preservation still exits 1. Exit 2 also applies when all differences have been
explicitly approved but qualification remains blocked, for example by a partial
matrix or another retained known failure.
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

## Additional diagnostics

Run these separately from the release matrix, from the repository root.
Use isolated libraries and a fresh directory for each run. Both scripts
accept `--help`. Their evidence supplements the 189 cases and cannot change
either verdict.

```powershell
Rscript --vanilla tools/diagnostics/outcome-families.R --baseline-library="<baseline-library>" --candidate-library="<candidate-library>" --output="<new-outcome-directory>"
Rscript --vanilla tools/diagnostics/long-session.R --library="<candidate-library>" --output="<new-session-directory>" --cycles=2 --gc-step=100 --seconds=1500 --memory-mb=8192
Rscript --vanilla tools/diagnostics/long-session.R --library="<candidate-library>" --output="<new-mixed-directory>" --workload=mixed --reference="<extended-reference.rds>" --cycles=3 --gc-step=100 --seconds=2400 --memory-mb=4096
```

The first command checks two small outcome models under both numerical
policies. It sums all 16 hidden-state paths per subject for the HMM and
uses a constant-hazard likelihood with right censoring for time-to-event
data. Both have independent objective, derivative and optimum checks.
The HMM also checks smoothed probabilities and the most likely path.
Four additional fits add a Gaussian random intercept of fixed variance
to the initial state log odds or log hazard. Analytical joint gradients
and Hessians are checked at nonzero ETAs. Adaptive integration over the
Gaussian intercept, scalar minimisation and subject score roots provide
independent targets for the marginal fit and conditional modes. The two
builds must agree on all eight canonical records.

The second command alternates optimised ADVAN13 IMP and FOCEI fits in
one supervised R process. The same seed is restored before every fit.
Each repeated result must match the first for its estimator, including
warnings and diagnostics. Use `--gc-step=0` for normal garbage collection.
The supervisor samples resident memory, stops the child on a time or
memory overrun and saves its verdict in `supervisor.rds`. See `progress.log`
for the per-fit measurements after garbage collection. Short-lived peaks
can escape sampling. Allocator caches can keep pages resident after a fit,
so RSS alone cannot establish a leak or prove that every tape was released.

The third command alternates the ADVAN13 fits with GQ covariance, SAEM
with interoccasion variability, full-OMEGA IMP and two-worker FOCEI.
`--reference` also compares every record with the saved fresh-process
reference under its original fixture and environment. A failure retains
the record on disk and stops the run. Use a new output directory for each
diagnostic.

To inspect individual tape lifetimes, run
`Rscript --vanilla tools/diagnostics/tape-lifetime.R "<candidate-library>"`.
The diagnostic checks ADVAN6 and ADVAN13 after failed recording,
replacement, shrinkage and regrowth. It enables
`options(LibeRation.profile_tape_roots = TRUE)` in that process. The
allocator counters cover the loaded library, so they can include other
contexts. A zero count of borrowed references in one context does not
imply that other users have released a shared tape.

### Native memory and reproducibility

Run these optional diagnostics from the source root with two isolated
builds. Each library must contain both LibeRtAD and LibeRation.

```powershell
Rscript --vanilla tools/diagnostics/stochastic-execution.R "<baseline-library>" "<candidate-library>"
Rscript --vanilla tools/diagnostics/native-packing.R "<candidate-library>" "<fresh-output-directory>"
Rscript --vanilla tools/diagnostics/subject-inputs.R "<candidate-library>"
```

The first command compares the serialized results, final random-number state
and counters for three proposal kernels on four execution paths. Any difference
stops the check. Repeat the last two commands for the baseline with a separate
output directory. Compare the result hashes in `profile.csv` and the printed
subject table before interpreting memory or timing differences.

Packing measurements use a fresh process per operation. The sampler can miss
brief peaks. On Windows a new process high-water mark during the call also
counts towards the peak. The subject diagnostic requires R memory profiling.
It reports large R allocations and retained vector storage separately from
native process memory. Neither diagnostic establishes a general speedup.

## Release entry point

`tools/ci-check.R` invokes both fast verifier self-tests and the synthetic
process-level wrapper tests in `release-qualification-gate-check.R`. The explicit release
entry point below additionally runs the original 22-fit gate and both full
189-case captures in sequence. The following command requests strict qualification.

```powershell
Rscript --vanilla tools/release-qualification-check.R --baseline-library="<baseline-library>" --candidate-library="<candidate-library>" --baseline-revision="<baseline-build-label>" --candidate-revision="<candidate-build-label>" --evidence="<fresh-evidence-directory>"
```

For previously reviewed corrections add `--approvals="<approval.json>"` to
that command. Use the same two library paths, installed artifacts, revision
labels, execution environment and fixture files as the review. Supply a new
evidence directory. The wrapper checks the document against the fixture and
both builds before fitting and rechecks its SHA-256 around each step. Only
the final comparison receives the approval. The original 22 fits and all
capture exit codes still count. In particular, a fresh baseline crash blocks
the wrapper even if a historical process failure was reviewed separately.

The strict run writes `extended-comparison.rds`. A reviewed run writes
`extended-reviewed.rds`, preserves the strict verdict in `preservation_pass`
and saves the approval source and hashes. Before reporting success the wrapper
reads both captures and recomputes the reviewed comparison. The per-case
`approved_transition` flags identify the entire scope of the decision.
Run with `--plan=true` to confirm which arguments reach each step.

After review, retain the qualified candidate capture and its installed build
as the reference for the next change. Keep the old baseline, failed runs,
approval, comparison and their exact harness together. Future runs against
the corrected reference start in strict mode without the previous approval.
When the harness changes, recapture the reference and the candidate under
the same new fixture. Never carry an approval across a manifest change.

The wrapper installs nothing, requires a new or empty evidence directory and records the
installed artifact hashes, exact step arguments, exit statuses and each step's
log. The two libraries must be distinct. Fixture and installed artifact hashes are
rechecked before and after each step. Whole-step time limits also cover the
original in-process gate: verifier checks get at most 60 seconds, the original
fit gate 300 seconds, comparison 120 seconds, and each full extended capture
3600 seconds by default. `--step-timeout=...` changes the overall step ceiling
(1–21600 seconds); `--timeout=...` remains the extended per-case limit.
It does not silently retry failed cases. Exit 2 means the requested comparison
passed but the candidate is still unqualified. Other failures exit 1.
An input change or step timeout stops further steps. Retain the failed evidence
and check for surviving processes before starting a new qualification run.
An ordinary CI pass is not a substitute for this release numerical check.
