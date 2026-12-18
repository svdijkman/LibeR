# Deferred improvement opportunities

The original opportunity IDs are stable. The register separates implemented
changes, measured effects and limitations. The numerical release gate remains
independent of these targeted checks.

| ID | Opportunity | Status and evidence |
| --- | --- | --- |
| I01 | Reduce repeated template instantiation/build work | Implemented. Header dependencies control recompilation. The optimizer adapter avoids CppAD. |
| I02 | Broaden native data/ownership boundaries | Implemented. Bind columns once per scan and read logical storage directly. Subject views retain their owners. |
| I03 | Check request and selection revisions across GUI work | Implemented. Sequence tests exercise stale patches, changed selections, repeated requests and targeted cancellation in four workbenches. |
| I04 | Modular frontend build with component-level tests — implemented during continuation | Four explicit ES-module workbenches, locked reproducible bundles, source/import/strictness/render/reducer/lifecycle tests; real DOM layout testing remains separate |
| I05 | Broader architecture characterisation | Implemented. [Additional diagnostics](../../tools/README-refactor-extended.md#additional-diagnostics) cover both mixed and fixed-effects outcomes, both policies and a repeated six-fit workload. |
| I06 | Replace private cross-package native helper access with a supported contract | Implemented. LibeRator imports the documented `LibeRation::nm_eta_draws()` interface. |
| I07 | Consider common runtime packaging | Assessment complete. Retain checked generated sources. See the dependency and size analysis below. |
| I08 | Stable small-input `expm1`/`log1p` program evaluation | Implemented. Direct, differentiated and cached evaluations are tested, including the negative tail and conditional graph export ([E20](ERRORS-FIXED.md)). |
| I09 | Extend headless run services to diagnostics/model editing — implemented during continuation | Model/diagnostic/report/selection services now own these operations; lazy payloads and existing selection/revision acceptance remain intact |
| I10 | Separate durable pending-job journal from client preferences | Implemented. Version 10 preferences migrate older pending jobs into a separate versioned journal. Recovery and conflicting writers are tested. |
| I11 | Explicit legacy bare-job-ID migration policy | Implemented. Both stored identity fields must match. Polling and manual open share the same checks. |
| I12 | External scheduler acknowledgement recovery | Implemented for Slurm and Grid Engine. A durable receipt restores the scheduler ID. Missing proof holds capacity until [operator reconciliation](../../LibeRties/README.md). |
| I13 | Reclaim replaced native tape roots before fit teardown | Implemented. [E17](ERRORS-FIXED.md) bounds the private cache. Separate slot references protect borrowed and aliased tapes until each native user has finished. |
| I14 | Durable article-publication receipts | Implemented. The activated manifest binds an article decision to its catalogue ID, revision and model digest. |
| I15 | React DOM interaction and layout coverage | Implemented for four workbenches. Chrome tests exercise desktop and mobile layouts, keyboard navigation, labels and focus. |
| I16 | Smaller production workbench bundles | Implemented. Whitespace minification preserves identifiers and parsed code. CI verifies deterministic output. |
| I17 | Profile native-result packing and peak memory | Implemented. Callers provide output views for posterior and support matrices. The interior solver releases its scratch space before allocating output. |
| I18 | Extract the remaining R-coupled stochastic execution context | Implemented. A standalone C++ owner and serial callbacks replace the implicit dependency of four member kernels on the R adapter. |

## Phase 1 findings

### Workbench revisions and stable arithmetic

The workbenches associate asynchronous work with its originating request and
selection. A late response cannot reopen an earlier fit over a newer one.
Tests also reproduce duplicate clicks on plot and AI requests during an
active worker and cancellation events arriving after the next task starts.

At both signs of `2^-60` the original expansions rounded to zero. Direct
and taped `expm1` and `log1p` now preserve the input increment. Both
derivatives of `expm1(-50)` retain `exp(-50)` even when the value rounds
to -1. Re-record affected old expression caches. An optimised conditional
program is recorded separately on export to avoid invalid CppAD graph
references. Replay tests cover dynamic inputs and successive saves.

The old graph writer also rounded the threshold 1.0000000000000002
to 1. Evaluating a strict comparison at the original threshold then
took the wrong branch. The new writer preserves enough significant
digits for round trips. Older compatible graphs pass the existing checks
before being recorded again from their source. Tests verify the result,
gradient and Hessian on both sides of the threshold and at equality.

### Mixed workloads and tape ownership

The eight fixed and random-intercept HMM and time-to-event fits passed
independent checks under the two policies. Three cycles of six mixed
workloads ran in a single process per build with forced collection every
100 allocations during fits. Each of the 18 records in each build matched
the frozen fresh-process reference, including warnings. The reference
process exited normally after 630 seconds and the phase 1 candidate after
642 seconds. Sampled peaks were 707 and 655 MiB respectively. These are
single-run observations. They do not establish a speedup or exclude leaks.

The tape lifetime diagnostic observed two borrowed slots, then one and
then zero after successive private replacements. With independent owners
released, CppAD in-use allocation fell by 48,459 and 73,389 bytes on the
ADVAN13 fixture and 9,626 and 14,549 bytes on ADVAN6. Cached bytes grew
as storage became reusable. Other contexts or R owners can keep a tape
alive. Failure, aliasing, forced collection and worker completion tests
guard against early release.

## Phase 2 findings

The [workspace journal](../../LibeRation/README.md) is published before
the old settings are overwritten. An empty journal is authoritative.
Independent session changes merge by key and contradictory changes fail
before publication. A restart after queue acceptance reuses the original
submission key. A bare record in another queue survives both polling and
manual import. Ambiguous associations remain untouched. Migration stops
if a damaged record would be lost. A failed journal publish restores
the last committed state in the running client. Recovery checks the
saved run's parent and queue identity in both the index and its payload.

Fake scheduler tests interrupt both sides of acknowledgement capture and
exercise encrypted direct submission, restart, cancellation and a worker
that finishes before metadata publication. An uncertain external launch
cannot be retried automatically. A legacy running worker without an
allocation ID retains its slot. Two simultaneous R processes attempting
to start the same queued job produced one owner. A late duplicate cannot
execute the payload or overwrite an active worker's result. The tests
use no production clusters.

Article tests use local fixtures. A process exit before publication left
revision 1.0.0 in place. A restart followed by exit just after activation
left 1.0.1, which the next run reused without extraction. A different
decision for the same source or a changed model cannot supply this proof.
This covers publication boundaries. It does not recover abandoned locks
inside the directory swap.

## Phase 3 findings

### Native matrix outputs

Each workload in [native-packing.R](../../tools/diagnostics/native-packing.R)
ran in a separate process per build on Windows with R 4.6.0. Each result
matrix held 4,194,304 doubles (32 MiB). Growth is peak resident memory
above the post-collection starting point during the native call. The
diagnostic uses the process high-water mark when it advances and samples
RSS otherwise. Hashing the result and RNG state starts after measurement.

| Workload | Before, MiB | After, MiB | Before, s | After, s |
| --- | ---: | ---: | ---: | ---: |
| Support probabilities | 64.3 | 31.9 | 0.52 | 0.12 |
| Two EM iterations | 63.0 | 31.9 | 1.48 | 0.40 |
| Interior-point solver | 65.3 | 65.3 | 2.25 | 1.83 |
| BAYES posterior | 95.2 | 63.3 | 37.30 | 37.72 |

All four complete result and seed hashes matched. Times are individual
observations. The initial interior-point change allocated output while
the solver still held scratch matrices and reached 97.5 MiB. Splitting
the fitted weights from the final responsibility calculation removed that
overlap. For column-major output, a 64-subject block reuses adjacent
values without changing either the support sum or the subject reduction
order. Tests include a partial block and an invalid final row.

### Input ownership and compilation

The 80-subject, 2,400-row [input diagnostic](../../tools/diagnostics/subject-inputs.R)
found 2,400 parent-column-sized allocations per signature scan. Matching
the storage type eliminated all 23,155,200 bytes in that size class.
Layout, count, projection and prediction/Jacobian hashes agreed. The
retained R vector deltas also agreed. This check excludes native heap
retention. Separate irregular-input checks matched 455 subject views.

Changing a header previously left both packages reporting no work on
incremental installation. Compiler-generated dependencies now rebuild the
affected objects. [Build probes](../../tools/native-build-check.R) check a
transitive edit, unrelated objects, no-op builds and cleanup. On Windows,
clean installs took 51.8 and 147.9 seconds for LibeRtAD and LibeRation.
Unchanged installs took 6.0 and 10.1 seconds. Removing the optimizer
adapter's unused bridge excluded 358 CppAD headers. Its paired compilation
average fell from 4.61 to 3.39 seconds. Both hot engine objects and the
optimizer core stayed byte-identical in that isolated comparison.

### Stochastic execution

`NativeStochasticContext` owns replacement tapes, subject state and its
pool. The adapter keeps borrowed tapes alive until successful replacement.
Workers complete before a failed dispatch returns or any tape is replaced.
Only the coordinator calls the recording, release, covariance, random
number, interrupt and output allocation adapters. The direct worker path
reads native model and event data. The [standalone test](../../LibeRation/tests/native/stochastic-boundaries.cpp)
compiles and executes these kernels without R headers or libraries.

[Twelve comparisons](../../tools/diagnostics/stochastic-execution.R) checked
three proposal kernels over recorded, direct serial, direct two-worker
and ADVAN13 routes. Serialized outputs, RNG state and telemetry matched.
ADVAN13 recorded 11, 57 and 57 replacements for random walk, Laplace and
Student-t respectively.

## Phase 4 findings

The LibeRation document was 449 pixels wide in a 390-pixel viewport.
Its header controls extended to 503 pixels. The controls now have a
separate row on narrow screens. Chrome checks hit-test the controls at
320 and 390 pixels and exercise theme switching, dialog focus, Tab,
Shift+Tab, Escape and return to the opener. The other workbenches cover
drawer visibility, teaching workflows, distinct label associations and
nested dialogs. These checks exercise representative paths in Chrome.
They do not establish complete accessibility or device coverage.

The four post-layout bundles totalled 665,594 bytes with original spacing
and 523,509 after whitespace minification. Independent compression totals
fell from 134,734 to 121,801 bytes with gzip and from 111,844 to 103,208
with Brotli. Syntax rewriting saved only a further 452 gzip bytes. We
kept the same parsed program and identifier names. External maps without
embedded source would add 71,947 gzip bytes if fetched. The distribution
omits them and retains the authored modules. See [frontend checks](../../tools/frontend/README.md).

## Phase 5 decisions

LibeRator's regimen sampler was the only private cross-package native
consumer in the six packages. LibeRation owns the R interface and the
existing native implementation. The public contract preserves draw
order, symmetrisation and the small negative eigenvalue tolerance. An
empty ETA vector consumes no random numbers. LibeRator imports the public
symbol and requires 0.10.11. LibeRation requires LibeRtAD 0.8.3 for the
updated native headers. The local compatibility manifest is beta.22.

Keep the three canonical R sources in `tools/shared` and check all 14
generated copies in CI. LibeRation imports and links to LibeRtAD.
LibeRality imports LibeRation and links to LibeRtAD. LibeRator imports
LibeRation. Neither the catalogue nor the queue needs a hard dependency
on those engines. Putting all helpers in LibeRation would introduce an
import cycle through LibeRtAD. Hosting them in LibeRtAD would make the
catalogue and queue install a compiled engine.

A separate package with no hard dependency on the six would be acyclic.
It would also require another versioned dependency for every installation,
an updated bootstrap and CI matrix, and a review of the two-engine
qualification provenance. The beta.21 Windows archives contained about
161 KB of compressed shared R bindings across the six lazy-load databases,
about 129 KB more than a single complete copy. That is a record-size
estimate before new package overhead. Since 26 July the canonical files
changed in six commits versus 19 for the ecosystem manifest through this
review. Revisit packaging if independent consumers need the runtime API,
the helper release cadence diverges or deployment measurements justify
the extra dependency.

## Local qualification of beta.22

All six packages were built into a fresh library from an archive of
`29bb9e610843ef28179c5cfc59d8084515678b2a` on Windows with R 4.6.0.
The version manifest matched all six installed packages. The subsequent
documentation changes leave the package and numerical test sources intact.

### Strict numerical qualification

All seven steps passed against the accepted `59accac` build without a
transition approval. The original 22 estimator and policy fits were
bit-identical. Both fresh captures matched every one of the 189 archived
records, including warnings and the 26 previously reviewed corrections.
There were 184 successes with 34,035 numerical values and five expected
rejections. No process failed. Optimised ADVAN13/IMP completed successfully.

Independent replay verified the fixture and installed build hashes, the
prior 26 decisions and the complete comparison against both the recaptured
and archived references. The accepted reference remains unchanged.

| Evidence | SHA-256 |
| --- | --- |
| Fixture manifest | `88b92906e22ae20d84802f57e97fd5a2cb0269b3f19e735f7eeab751646f9acd` |
| Ordered record digests, all three captures | `e7b9e012825441c644db366a9edcae5b5dee5902bbb52736c6e5fc515ee66c18` |
| Local strict comparison file | `282fa6919638488f109f1d998942ad513c19000356e517db81bd6d711cc72186` |

### Package and application checks

The local CI script passed all six package checks. Its two accepted
notes concerned the Eigen warning pragmas and the Windows large-object
flag. The installer, architecture, build, synchronized-source and
cross-package integration checks passed. The six browser suites ran
separately, all 53 frontend tests passed and all four bundles rebuilt
exactly. The three parallel-worker tests skipped in CRAN mode also
passed separately.

One internal test warning in the LibeRator hosted teaching fixture
occurred when Windows could not apply the requested file permissions
to a synthetic record. A separate probe with two existing files reproduced
the failure at 262 characters and succeeded at 244. The same package check
with detailed warning reporting passed without that warning under a shorter
temporary root. Use short Windows workspace and temporary paths. The file
permission helper still has this limitation.

These runs did not exercise macOS, Linux, live schedulers, external
estimation engines, optional ncar comparisons or clinical validation.
Raw records and logs stay under `releases/local-only/deferred/`.

### Additional reproducibility checks

The final installation matched all eight outcome-family and twelve
stochastic comparisons. The four subject-input hashes and all four
matrix-result and seed hashes matched. At the final revision peak
growth was 34.2, 31.9, 65.0 and 63.8 MiB in the table's workload order.
A fresh stress run repeated the complete six-fit workload three times
in one R process. All 18 records, including warnings, matched the accepted
reference. The process exited normally after 673 seconds with a sampled
peak of 655 MiB.

## Earlier numerical follow-up

### I05

The four additional outcome cases passed their independent checks under
both numerical policies. The merged reference and `cb3d384` also agreed
on the encoded objectives, derivatives, fits and HMM decoding.

On Windows with R 4.6.0, two cycles of optimised ADVAN13 IMP followed by
FOCEI ran in one supervised R process with forced collection every 100
allocations during fits. All four canonical records matched the accepted
fresh-process reference, including warnings and diagnostic counters. The
process exited normally after 241 seconds. Sampled peak RSS was 706 MiB,
and the R heap after collection was 44.5 MiB after both FOCEI fits. This
short stress test does not exclude leaks in longer or different workloads.

### I13

Two subjects sharing a four-tape budget exposed a separate private cache
problem. Alternating support sizes (3, 1) and (1, 3) left six recorded tapes
available for reuse. The cache now reserves all active slots before retaining
any spare entries. Shrinkage and redistribution tests on ADVAN6 and ADVAN13,
with one and two native threads, reproduced fresh objectives and gradients.
The limit concerns retained support tapes. It is not a byte limit on the
allocator, solver workspace or the entire process.

The original R external pointers can also be live through subject evaluators,
other contexts or multiple entries sharing a tape. Stochastic native retaping
already replaces its privately owned tape. Releasing a borrowed R root early
requires evidence that its last native user is finished and that workers have
returned before any finaliser can run. See the subsequent
[lifetime measurements](#mixed-workloads-and-tape-ownership).
