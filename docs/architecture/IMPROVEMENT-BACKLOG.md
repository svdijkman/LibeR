# Deferred improvement opportunities

These are opportunities, not measured speed gains or confirmed bugs. Keep them
separate from the behavior-preserving architectural migration.

| ID | Opportunity | Prerequisite / evidence required |
| --- | --- | --- |
| I01 | Reduce repeated template instantiation/build work | Measure clean/incremental builds after real interfaces exist; retain hot-path inlining |
| I02 | Broaden native data/ownership boundaries | Profile materializations and retention costs; retain subject views and persistent buffers |
| I03 | Enforce request/selection revisions consistently across GUI async work | Sequence tests for stale plots, model changes, cancellation and reconnects before protocol changes |
| I04 | Modular frontend build with component-level tests — implemented during continuation | Four explicit ES-module workbenches, locked reproducible bundles, source/import/strictness/render/reducer/lifecycle tests; real DOM layout testing remains separate |
| I05 | Broader architecture characterisation | The 189 cases cover estimator defaults, native and parallel paths, covariance, solvers, events and errors. [Additional diagnostics](../../tools/README-refactor-extended.md#additional-diagnostics) check small HMM and time-to-event models under both policies and repeated ADVAN13 fits in one process. Mixed-effects outcome models and longer, varied workloads remain open. |
| I06 | Replace private cross-package native helper access with a supported contract | Inventory consumers (including LibeRator multivariate draws), decide API ownership |
| I07 | Consider common runtime packaging | Assess dependency cycles, version cadence and deployment costs versus checked generated sources |
| I08 | Stable small-input `expm1`/`log1p` program evaluation | Existing expressions use `exp(x)-1`/`log(1+x)`; dedicated functions need derivative/rounding and cross-backend validation, not a silent refactor change |
| I09 | Extend headless run services to diagnostics/model editing — implemented during continuation | Model/diagnostic/report/selection services now own these operations; lazy payloads and existing selection/revision acceptance remain intact |
| I10 | Separate durable pending-job journal from client preferences | Requires schema migration and crash/recovery tests; current settings format and write order stay unchanged |
| I11 | Explicit legacy bare-job-ID migration policy | Existing fallback can use a context without rechecking its stored queue; characterize old settings and define mismatch handling before changing migration semantics |
| I12 | External scheduler acknowledgement/publication fault recovery | Fault-inject the gap between external acceptance and metadata publication; the executor port does not claim exactly-once external launch |
| I13 | Reclaim replaced native tape roots before fit teardown | [E17](ERRORS-FIXED.md) bounds the private weighted ODE cache. Original R owners remain protected. Measure which owners are still live and test finalisation, shared tapes, replacement failures and worker completion before shortening their lifetimes. |
| I14 | Durable article-publication receipts | The missing-publication resume bug is fixed, but identifying an interrupted new revision when an older same-source revision exists needs an explicit receipt/schema and crash-injection design |
| I15 | Full React DOM interaction and layout coverage | The browser suite now waits for the LibeRator teaching view to render before its assertions. Broader interaction, accessibility and layout coverage remains open. |
| I16 | Smaller production workbench bundles | Measure whitespace minification/compression and source-map delivery; authored modules are separate already, so this need not change source readability or UI behavior |
| I17 | Profile native-result packing and peak memory | Explicit native results can require a final copy into R matrices/lists; measure large posterior/support outputs before considering caller-owned output views, without weakening ownership or introducing R calls in worker kernels |
| I18 | Extract the remaining R-coupled stochastic execution context | Move native state and serial retaping behind an R-independent owner/port only after mapping ownership, worker quiescence and RNG ordering. Four out-of-line member fragments currently retain transitive R coupling; source splitting or token checks alone do not complete this boundary |

## Evidence from the numerical follow-up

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
returned before any finaliser can run. For a future experiment, count live
owners, active and retained slots, and in-use versus cached allocator bytes
across replacement, failure, shrinkage and regrowth. Check shared and distinct
owners under forced collection and verify gradients as well as objectives.
