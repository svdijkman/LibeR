# Deferred improvement opportunities

These are opportunities, not measured speed gains or confirmed bugs. Keep them
separate from the behavior-preserving architectural migration.

| ID | Opportunity | Prerequisite / evidence required |
| --- | --- | --- |
| I01 | Reduce repeated template instantiation/build work | Measure clean/incremental builds after real interfaces exist; retain hot-path inlining |
| I02 | Broaden native data/ownership boundaries | Profile materializations and retention costs; retain subject views and persistent buffers |
| I03 | Enforce request/selection revisions consistently across GUI async work | Sequence tests for stale plots, model changes, cancellation and reconnects before protocol changes |
| I04 | Modular frontend build with component-level tests — implemented during continuation | Four explicit ES-module workbenches, locked reproducible bundles, source/import/strictness/render/reducer/lifecycle tests; real DOM layout testing remains separate |
| I05 | Broader architecture characterization matrix — partially delivered in review follow-up | The maintained 189-case matrix adds estimator defaults, native/parallel paths, covariance, multiple PK solvers/events and explicit error classifications. HMM/TTE and wider long-lived-session stress coverage remain separate work; preservation is not scientific validation |
| I06 | Replace private cross-package native helper access with a supported contract | Inventory consumers (including LibeRator multivariate draws), decide API ownership |
| I07 | Consider common runtime packaging | Assess dependency cycles, version cadence and deployment costs versus checked generated sources |
| I08 | Stable small-input `expm1`/`log1p` program evaluation | Existing expressions use `exp(x)-1`/`log(1+x)`; dedicated functions need derivative/rounding and cross-backend validation, not a silent refactor change |
| I09 | Extend headless run services to diagnostics/model editing — implemented during continuation | Model/diagnostic/report/selection services now own these operations; lazy payloads and existing selection/revision acceptance remain intact |
| I10 | Separate durable pending-job journal from client preferences | Requires schema migration and crash/recovery tests; current settings format and write order stay unchanged |
| I11 | Explicit legacy bare-job-ID migration policy | Existing fallback can use a context without rechecking its stored queue; characterize old settings and define mismatch handling before changing migration semantics |
| I12 | External scheduler acknowledgement/publication fault recovery | Fault-inject the gap between external acceptance and metadata publication; the executor port does not claim exactly-once external launch |
| I13 | Reclaim replaced native tape roots before fit teardown | The safe lease retains original owners throughout a fit; measure memory and prove replacement lifetime/worker quiescence before shortening retention |
| I14 | Durable article-publication receipts | The missing-publication resume bug is fixed, but identifying an interrupted new revision when an older same-source revision exists needs an explicit receipt/schema and crash-injection design |
| I15 | Full React DOM interaction/layout coverage | Headless element/hook/transport tests do not replace real React reconciliation, accessibility or browser layout testing; introduce a reliable bounded harness independently of the previously hanging browser setup |
| I16 | Smaller production workbench bundles | Measure whitespace minification/compression and source-map delivery; authored modules are separate already, so this need not change source readability or UI behavior |
| I17 | Profile native-result packing and peak memory | Explicit native results can require a final copy into R matrices/lists; measure large posterior/support outputs before considering caller-owned output views, without weakening ownership or introducing R calls in worker kernels |
| I18 | Extract the remaining R-coupled stochastic execution context | Move native state and serial retaping behind an R-independent owner/port only after mapping ownership, worker quiescence and RNG ordering. Four out-of-line member fragments currently retain transitive R coupling; source splitting or token checks alone do not complete this boundary |
