# Deferred improvement opportunities

These are opportunities, not measured speed gains or confirmed bugs. Keep them
separate from the behavior-preserving architectural migration.

| ID | Opportunity | Prerequisite / evidence required |
| --- | --- | --- |
| I01 | Reduce repeated template instantiation/build work | Measure clean/incremental builds after real interfaces exist; retain hot-path inlining |
| I02 | Broaden native data/ownership boundaries | Profile materializations and retention costs; retain subject views and persistent buffers |
| I03 | Enforce request/selection revisions consistently across GUI async work | Sequence tests for stale plots, model changes, cancellation and reconnects before protocol changes |
| I04 | Modular frontend build with component-level tests | Reproducible build and semantic equivalence; no framework replacement needed |
| I05 | Broader architecture characterization matrix | Multiple solvers/events, HMM/TTE, covariance, random effects, unsupported controls and error paths |
| I06 | Replace private cross-package native helper access with a supported contract | Inventory consumers (including LibeRator multivariate draws), decide API ownership |
| I07 | Consider common runtime packaging | Assess dependency cycles, version cadence and deployment costs versus checked generated sources |
| I08 | Stable small-input `expm1`/`log1p` program evaluation | Existing expressions use `exp(x)-1`/`log(1+x)`; dedicated functions need derivative/rounding and cross-backend validation, not a silent refactor change |
| I09 | Headless completed-result reconciliation/import | Build on submission context-store boundary; test duplicate import, delayed download, selection changes and workspace recovery |
| I10 | Separate durable pending-job journal from client preferences | Requires schema migration and crash/recovery tests; current settings format and write order stay unchanged |
