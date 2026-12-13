# Migrated boundaries

These original checkpoint notes are supplemented by `CONTINUATION-REPORT.md`
for the completed six-package migration and `SOURCE-MIGRATION-INVENTORY.md`
for final authored sources and include order. Current verification status is in
`IMPLEMENTATION-STATUS.md`.

These are implementation boundaries, not a claim that all large files have
already been redesigned. Line counts describe this migration checkpoint.

## Native evaluation and lifetime

| File | Lines | Responsibility / dependency |
| --- | ---: | --- |
| `LibeRtAD/inst/include/LibeRtAD/program_native.hpp` | 316 | Validated IR and scalar-generic evaluation; CppAD/standard C++, no R/Rcpp |
| `LibeRtAD/inst/include/LibeRtAD/program_r.hpp` | 86 | R-to-IR conversion, compatible `Program` adapter, program/tape handles; includes the R-safe CppAD shim before native evaluation |
| `LibeRtAD/inst/include/LibeRtAD/program.hpp` | 11 | Source-compatible umbrella for existing consumers; no duplicated implementation |
| `LibeRation/src/r_subject_execution_lease.h` | 44 | Explicit main-thread R ownership of engine, objective-tape owners and subject inputs, including a tape-only form; no numerical work or copying |

The lease is a self-contained header included **before** `namespace liberation`
in `pk_engine.cpp`. Existing `pk_engine_*.h` fragments remain textual includes
inside that namespace, with their existing topological order. The weighted and
stochastic and fixed-ETA SAEM contexts declare the lease first so it is destroyed last. Worker pools
join before native data/tape destruction and R-root release. R access never moves
onto the native worker threads.

The compatibility umbrella remains for existing LibeR and external header
consumers. Its retirement requires a deliberate source-compatibility decision;
there is no second evaluator to maintain.

## Application operations

| File | Lines | Owns | Depends on |
| --- | ---: | --- | --- |
| `LibeRation/R/application-run-submission.R` | 141 | Persist-before-send, stable idempotency keys, retry and acknowledgement rules | Intent repository, context store, clock and notification ports |
| `LibeRation/R/application-submission-repository.R` | 80 | Existing durable submission-intent format and recovery readers | Workspace/filesystem infrastructure |
| `LibeRation/R/application-run-reconciliation.R` | 118 | Completed-result lookup/retrieval/import precedence, retries and client-context updates | Run repository, queue result operation, context store, clock and import/notification ports |
| `LibeRation/R/application-run-repository.R` | 19 | Adapter to project list/load/save APIs | Existing workspace contracts and project locking |

`zzz-gui-app.R` binds these services to reactive session state lazily. Service
construction does not read a reactive value or start work. Automatic refresh and
manual Open run use the same import operation. Selection, rendering and
selection-specific AI invalidation remain presentation responsibilities.

The workspace's existing project lock now also protects the queue/job identity
check immediately before creating a run. This closes the stale pre-download
lookup race without changing the on-disk schema or unqueued-run behavior.

## Queue infrastructure

| File | Lines | Owns | Does not own |
| --- | ---: | --- | --- |
| `LibeRties/R/job-repository.R` | 173 | Locked durable submission, idempotency records, verified metadata/results | Worker launching, scheduler commands, GUI or HTTP |
| `LibeRties/R/executor-runtime.R` | 117 | Backend launch, provenance facts, reattachment, accounting, cancellation and termination | Queue claims, capacity, durable job outcomes or result publication |
| `LibeRties/R/queue.R` | 540 | Poll order, claims, quotas, lifecycle/recovery decisions and guarded state publication | Backend command/launch details |

The runtime keeps user cancellation (scheduler acknowledgement required) distinct
from best-effort forced termination. A scheduler exit is not itself authority to
overwrite a worker's published terminal result. Both repository and runtime use
the queue's current root/executor, not a cached copy that becomes stale.

## Enforced contracts

`tools/architecture-check.R` checks dependency direction and the migrated native
ownership convention. `tools/architecture-regression-check.R` runs installed
contract tests, while full ecosystem CI and the original numerical baseline
remain the acceptance gates. These static checks deliberately do not pretend to
understand every dynamic R dependency or replace lifecycle/numerical tests.
