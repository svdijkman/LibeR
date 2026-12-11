# Errors fixed during architectural migration

This log distinguishes confirmed defects from structural changes and speculative
opportunities. No numerical defect is assumed merely because code is large.

| ID | Confirmed error | Correction | Regression evidence |
| --- | --- | --- | --- |
| E01 | Replaying an idempotent submission after loss of `metadata.rds` ignored a recoverable `metadata.rds.previous` and could reset an already completed job to queued | The durable repository treats either metadata record as an existing job and uses the established recovery/validation reader; invalid records still fail closed | Reproduced against the original `queue.R` from baseline HEAD: complete keyed job, move primary metadata to `.previous`, replay the same key; old status became queued. New test in `LibeRties/tests/testthat/test-job-repository.R` requires completed status and same job identity |
| E02 | Replaying a submission when only the idempotency claim's `.previous` record survived ignored the existing claim and created a duplicate job | Recover the existing claim through the established durable reader when either primary or recovery copy exists | Original queue produced two job IDs; new regression requires the same ID, one job and continued rejection of a different payload for that key |
| E03 | The numerical refactor gate could silently skip missing mode/method records because it iterated over `names(NULL)`, falsely reporting bit identity | Validate the exact mode/method/field structure and byte/value consistency before running comparisons | `tools/refactor-gate-check.R` rejects missing modes, estimators, fields, empty objectives, inconsistent bytes, duplicate keys and non-finite evidence |

Implementation entries will be added only when a defect is reproduced or its
cause is established. Dependency extraction alone is not logged as a bug fix.
