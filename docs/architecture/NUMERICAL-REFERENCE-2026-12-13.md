# Numerical reference after PR 2

Use the numerical sources merged at `43d573ea02eabdf19cc5fcd374feffad57e78b0a`
as the reference for subsequent investigations. Its tree matches the tested
PR head `f1ab0a9`. The fixes in `3f555c5` and `8778cb3` address E14 and E15.
See the [repair analysis](NUMERICAL-REPAIR-2026-12-11.md) for the failing
paths and independent regression checks.

## Decision and limits

The operator accepted the six known FOCEI errors becoming successful results.
The decision covers ADVAN11, ADVAN6 and ADVAN13 under both numerical policies,
at indices 40, 52, 55, 110, 122 and 125. It applies only to those exact
results and the reviewed pair of builds. No approval covers a changed
successful output. Optimised ADVAN13/IMP matched the original successful
record, including all 286 numeric fields.

Two complete schema 2 captures on Windows with R 4.6.0 reproduced the earlier
records of each build. Per-worker fixture and installed artifact checks passed.
The 22 original estimator-policy checks passed. All 178 previously successful
outputs matched bit for bit, and all five expected rejections were unchanged.
The corrected reference contains **184 successes and five expected rejections**.

Strict preservation against `4d2173d` failed on the six corrections. The
reviewed comparison passed and was replayed against the saved captures.
The release wrapper at `986db97` subsequently ran both builds again with
the original approval. All seven steps passed. An independent replay
confirmed that each build reproduced its 189 saved records, including
warnings, and that the reviewed report matched the archived report exactly.
Strict preservation still failed on those six cases.

These short fixtures do not establish population convergence or clinical
validity. In particular the six FOCEI fits stopped at the outer iteration limit.

## Reproducibility

The installed candidate retained its original label `b3eb3f9-scoped-repair`.
The actual installed artifact hashes and environment determine build identity.
Local evidence is excluded from Git. The original captures, earlier crashes
and strict comparisons remain in place. The accepted reference is a separate
copy under `releases/local-only/qualification-43d573e/reference/`.

| Evidence | SHA-256 |
| --- | --- |
| Schema 2 manifest | `2de63dcbf626acd95414585e9c4de6bbd8c9d8d116c9753070c68171b27d1c30` |
| Ordered corrected record hashes | `93c70a68c472fdc65cc7a5c8871bf56412ecf485b27d76c1905fa328d9aef1dd` |
| Corrected capture file | `d3fe8d8a0080570f330c3265d2155b3bbd30be73530e77336304109d3052447a` |
| Original 22-fit reference file | `0cd32dbf5dba26d35f2d057a06f303f4ac4280df192945407fe17b365112030b` |
| Six-case approval file | `60ab3d749f4380dc4680b17426795ca815f3478246abf8d61e55f7dee40246c6` |

For this harness the result digest is
`.liber_extended_hash(vapply(capture$records, function(r) r$sha256, character(1)))`.
File hashes include the execution journal, so new captures can have identical
results and distinct file hashes. Always validate the full capture and compare
using the matching harness. The digest alone cannot establish qualification.

The five fixture files at commit `986db97` reproduce this manifest. Later
command-line safeguards change the driver fingerprint. To replay the historical
decision, set `--root` to the archived fixture directory from that commit and
use the original approval with its evidence. Comparing a new build always
requires a separate run.

Run [the release command](../../tools/README-refactor-extended.md#release-entry-point)
in strict mode when comparing a later change against this reference. If the
harness changes, use it to capture both builds afresh. Retain the previous
manifest with its original evidence.
