# Numerical reference and review history

## Current reference

Use `59accac2a92de72a6d89754dec6c59dd6a5dc970` for both numerical suites.

**Strict release qualification passed** on Windows with R 4.6.0 and
Rtools45. All seven steps passed on the reviewed installation and an
independent clean build of `2641cc9b1b633da8f9ff0b5932d2066fbadb2c55`.
That commit added only documentation to `59accac`. Both packages were
rebuilt from source in a separate library. No approval file or numerical
tolerance was used.

| Check | Result |
| --- | --- |
| Original 22 fits | All four recorded fields matched bit for bit in every fit |
| Extended 189 cases | 184 identical successes and five identical expected rejections |
| Numerical values compared | 34,035 across the successful extended cases |
| Crashes, timeouts, unexpected errors or input changes | None |

Both fresh captures matched every frozen record, including warnings.
Recomputing the strict comparison against the frozen reference reproduced
the entire saved report. These short runs test numerical reproducibility.
They do not establish population convergence, external agreement or
clinical validity.

### Review decision

The operator explicitly accepted the 26 corrected successful records after
[reviewing the changes](ETA-HESSIAN-2026-12-13.md#impact-on-the-189-cases).
They comprise 12 changes to population estimates, six objective changes
with the same population estimates and eight changes confined to covariance
or diagnostics. All other records matched the previous reference exactly,
including the five expected compatibility rejections. The reference contains
**184 successes and five expected rejections**.

The separate 22-fit suite uses the same corrected build. Only compatibility
GQ changed in that suite. Its objective, THETA, OMEGA and SIGMA matched
the unconditional replay control. This is a separate 100-subject example
of the same Hessian correction.

The original comparisons with `43d573e` still fail strict preservation.
The operator's decision replaces the reference for later comparisons.
It does not extend the earlier FOCEI approval or waive future differences.
Run [the release command](../../tools/README-refactor-extended.md#release-entry-point)
in strict mode without an approvals file. If the harness changes, recapture
both builds under the new harness and retain the previous evidence.

### Retained evidence

The local archive is `releases/local-only/qualification-59accac/`.
Its `reference/` directory contains both frozen suites, the previous
strict comparison, the change tables, checksums and `acceptance.json`.
The decision records the 26 case names and both hashes for each pair.
The archive also includes the matching harness and a copy of the reviewed
installation in `reference-library.tar.gz`. The `strict/` directory holds
the seven-step run, including both captures and `extended-comparison.rds`.
The clean build is in `candidate-library.tar.gz`. Test extractions of both
installations reproduced every installed file byte for byte. Build
provenance includes absolute library paths.

| Evidence | SHA-256 |
| --- | --- |
| Schema 2 manifest | `88b92906e22ae20d84802f57e97fd5a2cb0269b3f19e735f7eeab751646f9acd` |
| Reviewed installation provenance | `87ee7756497529401aa9e5d0ec43ff99ea953e33e356f115cc7cf200c2859f54` |
| Ordered reference record hashes | `e7b9e012825441c644db366a9edcae5b5dee5902bbb52736c6e5fc515ee66c18` |
| Extended reference file | `9ad27e3e9fb6456a12728555242509b91f1683ecb20f2e95479069fe3c9cad72` |
| 22-fit reference file | `d3e65e3ebd0dcd132d0de4f43ecd65a4526159b0a5c3f99b327a7a6b250e8232` |
| 26-case acceptance record | `4cc968f83e99e678f91363850d2fb9c3e224916333dd8eb354a01f7462c10080` |
| Reference checksums file | `a70af36f047cfbd8503ff156093f1e87aabe31c3c65de210cea74b3e6cc74e9a` |
| Clean installation provenance | `57940b4bf77b7bacdd3e398ee246131414f123b49d23a4148d99d3202daf1ca9` |
| Strict qualification report | `282fa6919638488f109f1d998942ad513c19000356e517db81bd6d711cc72186` |
| Archive checksums file | `51fa4bd47dd1859a6cf3119285e69408bf295077b4266fb9b98774b75d392fdf` |

## Previous reference after PR 2

The previous reference was `43d573ea02eabdf19cc5fcd374feffad57e78b0a`.
Its tree matches the tested PR head `f1ab0a9`. The fixes in `3f555c5` and
`8778cb3` address E14 and E15.
See the [repair analysis](NUMERICAL-REPAIR-2026-12-11.md) for the failing
paths and independent regression checks.

### Decision and limits

The operator accepted the six known FOCEI errors becoming successful results.
The decision covers ADVAN11, ADVAN6 and ADVAN13 under both numerical policies,
at indices 40, 52, 55, 110, 122 and 125. It applies only to those exact
results and the reviewed pair of builds. That approval covered no changed
successful outputs. Optimised ADVAN13/IMP matched the original successful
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

### Reproducibility

The installed candidate retained its original label `b3eb3f9-scoped-repair`.
The actual installed artifact hashes and environment determine build identity.
Local evidence is excluded from Git. The original captures, earlier crashes
and strict comparisons remain in place. The earlier reference is a separate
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
