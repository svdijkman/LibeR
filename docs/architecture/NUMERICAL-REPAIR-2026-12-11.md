# Native estimation repairs, 11 December 2026

This follows [review findings R02 and R07](REVIEW-FOLLOWUP-2026-12-11.md).
The original failed captures and early diagnostic builds are retained.
All fits used synthetic data, R 4.6.0 on Windows and isolated libraries.

## Full matrix result

All 189 cases completed in fresh processes. The repaired build returned
**184 successful outputs and five expected compatibility rejections**.
There were no unexpected errors, crashes or timeouts.

| Saved reference | Bit-identical successes | Unchanged rejections | Changes to success |
| --- | ---: | ---: | --- |
| Pre-refactor `4d2173d` | 178 (32,769 numeric fields) | 5 | Six FOCEI errors |
| Reviewed build with the IMP exit | 177 (32,483 numeric fields) | 5 | Six FOCEI errors and one process failure |

The complete comparison used the archived H1 driver and fixtures to match
the original captures. It checked the output trees, metadata, warnings and
statuses with H1's existing timing exclusions. The final manifest and
installed artifact hashes were rechecked. H1 lacks the later per-worker
integrity checks. Case 127 matched its entire pre-refactor record. The
separate GC stress test also matched its output tree, including all 286
numeric fields.

**Strict preservation failed and release qualification remains blocked.**
This was the original H1 verdict. The [subsequent review and corrected
reference](NUMERICAL-REFERENCE-2026-12-13.md) retain it and record a separate
schema 2 qualification with the six accepted corrections.

The comparison against `4d2173d` exited 1 solely because the six historical
FOCEI errors became successes. No baseline was replaced and no approval
was supplied. See `comparison.log` and `inspect-results.log` in the final
evidence directory below.

## Optimised ADVAN13/IMP

When the first M-step created an L-BFGS history, the only protected R external
pointer went out of scope before optimisation. The remaining raw C++ pointer
and raw `SEXP` could not keep it alive. R allocations during tape recording or
result construction could trigger the finaliser. IMP then passed the returned
state to its next M-step. Both weighted and fixed-ETA adapters had this defect.

The symbol-enabled reproduction with collection every 100 allocations
recorded Windows exception `0xC0000005`, reading address `0x8`. The instruction
at DLL offset `0x1c5b00` compared the dimension at offset eight through a null
state pointer (`R15 = 0`). Rtools `addr2line` mapped it to
`SaemLbfgsState::prepare` in `pk_engine_saem.h`, inlined into
`optimize_saem_fixed_eta`. This identifies the failing operation in the
instrumented reproduction. Earlier stripped binaries lack equivalent traces.

The adapters now keep a typed `Rcpp::XPtr` live until the result list owns
the state. A cleared or wrong-class state raises an R error before native use.
`test-native-mstep-lifetime.R` forces collection in isolated children and
checks reuse and rejection of a serialised pointer. The full ADVAN13/IMP
stress case completed both native M-steps, reused the history, and took zero
fallbacks. Its canonical output matched the successful pre-refactor baseline.

## FOCEI

The initial gradient error originated inside the conditional mode search.
In all six original fixtures, a trial changed a recorded CppAD comparison.
The coordinator clipped that trial to an ETA displacement of two and restarted
the whole optimiser. The new starting point caused the opposite overshoot.
Each evaluation exhausted twelve recordings alternating between 2 and 0 for
the first subject. Both numerical policies produced the same pattern.

| Fixture | First path-changing trial from ETA 0 | Next trial from ETA 2 |
| --- | ---: | ---: |
| ADVAN11, three compartments | 15.28209 | −263586.86 |
| ADVAN6 | 4.57805 | −6.98523 × 10¹³ |
| ADVAN13 | 4.57805 | −6.98524 × 10¹³ |

The coordinator now detects a repeated freshly recorded anchor or exhaustion
of the existing restart limit. It resumes from the supplied starting ETA and
retains the accepted point, BFGS history and step length across comparison
changes within that search. Extreme or invalid provisional recordings cause
backtracking. A valid replacement must pass the comparison guard before its
derivatives can be used. Recording exceptions abort the unfinished CppAD
recording, and a failed set of recordings leaves the old tape owners intact.

The native tests cover smooth and piecewise objectives, invalid starts,
rejected trials and repeated invalid replacements. The R tests check the
compiled value, gradient, cache and conditional modes for all six cases.
They compare the ODE examples with the analytical ADVAN1 solution on the
same observations and independently check the ADVAN11 gradient by central
differences. The estimator still uses automatic differentiation.

The 20-subject runs in both policies used the persistent C++ population
objective and recorded zero gradient fallbacks. All 120 final conditional
modes converged. The two-iteration outer optimisations reported code 1, so
these short fixtures do not establish population parameter convergence.

| FOCEI model | Compatibility objective | Optimised objective |
| --- | ---: | ---: |
| ADVAN11 | −180.979907366267 | −180.979907366267 |
| ADVAN6 | −35.4241750742875 | −35.4241750742875 |
| ADVAN13 | −35.4241742219602 | −35.4241742219602 |

## Scope and evidence

The original 22 estimator-policy fits matched the pre-refactor baseline
bit-for-bit. The LibeRation suite passed 2,842 assertions with zero failures
or test warnings. At startup R reported that testthat was built with R 4.6.1.
Five tests were skipped, covering the opt-in browser,
NONMEM and nlmixr2 runs and two checks requiring ncar. Both standalone
native executables passed, as did the architecture dependency check and
92 assertions in the branch's extended comparison verifier.

An exploratory build also refreshed curvature after failed line searches
outside retaping. This changed previously successful quadrature and importance
sampling results. That experiment stopped after 55 cases. The final change
restores the accepted branch only for the new retaping recovery. Behaviour of
unrelated exact-Hessian callers after rejected trials remains a separate
question.

Local evidence lives under `releases/local-only/`.

| Directory | Evidence |
| --- | --- |
| `review-followup-2026-12-11/` | Original H1 captures, fixture archive and separate H2 crash record |
| `numerical-repair-20261211/` | `imp-symbols-gc100.stack`, supervisor record and pre-fix GC failures |
| `numerics-check/` | Six instrumented traces, trace diff and partial exploratory run |
| `numerics-check/scoped/` | Final build log, forced-GC fit, native checks and baseline comparisons |
