# Curvature at the returned conditional mode

The [accepted reference](NUMERICAL-REFERENCE-2026-12-13.md) is the numerical
code from `43d573e`. A separate investigation found that its exact conditional
Hessian could describe a discarded trial. Commit `3a7045b` corrects that
defect (E16). This changes some previously successful outputs. The six
reviewed FOCEI corrections do not authorise these changes.

## Why the Hessian was wrong

In [the ETA optimiser](../../LibeRation/src/pk_engine_eta_optimizer.h),
each line-search trial calls CppAD's zero-order forward sweep. That sweep
leaves the trial's values on the tape. The optimiser keeps the previous
accepted ETA, value and gradient when all 32 trials are rejected or when
an improving trial has a non-finite gradient. On a fixed tape the Hessian
calculation reused the trial's zero-order values. A relaxed gradient check
could even convert status 52 into success before the calculation.

The fix restores the accepted point before that status check when an exact
Hessian is requested. It counts the extra evaluation. Recovery after a tape
replacement already replayed the accepted point. Fixed-tape calls without a
Hessian still avoid the extra sweep.

Adaptive Gaussian quadrature and importance sampling transform their nodes
using the conditional curvature. The Gaussian proposal covariance is twice
the inverse Hessian of the conditional objective. SAEM also uses importance
sampling to score replicates, even with a single replicate. Its reported
objective can therefore change independently of its parameter trajectory.

## Independent checks

- A [native regression](../../LibeRation/tests/native/numerical-boundaries.cpp)
  uses the strictly convex function `2^-75 (z^4 + z^2 - z)` with `z = 2^53 x`.
  Every trial from zero is rejected. The original code gave 30,064,771,072
  instead of 4,294,967,296, exactly seven times the true curvature. The
  regression covers both final statuses. A second function has a finite
  trial value and singular gradient. Its retained point has curvature 1.5.
- The [IV bolus regression](../../LibeRation/tests/testthat/test-eta-mode-curvature.R)
  differentiates the proportional-error likelihood and normal ETA prior
  analytically. It checks the returned Hessian, a fresh derivative evaluation
  and the resulting importance proposal under both numerical policies.
- On the 40-subject IV bolus benchmark (seed 20260713), 6 of 40 Hessians
  disagreed with fresh evaluations under each policy before the fix. All
  80 agreed afterwards, with a maximum relative difference of 3.04 × 10⁻¹⁵
  from the analytical formula. All 80 ETAs and gradients were unchanged.
- A disposable control built from `43d573e` changed only the last argument
  of `objective_eta_hessian(*active_tape, point, positions, false)` to `true`.
  This recalculates the zero-order sweep for every exact Hessian. It agreed
  with the selective fix on all 80 curvatures and the original 22 fits'
  objective, THETA, OMEGA and SIGMA bytes. This control shares the production
  differentiation code. The analytical checks provide an independent reference.

## Original 22 fits

On Windows with R 4.6.0 and Rtools45, 21 fits matched the accepted reference
bit for bit. Compatibility-mode GQ changed in all four recorded fields.
The Hessian-only build, the build including the ODE cache limit (`c47d581`)
and the unconditional replay control agreed exactly on all 22 fits.

For the same 100-subject synthetic IV bolus example, order-three adaptive
GQ, seed 20260713 and tolerance 10⁻⁷, the following results separate the
two-iteration fixture from a run allowing up to 100 outer iterations.

| Compatibility GQ | Reference objective | Corrected objective | Largest absolute THETA change |
| --- | ---: | ---: | ---: |
| Original short run | −608.409438324681 | −608.412060366401 | 2.790 × 10⁻⁵ |
| At reported convergence | −622.832081956059 | −622.832082182124 | 7.029 × 10⁻⁵ |

In the longer run, the reference reported convergence after 17 iterations
and the correction after 13. The corrected fit and control agreed exactly
on the objective, parameters, ETAs and termination information. Optimised
GQ was unchanged across all three builds and converged after seven iterations.
These results describe one synthetic example. They do not establish a general
bound on the effect of the defect or clinical suitability.
