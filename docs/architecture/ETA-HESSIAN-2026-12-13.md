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

## A separate failure in GQ uncertainty estimates

The 40-subject IV bolus covariance example exposed a different problem
(E18). It occurred on the merged build, the corrected Hessian build and
the unconditional replay control. It persisted when the outer optimiser
reported convergence. The first THETA was about 1.82 and its reported
sandwich standard error was about 6.8 million.

At a fixed fitted point, GQ estimates information using a numerical
Jacobian of the quadrature scores with the proposal fixed. A rule that
works for the objective may have too few nodes to estimate that Jacobian.
At order three, the smallest eigenvalue was about −215. The existing
diagonal adjustment moved it just above zero. The sandwich formula uses
the inverse twice, amplifying the error. Increasing the order at the same
parameters showed why accepting the first positive matrix is inadequate.

| Tensor order | Smallest information eigenvalue | THETA1 standard error |
| ---: | ---: | ---: |
| 3 | −214.927 | 6,785,363 after adjustment |
| 5 | 35.378 | 0.123689 |
| 9 | 35.327 | 0.083809 |
| 15 | 35.314 | 0.085628 |
| 23 | 35.313 | 0.085666 |
| Continuous reference | 35.313 | 0.08566627 |

The reference integrates the analytical joint derivatives over each
subject's ETA. For a negative twice log likelihood, marginal curvature
equals the posterior mean of the conditional Hessian minus half the
posterior covariance of the gradient. Halving the integration step from
0.002 to 0.001 and extending the interval from ±3 to ±3.5 changed the
standard errors by less than 10⁻¹¹. An independent calculation integrating
over log individual clearance agreed. The [two-subject regression](../../LibeRation/tests/testthat/test-gq-covariance-resolution.R)
uses that change of variable and adaptive integration.

Commit `cb3d384` checks for a minimum eigenvalue below the negative
regularisation floor. Tensor GQ then refines the covariance rule while
holding the fitted parameters, proposal modes and curvature fixed. The
fitting grid and point limit stay intact. For each matrix entry, the
absolute change is divided by the geometric mean of the two corresponding
diagonal entries of the previous matrix. Both the information and covariance
must agree within 0.001 on two successive stable finer grids. The result
records the evaluated order and the refinement history. Objective telemetry
describes the selected grid.

If refinement cannot establish agreement, explicit Hessian and sandwich
requests fail with a diagnostic. Automatic selection may use a stable
subject-score matrix and records the reason. No refinement changes a
Smolyak level. A positive initial matrix does not trigger this recovery,
so a separate grid sensitivity check remains useful.

On the 40-subject example the three-iteration and converged runs under
both policies used final covariance orders 23 or 35. The largest relative
discrepancy from direct integration across all 16 standard errors was
6.31 × 10⁻⁶ or less. These checks concern the covariance at each fitted
point. The short fits still stopped at their iteration limit.

## High-order Gauss-Hermite weights

The refinement can reach orders where the original one-dimensional rule
lost accuracy in its tails (E19). The Jacobi matrix eigenvalues give the
nodes. Squaring the first component of each normalised eigenvector gives
the corresponding weight in exact arithmetic. At order 50, the two outer
weights should both be about 1.035 × 10⁻³⁷. Their computed values differed
by a factor of more than ten. The weights still summed to nearly one.
The 98th standard normal moment exposed the error because the outer nodes
contribute heavily to that integral.

In [the rule constructor](../../LibeRtAD/src/ad_engine.cpp), commit
`59accac` keeps the original nodes. When the smallest squared component
falls below double-precision machine epsilon, it computes each weight as
the reciprocal of the sum of squared orthonormal Hermite polynomials of
degrees zero through n − 1 at that node.

On the Windows build, all nodes and all rules of orders 1–23 stayed
bit-identical. Only the weights and log weights of orders 24–50 changed.
The order-50 relative error for moment 98 fell from 1.335 to 2.23 × 10⁻¹⁵
or less. Across orders 24–50 the maximum relative error for all even
moments up to degree 2n − 2 was below 9 × 10⁻¹⁵. The
[regression test](../../LibeRtAD/tests/testthat/test-quadrature.R)
covers orders 1–50. These checks apply to the one-dimensional rules used
in the tensor product. The sparse Smolyak grid retains its own pruning
step. Repeating the four covariance checks with the new installed library
gave the same bound of 6.31 × 10⁻⁶ on the relative standard error discrepancy.

## Impact on the 189 cases

**Strict preservation failed.** The Windows build at `59accac` produced
184 successful records and the same five expected rejections as the
accepted reference. No worker crashed. Of the 184, 158 matched bit for bit
and 26 changed. Every FOCEI record and every ADVAN13 record was preserved,
including optimised IMP. Warnings and convergence codes were unchanged
throughout. The three changed GQ fixtures reached their iteration limits.

Each row below counts a record once. A population change means at least one
of THETA, OMEGA or SIGMA changed. All 12 such records also changed objective.

| Method | Population change | Objective change with same population estimates | Covariance or diagnostics only | Total |
| --- | ---: | ---: | ---: | ---: |
| GQ | 3 | 0 | 0 | 3 |
| IMP | 9 | 3 | 6 | 18 |
| SAEM | 0 | 3 | 2 | 5 |
| **Total** | **12** | **6** | **8** | **26** |

One of the six in the middle column also changed a subject ETA by
7.20 × 10⁻¹⁷. The largest absolute changes over the 189 fixtures were
4.932 × 10⁻⁴ in objective, 2.720 × 10⁻⁴ in THETA, 9.373 × 10⁻⁶ in
OMEGA, 1.540 × 10⁻⁶ in SIGMA and 1.345 × 10⁻⁵ in ETA, rounded upwards.
The 22-fit check above uses a different sample and iteration limit.

### Affected cases by policy

| Policy and estimator | Population change | Objective change with same population estimates | Covariance or diagnostics only |
| --- | --- | --- | --- |
| Compatibility GQ | default, covariance | — | — |
| Optimised GQ | covariance | — | — |
| Compatibility IMP | default, covariance, parallel2, two-compartment, full-omega, advan16-radau, advan17-radau | advan6 | oral, three-compartment, infusion-steady-state, iov, advan18-dde |
| Optimised IMP | advan6, advan17-radau | iov, advan16-radau | covariance |
| Compatibility SAEM | — | iov, advan17-radau | covariance |
| Optimised SAEM | — | advan17-radau | covariance |

### Separating the fixes

The build with the Hessian correction and the ODE tape limit (`c47d581`)
already changed the same 26 records. On a targeted rerun of those cases,
the unconditional replay control reproduced the final objectives, THETA,
OMEGA, SIGMA, subject ETAs, convergence codes and warnings bit for bit.
Compared with `c47d581`, 20 control records were identical in full. In
the remaining six only `covariance/objective_telemetry/proposal_mode_evaluations`
differed. The selective fix counts the additional evaluation after a
rejection. The control refreshes the tape inside the Hessian calculation.
Thus the 26 changes in fitted results or diagnostics can be reproduced
without the ODE cache change. This targeted run covers only those 26 cases.

Adding the GQ refinement (`cb3d384`)
changed only the two GQ covariance objects. Adding the tail weight fix
changed only the order-35 covariance object, with an additional maximum
absolute change of 2.42 × 10⁻¹¹ in its standard errors. Neither step
changed fitted values in either suite.

| GQ covariance fixture | Reference THETA1 SE | Final THETA1 SE | Final order |
| --- | ---: | ---: | ---: |
| Compatibility | 7,467,585.64 | 0.08206889 | 35 |
| Optimised | 6,784,873.32 | 0.08566744 | 23 |

These figures use the short fixture fits. The earlier order sensitivity
table uses a single fixed point. The new grids removed the diagonal
adjustment in both cases. The largest absolute change in standard error
outside GQ was 2.55 × 10⁻⁷ or less, in compatibility IMP.

## Verification and review

The full captures used the same schema 2 fixture on Windows with R 4.6.0.
The reference recaptured with the updated driver reproduced the archived
reference records exactly. The final candidate combined the unchanged
installed LibeRation code from `cb3d384` with LibeRtAD from `59accac`.
The original 22 fits and the 189 cases were captured separately. Recomputing
the three extended comparisons against the reference, `c47d581` and
`cb3d384` reproduced all three saved reports. All input integrity checks
passed.

| Evidence | SHA-256 |
| --- | --- |
| Fixture manifest | `88b92906e22ae20d84802f57e97fd5a2cb0269b3f19e735f7eeab751646f9acd` |
| Ordered final record hashes | `e7b9e012825441c644db366a9edcae5b5dee5902bbb52736c6e5fc515ee66c18` |
| Ordered 26-case unconditional replay record hashes | `4a01fafb45c0c338dfc7384500ec0350a77ba2ad99401dffddd97fea539bd973` |
| Final 189-case capture file | `9ad27e3e9fb6456a12728555242509b91f1683ecb20f2e95479069fe3c9cad72` |
| Final 22-fit capture file | `d3e65e3ebd0dcd132d0de4f43ecd65a4526159b0a5c3f99b327a7a6b250e8232` |
| Strict comparison against reference | `2aa4155feec3d070ba969230c288acdb06c3e2d88d712a376469e323b2a10504` |

The local evidence directory is
`releases/local-only/hessian-43d573e/hermite-strict/`. The two derived
tables are `changes.csv` and `standard-errors.csv`. The first reports
absolute differences for each parameter group and lists changed fields.
The second reports the original and corrected standard errors. The raw
RDS files retain the exact values and metadata.

The two installed test suites passed 619 LibeRtAD and 2,917 LibeRation
assertions. Both Windows package checks passed with one allowlisted note
each (Eigen pragmas and the Windows assembler flag). The six browser suites
and cross-package integration passed separately. The browser run retained
a static inspection warning about three server-local names. Live NONMEM,
nlmixr2 and the two optional ncar comparisons were skipped.

The original 22-fit check and the extended strict comparison both failed
on changed successful results. The reference and the six-case FOCEI
approval remain intact. The [release verifier](../../tools/README-refactor-extended.md#release-entry-point)
does not allow that approval to cover these differences. A separate
review of changed successful outputs is needed before replacing the
reference. No tolerance was applied to the preservation decision.
