# Joint estimation from individual and collective choices

This experiment estimates five parameters separately for each pair and wave:
rho_i, r_i, rho_j, r_j, and phi. It uses 18 individual choices from each
member and 18 distinct collective choices, for 54 observations per pair-wave.
The sample is the same 652 pairs observed twice, or 1,304 separate
estimation problems. No parameters are constrained to be stable across waves.

The objective is the sum of three log-likelihoods:

    L(theta) = L_individual_i(rho_i,r_i)
             + L_individual_j(rho_j,r_j)
             + L_collective(rho_i,r_i,rho_j,r_j,phi).

Individual datasets enter once each. The two raw copies of each collective
choice are checked for agreement and deduplicated. The likelihood assumes
independent evaluation errors across members, alternatives and rounds, and
fresh errors in collective rounds.

## Model and interpretation

The utility, probability integral and noise model are shared with the parent
Section 7 code: shifted and normalized CRRA utility, 101 alternatives on each
observed budget, normal evaluation errors, 48-node Gauss-Hermite quadrature,
and a fixed 2% uniform tremble probability.

Collective weights and precision are recomputed as any relevant parameter
changes:

    alpha = r_i^phi / (r_i^phi + r_j^phi)
    r_group = 1 / (alpha^2/r_i + (1-alpha)^2/r_j).

There is no additional free collective-noise parameter. Both members' tastes
and precisions are shared between their individual and collective likelihood
terms. As a result, the new individual estimates use group choices too;
they are not estimates based solely on individual behavior.

Consequently, a relation between these updated precisions and group alignment
is an in-sample model relationship, not independent validation of the
precision-weighting mechanism. The earlier individual-only estimates remain
the relevant comparison for that kind of validation.

Bounds remain rho in [0.005,10], r in [0.001,10000], and phi in [0,1].
The optimizer uses four log coordinates and phi directly, retaining actual
phi endpoints. Derived group precision is not capped at the individual limit.
Rho/r boundary diagnostics use a 0.1% relative tolerance; phi uses 0.000001.

## Numerical procedure

The earlier refined individual MLE and NLLS-MM results are starting families
for one joint estimator, not two different joint estimators. For each family
the code considers phi = 0, 0.5, 1, plus its existing conditional phi estimate
when available. Every unique starting point is optimized by bounded L-BFGS-B.
The best feasible initial or optimized point is retained; all starting values
are evaluated under the same full likelihood, never the MM squared-error
criterion.

The probability score and most chain-rule derivatives are analytic. A central
difference with step 0.00001 in log rho differentiates the existing normalized
utility function. Gradient and likelihood checks against independent finite
differences and the original probability function are part of validation.

After optimization, a fixed-nuisance phi sweep checks for a better feasible
point. If one improves log likelihood by more than 0.000001, all five
parameters are restarted from it. A projected negative-log-likelihood gradient
above 0.001 also triggers refinement, using feasible directional probes and
nearby bound points. New optimization uses function tolerance 1e-13 and gradient
tolerance 1e-7. There are at most six combined phi/stationarity refinement
rounds; unresolved gains, gradients and numerical convergence are recorded.
Multiple starts and these checks
improve reliability but do not prove that the global optimum has been found.

## Run

From Code with the existing Section 7 Python environment active:

    python section7/joint_estimation/estimate_joint.py --workers 4
    python section7/joint_estimation/plot_diagnostics.py

The estimator writes completed pair-wave fits to a checkpoint as it runs.
If interrupted, resume with identical source files, inputs and settings:

    python section7/joint_estimation/estimate_joint.py --workers 4 --resume

Use a new output directory for a new configuration:

    python section7/joint_estimation/estimate_joint.py --output-dir /path/to/new/results

Continue an earlier completed multistart run with the tighter numerical checks:

    python section7/joint_estimation/estimate_joint.py --refine-from /path/to/prior/results

The destination must be new. The code verifies unchanged inputs and objective,
reevaluates every inherited retained candidate, and restarts all five parameters
from each pair's best prior point. Previous feasible candidates remain eligible.
Metadata fingerprints the prior configuration and checkpoint; the starts file
marks inherited starts and records their original optimizer tolerances. To resume
this continuation, pass both `--resume` and the same `--refine-from` path.

## Outputs

- [Pair-wave estimates](results/pair_estimates.csv): all five parameters,
  likelihood components, fitted group quantities, boundary and convergence
  flags, and gains over feasible starting estimates.
- [Member-wave estimates](results/member_estimates.csv): the two members'
  jointly fitted rho/r values in the usual individual-wave format.
- [Optimizer starts](results/optimizer_starts.csv): every optimized start,
  its initial/final parameters, likelihood, iterations, and convergence status.
- [Fit metadata](results/fit_metadata.json): model settings and input, source
  and output fingerprints.
- [Diagnostics](diagnostics/README.md): distributions, descriptive statistics,
  and comparisons with the earlier individual-only and conditional estimates.
- [Empirical alignment and weights](alpha_alignment/README.md): implied
  member weights and binned scatter plots with alpha on the horizontal axis and
  observed raw or placebo-adjusted alignment on the vertical axis.
  Run `python section7/joint_estimation/plot_alpha_alignment.py`
  from Code to regenerate these plots.

[Development logs](../../../Logs/joint_estimation_2026-11-22/) preserve the
interrupted provisional run, the completed run before numerical continuation,
and pilot checks. The partial provisional checkpoint is not
the final analysis sample or an alternative estimator.

## Identification and uncertainty

There are no reported joint confidence intervals or bootstrap standard errors.
A genuine profile likelihood for phi would require reoptimizing all four
individual parameters at every fixed phi. The stored phi-slice check instead
holds those four estimates fixed and must not be interpreted as that profile.

When this fixed-nuisance slice is numerically flat, phi_hat is left missing;
phi_optimizer preserves the representative value used for the fitted
likelihood. With exactly equal fitted precisions, alpha = 0.5 and r_group = 2r
are independent of phi. For flat slices with unequal fitted precisions,
alpha_i_hat and rg_hat are also missing; the explicitly named optimizer
fields retain the quantities at the selected representative solution.

Boundary estimates, flat directions and agreement among local optimizers do
not establish precise identification of all five latent parameters. These
files are an estimation experiment and do not replace manuscript tables
or simulation calibrations.
