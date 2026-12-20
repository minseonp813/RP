# Lasso predictors of estimated transparency

This experiment predicts jointly estimated pair-wave transparency, `phi_hat`,
using the 46 survey, individual, pair, and wave characteristics from the ML
analysis. The outcome comes from `../results/pair_estimates.csv`; the survey
data come from the canonical `Code/data/panel_individual.dta`.

There is one phi outcome per pair-wave. The two member-indexing conventions
change the right-hand-side predictors; they use the same pair-wave phi values.
Coefficient-plot panels refer to these predictor definitions.

All new code, prepared inputs, outputs, figures, and logs stay in this folder.
The joint estimates, main ML results, and manuscript are read only.

## Reproduce

Run from this folder:

```sh
mkdir -p logs
Rscript prepare.R > logs/prepare.log 2>&1
Rscript run_lasso.R > logs/lasso.log 2>&1
Rscript validate.R > logs/validate.log 2>&1
Rscript report.R > logs/report.log 2>&1
```

The scripts use R packages already installed for the main analysis, including
`haven`, `dplyr`, `glmnet`, `jsonlite`, `digest`, and `ggplot2`.

## Outcome and pair-wave construction

The joint estimator reports transparency for 1,244 of 1,304 pair-waves. The
60 flat cases have missing `phi_hat` and are excluded; their arbitrary
`phi_optimizer` representatives are not substituted. Estimates at zero and one
remain in the primary sample. There are 345 lower-bound and 583 upper-bound
estimates, or 74.6% of the usable sample.

The primary representation anchors own characteristics and signed differences
on the higher-CCEI member. In the 176 usable CCEI ties, the two oriented
member rows are averaged. Own characteristics then become pair averages,
signed differences become zero, and directional gender dummies can equal
one half. Both responses must be observed for a tied average to be observed.
This creates exactly one observation per pair-wave.

A sensitivity representation anchors on the member with higher jointly
estimated precision. That orientation has no precision ties in the usable
sample, but it uses another parameter from the same joint estimation as phi.

Missing survey responses are recovered using the canonical missing flags.
Imputation uses medians from the relevant training fold. Missing indicators
enter as unpenalized technical controls; only the 46 substantive characteristics
are candidates for lasso selection. Identical missing-indicator patterns are
deduplicated.

## Estimation and validation

The primary model is Gaussian lasso on the original phi scale, with an
intercept and standardized predictors. It includes wave among the 46 candidate
characteristics. No class fixed effects are included: classroom context is
part of the question, and an unseen class's fixed effect cannot be learned
from other classes.

Ten-fold cross-validation assigns whole classes to folds. Both waves and all
members of a pair remain together. Medians and predictor scales are fitted
inside each training fold. The report includes both the minimum-loss penalty
and the largest penalty within one standard error of the minimum.

Fifty repeated class-fold assignments measure how often a variable is selected.
These frequencies describe sensitivity to fold assignment; they are not
formal stability-selection error probabilities. A nested ten-fold evaluation,
with five inner class folds, measures prediction against training-mean and
missing-indicator-only baselines. Outer holdout outcomes do not choose penalties,
imputation values, or baseline coefficients.

Coefficients are reported in raw units and per one predictor SD. Predictions
are not clipped to the unit interval; the analysis reports any out-of-range
predictions. Model selection is assessed jointly with held-out prediction,
rather than treating a nonzero lasso coefficient as statistical significance.

## Interpretation

Higher phi means a more responsive collective weight ratio when members'
precisions differ. It is the elasticity of that weight ratio with respect to
the precision ratio; the actual weight advantage also depends on the precision
gap.

This analysis explains **estimated phi**. It does not propagate uncertainty
from the five-parameter joint estimator and does not identify causal mediation.
The endpoint mass and the 60 unreported outcomes matter for interpretation.
The joint estimator's fixed-nuisance phi slice is not a genuine profile
likelihood and is not used to construct precision weights. No ordinary
post-selection p-values are reported.
