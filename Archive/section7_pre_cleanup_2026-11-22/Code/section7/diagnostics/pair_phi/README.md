# Pair-wave transparency diagnostics

Both methods estimate phi by conditional maximum likelihood of actual collective choices. MM and MLE identify the fixed individual-parameter input, not a different collective estimator. The full model imposes both the preference weight and collective precision as functions of phi; group noise is not freely estimated.

Each method uses 1,304 pair-waves: 652 pairs observed twice, with 18 collective choices per pair-wave. There is no restriction to the smaller revealed-preference-distance regression sample.

## Pooled results

| Fixed member estimates | Flat | Exact equal precision | phi = 0 | phi = 1 | Median phi, nonflat | Median LR span, nonflat |
|---|---:|---:|---:|---:|---:|---:|
| NLLS/MM members | 52 (4.0%) | 40 | 396 | 492 | 0.454 | 0.539 |
| Joint MLE members | 60 (4.6%) | 5 | 441 | 472 | 0.361 | 0.544 |

Boundary and flat percentages use all 1,304 pair-waves. The CSV also reports boundary percentages among nonflat profiles, separate waves, LR support span and total support length.

Both methods have nonflat profiles in 1,209 pair-waves. The median absolute point-estimate difference among these is 0.064.

## Files

- [Summary statistics](summary.csv): pooled, baseline, and endline counts and medians for each method.
- [Matched comparison](phi_comparison.csv): one row per pair-wave, with both methods' parameters, flags, support sets, and their point-estimate difference.
- [Distribution PDF](phi_distributions.pdf) and [PNG](phi_distributions.png): common bins and scales. Flat cases are omitted from bars, while weights retain the all-pair denominator; the plotted percentages therefore sum to less than 100% when flat cases exist.
- [Likelihood examples PDF](likelihood_examples.pdf) and [PNG](likelihood_examples.png): one flat, interior, and boundary example per method, where available. Exact flat cases are preferred; within a category, the median support-length case is selected deterministically.
- [Plotting script](../plot_pair_phi.py). Run from Code: `python section7/diagnostics/plot_pair_phi.py`.

## Interpretation

Equal individual precisions make the full-model likelihood independent of phi. Numerically flat profiles are also left without a point estimate. Neither kind of flat case is assigned an arbitrary zero. Boundary estimates and broad likelihood profiles should not be read as precisely measured individual transparency.

The conditional LR support set uses the chi-squared-one reference cutoff 3.841458820694124 (a log-likelihood drop of 1.920729410347062). It may have disconnected components. Span means the outermost endpoints' difference; total support length sums the components. These are asymptotic-reference support sets, not bootstrapped confidence intervals. There are only 18 choices per pair-wave, and individual tastes and precisions are held fixed: first-stage uncertainty is omitted.

The empirical histogram is a distribution of fitted conditional estimates, including boundaries and weak profiles; it is not an estimated population distribution of latent transparency.

## Input provenance

### NLLS/MM members

- Fixed member source: `/Users/minseonp/Library/CloudStorage/Dropbox/RP/Code/results/section7/estimation/member_estimates_mm.csv`.
- Member SHA-256: `ab704538ba3638c6be21f6505917e8c4f9a93780117e9f0a730c6c7b8929fdbc`.
- [Fit metadata](../../../results/section7/pair_phi/mm/fit_metadata.json).
- [Pair estimates](../../../results/section7/pair_phi/mm/pair_phi_estimates.csv) and [likelihood grid](../../../results/section7/pair_phi/mm/phi_loglik_grid.csv).

### Joint MLE members

- Fixed member source: `/Users/minseonp/Library/CloudStorage/Dropbox/RP/Code/results/section7/mle_individual/estimation/member_estimates.csv`.
- Member SHA-256: `0b70fcb21e7e888bb12546083e34a4fb48f4c782dbb02ae4df6260b20eda9914`.
- [Fit metadata](../../../results/section7/pair_phi/mle/fit_metadata.json).
- [Pair estimates](../../../results/section7/pair_phi/mle/pair_phi_estimates.csv) and [likelihood grid](../../../results/section7/pair_phi/mle/phi_loglik_grid.csv).
