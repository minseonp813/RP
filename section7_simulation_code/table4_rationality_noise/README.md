# Table 4: CCEI and estimated noise

Prepared November 20, 2026.

This folder examines whether CCEI and estimated implementation noise each
predict revealed-preference distance when entered together. It contains the
analysis code, a snapshot of the available member estimates, source references,
and results. Original simulation files are preserved in the parent folder.

## Variables and interpretation

The model defines noise standard deviation as sigma = 1 / sqrt(r).

- Indicator specifications include Higher CCEI and Lower estimated noise
  together. Lower estimated noise means r_i >= r_j, including ties.
- Continuous specifications include CCEI_i - CCEI_j and the standardized
  log(sigma_i / sigma_j) together.
- The standardized log-noise ratio is exactly the negative of the standardized
  log-precision ratio. Its coefficient therefore reverses sign relative to the
  precision convention in the original tables; the fitted model is unchanged.
- Every specification controls for the placebo benchmark M_ig.

This is a comparison of two correlated measures constructed from the same
individual choices. It does not identify separate causal contributions of
latent rationality and implementation noise. Section 7.1 itself defines
rationality as implementation precision.

## Current input status

The supplied member-level estimates are the older maximum-likelihood (MLE)
estimates. The current manuscript's Table 4 uses moment-based (MM) estimates.
The RP folder containing additional data was still syncing when this package
was prepared.

Available member data permit fresh class-fixed-effects and
individual-fixed-effects regressions without the additional observable
controls. The archived MLE table includes the original control specifications;
these archived estimates are supplied separately and are not presented as new
fits or as MM results.

The panel data and matching MM member estimates are needed to rerun all
specifications using the current Table 4 estimator. No MM estimates are
substituted or reconstructed from aggregate tables.

## Files

- run_analysis.py: fits CCEI-only, noise-only, and joint models on a common
  sample; exports coefficient-level CSV, a joint LaTeX table, and JSON checks
  and metadata.
- summarize_archive.py: converts the previously estimated MLE joint table to
  noise units and labels its coefficients as archived and rounded.
- make_report.py: creates a two-page PDF separating newly fitted regressions
  from archived MLE results.
- inputs/member_estimates_mle.csv: supplied member estimates used for the
  available-data regression checks.
- reference/: original regression script, archived joint MLE table, and the
  current manuscript's MM Table 4, retained for provenance.
- source_manifest.json: source paths and SHA-256 hashes.
- results/: results and numerical checks, with estimator and control scope
  recorded in the output metadata.

## Running the analysis

From this folder, install the packages listed in requirements.txt and run
run_analysis.py. Its default input is the included MLE member-estimate file.
Run summarize_archive.py to regenerate the archived-results CSV, then
make_report.py to regenerate results/joint_analysis_report.pdf.

For the full Table 4 specifications, run run_analysis.py with:

    --members /path/to/member_estimates_mm.csv
    --panel /path/to/panel_individual_new_indices.dta
    --estimator-label MM
    --output results/mm_joint

These arguments must be supplied on the same command line. The label records
the provenance of the input estimates; it does not select or fit an estimator.
The supplied member file must contain id, t, and r_hat. The experimental
panel must contain the outcome, placebo benchmark, original CCEI variables,
class, partner identifier, and original Table 4 covariates.

## Estimation conventions

Regressions absorb class or individual fixed effects and cluster covariance
estimates by class. The implementation follows the supplied regression
script's correction for fixed effects nested within classes and its
normal-reference p-values and 95% intervals. Those conventions are recorded
explicitly in the CSV and JSON outputs.

The log-noise ratio is standardized using the sample standard deviation over
matched member-waves before dropping undefined distances, matching the
original precision script. All comparison models then use the same sample.

The numerical checks verify partner merges, positive precision, distance and
placebo complementarity, the noise/precision transformation, sample consistency,
and reproduction of the archived MLE baseline to its published rounding.
