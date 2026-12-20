# Individual parameter diagnostics

Estimator: joint maximum likelihood for rho and r.
Sample: 2,608 individual-waves from 1,304 individuals, with two waves and 18 individual choices per wave.

## Pooled distribution

| Parameter | Mean | SD | P25 | Median | P75 | Lower bound | At lower | Upper bound | At upper |
|---|---:|---:|---:|---:|---:|---:|---:|---:|---:|
| rho | 1.2 | 1.922 | 0.005 | 0.3838 | 1.455 | 0.005 | 870 (33.36%) | 10 | 29 (1.11%) |
| r | 2351 | 3929 | 15.7 | 121.6 | 1951 | 0.001 | 115 (4.41%) | 10000 | 507 (19.44%) |

## Files

- [Histogram PDF](parameter_distributions.pdf) and [PNG preview](parameter_distributions.png): rho on a linear x-axis and r on a logarithmic x-axis. Bars show percentages, with vertical dashed lines at both estimation bounds and boundary counts.
- [Summary statistics](parameter_summary.csv): pooled, baseline, and endline estimates, with sample SD, quantiles, and boundary counts.
- [Generation script](../plot_parameter_distributions.py): run with the Section 7 Python environment; paths are resolved from the script.

From Code with the Section 7 environment active:

    python section7/diagnostics/plot_parameter_distributions.py --estimator mle

## Interpretation and provenance

These are empirical distributions of estimated parameters, not an assumed or fitted population distribution. Boundary masses reflect the numerical estimation constraints; the latent values could lie beyond those constraints. The pooled sample counts individual-waves, so each person contributes two observations.

Boundary counts use the estimator's saved flags, checked against the numerical bounds. MLE counts include estimates within 0.1% of a bound. Only the plotting copy is clipped to the bounds so histogram bins retain all observations; source estimates are unchanged.

Input: /Users/minseonp/Library/CloudStorage/Dropbox/RP/Code/results/section7/mle_individual/estimation/member_estimates.csv
Input SHA-256: 0b70fcb21e7e888bb12546083e34a4fb48f4c782dbb02ae4df6260b20eda9914

The one-step fit maximizes the joint likelihood of the 18 individual choices over rho and r. It uses the existing shifted and normalized utility, 101 alternatives, 48-node quadrature, and a fixed 2% uniform tremble. Twenty-four coarse starting candidates and any supplied member estimates are screened, then the best candidate initializes one Nelder-Mead optimization. This run supplied 2 additional member-estimate files and allowed 1600 iterations. MM estimates are starting values only; both parameters are optimized jointly under the MLE objective.

Numerical convergence: 2,608/2,608. Local optimizer convergence does not guarantee a global maximum.

MLE boundary counts mean within 0.1% of a bound, following the inherited optimizer convention. Interior near-bound values are not snapped to the boundary in the histogram.

Comparison with NLLS/MM changes the criterion and some conventions: MLE rounds observed shares to the grid and includes 2% trembles; MM uses unsnapped shares and no trembles in its individual precision simulation. MM also uses an unshifted NLLS ideal share, while MLE uses shifted utility throughout. Differences are not solely an effect of estimating both parameters in one step.

Data fingerprints, optimizer settings, source hash, timing and convergence are in the fit metadata beside the input CSV.

The preserved initial run reproduced the archived MLE but had one nonconverged fit and 26 likelihoods below the likelihood at the MM parameter point. Screening the initial MLE and MM parameters as extra starts and raising the iteration limit resolved these checks. The preserved baseline is in initial_run beside the final estimates.

Additional records: [MM comparison](comparison_to_mm.csv), [likelihood checks](likelihood_checks.csv), [selected quadrature checks](quadrature_checks.csv), and [validation summary](validation_summary.json). The quadrature check reevaluates selected fitted points at 96 and 192 nodes; it is not a full refit at those node counts.
