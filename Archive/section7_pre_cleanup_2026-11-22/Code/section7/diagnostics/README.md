# Individual parameter diagnostics

Current estimator: NLLS for rho followed by simulated moment matching for r.
Sample: 2,608 individual-waves from 1,304 individuals, with two waves and 18 individual choices per wave.

## Pooled distribution

| Parameter | Mean | SD | P25 | Median | P75 | Lower bound | At lower | Upper bound | At upper |
|---|---:|---:|---:|---:|---:|---:|---:|---:|---:|
| rho | 1.48 | 2.384 | 0.4233 | 0.7289 | 1.229 | 0.005 | 209 (8.01%) | 10 | 158 (6.06%) |
| r | 1563 | 3412 | 2.775 | 31.46 | 315.5 | 0.001 | 282 (10.81%) | 10000 | 348 (13.34%) |

## Files

- [Histogram PDF](parameter_distributions.pdf) and [PNG preview](parameter_distributions.png): rho on a linear x-axis and r on a logarithmic x-axis. Bars show percentages, with vertical dashed lines at both estimation bounds and exact boundary counts.
- [Summary statistics](parameter_summary.csv): pooled, baseline, and endline estimates, with sample SD, quantiles, and boundary counts.
- [Generation script](plot_parameter_distributions.py): run with the Section 7 Python environment; paths are resolved from the script.

From Code with the Section 7 environment active:

    python section7/diagnostics/plot_parameter_distributions.py

## Interpretation and provenance

These are empirical distributions of estimated parameters, not an assumed or fitted population distribution. Boundary masses reflect the numerical estimation constraints; the latent values could lie beyond those constraints. The pooled sample counts individual-waves, so each person contributes two observations.

Boundary counts use the estimator's saved flags, checked against the numerical bounds. The source stores the upper rho endpoint as 10.000000000000002 because of floating-point arithmetic. Only the plotting copy is clipped to the bounds so histogram bins retain all observations; source estimates are unchanged.

Input: Code/results/section7/estimation/member_estimates_mm.csv
Input SHA-256: ab704538ba3638c6be21f6505917e8c4f9a93780117e9f0a730c6c7b8929fdbc

The input is the current documented MM reconstruction used for Table 4 and the empirical-subject simulations. This diagnostic does not re-estimate parameters or alter simulation/manuscript outputs.
