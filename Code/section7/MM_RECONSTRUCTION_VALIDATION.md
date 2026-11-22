# MM reconstruction: full-run validation

Current launcher: [`10_Section7.py`](../10_Section7.py) in `Code`. Historical command paths below are retained as recorded.

Validated against the supplied current draft, Table 4 (printed page 40), and the November 8 Section 7 handoff/technical estimator description. This is a new implementation of the written design. The original MM scripts and member-level estimates were not recovered; the original emailed ZIP was independently verified to omit them. No seeds, settings, or coefficients were tuned to the published targets.

## Commands and provenance

```sh
/private/tmp/rp_section7_review/venv/bin/python Replication_Package/7_Section7.py estimate-mm-reconstructed --workers 2
/private/tmp/rp_section7_review/venv/bin/python Replication_Package/7_Section7.py table4 --estimator mm
```

- Estimator: `section7/estimate_mm_reconstructed.py`; all 2,608 member-waves fitted in 9.49 seconds.
- Seed 20261108; 120 common normal draws per member across 29 precision-grid values from 0.001 to 10,000; no tremble in MM estimation.
- NLLS uses unsnapped observed shares and the unshifted CRRA ideal-share formula. Moment simulation uses the supplied shifted/normalized CRRA utility and 101 grid points. Residual variance is SSR/17.
- Explicit historical implementation choices: scalar NLLS minimization, member-specific seed construction, decreasing isotonic projection, interpolation in log precision, flat-block low-precision-endpoint rule. Maximum isotonic correction was 0.0000151.
- Output `results/section7/estimation/member_estimates_mm.csv` SHA256: `ab704538ba3638c6be21f6505917e8c4f9a93780117e9f0a730c6c7b8929fdbc`.
- Metadata `results/section7/estimation/member_estimates_mm_metadata.json` records reconstructed status, algorithm, seed, source hash, raw-data fingerprint, and output hash.

## Sample reconciliation

1,304 distinct students contribute two waves: 1,304 member-waves per wave, 2,608 member-waves total, or 652 actual pairs per wave. The regression uses 2,560 member-waves because 16 baseline and 32 endline member-wave distances are undefined. These 48 exclusions are outcome-definition exclusions, not missing precision estimates. This distinction resolves the coauthor email’s confusion between member-waves and pairs.

## Table 4: exact numerical comparison

All reconstructed coefficients retain the published negative signs and 1% significance. The sample size is 2,560 in all six columns. Exact published rounding is not reproduced. The largest absolute primary-coefficient difference is 0.002679.

| Quantity | Col 1 | Col 2 | Col 3 | Col 4 | Col 5 | Col 6 |
|---|---:|---:|---:|---:|---:|---:|
| Precision coefficient (draft) | -0.119 | -0.102 | -0.100 | -0.067 | -0.058 | -0.058 |
| Precision coefficient (reconstructed) | -0.118422 | -0.102323 | -0.102467 | -0.067470 | -0.059152 | -0.060679 |
| Precision coefficient (difference) | +0.000578 | -0.000323 | -0.002467 | -0.000470 | -0.001152 | -0.002679 |
| Precision SE (draft) | 0.017 | 0.017 | 0.024 | 0.009 | 0.009 | 0.014 |
| Precision SE (reconstructed) | 0.018050 | 0.018181 | 0.023742 | 0.009334 | 0.008935 | 0.013441 |
| Precision SE (difference) | +0.001050 | +0.001181 | -0.000258 | +0.000334 | -0.000065 | -0.000559 |
| M coefficient (draft) | 0.889 | 0.923 | 0.895 | 0.801 | 0.846 | 0.837 |
| M coefficient (reconstructed) | 0.890029 | 0.923583 | 0.893235 | 0.800543 | 0.843359 | 0.828277 |
| M coefficient (difference) | +0.001029 | +0.000583 | -0.001765 | -0.000457 | -0.002641 | -0.008723 |
| M SE (draft) | 0.050 | 0.055 | 0.086 | 0.055 | 0.059 | 0.091 |
| M SE (reconstructed) | 0.050299 | 0.055014 | 0.085138 | 0.054470 | 0.058211 | 0.089688 |
| M SE (difference) | +0.000299 | +0.000014 | -0.000862 | -0.000530 | -0.000789 | -0.001312 |
| Within R-squared (draft) | 0.292 | 0.316 | 0.261 | 0.292 | 0.317 | 0.261 |
| Within R-squared (reconstructed) | 0.291329 | 0.315631 | 0.262006 | 0.292863 | 0.317646 | 0.262985 |
| Within R-squared (difference) | -0.000671 | -0.000369 | +0.001006 | +0.000863 | +0.000646 | +0.001985 |

## Member-level diagnostics

| Diagnostic | Reported | Reconstructed |
|---|---:|---:|
| Lower precision bound | about 10% | 10.813% |
| Upper precision bound | 13% | 13.344% |
| Risk-neutral/lower taste bound | 7.5% | 8.014% |
| Log precision 25th percentile | 1.2 | 1.021 |
| Log precision 75th percentile | 5.8 | 5.754 |
| SD of within-pair log precision ratio | 6.4 | 6.438 |
| Spearman precision correlation with MLE | 0.74 | 0.7424 |
| Spearman taste correlation with MLE | 0.77 | 0.7686 |
| Precision/CCEI higher-member indicator agreement | 73% | 72.968% |
| MM/MLE higher-member indicator agreement | 78% | 78.566% |
| Across-wave correlation of log precision | 0.30 | 0.3030 |
| Lowest-decile mean CCEI | 0.72 | 0.72324 |
| Highest-decile mean CCEI | 0.996 | 0.99630 |
| Lowest-decile share CCEI=1 | 0.08 | 0.08429 |
| Highest-decile share CCEI=1 | 0.82 | 0.81992 |

MM/MLE indicator agreement uses the >= convention used by the regressions. Strict three-way ranking agreement (including equality as a separate outcome) is 77.071%; the difference illustrates why the tie convention must be reported.

Precision-decile mean CCEI rises in all ten deciles: 0.72324, 0.80404, 0.88447, 0.91667, 0.93702, 0.96132, 0.96978, 0.98142, 0.98812, 0.99630. Equal-count deciles split ties by deterministic member order.

## Interpretation and limitations

This run supports the broad reported member-estimate diagnostics and closely approximates Table 4, but cannot certify the historical Table 4 coefficients without the original scripts, seed, and member estimates. The small differences must remain visible. Subsequent simulations should be labeled as based on reconstructed estimates and compared separately with frozen original MM simulation summaries.

The fresh Table 3 benchmark reproduces all six primary coefficients and standard errors to three decimals. Its individual-fixed-effects R-squared differs from the draft because the borrowed Python estimator reports within R-squared, whereas draft Table 3 uses overall R-squared in those columns; the output column is explicitly named `r2_within`. Do not conflate the two.

Simulation results are evaluated separately in `VALIDATION.md`.
