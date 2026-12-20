# Five-parameter joint-estimation diagnostics

One joint maximum-likelihood estimator fits rho_i, r_i, rho_j, r_j, and phi to 54 observed choices per pair-wave: 18 individual choices from each member and 18 collective choices. The full model ties group precision to the member precisions and phi. MM and prior individual MLE supply starting families and comparison values; they are not separate joint estimators.

Sample: 1,304 pair-waves (652 pairs, two waves), with 2,608 updated member-wave estimates. Collective choices therefore contribute to the updated member estimates.

## Pooled estimates

| Parameter | Reported / all | Median | IQR | At/near lower | At/near upper |
|---|---:|---:|---:|---:|---:|
| rho | 2,608 / 2,608 | 0.3063 | [0.005, 1.26] | 971 (37.2%) | 23 (0.9%) |
| r | 2,608 / 2,608 | 84.97 | [8.396, 3088] | 193 (7.4%) | 583 (22.4%) |
| phi | 1,244 / 1,304 | 0.8173 | [0, 1] | 345 (26.5%) | 583 (44.7%) |

Selected-fit numerical convergence: 1,304/1,304. Optimizer convergence is not a guarantee of a global maximum.

The final continuation reoptimized all 1,304 selected best points from the earlier multi-start run, using tighter L-BFGS-B tolerances (ftol 1e-13, gtol 1e-07). Earlier candidate points remained eligible. The inherited MM/MLE start families and original numerical settings (ftol 1e-10, gtol 1e-05) are preserved in the metadata's refinement_source configuration. Fixed-nuisance phi-slice and stationarity checks can restart all five parameters; their restart and exhaustion counts are in the fit summary.

## Comparisons

- Against NLLS/MM: median absolute member-rho change = 0.3198; median absolute log-precision change = 1.266. In 1,204 pair-waves with both phi estimates reported, median absolute phi change = 0.08665.
- Full-likelihood gain from the saved feasible MM-start benchmark: median 10.38, minimum 0; 0 below -1e-7.
- Against prior individual MLE: median absolute member-rho change = 0.02324; median absolute log-precision change = 0.2157. In 1,227 pair-waves with both phi estimates reported, median absolute phi change = 0.
- Full-likelihood gain from the saved feasible MLE-start benchmark: median 1.504, minimum 1.742e-09; 0 below -1e-7.

Likelihood gains compare points evaluated under the same full joint likelihood, not the original MM objective. Earlier phi estimates condition on fixed member parameters; the new estimates update all five parameters. Differences in phi are not differences between two joint estimators.

## Files

- [Parameter distributions PDF](parameter_distributions.pdf) and [PNG](parameter_distributions.png): rho and precision pool both members; phi uses pair-waves. Precision uses a logarithmic axis. Bound lines and counts retain boundary mass. Plotting copies alone are clipped for floating-point roundoff.
- [Parameter summary](parameter_summary.csv): pooled and separate-wave moments, quantiles, unreported counts, and bound counts. Percentages use all observations; separate reported-only percentages are also supplied.
- [Member comparisons](member_comparison.csv): updated estimates and fixed NLLS/MM and refined individual-MLE estimates, matched by member and wave.
- [Pair comparisons](pair_comparison.csv): joint estimates and earlier fixed-member conditional-phi estimates, matched by pair and wave. Earlier conditional LR summaries are retained solely as earlier-result columns.
- [Fit summary](fit_summary.csv): convergence, selected starts, boundary counts, likelihood components, and full-likelihood gains by wave.
- [Plotting script](../plot_diagnostics.py): from Code, run `python section7/joint_estimation/plot_diagnostics.py`.

## Interpretation

These are empirical distributions of fitted points, not estimates of a latent population distribution. Numerical caps and weak identification can create boundary concentrations. Saved member flags use relative bound tolerance 0.001; phi flags use absolute tolerance 1e-06.

A missing reported phi means the phi likelihood was flat with the selected member parameters held fixed. The raw optimizer coordinate remains in phi_optimizer. This conditional flatness check does not reoptimize the four member parameters and is not a joint profile-likelihood identification assessment. It does not establish that joint phi uncertainty is zero or infinite. When phi is unreported and member precisions differ, its implied weight and group precision are also unreported; their raw optimizer values remain separate fields. A fixed-nuisance phi-slice check used to improve starting points is likewise not a joint profile interval. Unreported cases are omitted from phi bars while the all-pair denominator is retained.

No joint profile likelihoods, confidence sets, standard errors, or bootstrap uncertainty are computed here. The 54 observations per pair-wave and local optimization warrant care when interpreting point estimates.

## Provenance

- [Joint pair estimates](../results/pair_estimates.csv), [member estimates](../results/member_estimates.csv), and [fit metadata](../results/fit_metadata.json). Input output hashes are verified before generating diagnostics.
- member_mm: `results/section7/estimation/member_estimates_mm.csv`; SHA-256 `ab704538ba3638c6be21f6505917e8c4f9a93780117e9f0a730c6c7b8929fdbc`.
- member_mle: `results/section7/mle_individual/estimation/member_estimates.csv`; SHA-256 `0b70fcb21e7e888bb12546083e34a4fb48f4c782dbb02ae4df6260b20eda9914`.
- conditional_phi_mm: `results/section7/pair_phi/mm/pair_phi_estimates.csv`; SHA-256 `58ed66f28c59f197d2d2739674e38954bf37e067fc33d0ae65432dbaa5efda15`.
- conditional_phi_mle: `results/section7/pair_phi/mle/pair_phi_estimates.csv`; SHA-256 `70eb9d9315244f7682db7b48564c8033555b7c6b01518a602f404c5a4d96aed3`.
