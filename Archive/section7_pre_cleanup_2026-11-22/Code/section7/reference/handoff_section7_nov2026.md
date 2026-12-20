# Section 7 revision: handoff note for coauthors

Date: November 8, 2026. Paper: "Rationality-Based Preference Aggregation." Scope: Section 7 (opening, 7.1, 7.2), Appendix D, and the Online Appendix on estimation and simulation. Section 7.3 (CLAN) is untouched and still has placeholders.

## 1. What changed, in one paragraph

Section 7.2 now estimates each subject's taste and precision from her own individual choices, simulates the collective choices the Section 7.1 model predicts for the actual subjects at each transparency level phi, and reads off the phi and the collective weight that reproduce the empirical distances. The result is a weight of 0.61 to 0.64 on the more rational member under the subjects' own estimates, and 0.55 to 0.69 across estimators and noise specifications. The section has been shortened to about 2.7 pages (one table, one two-panel figure) and rewritten for a general reader with a closing Takeaways paragraph. Everything technical is in the Online Appendix.

## 2. Files

All files are in the project folder `section7_nov2026/` and in `section7_drafts_and_code.zip` (folder `section7_drafts/` for LaTeX, `simulation_code/` for Python).

Main text
- `section7.tex`: Section 7 with the one-paragraph opening and 7.1 (about 1.4 pages). It `\input`s `section7_2_body.tex` and `section7_3_body.tex`.
- `section7_2_body.tex`: Section 7.2. Revised passages are wrapped in `\rev{...}`, which prints bold. For a clean copy either use `section7_2_body_clean.tex` in the zip or put `\renewcommand{\rev}[1]{#1}` after the `\providecommand` line.
- Table 4: `tables_2025/section7/tab_precision_table3_mm_compact.tex`.
- Figure 9: `figures_2025/section7/fig_main9_mm.pdf`.

Appendix
- `appendix_section7.tex`: replaces Appendix D. Proposition part (iii) now states the bounds r_g >= max(r_i, r_j)/2 for phi >= 1/2 and r_g -> 0 as the weaker member's precision -> 0 for phi < 1/2, with proof and a short discussion. Then the Simulation Appendix via `appendix_simulation_body.tex`.
- `appendix_estimation_body.tex`: moment-based estimator, Monte Carlo check, maximum-likelihood alternative, member-level estimates, both-proxies regressions, MLE version of Table 4, pair-level free weights.
- `appendix_simulation_body.tex`: data-based simulation tables by phi and identification tables (moment-based and MLE), Figure A3 (simulated moments by phi), Figure A4 (alignment against the weight for the experimental subjects, with the informative/uninformative split, and the counterfactual with collective precision r_i + r_j), then the supplementary simulations with a calibrated population (Studies A and B, location noise).

Documentation
- `simulation_details.tex` / `.pdf`: design, algorithms, calibration, estimators, data-based simulation, replication (file list, run order, runtimes).
- `estimator_comparison_note.md`: why the moment-based estimator replaced MLE.
- `README_section7_revision.md`: integration steps into `main_v3.tex` and key numbers.

Compiled PDFs: `section7_standalone.pdf` (Section 7 with bibliography), `appendix_standalone.pdf` (Appendix D and the Online Appendix), `simulation_details.pdf`.

## 3. Structure of Section 7.2 as it now stands

Opening (one paragraph): Section 5 shows collective choices are closer to the more rational member, but a gap in distances is not a weight; this subsection turns the gap into a weight by estimating precisions, simulating collective choices for the actual subjects, and finding the phi that reproduces the data.

Estimated Precision and the Revealed-Preference Distance: precision r_m defined as how closely choices follow one utility function; estimated with the CRRA taste from the 18 individual choices (method in a footnote). Dispersion of estimates; CCEI rises with precision across every decile (0.72 to 0.996). Table 4 re-estimates equation (4.1) with the precision indicator and the standardized log precision ratio: coefficients -0.100 to -0.119 and -0.058 to -0.067, all at 1%. Conclusion: the Section 5 finding does not depend on the CCEI as the measure of rationality.

Simulating Collective Choices for the Experimental Subjects: the model gives the weight once phi is known, alpha = r_i^phi / (r_i^phi + r_j^phi). Design: observed individual choices and estimates, ten random re-matchings within wave (13,040 pairs per phi), collective choices from the model, placebo benchmark with 30 donors, Section 5 procedures; budgets, disturbances, and matchings fixed across phi. Figure 9(a): mean placebo-adjusted alignment of the higher-CCEI member against her mean weight as phi varies, monotone. At phi = 0 the alignment exceeds one half by 0.009 and the Table 3 coefficient is -0.029 (the mechanical advantage after the placebo correction); empirical values 0.034 and -0.090 to -0.096, three to four times the mechanical values. Empirical alignment reached at phi = 0.31 with weight 0.64; the Table 3 and Table 4 coefficients are matched at phi = 0.19 to 0.29. Implied weight on the higher-CCEI member 0.61 to 0.64, on the higher-precision member 0.69 to 0.75; at phi = 1 the higher-CCEI weight is 0.69. Untargeted moments at phi = 0.25: group CCEI by category 0.88 / 0.93 / 0.97 (data 0.883 / 0.927 / 0.961); sd of I 0.30 (data 0.32).

Distance and Weight within Pairs: Figure 9(b) plots raw and placebo-adjusted alignment against the model-implied weight in a population calibrated to the empirical CCEI distribution (phi = 0.5, stated in the notes only). Both monotone, both compressed (a unit move in the weight raises raw alignment by 0.6 and adjusted alignment by 0.2) because the distance is computed from noisy choices. The same holds for the experimental subjects except in pairs with a near-random member, where for phi < 1/2 the pair's own choices are nearly random and the adjusted alignment is flat (Appendix Figure A4; 42% of pairs).

Takeaways: the distance is an ordinal measure of the collective weight; the weight is large but not extreme (0.61 to 0.64; 0.55 to 0.69 across estimators and specifications; the less rational member keeps about a third); the magnitude rests on the model, the ordering does not.

## 4. Figure 9

Panel (a), "Experimental subjects: alignment and weight as transparency varies": x-axis is the mean placebo-adjusted alignment 1/2 - I*_ig of the higher-CCEI member, y-axis her mean collective weight, one point per phi with labels at 0, 0.1, 0.2, 0.5, 0.75, 1. No empirical line; a small open diamond with the note "empirical alignment 0.534 (Figure 3)" marks phi = 0.31 and weight 0.64.

Panel (b), "Calibrated population: alignment and weight": bin means of raw and adjusted alignment over ten bins of the model-implied weight, with the 45-degree line. phi = 0.5 and the calibration appear in the notes.

Script: `simulation/figure_main9.py _mm`. Figures removed from the main text (by-phi panels, experimental-subject alignment panel, coefficient panel, 3D version) are in the Online Appendix or in the zip as unused alternatives (`figure_main_combined.py`, `figure_ident3d.py`).

## 5. Estimation and simulation, key facts

- Moment-based estimator: rho by NLLS of the budget share on the CRRA ideal share; r such that the model-implied mean squared share deviation on the member's own budgets equals the residual variance (Monte Carlo inversion on a 29-point log grid). 10% of member-waves at the lower bound, 13% at the upper, 7.5% risk neutral. Monte Carlo: precision recovered within a factor of two for r in [30, 300]; taste pulled toward the center.
- MLE (robustness): Spearman 0.74 (precision) and 0.77 (taste) with the moment-based estimates; same more-precise member in 78% of pair-waves; phi 0.17 to 0.29 and weight 0.57 to 0.60 in the simulation.
- Table 4 (moment-based): higher r-hat -0.119 / -0.102 / -0.100; standardized log ratio -0.067 / -0.058 / -0.058; all 1%. Both proxies together: both significant in every column.
- Data-based simulation: ten re-matchings, tremble 0.02, 30 donors from 300, common random numbers across phi; phi grid 0, 0.05, 0.1, 0.15, 0.2, 0.25, 0.3, 0.4, 0.5, 0.75, 1.0. Runtime about 50 minutes on two cores.
- Collapse diagnostics (Appendix): for phi < 1/2 a near-random member drives r_g toward zero; in the extreme weight bins the median r_g is 0.6 and the group CCEI 0.85. Informative pairs (both precisions at least 3): 58%; adjusted alignment slope 0.54 there vs 0.02 in the rest; raw slope 0.52 overall. Counterfactual with r_g = r_i + r_j: raw slope 0.73.
- Calibrated population (Study B) at phi = 0.5: raw slope 0.59, adjusted slope 0.24; implied weight 0.65 to 0.69. Location-noise variant: 0.55 to 0.61.

## 6. Compiling

`pdflatex section7_standalone.tex` twice (plus `bibtex` once for the references); same for `appendix_standalone.tex` and `simulation_details.tex`. Both standalone files compile with no errors and no undefined references. The standalone wrappers define fake labels for cross-references into the main paper (Figure 3, Table 3, Section 5, etc.); when integrated into `main_v3.tex` these resolve to the real labels. Integration steps are in `README_section7_revision.md`.

## 7. Open items

- Section 7.3 still contains XXX placeholders and placeholder CLAN figures; its figure becomes Figure 10.
- Appendix Figure A3(b) still shows the higher-r-hat coefficient line; drop it if the appendix should mirror the main text.
- Abstract and introduction: update the weight statement to 0.61 to 0.64 (data-based) and "about two thirds" (calibrated population); the overall range is 0.55 to 0.69.
- Section 5.3 and Appendix Figure A9 (old CRRA Monte Carlo) are superseded by the new estimation; suggest removing "Comparison to a Parametric Approach."
- MLE robustness run uses six re-matchings without common random numbers; rerunning with the new seeds (about 36 minutes) would make it fully parallel to the main run.
- The CEIV solver has not been run on simulated datasets (`export_datasets.py` produces them); this would test the efficiency statement in Appendix D.
