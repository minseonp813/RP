# Main codebase audit against supplied draft

Source draft: `/Users/minseonp/Downloads/Rationality_Based_Preference_Aggregation.pdf` (text extracted by root to `draft.txt`). Audit is read-only; no analysis rerun and no existing data/result changed. Relative paths below are under `/Users/minseonp/Library/CloudStorage/Dropbox/RP`.

**Recommendation: use `Code` (formerly `Replication_Package`) as the integration base.** The upload folder is an older specification and does not reproduce the supplied manuscript. This conclusion follows output coefficients/sample/specification, not modification times.

| Check | Supplied PDF | Stored code/output evidence | Result |
|---|---|---|---|
| Table 3 main coefficients | Six columns: higher CCEI −.096, −.081, −.090; CCEI gap −.249, −.227, −.214 | `Code/results/tables/table_bargainingCCEI_M.tex` contains exactly these coefficients and SE .017,.018,.024,.047,.045,.068 | Match |
| Table 3 benchmark control | M coefficients .902,.941,.874,.862,.895,.858 | Same stored table contains exactly these values and corresponding SE .051,.055,.091,.062,.064,.100 | Match |
| Table 3 sample and fit | N=2,560 in every column; R² .280,.308,.684,.273,.304,.681 | Same stored table matches all values; `06_Tables_Main.do` asserts N=2560 and 64 class clusters, uses class/class/individual FE (keeps singletons) with M control | Match |
| Upload-folder main table | Manuscript has six columns, N=2,560, coefficients around −.1/−.2 | `Code_Replication Package_Upload/Tables/table_bargainingCCEI.tex` and `_I_ig.tex`: four columns, N=2,228, −.447,−.438,−.408,−.400. `_Ihat_ig.tex`: four columns, N=2,512, −.331,−.324,−.302,−.293 | Does not match |
| Upload-folder implementation | Current Table3 controls M and keeps all defined waves | `Code_Replication Package_Upload/13_main_results.do` requires both-wave defined I_ig, estimates four balanced regressions, no M control, and includes RA controls in later specs | Wrong specification |
| Table 1 | Baseline/endline: individual CCEI .900/.932; group CCEI .912/.936; CEIV .924/.946; I−M SD .247/.302; distance N1,288/1,272 | `Code/results/tables/table_ccei_summary_IminusM.tex` matches all displayed Table1 rows, including quantiles, SDs, sample counts and RA means .322/.297 (individual), .297/.265 (group) | Match |
| Table 2 stored output | Math coefficient −.066, randomization p=.085, attrition p=.375; joints χ²11.66,p=.473 and F1.11,p=.368 | `Code/results/tables/table_attrition_balance.tex` matches supplied PDF | Stored output matches; fresh generator may differ |
| Table 2 canonical-data correction | PDF retains old numbers | `Code/README.md` documents first-row/completeness correction in math import: fresh math −.067,p=.080,p=.395; joints χ²11.77,p=.464 and F1.11,p=.369. Current `06_Tables_Main.do` reads `data/cog_pre_clean.dta` | Documented fresh-run discrepancy; preserve and explain, do not force old numbers |
| Figure 6 group CCEI category means | LL .883,LH .927,HH .961; n348,608,348 | `Code/results/collective_quality/figure7_class_fe_review/adjusted_means.csv`: .882580542562165,.926582012974382,.960883954469434, n348,608,348 | Match (current PDF figure6; code calls figure7) |
| Figure 6 group CEIV category means | LL .904,LH .942,HH .954; LH→HH diff .012,p=.111 | Same CSV: .903860830479825,.942370589995523,.954411242171672. `category_differences.csv`: diff=.0120406521761491,p=.111152032965459 | Match |

## Reproduction inputs and commands

Run from `Code`. Existing prepared inputs for Section7 integration are `data/base_raw.dta`, `data/end_raw.dta`, `data/panel_individual.dta` and (if needed for legacy Section7 mapping) `data/panel_individual_new_indices.dta`. The current main table script reads the canonical `panel_individual.dta`; use it for a new integrated Section7 workflow unless comparison proves a needed difference.

The canonical empirical main workflow is Stata `do 06_Tables_Main.do`, then `Rscript 07_Figures_Main.R`; appendix is Stata `do 08_Tables_Appendix.do`, then `Rscript 09_Figures_Appendix.R`. These scripts copy assets to `../Overleaf`; reproduce in an isolated temporary project copy to avoid refreshing manuscript/data as a side effect during verification.

The current preparation sequence is `01_calculate_indices.R`, `02_clean_survey.R`, `03_build_panel_final.R`, `04_build_panel_group.R`, and `05_build_panel_individual.R`. Main script required inputs: panel_individual.dta,panel_group.dta,panel_final.dta,panel_group_new_indices.dta,riskpreference_pre.dta,male.dta,height.dta,cog_pre_clean.dta,NonCognitive_raw_pre.xlsx,network_survey.dta; helper `programs/build_collective_analysis_sample.do` also imports the CEIV CSV using `data_dir/../../TalkFile_ceiv_fresh_3dp.csv` (check real filename/path; workspace listing has `TalkFile_ceiv_fresh_3dp.csv.csv`). Helper rewrites group_new_indices and collective_analysis_sample, so read-only audit did not run it.

## Section 7.3 CLAN audit

The available `Code/11_1_ml_analysis_v2.R` is a separate workflow: y=`Ihat_ig`, treatment=`HighCCEI_both_high`; class FE and class-clustered regression stages; four learners glmnet/gbm/pcaNNet/rf; seed1211; 250 repeated splits; 2-fold tuning repeated twice; five heterogeneity groups and extreme 20% CLAN groups; 24-worker pool. Its raw split sends 2/3 of observations to training and 1/3 to holdout by row (not clustered splits). It does not reference M_ccei or Istar. `p_score=1` uses sample treatment prevalence. CLAN h−l comparisons are ordinary lm/glht in the inspected code. These are implementation facts, not an endorsement of causal interpretation.

Current expected output directories `Code/results/tables/ML`, `results/figures/ML` and `results/ML/RData` are absent, so current rerun cannot be checked against saved current numerical CLAN results. Legacy tables inspected at the former `Replication_Package/RP_ML_060226/Tables` path remain with their workflow in [`Code-Old/RP_ML_060226/Tables`](../../Code-Old/RP_ML_060226/Tables/); `Table3.txt` labels y=`I_ig`, ATE−.447/−.410; `Table4-1.txt` extreme-group effects −.248/−.603 and −.294/−.533. They belong to an older outcome/specification and must not fill the supplied PDF’s XXX placeholders.

The supplied PDF Figure9 labels match the text extracted from existing `Overleaf/figures_2025/Figure_clan_selected_boosting_{demographics,network,classroom}.pdf` assets exactly. However, the current `Code/11_2_ml_plot.R` selects a different set of variables: mathscore_diff,height_diff,outgoing_diff plus three gender variables (rather than own math,height,outgoing plus two gender variables), and nine classroom variables (rather than five). It also reverses Table5 differences and prints p-values in labels, unlike existing assets. Therefore source-to-Figure9 exact reproducibility is unresolved. Current manuscript Section7.3 retains XXX effect magnitudes and missing appendix references; no values should be invented from legacy outputs.

No conclusions depend on Dropbox connector search: connected Dropbox account was a collaborator account and had no access to these literal /RP project paths; local file hydration ultimately enabled reads.
