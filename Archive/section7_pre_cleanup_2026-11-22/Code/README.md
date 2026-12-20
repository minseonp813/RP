# Distance analysis and manuscript assets

Run the scripts from `Code`. The current workflow entry points are:

| Order | Scripts |
| --- | --- |
| Build inputs | `01_calculate_indices.R`, `02_clean_survey.R`, `03_build_panel_final.R`, `04_build_panel_group.R`, `05_build_panel_individual.R` |
| Main outputs | `06_Tables_Main.do`, then `07_Figures_Main.R` |
| Appendix outputs | `08_Tables_Appendix.do`, then `09_Figures_Appendix.R`, after `06_Tables_Main.do` |
| Section 7 | `10_Section7.py`; follow the stages in `section7/README.md` |
| Separate ML workflow | `11_1_ml_analysis_v2.R`, then `11_2_ml_plot.R` |

The preparation sequence ends with
`05_build_panel_individual.R`, which writes the canonical
`data/panel_individual.dta` containing the benchmarks, exact-choice shares,
sample flags and placebo-adjusted distance used by the manuscript.

`01_calculate_indices.R` calculates and merges the donor benchmarks; `03`
enriches the pair panel, `04` builds the group panel, and `05` maps member
benchmarks and adds exact corner/midpoint controls and `Istar_ccei = Ihat_ig - M_ccei`.
The CCEI benchmark must be present upstream before running `05`.
The panel retains all 2,608 student-waves; the current Table 3 sample is the
2,560 rows with defined distance. `balanced_t3` identifies the older balanced
subsample. There is one canonical individual panel and no additional
preparation step after `05`.

The manuscript generators read this panel:

| Script | Distance-related manuscript outputs |
| --- | --- |
| `06_Tables_Main.do` | Tables 1--3, their Figure 4 reference coefficients and Figure 8 LPM estimates |
| `07_Figures_Main.R` | Main Figures 3--8 only |
| `08_Tables_Appendix.do` | Tables A1--A7 and estimates for Figures A7/A10--A12 |
| `09_Figures_Appendix.R` | Figures A4--A8 and A10--A12 only |

The main scripts are locked to the active `Overleaf/main_v3.tex` tables and
figures. The main table script contains Tables 1--3 and the preparation/LPMs
needed by Figures 6--8. The main figure script generates only the six empirical
main figures below, with no appendix panels, legacy CEI tables, unadjusted
collective-CCEI plots or chat composites. Figures 1/2 are LaTeX drawings in the
draft. Figure 9 and both ML scripts are unchanged and remain a separate workflow.

| Main output | Locked definition |
| --- | --- |
| Table 1 | Student-/pair-wave summaries; distance is I-M; group CEIV comes from the supplied three-decimal values |
| Table 2 | Twelve baseline randomization regressions and the stacked-sample attrition comparisons, with class clustering |
| Table 3 | Six I-on-relative-CCEI specifications controlling for M; 2,560 rows and 64 classes; individual-FE columns retain one-wave students |
| Figure 3 | Class-adjusted I-M means/CDFs; ties assigned higher CCEI; class-clustered contrasts and ordinary KS tests |
| Figure 4 | 500 cyclic non-own pair reassignments within wave; M and covariates fixed; Table 3 Columns (2)/(3) |
| Figure 5 | Pooled I-M survey means; similarity panel restricts to RA disagreement at or above the pooled median |
| Figure 6 | CCEI/CEIV scatter with coincident-point counts; CEIV endpoint status uses the solver attainment flag |
| Figure 7 | Pooled-median pair categories; class-adjusted CCEI/CEIV means/CDFs, clustered contrasts and ordinary KS tests |
| Figure 8 | Four joint-outcome LPMs with Class FE, Class FE + controls and Pair FE + controls; one-SD effects and t(63) intervals |

Table 2 reuses `data/cog_pre_clean.dta`, prepared by `02`, so its math scores
follow the same first-row/completeness rule as the canonical analysis data.
The former Table 2 import sorted duplicate IDs only by completeness, leaving
two conflicting scores unresolved. The corrected math row is coefficient
-0.067, randomization p=0.080 and attrition p=0.395; the joint tests are
chi-squared(12)=11.77 (p=0.464) and F(12,62)=1.11 (p=0.369).
The draft Table 2 was refreshed to these corrected values on November 22, 2026.

The lock was checked in temporary project copies. Tables 1/3 and twelve of
the thirteen main empirical panels reproduce the draft's displayed output.
Figure 4(a)'s existing PDF is stale: it labels the actual coefficient -0.077,
whereas Table 3 Column (2) is -0.081. Figure 4 now reads its actual coefficients
directly from `results/tables/table3_focal_estimates.csv`, exported by `06`.
Both new placebo panels reproduce the pre-cleanup code's plotted output and
all 1,000 main coefficient draws match exactly. No draft assets were updated
during that validation. Table 2 has since been refreshed; the stale placebo
panels, now in Appendix Figure A8, await a separate draft refresh.

Supplementary analyses retain their existing `99_*` filenames:

| Scripts | Analysis |
| --- | --- |
| `99_1_Temp_cei_min.do` | Legacy collective-CEI exploration |
| `99_6_placebo_reassignment*.R` | Historical placebo reassignment: CCEI, HM and MaxMPI |
| `99_7_placebo_normalized_regressions.do`, `99_8_placebo_normalized_figures.R`, `99_22_table4_placebo_normalization.do` | Historical placebo-normalized regressions and figures |
| `99_9_Tables_Appendix_Backup.do`, `99_9_disjoint_choice.R` | Backup appendix regressions/decompositions and leave-one-choice-out validation |
| `99_10_Figures_Appendix_Backup.R` | Backup risk-distance, legacy Shapley and hold-out plots, plus review previews |
| `99_10_build_odd_even_indices.R` | Odd/even choice indices |
| `99_11_taking_turns_permutation.R` | Taking-turns permutations |
| `99_12_taking_turns_robustness.do` | Taking-turns robustness tables |
| `99_13_taking_turns_figures.R` | Taking-turns figures |
| `99_17_alpha_weighted_simulation.ipynb`, `99_17_alpha_i_minus_m.py` | Alpha simulations and paired I versus I-M experiments |
| `99_24_risk_survey_mean_check.R` | Risk-survey mean checks |
| `99_25_within_wave_median.do`, `99_25_within_wave_median.R` | Within-wave and class-wave median sensitivity |

The former standalone mover and alternative-measure appendix scripts were
retired; `08_Tables_Appendix.do` generates the current Tables A3 and A5 directly.
Their originals, `99_20_appendix_mover.do` and `99_21_appendix_robustness.do`,
are preserved in [`../Code-Old/Archive/`](../Code-Old/Archive/), together with
the superseded `2_4_build_distance_panel.do`. Its preparation is incorporated
into `05_build_panel_individual.R`. Their paths and hashes are recorded in
[`moved_superseded_scripts.tsv`](../Archive/code_cleanup_2026-11-22/moved_superseded_scripts.tsv).
Loose logs are stored in `Logs`. Batch logs that shared a name with an existing
analysis log have a `_batch` or `_project_root` suffix. Historical logs and saved
hash records retain the script names used when those analyses ran. The cleanup
record is in `../Archive/code_cleanup_2026-10-11/README.txt`.

Table A5 uses full HM/MaxMPI benchmarks in `results/benchmarks/{hm,maxmpi}`
and the retained RA benchmark in
`results/benchmarks/retained_ra/ra_placebo_member_wave.dta`. Its RA donor
matrix is retained in that directory for provenance. Figure 4 and A8 use the same retained donor matrix in
`results/placebo_normalized/placebo_donor_matrix.csv`, through
`programs/estimate_table3_placebo.R`. The main run estimates Columns (2)/(3);
the appendix run estimates Columns (5)/(6), using the same seed and assignments.

Run `06` before `07` for the main outputs, and `06`/`08` before `09` for the appendix.
Sections define their own paths and can be run independently from `Code`.
They write canonical assets to `results/tables` and `results/figures` and copy
manuscript assets to `../Overleaf`. For Figure A7, run its section in `08` before
its plotter in `09`. Figure A8 estimates its own 500 reassignments in `09`; it reads
the Table 3 reference coefficients from `06` and does not require running `07`.
Rebuilding a figure follows the current code and sample definitions; it is
separate from relocating its unchanged inputs.

Figures 3 and 7 include class fixed effects without additional controls.
`programs/class_fe_category_summary.R` standardizes predicted means to the
same sample-weighted class composition for every category. These means equal
the category averages of the class-adjusted outcomes used in the CDFs.
Both figures use mean +/- 1.96 SD/sqrt(n) bar intervals, treating the adjusted
values as observed. Mean contrasts use class-clustered CR1 and t(63).
CDFs show outcomes minus their estimated class effect plus its sample-weighted
average. KS p-values use ordinary asymptotic two-sample tests, treating the
adjusted values as observed. No bootstrapping is used in either figure.
Figure 7's adjusted CDF values can exceed one. The former standalone class-FE
review script was folded into `07`. Its former chat composites are no longer generated
by the main manuscript script.

Figure 8 and Appendix Figures A11--A12 express effects in percentage points
for a one-SD increase in the indicated member's rationality. Each member's SD
is computed from the pooled 1,304 pair-wave sample. Stored estimates remain
per 0.1 units; `programs/plot_collective_ame.R` rescales the points and intervals
by SD/0.1. `07_Figures_Main.R` generates Figure 8; `09_Figures_Appendix.R`
generates the A11 multinomial-logit counterpart. A12 uses HM and RevMaxMPI in
the same three LPM specifications as Figure 8, estimated by
`08_Tables_Appendix.do` and plotted by `09_Figures_Appendix.R`. Both LPM analyses reuse
`programs/collective_linear_ame.ado` and class-clustered t(63) intervals.

Collective-quality analysis is integrated into scripts `06`--`09`:

| Script | Current draft use |
| --- | --- |
| `06_Tables_Main.do` | Shared CEIV/pair-wave sample and Figure 8 LPMs |
| `07_Figures_Main.R` | Figures 6--8 |
| `08_Tables_Appendix.do` | Table A7, A10 R2 decompositions, A11 multinomial estimates and A12 alternative-index estimates |
| `09_Figures_Appendix.R` | A10--A12 panels and alternative-index SDs |
| `programs/build_collective_analysis_sample.do` | Shared CEIV inputs and pair-wave sample, called by `06` and `08` |

The collective sections in `06` and `08` prepare their own sample and define their
own locals; each can run independently from `Code`. The A10, A11 and A12
plotting sections in `09` likewise define their own paths. Model and plot helpers
remain in `programs`. Figure 6 checks outcome shares against the main LPM export,
so running the main workflow has no dependency on appendix estimates. The old
covariate-AME export is retained as a historical result and is no longer generated.

Figure A10 decomposes the overall R-squared of the four joint-outcome LPMs
under Class FE + controls and Pair FE + controls. The exact Shorrocks--Shapley
calculation includes fixed effects as one of five blocks and evaluates all
32 coalitions on the same sample. `08` writes decomposition, full-model and
coalition CSVs to `results/collective_quality/extensions`; `09` generates
`joint_outcome_shapley.pdf` and copies only that manuscript panel to Overleaf.

The appendix scripts are locked to the active, uncommented draft. `08` keeps
Tables A1--A7 and estimates for Figures A7/A10--A12. `09` writes nineteen figure
assets: eighteen panels plus the A7 legend. Figures A1--A3 are photographs or
LaTeX drawings, and Figure A9 belongs to the separate `99_17` simulation workflow.

`99_9_Tables_Appendix_Backup.do` retains the alternative ties-low regressions,
legacy collective-index/c_Ng regressions and Shapley decompositions, and the
leave-one-choice-out section. `99_10_Figures_Appendix_Backup.R` retains the
unused risk-distance figures, historical Shapley plots, hold-out review and
A7/A8/A10 review PNGs. Both run from `Code` and write review results without
copying assets to Overleaf. Run `08`/`09` before
`99_10_Figures_Appendix_Backup.R` for the current estimates, and
`99_9_Tables_Appendix_Backup.do` for the historical Shapley exports. The hold-out
input builder is `99_9_disjoint_choice.R`; its estimates are generated by
`99_9_Tables_Appendix_Backup.do`.
The R backup completed its smoke run; its optional legacy Shapley plots require
`ggpattern`, which is not installed here. The Stata backup's alternative tables
and initial legacy decompositions were smoke-tested; the remaining expensive
archival models and 18-fold hold-out were not rebuilt. Their code is preserved.

The appendix cleanup was checked in temporary project copies. All seven table
fragments reproduce the draft's numbers and formatting (whitespace aside);
the correlation-table generator now includes its draft's top horizontal rule.
All nineteen retained figure assets reproduce the fresh pre-cleanup run pixel
for pixel, and all 1,000 A8 coefficient draws match exactly. The exact R2,
LPM, alternative-index, SD and other table exports match byte-for-byte.
Multinomial AME interval exports differ by at most 1.1e-10, with unchanged point
estimates and interval signs. Historical CDF PNGs show small rendering differences
from both fresh runs; multinomial PNG differences are limited to 217/314 pixels.

Figure A8(a)'s existing draft PDF is stale: its reference is -0.228, while Table 3
Column (5) and the current code give -0.227. The code reads that reference directly
from Table 3's exported coefficients. The draft's A8 note also calls Columns
(5)/(6) higher-CCEI indicators; those columns and both plot axes use the CCEI
difference. These draft assets/notes were left unchanged. Figure A10 is now the
joint-outcome R2 decomposition, A11 the multinomial model and A12 the alternative
indices; code headings follow that current order. Historical records retain the
figure numbers used when they were written.

The unused individual/wide CEIV panel copies, continuous appendix-table
regressions and covariate review plots are no longer generated. The group
CEIV panel remains an input to Table 1. Historical result files are retained.

New benchmark calculations belong to section 7 of `01_calculate_indices.R`
and `programs/build_placebo_donor_matrices.R`. The retained CCEI and RA files
are completed historical inputs, not resumable caches for that builder.
Data and CSV files remain subject to the repository's existing Git ignores.

The historical review scripts, pilots, estimates and notes were retired to
`../Archive/IminusM_review_retirement_2026-10-11/Code/IminusM_review/`.
The retirement record and file hashes are in that archive's
`MIGRATION_CHECKS.md` and `migration_manifest.tsv`. The old review exporter
is also archived; the manuscript generators perform their own asset copies.

## Legacy duplicate cleanup (November 2026)

Thirteen exact duplicate scripts were removed on November 22, 2026. Nine legacy
drivers remain in `../Code-Old/`, and three historical ML variants remain in
`../Code-Old/RP_ML_060226/`. The extra Korean-named temporary CEI script remains
under the shorter name `99_1_Temp_cei_min.do`. Preserved paths and
SHA-256 hashes are recorded in
[`removed_duplicate_files.tsv`](../Archive/code_cleanup_2026-11-22/removed_duplicate_files.tsv).
No retained analysis code calls the removed copies.

An additional 66 duplicate-content files were removed from the nested legacy
archives, `RP_ML_060226`, `Tables`, and the loose group-CCEI table in `results`.
All remain in `../Code-Old/`: 45 match byte-for-byte and 21 differ only in
CRLF/LF line endings. Both versions' hashes and preserved paths are recorded in
[`removed_nested_duplicates.tsv`](../Archive/code_cleanup_2026-11-22/removed_nested_duplicates.tsv).
The distinct loose bargaining-CCEI table remains in this package.

The remaining 95 files in this package's `Archive` were subsequently moved to
[`../Code-Old/Archive/`](../Code-Old/Archive/), including the migration archives
and backup ZIP. The incoming `Dofiles` folder was named
`Dofiles_from_Replication_Package_2026-11-22` to preserve the existing
`Code-Old/Archive/Dofiles`. This package no longer has an `Archive` folder.
Original and new paths are recorded in
[`moved_package_archive.tsv`](../Archive/code_cleanup_2026-11-22/moved_package_archive.tsv).
Historical notes and manifests retain the paths used when they were written.

## Section 7 integration (November 2026 draft)

`10_Section7.py` runs the Section 7 estimation, simulation, figures and
validation using this package's canonical data. See
[`section7/README.md`](section7/README.md) for dependencies and the run order,
and [`section7/MAIN_CODEBASE_AUDIT.md`](section7/MAIN_CODEBASE_AUDIT.md) for the
comparison establishing this folder as the main codebase. The older
`Code_Replication Package_Upload` does not match the current main tables.

`python3 10_Section7.py check` runs the RP self-check, fresh Table 3/MLE
regressions, and frozen-summary Figure 8 regeneration. Fresh MM estimation
uses the separately labeled `estimate-mm-reconstructed` stage: the original
MM scripts and member estimates were omitted from the verified coauthor ZIP
and were not recovered. Reconstructed results and numerical discrepancies are
recorded under `results/section7`; frozen references remain separate. The
CLAN workflow remains separate; its updated estimation and Figure 9 pipeline
are described below.

## Machine learning and Figure 9

Run `Rscript 11_1_ml_analysis_v2.R`, then
`Rscript programs/validate_ml_results.R`, then `Rscript 11_2_ml_plot.R` from
`Code`. The scripts read the canonical `data/panel_individual.dta`.

The analysis estimates descriptive heterogeneity in the higher-CCEI association
with actual distance. It controls for `M_ccei` in both the learners and the
GATES/BLP regressions, and includes exact corner/midpoint shares. Individual
CCEI and the signed CCEI gap are excluded from the predictors because the gap
defines the higher-CCEI indicator. The remaining candidate characteristics
include individual traits, friendship/network measures, classroom perceptions,
wave, risk-aversion controls, and the existing missing indicators.

Each of 250 repeated splits assigns two thirds of classes to training and the
remaining classes to holdout. Inner two-fold CV, repeated twice, also groups
by class. All four learners are retained: elastic net, boosting, PCA neural
network, and random forest. Fixed tuning grids are recorded in
`results/ML/run_metadata.json`; elastic net evaluates 500 alpha/lambda cells
using five reusable regularization paths. Twelve worker processes are used by
default; set `ML_WORKERS` to change that count.

CLAN compares the predicted-effect quintiles 5 and 1, using class-clustered
inference. The contrast is less aligned minus more aligned. Split p-values
and interval bounds are aggregated by medians, with the corresponding
sample-splitting adjustment. These p-values are not an additional correction
across characteristics. Saved scores average out-of-sample predictions.

`11_2` selects boosting explicitly and reproduces Figure 9's fifteen
characteristics and sign convention. Results are under `results/tables/ML`
and `results/figures/ML`; a readable Markdown summary is
`results/ML/results_summary.md`. The original table filenames remain, while
the tidy CSV exports are the interfaces used by the plotter.
After validation passes, a production plot run also copies the three panels
to `Overleaf/figures_2025`, preserving prior PDFs under
`results/ML/previous_figure9`. Smoke runs do not copy manuscript assets.

Completed split/learner jobs are checkpointed under `results/ML/checkpoints`
using an input, source, and settings fingerprint. Re-running the same command
reuses matching checkpoints. A small isolated check can be run with
`ML_SMOKE=1 ML_WORKERS=2 Rscript 11_1_ml_analysis_v2.R`, followed by the
validator and plotter with the same `ML_SMOKE=1` setting. Smoke outputs go to
`results/ML_smoke`; they cannot replace the production estimates.

## Draft refresh (November 22, 2026)

Table 2 now uses the corrected canonical-data output. Table 4 and Figure 8
use the current reconstructed MM estimates and verified completed simulation
outputs, with changed manuscript text and table cells marked red. Figure 8
reaches the empirical alignment at transparency 0.294259 and mean higher-CCEI
weight 0.643618. The coefficient-matching ranges use the current generated
Table 4 CSV; `analyze_C.py` no longer hardcodes the older precision targets.
The update record and original manuscript assets are retained in
`../Logs/main_v3_update_2026-11-22/`. Historical validation records retain
their original draft targets and hashes.
