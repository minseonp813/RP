# Simulation files for Section 7.2 of "Rationality-Based Preference Aggregation"

Draft of November 8, 2026. See `simulation_details.pdf` (in `../tex/`) for the
full description of the design, algorithms, calibration, and findings.

## Requirements
Python >= 3.10 with numpy, pandas, scipy, statsmodels, matplotlib, numba.
Runs reported in the paper: Python 3.13, numpy 2.5, pandas 3.0, statsmodels 0.15,
numba 0.68, two CPU cores. Total runtime about one hour.

## Files
- `config.py`            grid size, rounds, calibrated population, empirical targets
- `rpd_core.py`          CCEI, cross-consistency costs, distance I_ig, placebo M_ig (self-tests: `python rpd_core.py`)
- `dgp.py`               budgets, CRRA utilities, random-utility choices, deliberation model,
                         free-weight variant, location-noise variant, true-preference efficiency index
- `common.py`            donor pools, per-pair computation, parallel execution
- `calibrate.py`         calibration moments and figure
- `study_A_mapping.py`   Study A (panels P, R, G, X); `study_A_addon.py` adds panel N
- `study_B_matching.py`  Study B (baseline); `python study_B_matching.py loc` for the location-noise robustness
- `analyze_A.py`, `analyze_B.py`   summaries and figures (`python analyze_B.py _loc` for the robustness run)
- `make_tables.py`       LaTeX tables (`python make_tables.py _loc` for the robustness run)
- `export_datasets.py`   regenerates the simulated choice data of Study B for one phi (long CSV)
- `estimate_model.py`    structural estimation of (rho, r) per member-wave from the raw individual choices
                         (needs the replication data in /mnt/user-data/uploads or edit UP), free pair-level (alpha, r_g),
                         likelihood-based phi (not used in the paper); `estimate_phi_profile.py` profile version
- `analyze_estimates.py`, `make_estimation_tables.py`   member-level summaries, figure, memo tables (estimation/)
- `table_precision_distance.py`   reproduces Table 3 of the paper and estimates it with the precision measures (Table 4)
- `study_C_data_based.py R`       data-based simulation: real individual choices, R random re-matchings per wave
                         (R=0: actual pairs), model-generated collective choices; `analyze_C.py` for Figures 9 and 10
- `study_B_estimated_population.py [tremble]`   Study B with members resampled from the estimates (memo only)

## Run order
```
python rpd_core.py
python calibrate.py
python study_A_mapping.py && python study_A_addon.py && python analyze_A.py
python study_B_matching.py && python analyze_B.py && python make_tables.py
python study_B_matching.py loc && python analyze_B.py _loc && python make_tables.py _loc
python export_datasets.py 0.5 2000     # optional: choice data for the CEIV solver
python estimate_model.py && python estimate_phi_profile.py && python analyze_estimates.py
python estimate_nlls.py && python estimate_mm.py && python make_mm_tables.py      # moment-based estimates (used in the paper)
python table_precision_distance.py mm && python table_precision_distance.py && python make_estimation_tables.py
PH=0,0.05,0.1,0.15,0.2,0.25,0.3,0.4,0.5,0.75,1.0
python study_C_data_based.py 10 0.02 base $PH mm && python study_C_data_based.py 0 0.02 base $PH mm && python analyze_C.py _mm
python study_C_data_based.py 10 0.02 fullrg 0.25,0.5,1.0 mm && python figure_weight_comparison.py 0.25 0.5 _mm 0 3
python figure_main9.py _mm                                                         # main-text Figure 9
python study_C_data_based.py 6 && python study_C_data_based.py 0 && python analyze_C.py   # maximum-likelihood robustness
```

`figure_main9.py` draws Figure 9: Panel (a) the mean collective weight of the higher-CCEI member against her mean placebo-adjusted alignment as phi varies (data-based simulation), Panel (b) raw and adjusted alignment against the model-implied weight in the calibrated population at phi = 0.5. `figure_weight_comparison.py` writes the bin means behind Panel (b) and the appendix figure `fig_weight_diagnostics_mm.pdf`; `fig_C_main_mm.pdf` (from `analyze_C.py _mm`) is the by-phi appendix figure. `figure_main_combined.py` and `figure_ident3d.py` are alternatives considered during the revision and are not used.

## Outputs
- `output/*.csv`   one row per simulated pair (`studyA_pairs.csv`, `studyB_pairs.csv`, `studyB_pairs_loc.csv`)
                   and summary tables (`studyA_summary.csv`, `studyA_slopes.csv`, `studyB_by_phi*.csv`, `studyB_identified*.csv`)
- `figures/*.pdf`  figures used in Section 7.2 and the Online Appendix
- `tables/*.tex`   LaTeX tables used in the Online Appendix and in simulation_details.pdf

All random seeds are fixed in the scripts; Study B uses common random numbers across phi. Estimation outputs are in `estimation/` (member_estimates.csv, pair_estimates.csv, tables/, fig_estimates.pdf); Study C outputs in `output/studyC_*.csv`.
