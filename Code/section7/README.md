# Section 7 replication

Run `10_Section7.py` from the main `Code` directory. Paths are
resolved from the script, so the working directory does not change the inputs.
New outputs go to `results/section7`; set `SECTION7_RESULTS` to isolate a run.

## Main codebase and source recovery

`Code` (formerly `Replication_Package`) matches the supplied November 20 manuscript's Tables 1
and 3 and Figure 6. `Code_Replication Package_Upload` has an older four-column
Table 3 with a different sample and specification. See `MAIN_CODEBASE_AUDIT.md`.
The coauthor's November 8 email also names `RP/Replication_Package/data` as
the data source.

The original emailed `section7_drafts_and_code.zip` was independently recovered
and compared with the local archive. Both have SHA-256
`5b79c1198a06e3c67e1d3b496b56bc080f8b283a50392c6998361447f42ab600`.
Both omit `estimate_nlls.py`, `estimate_mm.py`, `make_mm_tables.py`, and
`member_estimates_mm.csv`. Bounded local archive, Dropbox, and email searches
did not recover them. `reference/` retains numerical snapshots and recovery
records; `source_manifest.json` identifies borrowed source files and hashes.

`estimate_mm_reconstructed.py` is a new implementation of the written design,
not recovered historical code. It uses 120 common-random-number Monte Carlo
draws on the documented 29-point precision grid. The seed, NLLS optimizer,
isotonic correction and log-precision interpolation are explicit choices.
Its output and metadata label this reconstruction. Do not describe these
estimates as the original manuscript estimates.

## Environment and inputs

Tested with Python 3.11 and the packages pinned in `requirements.txt`:

```sh
python3 -m venv /tmp/rp-section7-env
source /tmp/rp-section7-env/bin/activate
python3 -m pip install -r section7/requirements.txt
```

The empirical inputs are the main package's `data/base_raw.dta`,
`data/end_raw.dta`, and canonical `data/panel_individual.dta`. The canonical
and `panel_individual_new_indices.dta` versions agree on the Section 7 sample,
distance, benchmark, rationality measures, and checked covariates. Raw payoffs
remain unsnapped in RP calculations; prices are normalized by observed own
expenditure, matching the main R implementation despite integer-KRW rounding.

## Run order

Quick checks regenerate Table 3 from the canonical panel, rerun the archived
MLE precision regressions, test the RP routines against brute force, and
regenerate Figure 8 from **frozen summaries**:

```sh
python3 10_Section7.py check
```

Fresh estimation and simulations, using the explicitly reconstructed MM
estimator, are separate:

```sh
python3 10_Section7.py estimate-mm-reconstructed --workers 2
python3 10_Section7.py table4 --estimator mm
python3 10_Section7.py simulate-c --estimator mm --rematchings 10 --workers 2
python3 10_Section7.py analyze-c --estimator mm
python3 10_Section7.py simulate-b --pairs 10000 --phis 0.5 --workers 2
python3 10_Section7.py weight-diagnostics --b-only
python3 10_Section7.py figure8
python3 10_Section7.py validate
```

Study C includes the actual 652 pairs per wave and ten random re-matchings of
the 1,304 member-waves per wave: 13,040 random pairs per transparency, plus
1,304 actual pairs. Its default grid is
`0,.05,.1,.15,.2,.25,.3,.4,.5,.75,1`. Budgets, disturbances, matching, trembles,
and donor draws are fixed across transparency. The fixed seed is recorded in
the output JSON. Historical seed values are unavailable.

Study B preserves the supplied population/donor/pair seeds and utility
specification. It generates the 10,000 calibrated-population pairs needed for
Figure 8(b), omitting the unused true-preference efficiency calculation.

Useful optional commands:

```sh
# Small independent run; smoke outputs cannot overwrite full simulations.
python3 10_Section7.py simulate-c --estimator mm --rematchings 1 --phis 0,.25,1 --max-pairs 3 --workers 2
python3 10_Section7.py analyze-c --estimator mm --smoke
# Counterfactual mentioned in the draft's footnote; analyze separately.
python3 10_Section7.py simulate-c --estimator mm --mode fullrg --phis 0.25,0.5,1 --workers 2
python3 10_Section7.py weight-diagnostics --tag _mm
# Original maximum-likelihood estimator and its diagnostic collective fits.
python3 10_Section7.py estimate-mle
```

`table4 --members /path/to/member_estimates_mm.csv --estimator mm` can use a
recovered member-estimate file directly. Full MLE estimation is optional and
is not used to substitute for the current manuscript's MM estimates.

## Outputs and interpretation

- `estimation/`: reconstructed members, estimator provenance, fresh Table 3
  and Table 4 coefficient CSVs and regression metadata.
- `output/`: new pair simulations, by-transparency summaries, matched moments,
  and weight-alignment bins/slopes.
- `tables/`: fresh precision and simulation LaTeX fragments.
  The main Table 4 fragment is `tab_precision_table3_mm_compact.tex`.
- `figures/fig8_reference.pdf`: frozen-summary regeneration with its own
  provenance; this is not evidence that new estimates reproduce the draft.
- `figures/fig8_mm.pdf`: newly simulated figure; consult its estimator and
  simulation provenance before interpreting historical agreement.
- `validation_comparison.csv` and `validation_summary.json`: explicit numeric
  comparisons, retaining discrepancies rather than tuning parameters to them.
- `run_manifest.json`: source, input, output and environment fingerprints for
  the completed validation run.

`MM_RECONSTRUCTION_VALIDATION.md` gives the fresh Table 4 comparison. Main
Table 3 reports overall R-squared in its individual-FE columns; the supplied
Python helper and manuscript Table 4 use within R-squared. The coefficient
and standard-error check is unaffected. The borrowed Python regressions use
normal-reference significance stars; the main Stata workflow uses class
cluster reference degrees of freedom, which can matter near a cutoff.

## Section 7.3 and remaining source issues

The existing `11_1_ml_analysis_v2.R` and `11_2_ml_plot.R` are the main package's
CLAN workflow. Its current expected model/result files are absent, and the
plotter's selected variables and sign treatment differ from the draft's
Figure 9. The manuscript itself still has `XXX` effect magnitudes. The older
[`RP_ML_060226` outputs](../../Code-Old/RP_ML_060226/), retained in `Code-Old`,
use a different outcome/specification and cannot supply
those missing values. This integration does not establish a reproduction of
Section 7.3.

The supplied Study C script predates its README: it lacked MM/fullrg/phi-grid
arguments and changed seeds across transparency. The integrated script adds
those interfaces, fixed random draws, and provenance. The supplied Figure 8
source was called `figure_main9.py` and referenced Figure 3 inside the panel;
the regenerated current figure refers to Figure 4. These numbering differences
are recorded rather than changing the draft itself.

See `VALIDATION.md` for the completed full-run comparison and remaining issues.
