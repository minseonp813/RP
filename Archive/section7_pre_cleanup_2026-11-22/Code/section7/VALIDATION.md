# Section 7 integration and validation

Current launcher: [`10_Section7.py`](../10_Section7.py) in `Code`. Historical command paths below are retained as recorded.

Validated against `Rationality_Based_Preference_Aggregation.pdf`, created
November 20, 2026 (82 pages; Section 7 on printed pages 38–44). The draft's
SHA-256 and page references are in `reference/draft_reference.json`.

**Use `Replication_Package` as the main codebase.** Its saved Tables 1 and 3
and Figure 6 match the supplied draft. The older upload folder's main tables
have four columns and N=2,228 or 2,512; the current Table 3 has six columns
and N=2,560. A fresh regression run also reproduces all six Table 3 primary
coefficients and standard errors to the draft's three decimals.

The integration is runnable, but **exact historical reproduction of all
Section 7 results is not established**. The original MM estimator files were
omitted from the original coauthor attachment, the reconstructed estimator
produces small numerical differences, and current CLAN outputs are missing.

## Entry point and files

`7_Section7.py` runs the workflow using the main package's canonical data.
`section7/README.md` gives the environment, commands and output map. Numerical
results, figures and LaTeX tables are written under `results/section7`.

The integration largely borrows the supplied RP core, utility and choice
model, maximum-likelihood routines, regressions, simulations and plotting
code. It adds portable data/output paths, documented CLI stages, current
MM/phi-grid/fullrg interfaces, common random draws, separate smoke files,
numeric comparisons and provenance. `source_manifest.json` verifies all 17
borrowed source/reference files against the original emailed ZIP.

## Completed numerical checks

| Result | Draft or original reference | Newly generated | Assessment |
|---|---|---|---|
| Table 3 primary coefficients | −.096, −.081, −.090; −.249, −.227, −.214 | All six coefficients, SEs and N=2,560 match displayed rounding | Fresh regression match |
| Table 4 precision coefficients | −.119, −.102, −.100; −.067, −.058, −.058 | −.118422, −.102323, −.102467; −.067470, −.059152, −.060679 | Close, not exact; maximum displayed-coefficient difference .002679; all remain significant at 1% |
| Figure 8(a), frozen summaries | Transparency .31; higher-CCEI weight .64 | .310413; .640288 | Regeneration of saved summaries, not new estimation |
| Figure 8(a), full reconstructed run | Transparency .31; higher-CCEI weight .64 | .294259; .643618 | Weight rounds to .64; transparency differs |
| Weights across matched moments | Higher-CCEI .61–.64; higher-precision .69–.75 | .605315–.645124; .677057–.752985 | Similar magnitude; endpoints and transparency values differ |
| Group CCEIs at transparency .25 | .88 / .93 / .97 | .880422 / .929265 / .971362 | All match displayed rounding |
| SD of distance at transparency .25 | .30 | .296665 | Matches displayed rounding |
| Mechanical benchmark at transparency 0 | Alignment excess .009; higher-CCEI coefficient −.029 | .010663; −.033706 | Does not match exactly |
| Higher-CCEI weight at transparency 1 | .69 | .697376 | Rounds to .70, not .69 |
| Figure 8(b), raw/adjusted slopes | .5926996204 / .2376831285 in supplied summaries | Same to numerical precision | Full 10,000-pair simulation; all 20 bin rows differ by at most 1.11e−16 |
| Full-precision counterfactual, raw slope | .73 | .739298 | Similar magnitude; rounds to .74 |

The fresh Study C run contains 157,784 pair observations: 13,040 random pairs
plus 1,304 actual pairs at each of eleven transparency values. It used ten
re-matchings, 30 placebo donors from a pool of 300, seed 7103 and six workers;
runtime was about 11.6 minutes. The counterfactual at .25 contains another
14,344 pairs and uses the same matching schedule. Study B ran 10,000 pairs at
.5 with the supplied seeds and took about two minutes on two workers.

`validation_comparison.csv` retains every checked difference, including SEs,
benchmark coefficients and within R-squared. `validation_summary.json` records
source provenance, full-sample structural checks and interpretation checks.
`MM_RECONSTRUCTION_VALIDATION.md` gives the full Table 4 and member-estimate
comparison. Identification uses the draft's empirical moment targets.

## Original-source recovery

The original November 8 coauthor email attachment was recovered and its 164
ZIP entries inspected. Its SHA-256 is exactly the same as the local ZIP:
`5b79c1198a06e3c67e1d3b496b56bc080f8b283a50392c6998361447f42ab600`.
Both omit:

- `estimate_nlls.py`
- `estimate_mm.py`
- `make_mm_tables.py`
- `member_estimates_mm.csv`

The handoff's `section7_nov2026` project folder and later code attachments
were not found in the checked local directories, relevant backup ZIPs,
connected Dropbox namespace or bounded email searches. Recovery evidence is
retained in `reference/`. The coauthor's original `section7_nov2026` folder,
particularly these files and the updated Study C source, remains the useful
source to obtain for an exact historical replication.

`estimate_mm_reconstructed.py` implements the written NLLS-plus-moment design,
including 120 Monte Carlo draws and the 29-point precision grid. Its seed,
optimizer, monotonicity policy and log-precision interpolation are explicit
reconstruction choices. It was not tuned to the published coefficients.

## Implementation issues corrected

- The supplied scripts used `/mnt/user-data/uploads` and uploaded filenames;
  the integration uses `data/base_raw.dta`, `end_raw.dta` and the canonical
  `panel_individual.dta`.
- The supplied Study C script lacked the MM, custom grid and fullrg options
  described in its README, and changed seeds across transparency. The new
  interfaces and fixed matching/budget/noise/donor schedule implement the
  stated design, with new provenance rather than a claim of recovered source.
- Preserving actual observed payoffs exposed integer-KRW budget rounding.
  Expenditure-normalized prices now match the main R comparisons. All 2,608
  individual CCEIs agree with the canonical values within 4.44e−16; six
  actual-pair distance checks agree within 5.0e−16.
- Relative output paths remain anchored to the caller; unsupported launcher
  options are rejected. Smoke simulations have separate filenames.
- Plot annotations use current figure numbering. Matching requires a unique
  bracketed alignment crossing; extrapolation is not used.
- Regression exports label within R-squared explicitly. Table 3's published
  individual-FE R-squared is overall R-squared, a different statistic.

The RP self-check passes its worked example and dense-grid brute-force tests.
One- and two-worker small simulations are byte-identical. Full simulations
pass row-count, matching, weight/precision formula, and distance/benchmark
adding-up checks; errors are at floating-point precision.

## Remaining issues to flag

1. **Missing historical MM source.** Small reconstruction differences are
   retained. Exact Table 4 and data-based simulation replication needs the
   missing original implementation and estimates.
2. **Section 7.3 is unverified.** Both available CLAN plotters select different
   variables from Figure 9. The recovered scored data use legacy `I_ig` and
   `HighCCEI`, with 2,406 valid scores, rather than the current outcome/treatment
   definitions. Those results cannot fill the draft's `XXX` placeholders.
3. **Simulation calibration is simpler than each empirical specification.**
   The supplied analysis fits pooled I on a relative-rationality measure and
   M with pair-clustered covariance, then matches several empirical FE/control
   column targets. It does not refit every full Table 3/4 specification on the
   simulations. Its SEs also omit first-stage estimation uncertainty and reuse
   of subjects across re-matchings; the matched transparencies are point
   calibrations, not confidence intervals.
4. **An exact within-pair ordinal interpretation is too strong.** The
   successfully reproduced Study B has strict weight/distance mis-orderings
   in 27.39% of defined pairs for raw distance and 35.04% for adjusted distance.
   Increasing bin means establish an average simulated relationship, not an
   exact ordering in every noisy finite dataset.
5. **Collective precision is not unconditionally increasing in both inputs.**
   The implemented model formula gives a counterexample: with transparency
   .6 and partner precision 1, increasing own precision from .0001 to .001
   lowers collective precision from .870080 to .824775. The main-text claim
   needs the qualifications in the theory appendix.

The borrowed Python regressions retain normal-reference significance stars;
the main Stata regressions use class-cluster reference degrees of freedom.
This can affect borderline results. The reconstructed Table 4's 1% findings
are not borderline.
