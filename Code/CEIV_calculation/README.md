# Replicating `ceiv_fresh_3dp.csv`

이 폴더에서 아래 명령 하나를 실행하면 652개 조의 두 조사 시점에 대해 CEIV를 다시 계산하고, 2026년 10월 10일 보관본과 1,304행 전체를 대조합니다.

```sh
python3 run.py
```

The inputs, estimator, October reference files and verifier are all in this folder. The program resolves their locations relative to `run.py`, so you can move the folder or invoke `run.py` by its full path. The computation can also be run with fewer processes, for example `python3 run.py --workers 4`. The default is up to eight on macOS and Linux and one on Windows.

The local replication bundle includes data, reference CSVs, and an Apple Silicon
solver runtime. These files and generated results are excluded from Git. A source
checkout needs the input and reference files from that bundle or the original
archive. On every platform, including Apple Silicon, a source checkout also
needs native installations of R packages `haven`, `gmp`, and `jsonlite`, and Z3.

## Requirements

Use Python 3 and R. On an Apple Silicon Mac with CRAN R 4.6, the package supplies the original Z3 5.1.0 executable and GMP library. R also needs `haven` and `jsonlite`. The tested versions are `haven` 2.5.5 and `jsonlite` 2.0.0. For a quick test of both arithmetic engines, run `Rscript --vanilla tests/check_runtime.R`.

On a different platform, use native installations of R, `haven`, `gmp`, `jsonlite`, and Z3. `Z3_BINARY` can point to the Z3 executable. `COLLECTIVE_R_LIB` can point to a private R library. The Python scripts use the standard library. See [runtime details](runtime/README.md).

For example, in a fresh R installation on Apple Silicon with CRAN R 4.6, the additional R packages can be installed from the R console with `install.packages(c("haven", "jsonlite"), repos = "https://cloud.r-project.org")`. Include `"gmp"` as well when using a different R platform or version.

## Inputs and calculation

1. `input/data/` contains the five Stata datasets read by the original estimator. The two raw files contain the individual and joint portfolio choices for the analysis sample. The three panel files link students to partners and waves and supply the individual CCEIs. Rows and columns retained from each archive member are documented in [input provenance](input/provenance.csv). These are participant-level research data with coded student and pair identifiers.
2. [The estimator](programs/collective_indices.R) rebuilds the choice sets and checks the individual CCEIs against the expenditure ratios. [The replication driver](programs/replicate_3dp.R) uses the October CEIV-only search. Each pair-wave first receives a direct test at budget retention 1. For interior cases the driver bisects to an interval of width at most 0.0001, verifies feasible witnesses in exact arithmetic, and checks the upper endpoint with a second Z3 arithmetic engine.
3. The calculation starts from the Stata inputs on every run. After all cases finish, the verifier opens `reference/` to check the outputs. The two reference CSVs are byte-for-byte copies of the archive's `ceiv_audit_2026-10-09/rerun/out_new/` files. The [original October driver](provenance/ceiv_fresh_run_2026-10-10.R.txt) is retained to document the method. The portable driver replaces historical absolute paths, omits per-case diagnostic files and the later merge with the September indices, and checks the solver flags before publication.

The optional [input preparation script](provenance/prepare_inputs.py) recreates the five Stata files from `RP_compress_20261202.zip`. With pandas 2.2.3, run `python3 provenance/prepare_inputs.py /path/to/RP_compress_20261202.zip /path/to/new_input` to build a separate copy. The [source manifest](provenance/archive_files.tsv) identifies the original code and reference files by archive path and SHA-256.

## Outputs

| File | Contents |
| --- | --- |
| `results/ceiv_fresh_3dp.csv` | One row per pair and wave. Three-decimal CEIV, endpoint attainment, secondary solver status, elapsed seconds and diagnostic flag. |
| `results/ceiv_fresh.csv` | Full-precision midpoint, lower and upper bounds, endpoint attainment and diagnostics. |
| `results/verification.txt` | Results of both comparisons and the R and Z3 versions used. |

The verifier matches observations by `group_wave_id`. It checks the displayed CEIV, `attained_at_1`, the secondary solver status, and the absence of errors. An additional check requires exact agreement on all full-precision midpoints and bounds. Runtime in `seconds` varies between runs. Use `attained_at_1` for the paper's classification. Of 774 observations displayed as `1.000`, 772 attain the endpoint and two round up to it.

To check a newly received copy against the October file, run `python3 verify.py --actual /path/to/ceiv_fresh_3dp.csv`. To verify the generated display file again, run `python3 verify.py`. The October display reference has SHA-256 `29aae989dca9a7f26507c887cfb6f94caf85b35c945b1a4ca8909f3e9834ab27`.

The [validation record](provenance/validation.md) documents the completed raw-data run, independent comparisons against the original ZIP, and tests on cases close to one.

## Placebo benchmark

From this folder, run a small timing and validation pilot, then the complete benchmark:

```sh
python3 run.py --placebo --pilot 32 --workers 8
python3 run.py --placebo --workers 8
```

The full calculation uses all 651 other pairs in the same wave for each of the 1,304 recipient pair-waves: 848,904 donor cells. Each cell keeps the recipient members' individual choices and calibrated CCEIs and replaces the collective choices with the donor's complete choice and budget block. It uses the same CEIV model, numerical precision and exact witness checks as the actual-pair replication. The existing October calibration is retained: use the exact individual CCEI when individual GARP holds there; otherwise subtract `1/1000000`. This finite calibration is unchanged by the placebo calculation.

Two exact optimizations reduce repeated work. The encoder computes GMP comparisons in batches and caches coordinate strings, producing the same ordered SMT assertions. Donor searches also use a certified upper bound: if each member has an individual choice strictly preferred to a donor group choice by calibrated affordability, the componentwise maximum of those individual choices is strictly preferred by both. Its cost on that donor budget is therefore an infeasible retention level. The search probes immediately below this bound on the original `1/16384` grid, then bisects if necessary. The final grid bounds, midpoint and endpoint classification are unchanged; feasible witnesses and the final upper bound retain their original checks. Default actual-pair replication keeps the October query sequence.

Full outputs are saved under `results/placebo/`:

| File | Contents |
| --- | --- |
| `ceiv_placebo_donors.csv` | Donor identities, full-precision CEIV midpoint and bounds, direct eta=1 status, attainment, solver diagnostics and runtime. |
| `ceiv_placebo_mean.csv` | `ceiv_placebo_mean`, averaging the full-precision midpoints over all 651 donors; mean lower/upper bounds; and `ceiv1_placebo_share`, the share passing the direct eta=1 test. |
| `ceiv_placebo_timing.csv` | Resolved/flagged counts, time per cell and elapsed wall time. |
| `donor_checkpoints/` | Recipient-specific donor results, saved after every 16 new cells and at the end of each recipient. |
| `ceiv_placebo_config.rds` | Input, source, solver and calculation-setting fingerprints required for resuming. |

Donor rows record `eta1_method` (`z3` or `join_bound`), the actual number of solver calls including the secondary check, and the exact rational join certificate when used. Certificate group rounds are numbered 19--36 and individual rounds 1--18. An upper bound of 1 with a failed endpoint test is retained as a valid narrow interval when corroborated by the second solver engine.

Rerun the same command to resume: resolved donor cells are retained, and unfinished or flagged cells are retried. Changed inputs, solver code or settings require a separate output directory. Errors and unresolved solver decisions are saved with flags and cause a nonzero exit. A recipient's benchmark is written only when every donor cell is resolved; final full results require all 1,304 recipient rows with 651 donors each. An unknown eta=1 decision is never recorded as a failed test.

The pilot samples 32 non-own donor cells with fixed seed `20261211` and also checks four actual-pair controls, including both observations rounded to `1.000` that fail the endpoint test. Its separate `results/placebo/pilot_32/` files are marked as pilot outputs and are not final benchmarks.

On macOS and Linux, the wrapper locks each output directory to prevent concurrent calculations from writing the same checkpoints. On Windows, run only one invocation per output directory.

On this Mac, the original 32-cell pilot averaged 2.58 seconds per cell. Batched exact comparisons reduced this to 1.94 seconds; the certified-bound search reduced it to 1.24 seconds, with identical CEIV bounds and classifications. A separate 128-cell holdout also matched the ordinary search exactly. For another fixed 128-cell sample, donor throughput was 6.43, 8.48 and 9.32 cells/second with 8, 12 and 16 workers. Twelve workers project to about 28 hours for all donors and leave four cores available. The full run uses 12 workers; progress is in `results/placebo/full_run.log` and `donor_checkpoints/`, with its process recorded in `process.json`. Timing comparisons are retained under `results/placebo/profiling/` and `scaling_128_summary.csv`.
