# Model estimation: adopted Gaussian-choice estimates

The current manuscript adopts these estimates, with the uniform-choice probability set to zero. All five parameters were re-estimated for each of the 1,304 pair-waves. This folder contains Table 4 (precision and revealed-preference distance), Figure 8 (observed alignment and jointly estimated utility weights), and the appendix parameter exhibits. Historical 2% fits are retained for numerical starting values and comparisons.

The historical 2% estimates and exhibit outputs are preserved in `baseline/`, along with `JOINT_ESTIMATION_REVIEW.md`, which documents that earlier specification. The former top-level `Code/section7/` folder has been removed. The seven analysis modules under this folder's internal `section7/` were copied from that baseline workflow. `comparison/code_changes.diff` records the limited changes: disable the uniform component, add the baseline joint parameters as a fresh numerical starting point under the new objective, and make the figure README's flat-likelihood count dynamic. Original source paths in saved manifests and metadata are retained as provenance.

## Reproduce

The run used `/Library/Frameworks/Python.framework/Versions/3.13/bin/python3` and the versions in `requirements.txt`.

From `Code`, rebuild the adopted exhibits and run the numerical audit:

```sh
python3.13 10_model_estimation.py outputs
python3.13 10_model_estimation.py validate
```

These commands read saved estimates; they do not rerun estimation or copy files
into Overleaf. The `table4`, `alignment`, `parameters`, and `precision-ccei`
stages rebuild individual exhibits. Logs and caches remain inside this folder.
To rebuild the baseline comparison, run `python3.13 run.py compare` here.

The folder was renamed from `section7_no_tremble` to `model_estimation`.
The active checkpoint configuration uses the new input paths, so `--resume`
continues to work. Its original configuration and pre-polish fit are archived in
[`../../Archive/model_estimation_cleanup_2026-12-13/initial_fit/`](../../Archive/model_estimation_cleanup_2026-12-13/initial_fit/);
historical fit metadata and source manifests retain their original locations.

The original full run used `python3.13 run.py all --workers 8` when its results folder was empty.

Run stages separately with `preflight`, `estimate`, `polish`, `outputs`, `audit`, or `compare`. The optional `polish` stage revisits recorded optimizer or stationarity flags and creates a local `initial_fit/` snapshot if further polishing is needed. It reuses the existing joint estimator and, when needed, a bounded SLSQP step with the same analytic gradient and objective. Actual optimizer statuses remain recorded.

Resume an interrupted fit with:

```sh
python3.13 run.py estimate --workers 8 --resume
```

An existing completed checkpoint is retained. To estimate from scratch again, use a separate results directory with `section7/joint_estimation/estimate_joint.py --output-dir PATH`; keep the saved results here for reproducibility.

## Model and estimation

- Baseline: `P = 0.98 P_Gaussian + 0.02/101`.
- Adopted specification: `P = P_Gaussian`.
- The data, 101-point choice grid, normalized shifted CRRA utility, Gaussian errors, 48-node quadrature, parameter bounds, regression specifications and reporting samples are retained.
- Every original MM/MLE starting family is reused. The baseline joint estimate is added as a starting parameter vector and evaluated under the zero-lapse likelihood. All five parameters are optimized jointly; the old likelihood values are not inherited.
- `data/` and `results/section7/` link to the canonical data and historical numerical starting inputs. These are read-only inputs to this workflow. The figure's reference statistics are copied to `results/figures/`.

## Outputs

| Location | Contents |
|---|---|
| `baseline/` | Preserved 2% estimates and exhibit outputs |
| `baseline/table4_reproduced/` | Baseline Table 4 reproduced by the copied code and current Python environment |
| `section7/joint_estimation/results/` | Zero-lapse estimates, multistart diagnostics, checkpoint and provenance |
| `section7/joint_estimation/table4/` | Zero-lapse Table 4, unchanged Table 3 reconstruction, and appendix parameter exhibits |
| `section7/joint_estimation/alpha_alignment/` | Zero-lapse Figure 8 and underlying data |
| `comparison/` | Retained `code_changes.diff`; coefficient comparisons, overlays and summaries are generated on demand |
| `validation/` | Likelihood, coverage, convergence, gradient and quadrature audits |
| `logs/` | Original estimation and polishing logs; other stage logs are recreated when run |

The December 13 cleanup removed plotting caches, review previews, and generated
comparison outputs and stage logs. The archive's
[`manifest.json`](../../Archive/model_estimation_cleanup_2026-12-13/manifest.json)
records the removed items and verifies the archived snapshot's file hashes.
The current estimates, baseline inputs, adoption manifest, and validation evidence
remain here.

The comparison checks baseline numerical reproduction and verifies that observed distances, placebo benchmarks, Figure 8 vertical coordinates, and Table 3 coefficients are unchanged. Figure 8's fitted utility weights, fitted line, bins, and alignment-matched horizontal diamond coordinates may change.

The numerical audit reevaluates all old and new parameter vectors under the zero-lapse objective. Selected gradient and higher-node quadrature checks assess numerical accuracy; their scope and any warnings are reported in `validation/audit.json`. Regression standard errors retain the existing class-clustered convention. Structural-parameter uncertainty is not bootstrapped in these results.
