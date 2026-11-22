"""Compare generated Section 7 outputs with the supplied November 20 draft.

Mismatches are findings, not an invitation to tune the estimator. Reference
figure regeneration is identified separately from new estimation/simulation.
"""

import json
from pathlib import Path

import numpy as np
import pandas as pd

from config import EST, OUT, RESULTS, REFERENCE, ensure_output_dirs
from dgp import model_precision


def main():
    ensure_output_dirs()
    rows = []

    def compare(component, statistic, value, expected, decimals, evidence):
        rows.append({"component": component, "statistic": statistic,
                     "generated": float(value), "draft_or_reference": float(expected),
                     "difference": float(value - expected),
                     "matches_target_rounding": bool(round(float(value), decimals) == expected),
                     "evidence": evidence})

    table3 = Path(EST) / "table3_check_mle.csv"
    if table3.exists():
        d = pd.read_csv(table3)
        for k, (b, se) in enumerate(zip([-.096, -.081, -.090, -.249, -.227, -.214],
                                       [.017, .018, .024, .047, .045, .068])):
            for field, target, digits in [("b", b, 3), ("se", se, 3), ("N", 2560, 0)]:
                compare("Table 3", f"column {k + 1} {field}", d.iloc[k][field], target, digits,
                        "fresh regression on the main canonical panel")

    table4 = Path(EST) / "table4_coefficients_mm.csv"
    if table4.exists():
        d = pd.read_csv(table4)
        targets = {"b": [-.119, -.102, -.100, -.067, -.058, -.058],
                   "se": [.017, .017, .024, .009, .009, .014],
                   "M_b": [.889, .923, .895, .801, .846, .837],
                   "M_se": [.050, .055, .086, .055, .059, .091],
                   "r2_within": [.292, .316, .261, .292, .317, .261]}
        for k in range(6):
            for field, values in targets.items():
                compare("Table 4", f"column {k + 1} {field}", d.iloc[k][field], values[k], 3,
                        "fresh regression; consult MM estimator provenance")
            compare("Table 4", f"column {k + 1} N", d.iloc[k].N, 2560, 0,
                    "fresh regression")

    for name, evidence in [("fig8_reference", "frozen supplied summaries; not fresh estimation"),
                           ("fig8_mm", "new simulation; consult estimator provenance")]:
        path = RESULTS / (name + "_metadata.json")
        if path.exists():
            d = json.loads(path.read_text())
            for field, expected in [("phi", .31), ("weight_higher_ccei", .64)]:
                compare("Figure 8(a)", field, d[field], expected, 2, evidence)

    by_path = Path(OUT) / "studyC_by_phi_mm.csv"
    if by_path.exists():
        d = pd.read_csv(by_path).query("sample == 'random re-matching'")
        for phi, targets in [(0., {"Istar_higher": -.009, "beta_higher": -.029}),
                             (.25, {"gccei_LL": .88, "gccei_LH": .93, "gccei_HH": .97, "sd_I": .30}),
                             (1., {"alpha_higher_ccei": .69})]:
            selected = d[np.isclose(d.phi, phi)]
            if len(selected) == 1:
                for field, target in targets.items():
                    compare("Study C", f"phi={phi:g} {field}", selected.iloc[0][field], target,
                            3 if phi == 0 else 2, "new simulation; reconstructed MM if so recorded")
                compare("Study C", f"phi={phi:g} random pairs", selected.iloc[0].n_pairs,
                        13040, 0, "new simulation")

    b_path = Path(OUT) / "weight_mapping_slopes_B.csv"
    if b_path.exists():
        new = pd.read_csv(b_path)
        ref = pd.read_csv(REFERENCE / "weight_mapping_slopes_mm.csv").query("sample == 'B_all'")
        for measure in ("raw", "adj"):
            compare("Figure 8(b)", measure + " slope", new.loc[new.measure == measure, "slope"].iloc[0],
                    round(float(ref.loc[ref.measure == measure, "slope"].iloc[0]), 9), 9,
                    "fresh 10,000-pair Study B versus frozen source summary")

    counterfactual_path = Path(OUT) / "studyC_pairs_fullrg_mm.csv"
    if counterfactual_path.exists():
        d = pd.read_csv(counterfactual_path)
        d = d[(d.rep > 0) & np.isclose(d.phi, .25)].dropna(subset=["I_i", "I_j"])
        if len(d):
            alpha = np.r_[d.alpha, 1 - d.alpha]
            alignment = np.r_[1 - d.I_i, 1 - d.I_j]
            compare("Study C counterfactual", "raw alignment slope",
                    float(np.polyfit(alpha, alignment, 1)[0]), .73, 2,
                    "new full-precision simulation at phi=.25 using reconstructed MM estimates")

    frame = pd.DataFrame(rows)
    frame.to_csv(RESULTS / "validation_comparison.csv", index=False)
    estimator_path = Path(EST) / "member_estimates_mm_metadata.json"
    estimator = json.loads(estimator_path.read_text()) if estimator_path.exists() else None
    simulation_checks = {}
    pairs_c = Path(OUT) / "studyC_pairs_mm.csv"
    if pairs_c.exists():
        d = pd.read_csv(pairs_c)
        meta = json.loads(pairs_c.with_suffix(".json").read_text())
        wi, wj = d.r_i ** d.phi, d.r_j ** d.phi
        precision = (wi + wj) ** 2 / (wi ** 2 / d.r_i + wj ** 2 / d.r_j)
        expected = meta["n_member_waves"] // 2 * (meta["arguments"]["rematchings"] + 1) * len(meta["phis"])
        simulation_checks = {
            "rows": len(d), "expected_rows": expected, "row_count_pass": len(d) == expected,
            "max_distance_complement_error": float((d.I_i + d.I_j - 1).abs().max()),
            "max_benchmark_complement_error": float((d.M_i + d.M_j - 1).abs().max()),
            "max_weight_formula_error": float((d.alpha - wi / (wi + wj)).abs().max()),
            "max_relative_precision_formula_error": float(((d.r_g - precision) / precision).abs().max()),
            "matching_fixed_across_phi": bool(d.groupby(["t", "rep", "pair"])[["id_i", "id_j"]].nunique().eq(1).all().all()),
        }
        from study_C_data_based import load_members
        from rpd_core import ccei
        members, _ = load_members("mm")
        simulation_checks["observed_member_waves_checked"] = len(members)
        simulation_checks["max_canonical_ccei_error"] = max(
            abs(ccei(m["X"], m["P"]) - m["ccei"]) for m in members.values())
        if counterfactual_path.exists():
            f = pd.read_csv(counterfactual_path)
            keys = ["t", "rep", "pair"]
            base = d[np.isclose(d.phi, .25)].sort_values(keys).reset_index(drop=True)
            f = f[np.isclose(f.phi, .25)].sort_values(keys).reset_index(drop=True)
            simulation_checks["counterfactual_uses_same_pairs"] = bool(base[keys + ["id_i", "id_j"]].equals(f[keys + ["id_i", "id_j"]]))
            simulation_checks["max_relative_full_precision_error"] = float(((f.r_g - f.r_i - f.r_j) / (f.r_i + f.r_j)).abs().max())
    model_checks = {"collective_precision_monotonicity_counterexample": {
        "phi": .6, "r_j": 1., "r_i_before": .0001, "r_i_after": .001,
        "r_g_before": float(model_precision(.0001, 1., .6)),
        "r_g_after": float(model_precision(.001, 1., .6)),
        "interpretation": "The implemented formula does not imply unconditional monotonicity in each precision."}}
    pairs_b = Path(OUT) / "studyB_pairs.csv"
    if pairs_b.exists():
        d = pd.read_csv(pairs_b)
        d = d[np.isclose(d.phi, .5)].dropna(subset=["I_i", "M_i"])
        if len(d):
            weight_gap = d.alpha - .5
            model_checks["finite_dataset_pair_ordering"] = {
                "study": "calibrated population at phi=.5", "n_defined_pairs": len(d),
                "raw_strict_misordering_share": float(((d.I_i - .5) * weight_gap > 1e-12).mean()),
                "adjusted_strict_misordering_share": float(((d.I_i - d.M_i) * weight_gap > 1e-12).mean()),
                "interpretation": "Monotone bin means do not establish exact within-pair ordering for noisy finite datasets."}
    summary = {
        "main_codebase": "Replication_Package; checked against draft Tables 1/3 and Figure 6",
        "draft_reference": json.loads((REFERENCE / "draft_reference.json").read_text()),
        "missing_originals": ["estimate_nlls.py", "estimate_mm.py", "make_mm_tables.py", "member_estimates_mm.csv"],
        "recovery": "Original emailed ZIP independently recovered; identical SHA256 and missing the same files",
        "mm_estimator": estimator,
        "full_simulation_checks": simulation_checks,
        "model_interpretation_checks": model_checks,
        "checks": len(rows),
        "matches_target_rounding": int(frame.matches_target_rounding.sum()) if len(rows) else 0,
        "exact_historical_section7_reproduction_established": False,
        "interpretation": "Frozen-figure regeneration, fresh empirical regressions, and reconstructed simulations are distinct evidence. Numeric mismatches are retained.",
    }
    (RESULTS / "validation_summary.json").write_text(json.dumps(summary, indent=2) + "\n")
    print(frame.to_string(index=False))
    print(f"Wrote {len(rows)} comparisons to {RESULTS / 'validation_comparison.csv'}")


if __name__ == "__main__":
    main()
