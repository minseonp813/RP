#!/usr/bin/env python3
"""Compare CCEI and estimated noise in the revealed-preference-distance regressions.

Without --panel, available member data support class and individual fixed effects
without observable controls. Supplying the original Stata panel enables the three
Table 4 specifications. This script uses supplied estimates; it does not refit
precision or replace missing MM estimates with MLE estimates.
"""

import argparse
import hashlib
import json
import math
from pathlib import Path

import numpy as np
import pandas as pd

ROOT = Path(__file__).resolve().parent
REFERENCE_MLE_SHA256 = "2ba27b7c4e6d0a92338a46eeff910e167b31af2682a33de08330acf8e45e774f"
GROUP = "mathscore_i mathscore_diff height_i height_diff outgoing_i outgoing_diff opened_i opened_diff agreeable_i agreeable_diff conscientious_i conscientious_diff stable_i stable_diff female_i_male_j male_i_female_j".split()
GENDER = {"female_i_male_j", "male_i_female_j"}
FRIEND = "inclass_n_friends_i inclass_n_diff inclass_popularity_i inclass_pop_diff".split()
MISSING = "mathscore_diff_missing outgoing_diff_missing opened_diff_missing agreeable_diff_missing conscientious_diff_missing stable_diff_missing".split()
SHARE = "corner_share_i corner_share_diff mid_share_i mid_share_diff".split()
FORMS = {
    "indicator": ("higher_ccei", "lower_noise"),
    "continuous": ("ccei_gap", "log_noise_ratio_sd"),
}
LABELS = {
    "higher_ccei": r"Higher CCEI$_i$",
    "lower_noise": r"Lower estimated noise$_i$",
    "ccei_gap": r"CCEI$_i-$CCEI$_j$",
    "log_noise_ratio_sd": r"$\log(\hat\sigma_i/\hat\sigma_j)$, standardized",
    "M_ccei": r"$M_{ig}$",
}


def canonical_id(series):
    return pd.to_numeric(series, errors="raise").astype("int64").astype(str)


def load_data(members_path, panel_path):
    members = pd.read_csv(members_path)
    members["id"] = canonical_id(members["id"])
    members["t"] = members["t"].astype(float)
    if members.duplicated(["id", "t"]).any():
        raise ValueError("Member estimates must have one row per id and wave.")
    if panel_path:
        d = pd.read_stata(panel_path, convert_categoricals=False)
        d["id"] = canonical_id(d["id"])
        d["t"] = d["post"].astype(float)
        d = d.merge(members[["id", "t", "r_hat"]], on=["id", "t"],
                    how="left", validate="one_to_one")
    else:
        d = members.copy()
    required = ["id", "t", "partner_id", "r_hat", "I_ccei", "M_ccei", "class"]
    if panel_path:
        required += ["HighCCEI_both_high", "ccei_gap_ij"] + GROUP + FRIEND + MISSING + SHARE
    else:
        required += ["ccei_i", "ccei_j"]
    missing = sorted(set(required) - set(d))
    if missing:
        raise ValueError(f"Missing columns {missing}; supply --panel for the original experimental panel.")
    d["partner_id"] = canonical_id(d["partner_id"])
    partner = members[["id", "t", "r_hat"]].rename(
        columns={"id": "partner_id", "r_hat": "r_hat_j"})
    d = d.merge(partner, on=["partner_id", "t"], how="left", validate="one_to_one")
    if d[["r_hat", "r_hat_j"]].isna().any().any():
        raise ValueError("Every panel member and partner must have a supplied precision estimate.")
    if not np.isfinite(d[["r_hat", "r_hat_j"]]).all().all() or not (d[["r_hat", "r_hat_j"]] > 0).all().all():
        raise ValueError("Precision estimates must be finite and strictly positive.")
    d["higher_ccei"] = (d["HighCCEI_both_high"].astype(float) if panel_path
                         else (d.ccei_i >= d.ccei_j).astype(float))
    d["ccei_gap"] = d["ccei_gap_ij"].astype(float) if panel_path else d.ccei_i - d.ccei_j
    d["lower_noise"] = (d.r_hat >= d.r_hat_j).astype(float)
    log_precision_ratio = np.log(d.r_hat / d.r_hat_j)
    log_noise_ratio = -0.5 * log_precision_ratio
    d["log_noise_ratio_sd"] = log_noise_ratio / log_noise_ratio.std(ddof=1)
    standardized_precision = log_precision_ratio / log_precision_ratio.std(ddof=1)
    transform_error = float(np.max(np.abs(d.log_noise_ratio_sd + standardized_precision)))
    matched_n = len(d)
    d = d[d.I_ccei.notna() & d.M_ccei.notna()].copy()
    d["class"] = d["class"].astype(int)
    if panel_path:
        controls = GROUP + FRIEND + MISSING + SHARE
        d[controls] = d[controls].astype(float).fillna(0.0)
    pairs = d[["id", "partner_id", "t", "I_ccei", "M_ccei"]].merge(
        d[["id", "t", "I_ccei", "M_ccei"]].rename(
            columns={"id": "partner_id", "I_ccei": "I_partner", "M_ccei": "M_partner"}),
        on=["partner_id", "t"], validate="one_to_one")
    checks = {
        "unique_member_wave_keys": True,
        "partner_merge_one_to_one": True,
        "positive_finite_precision": True,
        "matched_member_waves_before_outcome_filter": matched_n,
        "estimation_member_waves": len(d),
        "all_valid_outcomes_have_valid_partners": len(pairs) == len(d),
        "max_distance_complementarity_error": float(np.max(np.abs(pairs.I_ccei + pairs.I_partner - 1))),
        "max_placebo_complementarity_error": float(np.max(np.abs(pairs.M_ccei + pairs.M_partner - 1))),
        "max_standardized_log_noise_identity_error": transform_error,
        "fixed_effects_nested_in_class": bool(d.groupby("id")["class"].nunique().eq(1).all()),
        "standardization": "Sample SD (ddof=1), before filtering undefined I or M; no mean subtraction, matching the original precision script.",
    }
    assert checks["all_valid_outcomes_have_valid_partners"]
    assert checks["fixed_effects_nested_in_class"]
    assert checks["max_distance_complementarity_error"] < 1e-8
    assert checks["max_placebo_complementarity_error"] < 1e-8
    assert transform_error < 1e-12
    return d, checks


def fit_fe(d, terms, fe):
    """Original within estimator and class-cluster sandwich, including its correction."""
    data = d[["I_ccei"] + terms]
    within = data - data.groupby(d[fe]).transform("mean")
    X = within[terms].to_numpy()
    keep = X.std(axis=0) > 1e-12
    kept_terms = np.array(terms)[keep]
    X = X[:, keep]
    y = within.I_ccei.to_numpy()
    beta = np.linalg.lstsq(X, y, rcond=None)[0]
    residual = y - X @ beta
    cluster = d["class"].to_numpy()
    scores = np.array([X[cluster == g].T @ residual[cluster == g] for g in np.unique(cluster)])
    bread = np.linalg.pinv(X.T @ X)
    n, k = X.shape
    groups = len(scores)
    correction = groups / (groups - 1) * (n - 1) / (n - k)
    variance = correction * bread @ scores.T @ scores @ bread
    se = np.sqrt(np.maximum(np.diag(variance), 0))
    rows = []
    for term, b, s in zip(kept_terms, beta, se):
        p = math.erfc(abs(float(b / s)) / math.sqrt(2)) if s else float(b == 0)
        rows.append({"term": term, "coefficient": float(b), "std_error": float(s),
                     "p_normal": p, "ci_low": float(b - 1.959963984540054 * s),
                     "ci_high": float(b + 1.959963984540054 * s)})
    stats = {"n": n, "n_clusters": groups, "within_r2": float(1 - residual @ residual / (y @ y)),
             "n_regressors": k, "matrix_rank": int(np.linalg.matrix_rank(X))}
    return rows, stats


def stars(p):
    return r"$^{**}$" if p < .01 else r"$^{*}$" if p < .05 else r"$^{+}$" if p < .1 else ""


def export_joint_tex(results, specs, path):
    joint = results[results.model.eq("joint")]
    columns = [(form, spec) for form in FORMS for spec in specs]
    lines = [r"\begin{tabular}{l" + "c" * len(columns) + "}", r"\toprule",
             r"Dependent variable: $I_{ig}$ & " + " & ".join(f"({i+1})" for i in range(len(columns))) + r" \\", r"\midrule"]
    for term in ["higher_ccei", "lower_noise", "ccei_gap", "log_noise_ratio_sd", "M_ccei"]:
        values, errors = [], []
        for form, spec in columns:
            row = joint[joint.form.eq(form) & joint.specification.eq(spec) & joint.term.eq(term)]
            if row.empty:
                values.append(""); errors.append("")
            else:
                r = row.iloc[0]
                values.append(f"{r.coefficient:.3f}" + stars(r.p_normal))
                errors.append(f"({r.std_error:.3f})")
        lines += [LABELS[term] + " & " + " & ".join(values) + r" \\", " & " + " & ".join(errors) + r" \\"]
    lines.append(r"\midrule")
    for label, field in [("N", "n"), ("Classes", "n_clusters"), ("Within R-squared", "within_r2"),
                         ("Fixed effects", "fixed_effects"), ("Observable controls", "observable_controls")]:
        values = []
        for form, spec in columns:
            r = joint[joint.form.eq(form) & joint.specification.eq(spec)].iloc[0]
            value = r[field]
            if field == "within_r2": value = f"{value:.3f}"
            elif field in ("n", "n_clusters"): value = str(int(value))
            elif field == "observable_controls": value = "Yes" if value else "No"
            values.append(str(value))
        lines.append(label + " & " + " & ".join(values) + r" \\")
    lines += [r"\bottomrule", r"\end{tabular}"]
    path.write_text("\n".join(lines) + "\n")


def main():
    parser = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    parser.add_argument("--members", type=Path, default=ROOT / "inputs/member_estimates_mle.csv")
    parser.add_argument("--panel", type=Path, help="Original panel_individual_new_indices.dta, enabling full Table 4 controls.")
    parser.add_argument("--estimator-label", default="MLE", help="Provenance label for the supplied estimates; does not select or refit an estimator.")
    parser.add_argument("--output", type=Path, default=ROOT / "results")
    args = parser.parse_args()
    d, checks = load_data(args.members, args.panel)
    specs = {"class_fe": ("class", [])}
    if args.panel:
        specs["class_fe_controls"] = ("class", GROUP + FRIEND + MISSING + SHARE)
        specs["individual_fe_controls"] = ("id", [v for v in GROUP if v not in GENDER] + FRIEND + MISSING + SHARE)
    else:
        specs["individual_fe_no_controls"] = ("id", [])
    rows = []
    for form, (rationality, noise) in FORMS.items():
        for spec, (fe, controls) in specs.items():
            for model, regressors in [("rationality_only", [rationality]), ("noise_only", [noise]), ("joint", [rationality, noise])]:
                estimates, stats = fit_fe(d, regressors + ["M_ccei"] + controls, fe)
                for estimate in estimates:
                    rows.append({"estimator": args.estimator_label, "form": form, "specification": spec,
                                 "model": model, "fixed_effects": "Class" if fe == "class" else "Individual",
                                 "observable_controls": bool(controls), **estimate, **stats})
    results = pd.DataFrame(rows)
    checks["same_sample_all_models"] = bool(results.n.eq(len(d)).all())
    checks["all_results_finite"] = bool(np.isfinite(results[["coefficient", "std_error", "p_normal", "within_r2"]]).all().all())
    members_sha256 = hashlib.sha256(args.members.read_bytes()).hexdigest()
    archival_reference_applies = (args.estimator_label.upper() == "MLE" and args.panel is None
                                  and members_sha256 == REFERENCE_MLE_SHA256)
    checks["archived_mle_baseline_reference"] = {"applicable": archival_reference_applies, "passed": None}
    if archival_reference_applies:
        targets = {("indicator", "higher_ccei"): -.080, ("indicator", "lower_noise"): -.072,
                   ("continuous", "ccei_gap"): -.167, ("continuous", "log_noise_ratio_sd"): .044}
        matches = []
        for (form, term), expected in targets.items():
            value = results[results.form.eq(form) & results.specification.eq("class_fe") & results.model.eq("joint") & results.term.eq(term)].iloc[0].coefficient
            matches.append(round(float(value), 3) == expected)
        checks["archived_mle_baseline_reference"]["passed"] = all(matches)
    summary = {
        "estimator": args.estimator_label,
        "members_file": str(args.members.resolve().relative_to(ROOT)) if args.members.resolve().is_relative_to(ROOT) else str(args.members.resolve()),
        "members_sha256": members_sha256,
        "panel_file": str(args.panel.resolve()) if args.panel else None,
        "panel_sha256": hashlib.sha256(args.panel.read_bytes()).hexdigest() if args.panel else None,
        "scope": "Full Table 4 control specifications" if args.panel else "Available-member-data regressions; no observable controls. Not a rerun of controlled Table 4 columns.",
        "noise_definition": "sigma_hat = r_hat**(-1/2); the lower-noise indicator is r_i >= r_j, including ties.",
        "inference": "Class-clustered sandwich covariance with original nested-FE finite-sample correction; normal-reference p-values and 95% intervals, as in the supplied script.",
        "interpretation": "CCEI and estimated noise are correlated proxies from the same choices; entering both does not identify a structural separation of rationality and noise.",
        "joint_results": results[results.model.eq("joint") & results.term.isin(list(LABELS))].to_dict("records"),
    }
    args.output.mkdir(parents=True, exist_ok=True)
    results.to_csv(args.output / "regression_results.csv", index=False)
    (args.output / "checks.json").write_text(json.dumps(checks, indent=2) + "\n")
    (args.output / "summary.json").write_text(json.dumps(summary, indent=2) + "\n")
    export_joint_tex(results, specs, args.output / "joint_results.tex")
    display = results[results.model.eq("joint") & results.term.ne("M_ccei") & results.term.isin(LABELS)]
    print(summary["scope"])
    print(display[["form", "specification", "term", "coefficient", "std_error", "p_normal", "n"]].to_string(index=False, float_format=lambda x: f"{x:.6f}"))
    print("Checks:", json.dumps(checks, sort_keys=True))


if __name__ == "__main__":
    main()
