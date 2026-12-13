"""Audit the isolated zero-tremble fit with the reused likelihood routines."""

import argparse
import json
from pathlib import Path
import sys

import numpy as np
import pandas as pd


def theta(row):
    values = [row[name] for name in ("rho_i", "r_i", "rho_j", "r_j")]
    return np.r_[np.log(values), row["phi_optimizer"]]


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--root", type=Path, default=Path(__file__).resolve().parent)
    parser.add_argument("--results", type=Path)
    args = parser.parse_args()
    root = args.root.resolve()
    results = (args.results or root / "section7/joint_estimation/results").resolve()
    out = root / "validation"
    out.mkdir(parents=True, exist_ok=True)
    sys.path[:0] = [str(root / "section7/joint_estimation"), str(root / "section7")]
    import estimate_joint as ej
    import estimate_model as em

    assert em.TREMBLE == 0 and np.isneginf(em.LOG_TREMBLE) and em.LOG_1M_TREMBLE == 0
    pairs = pd.read_csv(results / "pair_estimates.csv", dtype={"group_id": str})
    members = pd.read_csv(results / "member_estimates.csv", dtype={"id": str})
    baseline = pd.read_csv(root / "baseline/results/pair_estimates.csv", dtype={"group_id": str})
    raw, keep = em.load_data()
    jobs = {(j["group_id"], j["t"]): j for j in ej.prepare_jobs(raw, keep)}
    pairs = pairs.set_index(["group_id", "t"], verify_integrity=True)
    baseline = baseline.set_index(["group_id", "t"], verify_integrity=True)
    expected_members = set(zip(keep.id, keep.t))
    checks = {
        "zero_tremble": True,
        "pair_coverage": len(pairs) == 1304 and set(pairs.index) == set(jobs) == set(baseline.index),
        "member_coverage": len(members) == 2608 and not members.duplicated(["id", "t"]).any()
        and set(zip(members.id, members.t)) == expected_members,
        "reported_convergence": bool(pairs.converged.all()),
        "reported_stationarity": bool((pairs.projected_gradient_max <= 1e-3).all()),
        "reported_phi_slice": bool((pairs.conditional_phi_potential_gain <= 1e-6).all()),
    }
    if not checks["pair_coverage"] or not checks["member_coverage"]:
        raise ValueError("Fit coverage differs from the canonical analysis sample.")

    diagnostics = []
    for key, row in pairs.iterrows():
        model = ej.JointLikelihood(jobs[key])
        components = model.components(theta(row))
        old_ll = float(model.components(theta(baseline.loc[key])).sum())
        new_ll = float(components.sum())
        em.LOG_1M_TREMBLE, em.LOG_TREMBLE = np.log(.98), np.log(.02 / em.M)
        try:
            reproduced_baseline = float(model.components(theta(baseline.loc[key])).sum())
        finally:
            em.LOG_1M_TREMBLE, em.LOG_TREMBLE = 0., -np.inf
        diagnostics.append({
            "group_id": key[0], "t": key[1], "loglik_reevaluated": new_ll,
            "baseline_joint_loglik_zero_tremble": old_ll,
            "gain_over_baseline_joint_start": new_ll - old_ll,
            "stored_loglik_error": new_ll - row.loglik_total,
            "original_baseline_loglik_error": reproduced_baseline - baseline.loc[key].loglik_total,
            "worst_component_loglik": float(components.min()),
            "projected_gradient_max": row.projected_gradient_max,
            "conditional_phi_potential_gain": row.conditional_phi_potential_gain,
            "max_precision": max(row.r_i, row.r_j),
            "max_log_precision_change": float(np.abs(np.log(
                row[["r_i", "r_j"]].to_numpy(dtype=float)
                / baseline.loc[key, ["r_i", "r_j"]].to_numpy(dtype=float))).max()),
            "absolute_alpha_change": abs(row.alpha_i_optimizer - baseline.loc[key].alpha_i_optimizer),
        })
    diag = pd.DataFrame(diagnostics).set_index(["group_id", "t"])
    checks.update({
        "finite_likelihoods": bool(np.isfinite(diag[["loglik_reevaluated", "baseline_joint_loglik_zero_tremble"]]).all().all()),
        "stored_likelihood_matches": bool((diag.stored_loglik_error.abs() <= 1e-6).all()),
        "at_least_baseline_joint_start": bool((diag.gain_over_baseline_joint_start >= -1e-7).all()),
        "original_baseline_likelihood_reproduced": bool((diag.original_baseline_loglik_error.abs() <= 1e-6).all()),
    })
    starts = pd.read_csv(results / "optimizer_starts.csv", dtype={"group_id": str})
    represented = set()
    names = ["rho_i", "r_i", "rho_j", "r_j", "phi"]
    for key, group in starts.groupby(["group_id", "t"]):
        target = baseline.loc[key, names[:4] + ["phi_optimizer"]].to_numpy(dtype=float)
        values = group[[f"initial_{name}" for name in names]].to_numpy(dtype=float)
        if np.isclose(values, target, rtol=1e-9, atol=1e-10).all(axis=1).any():
            represented.add(key)
    checks["baseline_joint_start_recorded"] = represented == set(pairs.index)
    diag.to_csv(out / "pair_fit_diagnostics.csv")

    criteria = [("projected_gradient_max", False), ("worst_component_loglik", True),
                ("max_precision", False), ("max_log_precision_change", False),
                ("absolute_alpha_change", False)]
    selected = {}
    rankings = [(name, list(diag.sort_values(name, ascending=ascending).index))
                for name, ascending in criteria]
    for rank in range(len(diag)):
        for name, ranking in rankings:
            key = ranking[rank]
            selected.setdefault(key, []).append(name)
            if len(selected) == 8:
                break
        if len(selected) == 8:
            break

    gradient_rows, quadrature_rows = [], []
    original = (em.NODES, em.WEIGHTS, em.E_NODES, em.LOGW)
    try:
        for key, reasons in selected.items():
            model = ej.JointLikelihood(jobs[key])
            point = np.clip(theta(pairs.loc[key]), ej.LOWER, ej.UPPER)
            _, analytic = model.value_gradient(point)
            finite_difference, schemes = [], []
            for column in range(5):
                lo, hi = point.copy(), point.copy()
                lo[column] = max(point[column] - 1e-5, ej.LOWER[column])
                hi[column] = min(point[column] + 1e-5, ej.UPPER[column])
                finite_difference.append(-(model.components(hi).sum() - model.components(lo).sum())
                                         / (hi[column] - lo[column]))
                schemes.append("forward" if lo[column] == point[column] else
                               "backward" if hi[column] == point[column] else
                               "centered" if abs(hi[column] + lo[column] - 2 * point[column]) < 1e-12
                               else "bounded_secant")
            finite_difference = np.asarray(finite_difference)
            for column, name in enumerate(("log_rho_i", "log_r_i", "log_rho_j", "log_r_j", "phi")):
                error = float(abs(analytic[column] - finite_difference[column]))
                gradient_rows.append({"group_id": key[0], "t": key[1], "parameter": name,
                                      "difference_scheme": schemes[column],
                                      "analytic": analytic[column], "finite_difference": finite_difference[column],
                                      "absolute_error": error,
                                      "scaled_error": error / (1 + abs(finite_difference[column]))})
            likelihoods = {}
            for nodes in (48, 96, 192):
                em.NODES, em.WEIGHTS = np.polynomial.hermite.hermgauss(nodes)
                em.E_NODES = np.sqrt(2) * em.NODES
                em.LOGW = np.log(em.WEIGHTS / np.sqrt(np.pi))
                likelihoods[nodes] = float(model.components(point).sum())
            quadrature_rows.append({"group_id": key[0], "t": key[1],
                                    "selection_reasons": ";".join(reasons),
                                    **{f"loglik_{n}": value for n, value in likelihoods.items()},
                                    "difference_96_minus_48": likelihoods[96] - likelihoods[48],
                                    "difference_192_minus_48": likelihoods[192] - likelihoods[48],
                                    "difference_192_minus_96": likelihoods[192] - likelihoods[96]})
            em.NODES, em.WEIGHTS, em.E_NODES, em.LOGW = original
    finally:
        em.NODES, em.WEIGHTS, em.E_NODES, em.LOGW = original
    gradients = pd.DataFrame(gradient_rows)
    quadrature = pd.DataFrame(quadrature_rows)
    gradients.to_csv(out / "gradient_checks.csv", index=False)
    quadrature.to_csv(out / "quadrature_checks.csv", index=False)
    checks["selected_gradient_checks"] = bool(np.isfinite(gradients.scaled_error).all()
                                               and (gradients.scaled_error <= 1e-3).all())
    quadrature["material_change"] = quadrature.difference_192_minus_48.abs() > .05
    quadrature.to_csv(out / "quadrature_checks.csv", index=False)
    warnings = []
    if quadrature.material_change.any():
        warnings.append("Selected fixed-parameter log likelihoods change by more than 0.05 at 192 nodes; higher-node refits are needed to assess parameter sensitivity.")
    report = {
        "results": str(results), "checks": checks,
        "estimation_checks_passed": bool(all(checks.values())),
        "passed": bool(all(checks.values()) and not warnings), "accuracy_warnings": warnings,
        "n_pair_waves": len(pairs), "n_member_waves": len(members),
        "n_reported_converged": int(pairs.converged.sum()),
        "max_projected_gradient": float(pairs.projected_gradient_max.max()),
        "max_phi_slice_potential_gain": float(pairs.conditional_phi_potential_gain.max()),
        "minimum_gain_over_baseline_joint_start": float(diag.gain_over_baseline_joint_start.min()),
        "max_stored_likelihood_error": float(diag.stored_loglik_error.abs().max()),
        "max_original_baseline_likelihood_error": float(diag.original_baseline_loglik_error.abs().max()),
        "max_selected_gradient_scaled_error": float(gradients.scaled_error.max()),
        "max_selected_quadrature_change_192_vs_48": float(quadrature.difference_192_minus_48.abs().max()),
        "quadrature_loglik_warning_threshold": .05,
        "scope": "Eight selected fitted points; quadrature checks are fixed-parameter comparisons, not refits or a full-sample high-node validation.",
    }
    (out / "audit.json").write_text(json.dumps(report, indent=2, allow_nan=False) + "\n")
    print(json.dumps(report, indent=2, allow_nan=False))


if __name__ == "__main__":
    main()
