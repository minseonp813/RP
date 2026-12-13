"""Fit full-model transparency separately for each observed pair-wave.

Individual MLE or NLLS/MM parameters are fixed inputs. Both the preference
weight and collective precision are implied by phi; no group noise is free.
"""

import argparse
from functools import lru_cache, partial
import hashlib
import json
from multiprocessing import Pool
from pathlib import Path
import time

import numpy as np
import pandas as pd
from scipy.optimize import brentq, minimize_scalar

import estimate_model as em
from config import DATA, RESULTS, ROOT

LR_CUTOFF = 3.841458820694124
FLAT_TOLERANCE = 1e-8
OPTIMIZER_TOLERANCE = 1e-8


def sha256(path):
    return hashlib.sha256(Path(path).read_bytes()).hexdigest()


def member_source(estimator):
    if estimator == "mm":
        source = ROOT / "results/section7/estimation/member_estimates_mm.csv"
        metadata = source.with_name("member_estimates_mm_metadata.json")
    else:
        source = ROOT / "results/section7/mle_individual/estimation/member_estimates.csv"
        metadata = source.with_name("member_estimates_metadata.json")
    provenance = json.loads(metadata.read_text())
    if sha256(source) != provenance["output_sha256"]:
        raise ValueError(f"Member estimates do not match their metadata: {source}")
    return source, provenance


def prepare_jobs(raw, keep, estimator):
    source, provenance = member_source(estimator)
    members = pd.read_csv(source, dtype={"id": str, "partner_id": str, "group_id": str})
    if members.duplicated(["id", "t"]).any():
        raise ValueError("Duplicate member-wave estimates.")
    if set(zip(members.id, members.t)) != set(zip(keep.id, keep.t)):
        raise ValueError("Member estimates do not cover the canonical analysis sample.")
    if not np.isfinite(members[["rho_hat", "r_hat"]]).all().all():
        raise ValueError("Nonfinite individual estimates.")
    if not members[["rho_hat", "r_hat"]].gt(0).all().all():
        raise ValueError("Individual tastes and precisions must be positive.")

    collective = raw.loc[raw.game_type == 2]
    keys = ["group_id", "t", "round_number"]
    if not collective.groupby(keys).size().eq(2).all():
        raise ValueError("Expected exactly two copies of each collective choice.")
    columns = ["coord_x", "coord_y", "intercept_x", "intercept_y", "idx"]
    if not collective.groupby(keys)[columns].nunique().eq(1).all().all():
        raise ValueError("Members' copies of collective choices disagree.")
    unique = collective.drop_duplicates(keys)
    if not unique.groupby(["group_id", "t"]).round_number.agg(
        ["count", "nunique"]
    ).eq(18).all().all():
        raise ValueError("Every pair-wave must have 18 distinct collective choices.")

    arrays = em.group_arrays(raw)
    grouped = members.groupby(["group_id", "t"], sort=True)
    if set(arrays) != set(grouped.groups):
        raise ValueError("Collective and member-estimate pair-wave keys disagree.")
    jobs = []
    for (group_id, wave), group in grouped:
        group = group.sort_values("id")
        if len(group) != 2:
            raise ValueError("Each pair-wave must have two members.")
        i, j = list(group.itertuples(index=False))
        if i.partner_id != j.id or j.partner_id != i.id:
            raise ValueError(f"Nonreciprocal partner identifiers: {group_id}, {wave}")
        budgets, indices = arrays[(group_id, wave)]
        jobs.append({
            "group_id": group_id, "t": wave, "id_i": i.id, "id_j": j.id,
            "rho_i": i.rho_hat, "r_i": i.r_hat,
            "rho_j": j.rho_hat, "r_j": j.r_hat,
            "budgets": budgets, "indices": indices,
        })
    return jobs, source, provenance


def support_components(nodes, values, objective, target):
    """Retain disconnected conditional LR support components."""
    inside = values >= target
    components = []
    start = nodes[0] if inside[0] else None
    for k in range(len(nodes) - 1):
        if inside[k] == inside[k + 1]:
            continue
        crossing = brentq(lambda phi: objective(phi) - target,
                          nodes[k], nodes[k + 1], xtol=OPTIMIZER_TOLERANCE)
        if inside[k]:
            components.append([float(start), float(crossing)])
            start = None
        else:
            start = crossing
    if inside[-1]:
        components.append([float(start), float(nodes[-1])])
    return components


def fit_pair(job, phis):
    x = em.grid_payoffs(job["budgets"])
    ui, uj = em.utility(x, job["rho_i"]), em.utility(x, job["rho_j"])
    ri, rj = job["r_i"], job["r_j"]

    @lru_cache(maxsize=None)
    def objective(phi):
        alpha, precision = em.weight_precision(ri, rj, float(phi))
        # The derived collective precision is not capped at the individual bound.
        return em.loglik_given_U(alpha * ui + (1 - alpha) * uj,
                                job["indices"], precision)

    exact_equal = ri == rj
    if exact_equal:
        profile = np.full(len(phis), objective(0.))
    else:
        profile = np.array([objective(float(phi)) for phi in phis])
    profile_range = float(profile.max() - profile.min())
    flat = profile_range <= FLAT_TOLERANCE
    local_peaks = [
        k for k in range(1, len(phis) - 1)
        if profile[k] >= profile[k - 1] and profile[k] >= profile[k + 1]
        and (profile[k] > profile[k - 1] or profile[k] > profile[k + 1])
    ] if not flat else []
    candidates = list(zip(phis, profile))
    failures = 0
    for k in local_peaks:
        refined = minimize_scalar(lambda phi: -objective(float(phi)),
                                  bounds=(phis[k - 1], phis[k + 1]),
                                  method="bounded",
                                  options={"xatol": OPTIMIZER_TOLERANCE, "maxiter": 150})
        failures += int(not refined.success)
        if refined.success:
            candidates.append((float(refined.x), float(-refined.fun)))
    candidate_phi, maximum = max(candidates, key=lambda pair: pair[1])
    phi_hat = np.nan if flat else float(candidate_phi)
    nodes = np.unique([candidate[0] for candidate in candidates])
    values = np.array([objective(float(phi)) for phi in nodes])
    components = support_components(nodes, values, objective,
                                    maximum - LR_CUTOFF / 2)
    support_measure = sum(hi - lo for lo, hi in components)

    if flat and not exact_equal:
        alpha_hat = precision_hat = np.nan
    else:
        alpha_hat, precision_hat = em.weight_precision(
            ri, rj, 0. if exact_equal else phi_hat)
    row = {key: value for key, value in job.items()
           if key not in ["budgets", "indices"]}
    row.update({
        "n_choices": len(job["indices"]), "phi_hat": phi_hat,
        "alpha_i_hat": alpha_hat, "rg_hat": precision_hat,
        "exact_equal_precision": exact_equal, "profile_flat": flat,
        "loglik_max": float(maximum), "grid_loglik_max": float(profile.max()),
        "loglik_phi0": objective(0.), "loglik_phi1": objective(1.),
        "loglik_range": profile_range,
        "lower_bound": bool(not flat and phi_hat <= 1e-6),
        "upper_bound": bool(not flat and phi_hat >= 1 - 1e-6),
        "n_grid_local_maxima": len(local_peaks), "refinement_failures": failures,
        "lr_support_lower": components[0][0],
        "lr_support_upper": components[-1][1],
        "lr_support_span": components[-1][1] - components[0][0],
        "lr_support_measure": support_measure,
        "lr_support_n_components": len(components),
        "lr_support_components": json.dumps(components),
        "lr_includes_zero": bool(2 * (maximum - objective(0.)) <= LR_CUTOFF),
        "lr_includes_one": bool(2 * (maximum - objective(1.)) <= LR_CUTOFF),
        "lr_full_support": bool(support_measure >= 1 - 1e-8),
    })
    return row, profile


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--estimator", choices=["mm", "mle", "both"], default="both")
    parser.add_argument("--workers", type=int, default=2)
    parser.add_argument("--grid-points", type=int, default=201)
    args = parser.parse_args()
    if args.workers < 1 or args.grid_points < 5:
        parser.error("workers must be positive; grid-points must be at least five")
    raw, keep = em.load_data()
    phis = np.linspace(0, 1, args.grid_points)
    data_hashes = {name: sha256(DATA / name)
                   for name in ["base_raw.dta", "end_raw.dta", "panel_individual.dta"]}
    estimators = ["mm", "mle"] if args.estimator == "both" else [args.estimator]
    for estimator in estimators:
        started = time.time()
        jobs, source, input_metadata = prepare_jobs(raw, keep, estimator)
        output = RESULTS / "pair_phi" / estimator
        output.mkdir(parents=True, exist_ok=True)
        print(f"{estimator}: {len(jobs)} pair-waves; {len(phis)} grid points", flush=True)
        results = []
        with Pool(args.workers) as pool:
            worker = partial(fit_pair, phis=phis)
            for number, fitted in enumerate(pool.imap(worker, jobs, chunksize=5), 1):
                results.append(fitted)
                if number % 100 == 0 or number == len(jobs):
                    print(f"{estimator}: fitted {number}/{len(jobs)}", flush=True)
        estimates = pd.DataFrame([result[0] for result in results])
        profiles = pd.DataFrame(
            np.vstack([result[1] for result in results]),
            columns=[f"phi_{phi:.5f}" for phi in phis],
        )
        profiles.insert(0, "t", estimates.t)
        profiles.insert(0, "group_id", estimates.group_id)
        if profiles.columns.duplicated().any():
            raise ValueError("Grid labels collide; reduce grid-points.")
        estimates_path = output / "pair_phi_estimates.csv"
        profiles_path = output / "phi_loglik_grid.csv"
        estimates.to_csv(estimates_path, index=False)
        profiles.to_csv(profiles_path, index=False)
        metadata = {
            "estimator": estimator, "method": "Conditional pair-wave maximum likelihood",
            "individual_estimator": input_metadata["estimator"],
            "member_source": str(source), "member_sha256": sha256(source),
            "n_pair_waves": len(estimates), "n_pairs": estimates.group_id.nunique(),
            "n_group_choices": int(estimates.n_choices.sum()),
            "phi_bounds": [0, 1], "phi_grid_points": len(phis),
            "phi_grid_step": float(phis[1] - phis[0]),
            "refinement": "Bounded local refinement at every grid local maximum; grid/endpoints retained",
            "optimizer_xatol": OPTIMIZER_TOLERANCE,
            "exact_equal_precision": int(estimates.exact_equal_precision.sum()),
            "numerically_flat_profiles": int(estimates.profile_flat.sum()),
            "flat_loglik_range_tolerance": FLAT_TOLERANCE,
            "flat_phi_reporting": "Missing phi_hat; support set [0,1]; no arbitrary zero",
            "group_noise": "Implied by phi and individual precisions; not estimated freely or capped",
            "tremble": em.TREMBLE, "grid_alternatives": em.M,
            "quadrature_nodes": len(em.NODES),
            "lr_cutoff": LR_CUTOFF,
            "lr_interpretation": "Conditional asymptotic-reference support sets, not bootstrapped confidence intervals",
            "input_uncertainty": "Individual estimates held fixed; first-stage uncertainty omitted",
            "refinement_failures": int(estimates.refinement_failures.sum()),
            "data_sha256": data_hashes,
            "source_sha256": {Path(__file__).name: sha256(__file__),
                              "estimate_model.py": sha256(em.__file__)},
            "output_sha256": {estimates_path.name: sha256(estimates_path),
                              profiles_path.name: sha256(profiles_path)},
            "elapsed_seconds": time.time() - started,
        }
        (output / "fit_metadata.json").write_text(json.dumps(metadata, indent=2) + "\n")
        print(estimates[["phi_hat", "alpha_i_hat", "rg_hat"]].describe().to_string(), flush=True)
        print(f"{estimator}: flat profiles {estimates.profile_flat.sum()}; "
              f"LR full support {estimates.lr_full_support.sum()}", flush=True)


if __name__ == "__main__":
    main()
