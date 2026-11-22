"""Reconstruct Section 7's NLLS-plus-moment estimator from its written design.

The original estimate_nlls.py and estimate_mm.py were not supplied. This is
an independent implementation, not the recovered historical source. The
120 simulation draws and 29-point precision grid follow simulation_details.tex.
The seed, scalar minimization, isotonic correction, and interpolation in log r
are explicit implementation choices whose historical values are unavailable.
"""

import argparse
import hashlib
import json
import multiprocessing as mp
import time
from pathlib import Path

import numpy as np
import pandas as pd
from numba import njit
from scipy.optimize import isotonic_regression, minimize_scalar
from scipy.special import expit

import estimate_model as em
from config import EST


PRECISION_GRID = np.geomspace(em.R_LB, em.R_UB, 29)


def ideal_share(A, rho):
    """Unshifted CRRA ideal share used for the NLLS stage in the appendix."""
    return expit((1.0 / rho - 1.0) * np.log(A[:, 0] / A[:, 1]))


def fit_taste(A, observed_share):
    """Minimize the share SSR, including the two parameter bounds."""
    log_grid = np.linspace(np.log(em.RHO_LB), np.log(em.RHO_UB), 81)

    def objective(log_rho):
        error = observed_share - ideal_share(A, np.exp(log_rho))
        return float(error @ error)

    values = np.array([objective(x) for x in log_grid])
    candidates = [(values[0], log_grid[0]), (values[-1], log_grid[-1])]
    for k in range(1, len(log_grid) - 1):
        if values[k] <= values[k - 1] and values[k] <= values[k + 1]:
            fit = minimize_scalar(objective, bounds=(log_grid[k - 1], log_grid[k + 1]),
                                  method="bounded", options={"xatol": 1e-10})
            candidates.append((float(fit.fun), float(fit.x)))
    ssr, log_rho = min(candidates)
    return float(np.exp(log_rho)), ssr


@njit(cache=True)
def simulated_moments(U, ideal, eps, precisions):
    """Mean squared share deviations; the same shocks are used at every r."""
    draws, rounds, alternatives = eps.shape
    answer = np.empty(len(precisions))
    for g in range(len(precisions)):
        scale = np.sqrt(precisions[g])
        total = 0.0
        for draw in range(draws):
            for t in range(rounds):
                best = 0
                value = U[t, 0] * scale + eps[draw, t, 0]
                for k in range(1, alternatives):
                    candidate = U[t, k] * scale + eps[draw, t, k]
                    if candidate > value:
                        value = candidate
                        best = k
                deviation = best / (alternatives - 1.0) - ideal[t]
                total += deviation * deviation
        answer[g] = total / (draws * rounds)
    return answer


def invert_precision(variance, curve, grid=PRECISION_GRID):
    """Project simulation noise to a decreasing curve and interpolate in log r."""
    monotone = isotonic_regression(np.asarray(curve), increasing=False).x
    if variance >= monotone[0]:
        return float(grid[0]), monotone
    if variance <= monotone[-1]:
        return float(grid[-1]), monotone
    # np.interp requires strictly increasing support; retain the low-r end of
    # an interior flat block, making the inversion's tie rule explicit.
    reverse = monotone[::-1]
    values, last = np.unique(reverse, return_index=False), []
    for value in values:
        last.append(np.flatnonzero(reverse == value)[-1])
    estimate = np.interp(variance, values, np.log(grid)[::-1][np.array(last)])
    return float(np.exp(estimate)), monotone


def member_seed(seed, key):
    payload = f"{seed}|{key[0]}|{float(key[1]):g}".encode()
    return int.from_bytes(hashlib.sha256(payload).digest()[:8], "little")


def fit_member(job):
    key, A, observed_share, draws, seed = job
    rho, ssr = fit_taste(A, observed_share)
    variance = ssr / (len(observed_share) - 1)
    ideal = ideal_share(A, rho)
    rng = np.random.default_rng(member_seed(seed, key))
    eps = rng.standard_normal((draws, len(A), em.M))
    curve = simulated_moments(em.utility(em.grid_payoffs(A), rho), ideal,
                              eps, PRECISION_GRID)
    r, monotone = invert_precision(variance, curve)
    return {
        "id": key[0], "t": key[1], "rho_hat": rho, "r_hat": r,
        "share_ssr": ssr, "share_residual_variance": variance,
        "r_lower_bound": int(r == em.R_LB), "r_upper_bound": int(r == em.R_UB),
        "rho_lower_bound": int(np.isclose(rho, em.RHO_LB)),
        "rho_upper_bound": int(np.isclose(rho, em.RHO_UB)),
        "mc_increasing_steps": int(np.sum(np.diff(curve) > 0)),
        "mc_curve_max_adjustment": float(np.max(np.abs(curve - monotone))),
        "estimator": "MM reconstruction",
    }


def prepare_jobs(raw, draws, seed, limit=None):
    individual = raw[raw.game_type == 1].sort_values(["id", "t", "round_number"])
    jobs = []
    for key, data in individual.groupby(["id", "t"], sort=True):
        if len(data) != 18 or data.round_number.duplicated().any():
            raise ValueError(f"Expected 18 distinct individual rounds for {key}")
        A = data[["ax", "ay"]].to_numpy(dtype=float)
        shares = data.s.to_numpy(dtype=float)
        if not (np.isfinite(A).all() and (A > 0).all() and
                np.isfinite(shares).all() and ((shares >= 0) & (shares <= 1)).all()):
            raise ValueError(f"Invalid individual budgets or shares for {key}")
        jobs.append((key, A, shares, draws, seed))
    return jobs if limit is None else jobs[:limit]


def write_summary(members, directory):
    summary = members[["rho_hat", "r_hat", "share_residual_variance"]].describe(
        percentiles=[.1, .25, .5, .75, .9])
    summary.to_csv(directory / "summary_members_mm.csv")
    # Equal-count deciles split precision ties by deterministic member ordering.
    members = members.copy()
    members["decile"] = pd.qcut(members.r_hat.rank(method="first"),
                                  min(10, len(members)), labels=False) + 1
    members["ccei_one"] = members.ccei_i >= 1 - 1e-9
    members.groupby("decile").agg(
        n=("id", "size"), mean_r=("r_hat", "mean"),
        mean_ccei=("ccei_i", "mean"), share_ccei_one=("ccei_one", "mean")
    ).to_csv(directory / "precision_deciles_mm.csv")


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--seed", type=int, default=20261108)
    parser.add_argument("--draws", type=int, default=120)
    parser.add_argument("--workers", type=int, default=2)
    parser.add_argument("--limit", type=int)
    args = parser.parse_args()
    if args.draws < 1 or args.workers < 1 or (args.limit is not None and args.limit < 1):
        parser.error("draws, workers, and limit must be positive")
    started = time.time()
    raw, keep = em.load_data()
    jobs = prepare_jobs(raw, args.draws, args.seed, args.limit)
    print(f"Reconstructing MM for {len(jobs)} member-waves; {args.draws} draws", flush=True)
    if args.workers == 1:
        fits = [fit_member(job) for job in jobs]
    else:
        with mp.get_context("spawn").Pool(args.workers) as pool:
            fits = list(pool.imap(fit_member, jobs, chunksize=10))
    members = pd.DataFrame(fits).merge(keep, on=["id", "t"], how="left",
                                      validate="one_to_one")
    directory = Path(EST)
    directory.mkdir(parents=True, exist_ok=True)
    target = directory / "member_estimates_mm.csv"
    members.to_csv(target, index=False)
    write_summary(members, directory)
    identity = raw[["id", "t", "game_type", "round_number", "ax", "ay", "s"]]
    metadata = {
        "estimator": "MM reconstruction from written design; original source unavailable",
        "seed": args.seed, "draws": args.draws, "workers": args.workers,
        "n_members": len(members), "partial_run": args.limit is not None,
        "precision_grid": PRECISION_GRID.tolist(), "tremble": 0,
        "share_measure": "observed, unsnapped budget share",
        "taste_model": "unshifted ideal share; CRRA curvature bounded [0.005,10]",
        "residual_variance": "SSR / (18 - 1)",
        "simulation_utility": "estimate_model.utility: payoff shift 0.03, normalized",
        "common_random_numbers": "within member, across all precision grid points",
        "inversion": "decreasing isotonic least-squares projection; linear in log precision",
        "flat_block_rule": "low-precision endpoint",
        "historically_unspecified": ["random seed", "NLLS numerical optimizer",
                                    "monotonicity policy", "interpolation scale"],
        "member_seed_rule": "first 8 SHA256 bytes, little-endian, of seed|id|wave",
        "source_sha256": hashlib.sha256(Path(__file__).read_bytes()).hexdigest(),
        "raw_data_fingerprint": hashlib.sha256(
            pd.util.hash_pandas_object(identity, index=False).values.tobytes()).hexdigest(),
        "output_sha256": hashlib.sha256(target.read_bytes()).hexdigest(),
        "elapsed_seconds": time.time() - started,
        "share_at_lower_precision_bound": float(members.r_lower_bound.mean()),
        "share_at_upper_precision_bound": float(members.r_upper_bound.mean()),
        "share_at_lower_taste_bound": float(members.rho_lower_bound.mean()),
        "max_isotonic_adjustment": float(members.mc_curve_max_adjustment.max()),
    }
    (directory / "member_estimates_mm_metadata.json").write_text(
        json.dumps(metadata, indent=2) + "\n")
    print(json.dumps({k: metadata[k] for k in ["n_members", "elapsed_seconds",
                     "share_at_lower_precision_bound", "share_at_upper_precision_bound",
                     "share_at_lower_taste_bound", "max_isotonic_adjustment"]}, indent=2))
    print(f"Saved reconstructed estimates: {target}", flush=True)


if __name__ == "__main__":
    main()
