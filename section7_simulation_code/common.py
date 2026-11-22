"""
common.py
=========

Shared routines for Studies A and B: donor pools, the per-pair computation,
and parallel execution.
"""

import warnings
import numpy as np
from multiprocessing import Pool

from config import *
from dgp import (draw_budgets, individual_choices, collective_choices_model,
                 collective_choices_free, risk_aversion, true_efficiency_index,
                 individual_choices_location, collective_choices_location_model)
from rpd_core import ccei, distance, placebo_benchmark

warnings.filterwarnings("ignore")


def make_donor_pool(rng, n_donors, phi=1.0, noise="ru"):
    """
    Group datasets of n_donors randomly matched pairs from the calibrated
    population under the deliberation model with transparency phi.
    noise = "ru" (random utility, baseline) or "loc" (location noise).
    """
    rho, r = draw_population(rng, 2 * n_donors, noise=noise)
    donors = []
    for d in range(n_donors):
        A, P = draw_budgets(rng, K)
        if noise == "ru":
            xg, _, _ = collective_choices_model(rng, rho[2 * d], rho[2 * d + 1],
                                                r[2 * d], r[2 * d + 1], phi, A, M)
        else:
            sg = SIGMA_G_LOC if noise == "loc2" else 0.0
            xg, _, _ = collective_choices_location_model(rng, rho[2 * d], rho[2 * d + 1],
                                                         r[2 * d], r[2 * d + 1], phi, A, M, sigma_g=sg)
        donors.append((xg, P))
    return donors


def simulate_pair(rng, rho_i, rho_j, r_i, r_j, donors, mode, alpha=None,
                  r_g=None, phi=None, n_donors_use=None, compute_tei=True):
    """
    Simulate one pair: 18 individual rounds for each member and 18 collective
    rounds, then compute all indices.

    mode = "free":  collective choices maximize alpha u_i + (1-alpha) u_j with
                    precision r_g (Chiappori weight supplied directly)
    mode = "model": collective choices come from the deliberation model with
                    transparency phi (alpha and r_g implied)
    mode = "model_loc": the same under the location-noise model (robustness);
                    individual choices also use location noise
    mode = "model_loc2": location noise plus collective implementation noise
                    with standard deviation SIGMA_G_LOC (calibrated to the group CCEI)
    """
    Ai, Pi = draw_budgets(rng, K)
    Aj, Pj = draw_budgets(rng, K)
    Ag, Pg = draw_budgets(rng, K)
    if mode in ("model_loc", "model_loc2"):
        Xi, _ = individual_choices_location(rng, rho_i, r_i, Ai, M)
        Xj, _ = individual_choices_location(rng, rho_j, r_j, Aj, M)
        sg = SIGMA_G_LOC if mode == "model_loc2" else 0.0
        Xg, a_used, rg_used = collective_choices_location_model(rng, rho_i, rho_j, r_i, r_j, phi, Ag, M, sigma_g=sg)
    else:
        Xi, _ = individual_choices(rng, rho_i, r_i, Ai, M)
        Xj, _ = individual_choices(rng, rho_j, r_j, Aj, M)
        if mode == "free":
            Xg = collective_choices_free(rng, rho_i, rho_j, alpha, r_g, Ag, M)
            a_used, rg_used = alpha, r_g
        else:
            Xg, a_used, rg_used = collective_choices_model(rng, rho_i, rho_j, r_i, r_j, phi, Ag, M)
    out = {"rho_i": rho_i, "rho_j": rho_j, "r_i": r_i, "r_j": r_j,
           "alpha": a_used, "r_g": rg_used}
    out["ccei_i"], out["ccei_j"], out["ccei_g"] = ccei(Xi, Pi), ccei(Xj, Pj), ccei(Xg, Pg)
    out["ra_i"], out["ra_j"], out["ra_g"] = risk_aversion(Xi, Pi), risk_aversion(Xj, Pj), risk_aversion(Xg, Pg)
    Ii, Ij, ci, cj, cN = distance(Xi, Pi, Xj, Pj, Xg, Pg)
    out.update({"I_i": Ii, "I_j": Ij, "c_i": ci, "c_j": cj, "c_N": cN})
    if n_donors_use is not None and n_donors_use < len(donors):
        idx = rng.choice(len(donors), size=n_donors_use, replace=False)
        dl = [donors[k] for k in idx]
    else:
        dl = donors
    out["M_i"], out["M_j"] = placebo_benchmark(Xi, Pi, Xj, Pj, dl)
    if compute_tei:
        out["tei"], _ = true_efficiency_index(Xg, Pg, Ag, rho_i, rho_j)
    return out


_DONORS = None


def _init(donors):
    global _DONORS
    _DONORS = donors


def _worker(job):
    seed, kwargs = job
    rng = np.random.default_rng(seed)
    extra = kwargs.pop("extra", {})
    res = simulate_pair(rng, donors=_DONORS, **kwargs)
    res.update(extra)
    return res


def run_parallel(jobs, donors, n_workers=2, chunksize=20):
    """
    jobs: list of (seed, kwargs) with kwargs for simulate_pair except
    `donors`, plus an optional 'extra' dict copied into the result.
    The donor pool is passed once to each worker.
    """
    with Pool(n_workers, initializer=_init, initargs=(donors,)) as pool:
        return pool.map(_worker, jobs, chunksize=chunksize)
