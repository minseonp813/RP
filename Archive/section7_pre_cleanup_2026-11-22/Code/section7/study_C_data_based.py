"""Simulate collective choices for observed member-waves (Section 7.2).

Fresh outputs distinguish MM/MLE estimates, base/fullrg, and limited smoke
runs. Observed payoffs remain unsnapped for revealed-preference calculations;
the 101-point grid is used only for generated collective choices.
"""

import argparse
import hashlib
import json
from multiprocessing import get_context
from pathlib import Path
import time

import numpy as np
import pandas as pd

import estimate_model as em
from config import DATA, EST, OUT
from dgp import draw_budgets
from rpd_core import ccei, distance, placebo_benchmark

K, M = 18, em.M
PHIS = "0,0.05,0.1,0.15,0.2,0.25,0.3,0.4,0.5,0.75,1"
_MEM = _DON = _OPTIONS = None


def output_suffix(estimator, mode="base", smoke=False):
    return ("_fullrg" if mode == "fullrg" else "") + "_" + estimator + ("_smoke" if smoke else "")


def collective_choices(rng, rho_i, rho_j, r_i, r_j, phi, tremble=0.02, mode="base"):
    A, P = draw_budgets(rng, K)
    X = em.grid_payoffs(A)
    Ui, Uj = em.utility(X, rho_i), em.utility(X, rho_j)
    wi, wj = r_i ** phi, r_j ** phi
    alpha = wi / (wi + wj)
    r_base = (wi + wj) ** 2 / (wi ** 2 / r_i + wj ** 2 / r_j)
    noise = alpha * rng.standard_normal(Ui.shape) / np.sqrt(r_i)
    noise += (1 - alpha) * rng.standard_normal(Uj.shape) / np.sqrt(r_j)
    r_g = r_i + r_j if mode == "fullrg" else r_base
    if mode == "fullrg":
        noise *= np.sqrt(r_base / r_g)
    idx = np.argmax(alpha * Ui + (1 - alpha) * Uj + noise, axis=1)
    hit = rng.random(K) < tremble
    tremble_idx = rng.integers(0, M, size=K)
    idx[hit] = tremble_idx[hit]
    return X[np.arange(K), idx], P, alpha, r_g


def load_members(estimator):
    raw, _ = em.load_data()
    name = "member_estimates_mm.csv" if estimator == "mm" else "member_estimates.csv"
    estimates_path = Path(EST) / name
    estimates = pd.read_csv(estimates_path, dtype={"id": str, "partner_id": str})
    estimates["id"] = estimates.id.str.removesuffix(".0")
    estimates = estimates.set_index(["id", "t"], verify_integrity=True)
    ind = raw[raw.game_type == 1].sort_values(["id", "t", "round_number"])
    mem = {}
    for (i, t), g in ind.groupby(["id", "t"], sort=True):
        if len(g) != K:
            raise ValueError(f"Member {(i, t)} has {len(g)} individual rounds, expected {K}.")
        key = (str(i).removesuffix(".0"), float(t))
        e = estimates.loc[key]
        r, rho = float(e.r_hat), float(e.rho_hat)
        if not (np.isfinite(r) and r > 0 and np.isfinite(rho) and rho > 0):
            raise ValueError(f"Invalid estimated parameters for {key}.")
        X = g[["coord_x", "coord_y"]].to_numpy(float) / 1000
        P = 1 / g[["ax", "ay"]].to_numpy(float)
        expenditure = np.sum(P * X, axis=1)
        if np.any(expenditure <= 0):
            raise ValueError(f"Nonpositive observed expenditure for {key}.")
        # The main R code compares p_t x_s / p_t x_t. Integer-KRW
        # rounding makes observed p_t x_t differ slightly from one.
        mem[key] = {"X": X, "P": P / expenditure[:, None],
                    "raw_budget_residual": float(np.max(np.abs(expenditure - 1))),
                    "rho": rho, "r": r, "ccei": float(e.ccei_i),
                    "partner": str(e.partner_id).removesuffix(".0")}
    if set(mem) != set(estimates.index):
        raise ValueError("Member estimates and observed individual datasets have different keys.")
    return mem, estimates_path


def make_schedule(mem, wave, rematchings, seed, max_pairs=None):
    """Draw matchings, choice seeds, and donor IDs once, independently of phi."""
    keys = sorted(k for k in mem if k[1] == wave)
    rng = np.random.default_rng(np.random.SeedSequence([seed, int(wave), 0]))
    donors = []
    for _ in range(300):
        i, j = rng.choice(len(keys), 2, replace=False)
        donors.append((keys[i], keys[j], int(rng.integers(0, 2 ** 63))))
    pairs, done = [], set()
    for k in keys:
        if k in done:
            continue
        partner = (mem[k]["partner"], wave)
        if partner not in mem or partner == k or mem[partner]["partner"] != k[0]:
            raise ValueError(f"Non-reciprocal or missing partner for {k}.")
        pairs.append((k, partner))
        done.update((k, partner))
    jobs = []
    for rep in range(rematchings + 1):
        if rep:
            perm = rng.permutation(len(keys))
            pairs = [(keys[perm[a]], keys[perm[a + 1]]) for a in range(0, len(keys) - 1, 2)]
        for pair, (ki, kj) in enumerate(pairs):
            choice_seed = int(rng.integers(0, 2 ** 63))
            donor_ids = tuple(int(x) for x in rng.choice(300, 30, replace=False))
            if max_pairs is None or pair < max_pairs:
                jobs.append((choice_seed, ki, kj, rep, pair, donor_ids))
    return donors, jobs


def _init(mem, donors, options):
    global _MEM, _DON, _OPTIONS
    _MEM, _DON, _OPTIONS = mem, donors, options


def _worker(job):
    seed, ki, kj, rep, pair, donor_ids, phi = job
    mi, mj = _MEM[ki], _MEM[kj]
    Xg, Pg, alpha, r_g = collective_choices(np.random.default_rng(seed), mi["rho"], mj["rho"],
                                           mi["r"], mj["r"], phi, **_OPTIONS)
    Ii, Ij, ci, cj, cN = distance(mi["X"], mi["P"], mj["X"], mj["P"], Xg, Pg)
    Mi, Mj = placebo_benchmark(mi["X"], mi["P"], mj["X"], mj["P"], [_DON[k] for k in donor_ids])
    return {"id_i": ki[0], "id_j": kj[0], "t": ki[1], "phi": phi, "rep": rep, "pair": pair,
            "rho_i": mi["rho"], "rho_j": mj["rho"], "r_i": mi["r"], "r_j": mj["r"],
            "ccei_i": mi["ccei"], "ccei_j": mj["ccei"], "alpha": alpha, "r_g": r_g,
            "ccei_g": ccei(Xg, Pg), "I_i": Ii, "I_j": Ij, "c_i": ci, "c_j": cj, "c_N": cN,
            "M_i": Mi, "M_j": Mj}


def main(argv=None):
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--estimator", choices=("mm", "mle"), default="mm")
    parser.add_argument("--rematchings", type=int, default=10)
    parser.add_argument("--phis", default=PHIS, help="Comma-separated transparency values in [0, 1].")
    parser.add_argument("--workers", type=int, default=2)
    parser.add_argument("--seed", type=int, default=7103)
    parser.add_argument("--mode", choices=("base", "fullrg"), default="base")
    parser.add_argument("--tremble", type=float, default=0.02)
    parser.add_argument("--max-pairs", type=int, help="Cap pairs per wave and replication; write _smoke outputs.")
    args = parser.parse_args(argv)
    phis = sorted(set(float(p) for p in args.phis.split(",")))
    if not phis or any(not 0 <= p <= 1 for p in phis):
        parser.error("--phis must contain values in [0, 1].")
    if args.rematchings < 0 or args.workers < 1 or args.seed < 0 or not 0 <= args.tremble <= 1:
        parser.error("Invalid rematchings, workers, seed, or tremble.")
    if args.max_pairs is not None and args.max_pairs < 1:
        parser.error("--max-pairs must be positive.")
    started = time.time()
    mem, estimates_path = load_members(args.estimator)
    options = {"tremble": args.tremble, "mode": args.mode}
    schedules = {wave: make_schedule(mem, wave, args.rematchings, args.seed, args.max_pairs)
                 for wave in sorted({key[1] for key in mem})}
    frames = []
    for phi in phis:
        for wave, (donor_specs, schedule) in schedules.items():
            donors = []
            for ki, kj, seed in donor_specs:
                mi, mj = mem[ki], mem[kj]
                Xg, Pg, _, _ = collective_choices(np.random.default_rng(seed), mi["rho"], mj["rho"],
                                                 mi["r"], mj["r"], phi, **options)
                donors.append((Xg, Pg))
            jobs = [(*job, phi) for job in schedule]
            if args.workers == 1:
                _init(mem, donors, options)
                rows = list(map(_worker, jobs))
            else:
                with get_context("spawn").Pool(args.workers, initializer=_init, initargs=(mem, donors, options)) as pool:
                    rows = pool.map(_worker, jobs, chunksize=20)
            frames.append(pd.DataFrame(rows))
        print(f"phi={phi:.2f} done ({(time.time() - started) / 60:.1f} min)", flush=True)
    suffix = output_suffix(args.estimator, args.mode, args.max_pairs is not None)
    destination = Path(OUT) / f"studyC_pairs{suffix}.csv"
    destination.parent.mkdir(parents=True, exist_ok=True)
    frame = pd.concat(frames, ignore_index=True)
    frame.to_csv(destination, index=False)
    metadata = {"status": "fresh simulation; historical MM implementation unavailable",
                "arguments": vars(args), "phis": phis, "n_member_waves": len(mem), "n_pairs": len(frame),
                "estimates": str(estimates_path), "estimates_sha256": hashlib.sha256(estimates_path.read_bytes()).hexdigest(),
                "data": str(DATA), "observed_choices": "raw coord_x/coord_y in thousand KRW, no grid snapping",
                "observed_prices": "normalized by observed own expenditure, matching the main R revealed-preference comparisons",
                "max_raw_budget_residual": max(m["raw_budget_residual"] for m in mem.values()),
                "max_observed_budget_residual": max(float(np.max(np.abs(np.sum(m["P"] * m["X"], axis=1) - 1))) for m in mem.values()),
                "common_random_numbers": "matchings, budgets, member disturbances, trembles, donor assignments fixed across phi",
                "schedule_sha256": hashlib.sha256(repr(schedules).encode()).hexdigest(),
                "elapsed_seconds": time.time() - started}
    destination.with_suffix(".json").write_text(json.dumps(metadata, indent=2) + "\n")
    print(f"Saved {len(frame)} pair observations to {destination}", flush=True)


if __name__ == "__main__":
    main()
