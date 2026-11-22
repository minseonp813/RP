"""
study_B_matching.py
===================

Study B: random matching under the deliberation model.

For each transparency level phi on a grid, N_PAIRS pairs are formed by
drawing both members independently from the calibrated population (random
matching).  Each member makes 18 individual choices; the pair makes 18
collective choices under the deliberation model, so that the Chiappori
weight alpha = r_i^phi/(r_i^phi + r_j^phi) and the collective precision are
implied by the members' precisions.  For every pair we record individual
and group CCEIs, the distances I_ig, the placebo benchmarks M_ig (30 donors
from a pool of 300 unrelated pairs simulated under the same phi), the
risk-aversion measures, and the true-preference efficiency index.

Common random numbers are used across phi: the population draw, the donor
pool seed, and the per-pair seeds are the same for every phi, so that
individual datasets are identical across phi and only the collective
choices change.

Output: output/studyB_pairs.csv (one row per simulated pair).
"""

import os, time
import numpy as np, pandas as pd
from config import *
from common import make_donor_pool, run_parallel

PHIS = np.round(np.linspace(0, 1, 11), 2)
N_PAIRS = 10000

if __name__ == "__main__":
    import sys
    noise = sys.argv[1] if len(sys.argv) > 1 else "ru"   # "ru" baseline; "loc", "loc2" robustness
    mode = {"ru": "model", "loc": "model_loc", "loc2": "model_loc2"}[noise]
    suffix = {"ru": "", "loc": "_loc", "loc2": "_loc2"}[noise]
    n_pairs = N_PAIRS if noise == "ru" else N_PAIRS // 2
    os.makedirs(OUT, exist_ok=True)
    t0 = time.time()
    frames = []
    for phi in PHIS:
        # Common random numbers across phi: the population, the donor pool
        # seeds, and the per-pair seeds do not depend on phi, so individual
        # choices are identical across phi and only collective choices differ.
        rng = np.random.default_rng(8000)
        donors = make_donor_pool(rng, 300, phi=float(phi), noise=noise)
        rho, r = draw_population(rng, 2 * n_pairs, noise=noise)
        jobs = []
        base = 5_000_000
        for b in range(n_pairs):
            jobs.append((base + b, dict(rho_i=rho[2 * b], rho_j=rho[2 * b + 1],
                                        r_i=r[2 * b], r_j=r[2 * b + 1],
                                        mode=mode, phi=float(phi), n_donors_use=30,
                                        extra={"phi": float(phi), "pair": b})))
        res = run_parallel(jobs, donors, n_workers=2, chunksize=50)
        df = pd.DataFrame(res)
        frames.append(df)
        print("phi=%.2f done (%.1f min elapsed)" % (phi, (time.time() - t0) / 60), flush=True)
    df = pd.concat(frames, ignore_index=True)
    df.to_csv(os.path.join(OUT, "studyB_pairs%s.csv" % suffix), index=False)
    print("Study B saved: %d pairs" % len(df))
