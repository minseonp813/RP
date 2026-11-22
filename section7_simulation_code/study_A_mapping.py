"""
study_A_mapping.py
==================

Study A: the mapping from the Chiappori weight alpha to the revealed-
preference distance across situations.

For each situation (a cell) and each alpha on a grid, B pairs are simulated.
Members make 18 individual choices with precisions (r_i, r_j); the pair
makes 18 collective choices maximizing alpha u_i + (1-alpha) u_j with
precision r_g.  For each pair we compute I_ig (Definition 4), the placebo
benchmark M_ig against 30 donors from a pool of unrelated pairs, individual
and group CCEIs, and the true-preference efficiency index.

Cells
-----
Panel P (preference diversity), r_i = r_j = 30, r_g = 60:
    similar (rho_i, rho_j) = (0.5, 0.6); moderate (0.3, 1.0); diverse (0.1, 3.0)
Panel R (rationality diversity), (rho_i, rho_j) = (0.3, 1.0), r_g = r_i + r_j:
    equal (30, 30); i more precise (100, 10); j more precise (10, 100)
Panel G (collective precision), (rho_i, rho_j) = (0.3, 1.0), r_i = r_j = 30:
    r_g in {10, 60, 300}
Panel X (both diverse): (rho_i, rho_j) = (0.1, 3.0), r_g = r_i + r_j:
    (100, 10) and (10, 100)

Output: output/studyA_pairs.csv (one row per simulated pair).
"""

import os, time, itertools
import numpy as np, pandas as pd
from config import *
from common import make_donor_pool, run_parallel

B = 300
ALPHAS = np.round(np.linspace(0, 1, 11), 2)
CELLS = []
for name, rho in [("similar", (0.5, 0.6)), ("moderate", (0.3, 1.0)), ("diverse", (0.1, 3.0))]:
    CELLS.append(("P", name, rho, (30.0, 30.0), 60.0))
for name, r in [("equal", (30.0, 30.0)), ("i_precise", (100.0, 10.0)), ("j_precise", (10.0, 100.0))]:
    CELLS.append(("R", name, (0.3, 1.0), r, r[0] + r[1]))
for name, rg in [("low", 10.0), ("medium", 60.0), ("high", 300.0)]:
    CELLS.append(("G", name, (0.3, 1.0), (30.0, 30.0), rg))
for name, r in [("i_precise", (100.0, 10.0)), ("j_precise", (10.0, 100.0))]:
    CELLS.append(("X", name, (0.1, 3.0), r, r[0] + r[1]))

if __name__ == "__main__":
    os.makedirs(OUT, exist_ok=True)
    t0 = time.time()
    rng = np.random.default_rng(7101)
    donors = make_donor_pool(rng, 300, phi=1.0)
    jobs = []
    seed = 1_000_000
    for (panel, name, rho, r, rg) in CELLS:
        for a in ALPHAS:
            for b in range(B):
                seed += 1
                jobs.append((seed, dict(rho_i=rho[0], rho_j=rho[1], r_i=r[0], r_j=r[1],
                                        mode="free", alpha=float(a), r_g=rg,
                                        n_donors_use=30,
                                        extra={"panel": panel, "cell": name, "rep": b})))
    print("Study A: %d pairs" % len(jobs))
    res = run_parallel(jobs, donors, n_workers=2, chunksize=50)
    df = pd.DataFrame(res)
    df["Istar_i"] = df["I_i"] - df["M_i"]
    df.to_csv(os.path.join(OUT, "studyA_pairs.csv"), index=False)
    print("done in %.1f min" % ((time.time() - t0) / 60))
    g = df.groupby(["panel", "cell", "alpha"]).agg(one_minus_I=("I_i", lambda s: 1 - s.mean()),
                                                   adj=("Istar_i", lambda s: 0.5 - s.mean()),
                                                   undefined=("I_i", lambda s: s.isna().mean()),
                                                   ccei_g=("ccei_g", "mean"), tei=("tei", "mean"))
    print(g.round(3).to_string())
