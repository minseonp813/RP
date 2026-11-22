"""
export_datasets.py
==================

Regenerates the simulated choice data of Study B for one transparency level
and writes them in long format, so that the CEIV solver used for the
experimental data (or any other index) can be applied to simulated pairs.

Because Study B uses fixed seeds and a fixed draw order (budgets of member i,
member j, and the pair; then the two members' individual choices; then the
collective choices), the exported datasets are exactly those behind the
rows of output/studyB_pairs.csv with the same phi and pair index.

Usage:  python export_datasets.py PHI [N_PAIRS]      e.g. python export_datasets.py 0.5 2000
Output: output/studyB_choices_phi{PHI}.csv with columns
        phi, pair, dataset (i, j, g), round, x_r, x_b, p_r, p_b, rho_i, rho_j, r_i, r_j, alpha, r_g
"""

import os, sys
import numpy as np, pandas as pd
from config import *
from dgp import draw_budgets, individual_choices, collective_choices_model

phi = float(sys.argv[1]) if len(sys.argv) > 1 else 0.5
n_export = int(sys.argv[2]) if len(sys.argv) > 2 else 2000

rng = np.random.default_rng(8000)
# reproduce the draws of study_B_matching.py: donor pool first, then population
from common import make_donor_pool
_ = make_donor_pool(rng, 300, phi=phi)
rho, r = draw_population(rng, 2 * 10000)
base = 5_000_000

rows = []
for b in range(n_export):
    prng = np.random.default_rng(base + b)
    rho_i, rho_j, r_i, r_j = rho[2 * b], rho[2 * b + 1], r[2 * b], r[2 * b + 1]
    Ai, Pi = draw_budgets(prng, K)
    Aj, Pj = draw_budgets(prng, K)
    Ag, Pg = draw_budgets(prng, K)
    Xi, _ = individual_choices(prng, rho_i, r_i, Ai, M)
    Xj, _ = individual_choices(prng, rho_j, r_j, Aj, M)
    Xg, alpha, r_g = collective_choices_model(prng, rho_i, rho_j, r_i, r_j, phi, Ag, M)
    for name, X, P in [("i", Xi, Pi), ("j", Xj, Pj), ("g", Xg, Pg)]:
        for t in range(K):
            rows.append((phi, b, name, t + 1, X[t, 0], X[t, 1], P[t, 0], P[t, 1],
                         rho_i, rho_j, r_i, r_j, alpha, r_g))
df = pd.DataFrame(rows, columns=["phi", "pair", "dataset", "round", "x_r", "x_b", "p_r", "p_b",
                                 "rho_i", "rho_j", "r_i", "r_j", "alpha", "r_g"])
os.makedirs(OUT, exist_ok=True)
fn = os.path.join(OUT, "studyB_choices_phi%.1f.csv" % phi)
df.to_csv(fn, index=False)
print("wrote %s (%d rows, %d pairs)" % (fn, len(df), n_export))
