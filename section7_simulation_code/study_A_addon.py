"""
study_A_addon.py
================
Adds Panel N (precision level of both members) to Study A:
(rho_i, rho_j) = (0.3, 1.0), r_i = r_j in {5, 30, 300}, r_g = r_i + r_j.
Appends rows to output/studyA_pairs.csv.
"""
import os, time
import numpy as np, pandas as pd
from config import *
from common import make_donor_pool, run_parallel
from study_A_mapping import B, ALPHAS

CELLS = [("N", "r5", (0.3, 1.0), (5.0, 5.0), 10.0),
         ("N", "r30", (0.3, 1.0), (30.0, 30.0), 60.0),
         ("N", "r300", (0.3, 1.0), (300.0, 300.0), 600.0)]

if __name__ == "__main__":
    t0 = time.time()
    rng = np.random.default_rng(7101)          # same donor pool as Study A
    donors = make_donor_pool(rng, 300, phi=1.0)
    jobs, seed = [], 2_000_000
    for (panel, name, rho, r, rg) in CELLS:
        for a in ALPHAS:
            for b in range(B):
                seed += 1
                jobs.append((seed, dict(rho_i=rho[0], rho_j=rho[1], r_i=r[0], r_j=r[1],
                                        mode="free", alpha=float(a), r_g=rg, n_donors_use=30,
                                        extra={"panel": panel, "cell": name, "rep": b})))
    res = run_parallel(jobs, donors, n_workers=2, chunksize=50)
    df = pd.DataFrame(res); df["Istar_i"] = df["I_i"] - df["M_i"]
    old = pd.read_csv(os.path.join(OUT, "studyA_pairs.csv"))
    old = old[old.panel != "N"]
    pd.concat([old, df], ignore_index=True).to_csv(os.path.join(OUT, "studyA_pairs.csv"), index=False)
    print("addon done in %.1f min" % ((time.time() - t0) / 60))
