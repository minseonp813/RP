"""
study_B_estimated_population.py
===============================

Repeats Study B with the population replaced by the structural estimates:
(rho, r) pairs are resampled from the 2,608 member-wave estimates in
estimation/member_estimates.csv, the utility is the shifted CRRA used in
estimation (W = 0.03), and collective choices follow the deliberation model
for several phi.  Reports the Section 5.1 moments for each phi.

Output: output/studyB_estimated_population.csv
"""

import os, sys, time
import numpy as np, pandas as pd
import statsmodels.formula.api as smf
import dgp, common, estimate_model as em
from config import K, M, OUT
from common import run_parallel

# use the estimation utility inside the DGP
dgp.utility = em.utility
common.utility = em.utility

# optional tremble (as in the estimation likelihood): with probability TREMBLE a
# choice is replaced by a uniformly drawn grid point, in individual and collective rounds
TREMBLE = float(sys.argv[1]) if len(sys.argv) > 1 else 0.0
_ind, _col = dgp.individual_choices, dgp.collective_choices_model

def _tremble(rng, X, idx):
    if TREMBLE > 0:
        hit = rng.random(len(idx)) < TREMBLE
        idx = idx.copy(); idx[hit] = rng.integers(0, X.shape[1], size=hit.sum())
    return X[np.arange(X.shape[0]), idx], idx

def individual_choices_t(rng, rho, r, A, M):
    S, X = dgp.grid_points(A, M)
    U = dgp.utility(X, rho)
    idx = np.argmax(U + rng.standard_normal(U.shape) / np.sqrt(r), axis=1)
    return _tremble(rng, X, idx)

def collective_choices_model_t(rng, rho_i, rho_j, r_i, r_j, phi, A, M):
    S, X = dgp.grid_points(A, M)
    Ui, Uj = dgp.utility(X, rho_i), dgp.utility(X, rho_j)
    wi, wj = r_i ** phi, r_j ** phi
    V = wi * (Ui + rng.standard_normal(Ui.shape) / np.sqrt(r_i)) + wj * (Uj + rng.standard_normal(Uj.shape) / np.sqrt(r_j))
    idx = np.argmax(V, axis=1)
    xg, _ = _tremble(rng, X, idx)
    return xg, wi / (wi + wj), (wi + wj) ** 2 / (wi ** 2 / r_i + wj ** 2 / r_j)

dgp.individual_choices = individual_choices_t; dgp.collective_choices_model = collective_choices_model_t
common.individual_choices = individual_choices_t; common.collective_choices_model = collective_choices_model_t

PHIS = [0.0, 0.1, 0.2, 0.3, 0.5, 1.0] if TREMBLE == 0 else [0.0, 0.1, 0.15, 0.2, 0.3, 0.5]
N_PAIRS = 4000

if __name__ == "__main__":
    t0 = time.time()
    mem = pd.read_csv(os.path.join(em.OUTDIR, "member_estimates.csv"))
    pool_rho, pool_r = mem.rho_hat.values, mem.r_hat.values
    rows = []
    for phi in PHIS:
        rng = np.random.default_rng(9100)
        # donor pool from the estimated population
        pick = rng.choice(len(mem), size=600)
        donors = []
        for d in range(300):
            A, P = dgp.draw_budgets(rng, K)
            xg, _, _ = dgp.collective_choices_model(rng, pool_rho[pick[2 * d]], pool_rho[pick[2 * d + 1]],
                                                    pool_r[pick[2 * d]], pool_r[pick[2 * d + 1]], phi, A, M)
            donors.append((xg, P))
        pick = rng.choice(len(mem), size=2 * N_PAIRS)
        jobs = [(7_000_000 + b, dict(rho_i=pool_rho[pick[2 * b]], rho_j=pool_rho[pick[2 * b + 1]],
                                     r_i=pool_r[pick[2 * b]], r_j=pool_r[pick[2 * b + 1]], mode="model",
                                     phi=float(phi), n_donors_use=30, compute_tei=False,
                                     extra={"phi": float(phi), "pair": b})) for b in range(N_PAIRS)]
        df = pd.DataFrame(run_parallel(jobs, donors, n_workers=2, chunksize=50))
        a = df[["pair", "ccei_i", "ccei_j", "I_i", "M_i", "alpha"]].copy(); a.columns = ["pair", "c_own", "c_p", "I", "M", "a_own"]
        b = df[["pair", "ccei_j", "ccei_i", "I_j", "M_j", "alpha"]].copy(); b["alpha"] = 1 - b["alpha"]; b.columns = a.columns
        L = pd.concat([a, b]).dropna(subset=["I"])
        L["higher"] = (L.c_own >= L.c_p).astype(int); L["diff"] = L.c_own - L.c_p; L["Istar"] = L.I - L.M
        m1 = smf.ols("I ~ higher + M", data=L).fit(cov_type="cluster", cov_kwds={"groups": L["pair"]})
        m2 = smf.ols("I ~ diff + M", data=L).fit(cov_type="cluster", cov_kwds={"groups": L["pair"]})
        rows.append({"phi": phi, "gap": L.loc[L.higher == 0, "Istar"].mean() - L.loc[L.higher == 1, "Istar"].mean(),
                     "beta_higher": m1.params["higher"], "se_higher": m1.bse["higher"], "beta_diff": m2.params["diff"],
                     "se_diff": m2.bse["diff"], "rho_M": m1.params["M"], "sd_I": L.I.std(), "sd_diff": L["diff"].std(),
                     "ccei_i_mean": df.ccei_i.mean(), "ccei_i_p10": df.ccei_i.quantile(.1), "ccei_i_p50": df.ccei_i.median(),
                     "ccei_g_mean": df.ccei_g.mean(), "undefined": df.I_i.isna().mean(),
                     "alpha_higher_ccei": L.loc[L.higher == 1, "a_own"].mean()})
        print(pd.DataFrame(rows).round(3).iloc[-1].to_dict(), "%.1f min" % ((time.time() - t0) / 60), flush=True)
    pd.DataFrame(rows).to_csv(os.path.join(OUT, "studyB_estimated_population%s.csv" % ("" if TREMBLE == 0 else "_tremble")), index=False)
