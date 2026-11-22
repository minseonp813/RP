"""
estimate_phi_profile.py
=======================

Profile-likelihood estimate of the transparency phi that uses only the
weight restriction of Proposition 4(ii), alpha = r_i^phi/(r_i^phi + r_j^phi),
and lets the collective precision r_g be a free pair-specific parameter.
For each pair-wave and each phi on a grid, r_g is profiled out by
maximizing the collective-choice likelihood over log r_g.  The pooled
profile log-likelihood over pairs is then maximized over phi.  This
separates the weight mechanism from the precision-adding mechanism, which
the joint specification in estimate_model.py ties together.

Outputs (estimation/): phi_profile_grid.csv (pair x phi profile log-likelihoods
and the profiled r_g), phi_profile_estimates.csv.
"""

import os, time
import numpy as np, pandas as pd
from scipy.optimize import minimize_scalar
from multiprocessing import Pool
import estimate_model as em

OUTDIR = em.OUTDIR
PHIS = np.round(np.arange(0.0, 2.01, 0.1), 2)


def profile_pair(args):
    key, Ag, idxg, rho_i, r_i, rho_j, r_j = args
    X = em.grid_payoffs(Ag)
    Ui, Uj = em.utility(X, rho_i), em.utility(X, rho_j)
    ll = np.empty(len(PHIS)); rg = np.empty(len(PHIS))
    for k, phi in enumerate(PHIS):
        a, _ = em.weight_precision(r_i, r_j, phi)
        U = a * Ui + (1 - a) * Uj
        res = minimize_scalar(lambda lr: -em.loglik_given_U(U, idxg, np.exp(lr)),
                              bounds=(np.log(em.R_LB), np.log(em.R_UB)), method="bounded",
                              options={"xatol": 1e-2})
        ll[k], rg[k] = -res.fun, np.exp(res.x)
    return key, ll, rg


if __name__ == "__main__":
    t0 = time.time()
    raw, keep = em.load_data()
    mem = pd.read_csv(os.path.join(OUTDIR, "member_estimates.csv"))
    mem["id"] = mem["id"].astype(str)
    garr = em.group_arrays(raw)
    jobs = []
    for (gid, t), (Ag, idxg) in garr.items():
        members = mem[(mem.group_id.astype(str) == gid) & (mem.t == t)]
        if len(members) != 2:
            continue
        mi, mj = members.iloc[0], members.iloc[1]
        jobs.append(((gid, t), Ag, idxg, mi.rho_hat, mi.r_hat, mj.rho_hat, mj.r_hat))
    print("pairs:", len(jobs), flush=True)
    with Pool(2) as pool:
        res = pool.map(profile_pair, jobs, chunksize=10)
    keys = [r[0] for r in res]
    LL = np.vstack([r[1] for r in res]); RG = np.vstack([r[2] for r in res])
    df = pd.DataFrame(LL, columns=["ll_phi_%.1f" % p for p in PHIS])
    for k, p in enumerate(PHIS):
        df["rg_phi_%.1f" % p] = RG[:, k]
    df.insert(0, "t", [k[1] for k in keys]); df.insert(0, "group_id", [k[0] for k in keys])
    df.to_csv(os.path.join(OUTDIR, "phi_profile_grid.csv"), index=False)

    tvec = np.array([k[1] for k in keys]); rng = np.random.default_rng(7)
    rows = []
    for label, mask in [("all", np.ones(len(keys), bool)), ("baseline", tvec == 0.0), ("endline", tvec == 1.0)]:
        tot = LL[mask].sum(axis=0); k = int(np.argmax(tot))
        idxs = np.where(mask)[0]
        boots = np.array([PHIS[int(np.argmax(LL[rng.choice(idxs, len(idxs))].sum(axis=0)))] for b in range(500)])
        rows.append({"sample": label, "n_pairs": int(mask.sum()), "phi_hat": PHIS[k], "se_boot": boots.std(),
                     "ci_lo": np.quantile(boots, .025), "ci_hi": np.quantile(boots, .975),
                     "LR_vs_phi0": 2 * (tot[k] - tot[0]), "LR_vs_phi1": 2 * (tot[k] - tot[np.argmin(np.abs(PHIS - 1))]),
                     **{"ll_phi_%.1f" % p: tot[j] for j, p in enumerate(PHIS)}})
    out = pd.DataFrame(rows); out.to_csv(os.path.join(OUTDIR, "phi_profile_estimates.csv"), index=False)
    print(out.iloc[:, :8].round(3).to_string(index=False))
    print("profile log-likelihood (all):", " ".join("%.1f:%.0f" % (p, v) for p, v in zip(PHIS, LL.sum(axis=0))))
    print("done in %.1f min" % ((time.time() - t0) / 60))
