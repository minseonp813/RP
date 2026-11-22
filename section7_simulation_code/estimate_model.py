"""
estimate_model.py
=================

Structural estimation of the Section 7.1 model on the experimental data.

Stage 1 (member-wave level).  For each of the 2,608 member-waves in the
analysis sample, the 18 individual choices are mapped to the nearest point of
the 101-point grid on each budget line, and the random-utility model

    v(x) = u(x; rho) + r^{-1/2} eps(x),   eps i.i.d. standard normal,

is estimated by maximum likelihood over (rho, r).  The choice probability of
grid point k is the one-dimensional integral

    P(k) = int phi(e) prod_{l != k} Phi(e + sqrt(r) [u_k - u_l]) de,

computed by Gauss-Hermite quadrature.  Utility is CRRA over payoffs shifted
by W (thousand KRW), normalized so that u(0.3,0.3) = 0 and u(3,3) = 1, the
same normalization as in the simulations, so that r is on the same scale as
the calibrated precision distribution.  Each choice is a tremble, uniform on
the grid, with probability TREMBLE; this bounds every choice probability away
from zero (exact corners are 27% of individual choices and have very low
utility under high risk aversion) and makes the pooled likelihood robust.

Stage 2 (pair-wave level).  Given the member estimates, the 18 collective
choices of a pair maximize alpha u_i + (1-alpha) u_j + r_g^{-1/2} eps_g with
alpha and r_g implied by (r_i, r_j, phi) (Proposition 4).  The transparency
phi is estimated by maximizing the pooled log-likelihood over all pair-waves
(overall, and separately by wave).  Standard errors come from a pair-cluster
bootstrap that holds the stage-1 estimates fixed.

Stage 3 (model check).  For each pair-wave, (alpha_g, r_g) are also estimated
freely.  Proposition 4(ii) predicts log[alpha/(1-alpha)] = phi log(r_i/r_j),
and 4(iii) predicts r_g = r_i + r_j at phi = 1.

Outputs (estimation/):
    member_estimates.csv, pair_estimates.csv, phi_estimates.csv,
    phi_loglik_grid.csv, and summary printed to stdout.
"""

import os, sys, time, warnings
import numpy as np, pandas as pd
from scipy.special import log_ndtr, logsumexp
from scipy.optimize import minimize, minimize_scalar
from multiprocessing import Pool

warnings.filterwarnings("ignore")

UP = "/mnt/user-data/uploads"
OUTDIR = "estimation"
M = 101                      # grid points on the budget line
W = 0.03                     # payoff shift (thousand KRW) that gives corners finite utility
LO, HI = 0.3, 3.0
NODES, WEIGHTS = np.polynomial.hermite.hermgauss(48)
E_NODES = np.sqrt(2.0) * NODES                 # standard normal nodes
LOGW = np.log(WEIGHTS / np.sqrt(np.pi))        # log weights
S = np.linspace(0.0, 1.0, M)

RHO_LB, RHO_UB = 0.005, 10.0
R_LB, R_UB = 1e-3, 1e4
TREMBLE = 0.02               # probability that a choice is uniform on the grid (robustness to outliers)
LOG_TREMBLE = np.log(TREMBLE / M)
LOG_1M_TREMBLE = np.log(1.0 - TREMBLE)


# ---------------------------------------------------------------------------
# Utility
# ---------------------------------------------------------------------------

def crra_raw(x, rho):
    z = x + W
    if abs(rho - 1.0) < 1e-10:
        return 0.5 * (np.log(z[..., 0]) + np.log(z[..., 1]))
    return 0.5 * (z[..., 0] ** (1 - rho) + z[..., 1] ** (1 - rho)) / (1 - rho)


def utility(X, rho):
    u0 = crra_raw(np.array([LO, LO]), rho)
    u1 = crra_raw(np.array([HI, HI]), rho)
    return (crra_raw(X, rho) - u0) / (u1 - u0)


def grid_payoffs(A):
    """A: (K,2) intercepts -> X: (K,M,2) payoffs on the grid."""
    X = np.empty((A.shape[0], M, 2))
    X[:, :, 0] = A[:, [0]] * S[None, :]
    X[:, :, 1] = A[:, [1]] * (1 - S[None, :])
    return X


# ---------------------------------------------------------------------------
# Likelihood of a dataset under utility matrix U (K x M) and precision r
# ---------------------------------------------------------------------------

def loglik_given_U(U, idx, r):
    """
    U: (K,M) utilities, idx: (K,) chosen grid index, r: precision.
    Returns sum_t log P(idx_t) under i.i.d. standard normal disturbances.
    """
    K = U.shape[0]
    uc = U[np.arange(K), idx]                       # (K,)
    D = uc[:, None] - U                             # (K,M) utility gaps, zero at chosen
    Z = E_NODES[None, :, None] + np.sqrt(r) * D[:, None, :]    # (K,N,M)
    L = log_ndtr(Z)                                 # log Phi
    L[np.arange(K), :, idx] = 0.0                   # exclude the chosen alternative
    A = L.sum(axis=2) + LOGW[None, :]               # (K,N)
    lp = logsumexp(A, axis=1)                       # log P_RU(idx_t)
    return float(np.logaddexp(LOG_1M_TREMBLE + lp, LOG_TREMBLE).sum())


# ---------------------------------------------------------------------------
# Stage 1: member-wave MLE of (rho, r)
# ---------------------------------------------------------------------------

def fit_member(args):
    key, A, idx = args
    X = grid_payoffs(A)

    def negll(theta):
        rho, r = np.exp(theta[0]), np.exp(theta[1])
        if not (RHO_LB <= rho <= RHO_UB and R_LB <= r <= R_UB):
            return 1e9
        return -loglik_given_U(utility(X, rho), idx, r)

    best = None
    for rho0 in [0.05, 0.2, 0.5, 1.0, 2.0, 5.0]:
        U0 = utility(X, rho0)
        for r0 in [0.3, 3.0, 30.0, 300.0]:
            v = -loglik_given_U(U0, idx, r0)
            if best is None or v < best[0]:
                best = (v, np.log(rho0), np.log(r0))
    res = minimize(negll, x0=np.array([best[1], best[2]]), method="Nelder-Mead",
                   options={"xatol": 1e-3, "fatol": 1e-4, "maxiter": 400})
    rho, r = np.exp(res.x[0]), np.exp(res.x[1])
    # baseline fit: uniform random choice over the grid
    ll_uniform = -A.shape[0] * np.log(M)            # uniform random choice benchmark
    return {"key": key, "rho_hat": rho, "r_hat": r, "loglik": -res.fun, "ll_uniform": ll_uniform,
            "r_capped": int(r >= R_UB * 0.999), "rho_capped": int(rho >= RHO_UB * 0.999 or rho <= RHO_LB * 1.001),
            "converged": int(res.success)}


# ---------------------------------------------------------------------------
# Stage 2 and 3: collective choices
# ---------------------------------------------------------------------------

def weight_precision(ri, rj, phi):
    wi, wj = ri ** phi, rj ** phi
    alpha = wi / (wi + wj)
    rg = (wi + wj) ** 2 / (wi ** 2 / ri + wj ** 2 / rj)
    return alpha, rg


def pair_loglik_phi_grid(args):
    """Log-likelihood of a pair's collective choices on a grid of phi."""
    key, Ag, idxg, rho_i, r_i, rho_j, r_j, phis = args
    X = grid_payoffs(Ag)
    Ui, Uj = utility(X, rho_i), utility(X, rho_j)
    out = np.empty(len(phis))
    for k, phi in enumerate(phis):
        a, rg = weight_precision(r_i, r_j, phi)
        out[k] = loglik_given_U(a * Ui + (1 - a) * Uj, idxg, rg)
    return key, out


def fit_pair_free(args):
    """Free (alpha_g, r_g) MLE for a pair's collective choices."""
    key, Ag, idxg, rho_i, rho_j = args
    X = grid_payoffs(Ag)
    Ui, Uj = utility(X, rho_i), utility(X, rho_j)

    def negll(theta):
        a = 1 / (1 + np.exp(-theta[0])); rg = np.exp(theta[1])
        if not (R_LB <= rg <= R_UB):
            return 1e9
        return -loglik_given_U(a * Ui + (1 - a) * Uj, idxg, rg)

    best = None
    for a0 in [0.05, 0.25, 0.5, 0.75, 0.95]:
        for r0 in [0.3, 3.0, 30.0, 300.0]:
            v = negll(np.array([np.log(a0 / (1 - a0)), np.log(r0)]))
            if best is None or v < best[0]:
                best = (v, np.log(a0 / (1 - a0)), np.log(r0))
    res = minimize(negll, x0=np.array([best[1], best[2]]), method="Nelder-Mead",
                   options={"xatol": 1e-3, "fatol": 1e-4, "maxiter": 400})
    a = 1 / (1 + np.exp(-res.x[0])); rg = np.exp(res.x[1])
    return {"key": key, "alpha_free": a, "rg_free": rg, "loglik_free": -res.fun}


# ---------------------------------------------------------------------------
# Data preparation
# ---------------------------------------------------------------------------

def load_data():
    raw = pd.concat([pd.read_stata(os.path.join(UP, "61b62fc9-base_raw.dta"), convert_categoricals=False),
                     pd.read_stata(os.path.join(UP, "f788d67c-end_raw.dta"), convert_categoricals=False)],
                    ignore_index=True)
    panel = pd.read_stata(os.path.join(UP, "0a558c67-panel_individual.dta"), convert_categoricals=False)
    raw["id"] = raw["id"].astype(str); raw["group_id"] = raw["group_id"].astype(str)
    panel["id"] = panel["id"].astype(str); panel["group_id"] = panel["group_id"].astype(str)
    panel["t"] = panel["post"].astype(float)
    keep = panel[["id", "t", "group_id", "partner_id", "class", "ccei_i", "ccei_j", "ccei_g", "Ihat_ig",
                  "M_ccei", "I_ccei", "Istar_ccei", "RA_i", "RA_j", "RA_g", "mover"]].copy()
    raw = raw.merge(keep[["id", "t"]].drop_duplicates(), on=["id", "t"], how="inner")
    raw["ax"] = raw.intercept_x / 1000.0; raw["ay"] = raw.intercept_y / 1000.0
    raw["s"] = np.clip(raw.coord_x / 1000.0 / raw.ax, 0, 1)
    raw["idx"] = np.rint(raw["s"] * (M - 1)).astype(int)
    return raw, keep


def member_arrays(raw):
    ind = raw[raw.game_type == 1].sort_values(["id", "t", "round_number"])
    jobs = []
    for (i, t), g in ind.groupby(["id", "t"], sort=False):
        A = g[["ax", "ay"]].values; idx = g["idx"].values
        if len(g) != 18:
            continue
        jobs.append(((i, t), A, idx))
    return jobs


def group_arrays(raw):
    grp = raw[raw.game_type == 2].sort_values(["group_id", "t", "round_number"])
    grp = grp.drop_duplicates(["group_id", "t", "round_number"])
    out = {}
    for (gid, t), g in grp.groupby(["group_id", "t"], sort=False):
        if len(g) != 18:
            continue
        out[(gid, t)] = (g[["ax", "ay"]].values, g["idx"].values)
    return out


# ---------------------------------------------------------------------------
# Main
# ---------------------------------------------------------------------------

if __name__ == "__main__":
    os.makedirs(OUTDIR, exist_ok=True)
    t0 = time.time()
    raw, keep = load_data()
    jobs = member_arrays(raw)
    print("member-waves to estimate:", len(jobs), flush=True)

    with Pool(2) as pool:
        res = pool.map(fit_member, jobs, chunksize=20)
    mem = pd.DataFrame(res)
    mem["id"] = [k[0] for k in mem.key]; mem["t"] = [k[1] for k in mem.key]
    mem = mem.drop(columns="key").merge(keep, on=["id", "t"], how="left")
    mem["pseudo_r2"] = 1 - mem["loglik"] / mem["ll_uniform"]
    mem.to_csv(os.path.join(OUTDIR, "member_estimates.csv"), index=False)
    print("stage 1 done in %.1f min" % ((time.time() - t0) / 60), flush=True)
    print(mem[["rho_hat", "r_hat", "pseudo_r2"]].describe(percentiles=[.1, .25, .5, .75, .9]).round(3).to_string())
    print("capped r:", mem.r_capped.mean().round(3), " capped rho:", mem.rho_capped.mean().round(3))
    print("corr(log r_hat, ccei_i) = %.3f; Spearman = %.3f" % (
        np.corrcoef(np.log(mem.r_hat), mem.ccei_i)[0, 1], mem[["r_hat", "ccei_i"]].corr("spearman").iloc[0, 1]))

    # ---- pair-level inputs
    garr = group_arrays(raw)
    mem_lookup = mem.set_index(["id", "t"])
    pairs = []
    for (gid, t), (Ag, idxg) in garr.items():
        members = mem[(mem.group_id == gid) & (mem.t == t)]
        if len(members) != 2:
            continue
        mi, mj = members.iloc[0], members.iloc[1]
        pairs.append({"group_id": gid, "t": t, "id_i": mi.id, "id_j": mj.id,
                      "rho_i": mi.rho_hat, "r_i": mi.r_hat, "rho_j": mj.rho_hat, "r_j": mj.r_hat,
                      "ccei_i": mi.ccei_i, "ccei_j": mi.ccei_j, "ccei_g": mi.ccei_g,
                      "I_i": mi.I_ccei, "M_i": mi.M_ccei, "Ag": Ag, "idxg": idxg})
    print("pair-waves:", len(pairs), flush=True)

    # ---- stage 2: phi on a grid, pooled
    PHIS = np.round(np.linspace(0.0, 2.0, 81), 3)
    jobs2 = [((p["group_id"], p["t"]), p["Ag"], p["idxg"], p["rho_i"], p["r_i"], p["rho_j"], p["r_j"], PHIS) for p in pairs]
    with Pool(2) as pool:
        res2 = pool.map(pair_loglik_phi_grid, jobs2, chunksize=20)
    LL = np.vstack([r[1] for r in res2])                      # (n_pairs, n_phi)
    keys = [r[0] for r in res2]
    grid = pd.DataFrame(LL, columns=["phi_%.2f" % p for p in PHIS])
    grid.insert(0, "t", [k[1] for k in keys]); grid.insert(0, "group_id", [k[0] for k in keys])
    grid.to_csv(os.path.join(OUTDIR, "phi_loglik_grid.csv"), index=False)

    def phi_hat(mask):
        tot = LL[mask].sum(axis=0)
        k = int(np.argmax(tot))
        # quadratic refinement around the grid maximum
        if 0 < k < len(PHIS) - 1:
            y0, y1, y2 = tot[k - 1], tot[k], tot[k + 1]
            denom = (y0 - 2 * y1 + y2)
            shift = 0.5 * (y0 - y2) / denom if denom < 0 else 0.0
            return PHIS[k] + shift * (PHIS[1] - PHIS[0]), tot
        return PHIS[k], tot

    tvec = np.array([k[1] for k in keys])
    rows = []
    rng = np.random.default_rng(2026)
    for label, mask in [("all", np.ones(len(keys), bool)), ("baseline", tvec == 0.0), ("endline", tvec == 1.0)]:
        ph, tot = phi_hat(mask)
        idxs = np.where(mask)[0]
        boots = []
        for b in range(500):
            samp = rng.choice(idxs, size=len(idxs), replace=True)
            boots.append(PHIS[int(np.argmax(LL[samp].sum(axis=0)))])
        boots = np.array(boots)
        ll0 = tot[0]; ll1 = tot[np.argmin(np.abs(PHIS - 1.0))]; llmax = tot.max()
        rows.append({"sample": label, "n_pairs": int(mask.sum()), "phi_hat": ph, "se_boot": boots.std(),
                     "ci_lo": np.quantile(boots, .025), "ci_hi": np.quantile(boots, .975),
                     "LR_vs_phi0": 2 * (llmax - ll0), "LR_vs_phi1": 2 * (llmax - ll1), "loglik_max": llmax})
    phis_df = pd.DataFrame(rows)
    phis_df.to_csv(os.path.join(OUTDIR, "phi_estimates.csv"), index=False)
    print(phis_df.round(3).to_string(index=False), flush=True)
    print("stage 2 done in %.1f min" % ((time.time() - t0) / 60), flush=True)

    # ---- stage 3: free (alpha, r_g) per pair
    jobs3 = [((p["group_id"], p["t"]), p["Ag"], p["idxg"], p["rho_i"], p["rho_j"]) for p in pairs]
    with Pool(2) as pool:
        res3 = pool.map(fit_pair_free, jobs3, chunksize=20)
    free = pd.DataFrame(res3)
    pdf = pd.DataFrame([{k: v for k, v in p.items() if k not in ("Ag", "idxg")} for p in pairs])
    pdf["key"] = list(zip(pdf.group_id, pdf.t))
    pdf = pdf.merge(free, on="key").drop(columns="key")
    # model-implied alpha and r_g at phi_hat (all)
    ph_all = float(phis_df.loc[phis_df["sample"] == "all", "phi_hat"].iloc[0])
    a_hat, rg_hat = weight_precision(pdf.r_i.values, pdf.r_j.values, ph_all)
    pdf["alpha_model"], pdf["rg_model"] = a_hat, rg_hat
    pdf["loglik_model"] = LL[:, int(np.argmin(np.abs(PHIS - ph_all)))]
    pdf.to_csv(os.path.join(OUTDIR, "pair_estimates.csv"), index=False)
    print("stage 3 done in %.1f min" % ((time.time() - t0) / 60), flush=True)
    print(pdf[["alpha_free", "rg_free", "alpha_model", "rg_model"]].describe(percentiles=[.1, .5, .9]).round(3).to_string())
