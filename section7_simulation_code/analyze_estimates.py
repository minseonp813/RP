"""
analyze_estimates.py
====================

Summaries, tests, and figures for the structural estimates produced by
estimate_model.py.

Outputs (estimation/):
    summary_members.csv       distribution of rho_hat and r_hat; comparison with the calibration
    tests_pairs.csv           log-odds test of Proposition 4(ii), precision-adding test of 4(iii),
                              and the link between model-implied weights and the RP distance
    fig_estimates.pdf         four-panel figure
"""

import os
import numpy as np, pandas as pd
import statsmodels.formula.api as smf
import matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt

OUTDIR = "estimation"
mem = pd.read_csv(os.path.join(OUTDIR, "member_estimates.csv"))
pairs = pd.read_csv(os.path.join(OUTDIR, "pair_estimates.csv"))
phis = pd.read_csv(os.path.join(OUTDIR, "phi_estimates.csv"))
pd.set_option("display.width", 220)

# ----------------------------------------------------------------- members
mem["log_r"] = np.log(mem.r_hat)
q = [.1, .25, .5, .75, .9]
rows = []
for name, s in [("r_hat", mem.r_hat), ("log r_hat", mem.log_r), ("rho_hat", mem.rho_hat)]:
    rows.append({"variable": name, **{"p%d" % int(100 * k): s.quantile(k) for k in q}, "mean": s.mean(), "sd": s.std()})
# calibrated baseline population for comparison: log r ~ N(log 12, 3^2); log rho ~ N(log 0.6, 1.5^2)
from scipy.stats import norm
rows.append({"variable": "calibration: log r", **{"p%d" % int(100 * k): norm.ppf(k, np.log(12), 3) for k in q},
             "mean": np.log(12), "sd": 3.0})
rows.append({"variable": "calibration: rho", **{"p%d" % int(100 * k): np.exp(norm.ppf(k, np.log(0.6), 1.5)) for k in q},
             "mean": np.nan, "sd": np.nan})
summ = pd.DataFrame(rows)
summ["share_r_capped"] = mem.r_capped.mean(); summ["share_rho_at_lb"] = (mem.rho_hat <= 0.0051).mean()
summ["share_rho_at_ub"] = (mem.rho_hat >= 9.99).mean()
summ["corr_logr_ccei"] = np.corrcoef(mem.log_r, mem.ccei_i)[0, 1]
summ["spearman_r_ccei"] = mem[["r_hat", "ccei_i"]].corr("spearman").iloc[0, 1]
summ.to_csv(os.path.join(OUTDIR, "summary_members.csv"), index=False)
print(summ.round(3).to_string(index=False))

# E[CCEI | r_hat bins] and share of precision ranking agreement
mem["r_bin"] = pd.qcut(mem.log_r, 10, labels=False, duplicates="drop")
byb = mem.groupby("r_bin").agg(log_r=("log_r", "mean"), ccei=("ccei_i", "mean"), n=("ccei_i", "size"))
print(byb.round(3).to_string())

# within-member stability across waves
wide = mem.pivot_table(index="id", columns="t", values=["log_r", "rho_hat", "ccei_i"])
if wide.shape[0] > 0:
    both = wide.dropna()
    print("across-wave correlations (n=%d): log r %.3f, log rho %.3f, CCEI %.3f" % (
        len(both), np.corrcoef(both[("log_r", 0.0)], both[("log_r", 1.0)])[0, 1],
        np.corrcoef(np.log(both[("rho_hat", 0.0)]), np.log(both[("rho_hat", 1.0)]))[0, 1],
        np.corrcoef(both[("ccei_i", 0.0)], both[("ccei_i", 1.0)])[0, 1]))

# ----------------------------------------------------------------- pairs
p = pairs.copy()
p["log_ratio_r"] = np.log(p.r_i / p.r_j)
p["log_ratio_rho"] = np.log(p.rho_i / p.rho_j)
a = np.clip(p.alpha_free, 1e-4, 1 - 1e-4)
p["logit_alpha"] = np.log(a / (1 - a))
p["log_rg_free"] = np.log(p.rg_free); p["log_sum_r"] = np.log(p.r_i + p.r_j)
p["log_rg_model"] = np.log(p.rg_model)
p["ccei_diff"] = p.ccei_i - p.ccei_j
interior = (p.alpha_free > 0.01) & (p.alpha_free < 0.99)
p["gid"] = p.group_id.astype(str)

tests = []
def reg(formula, data, label):
    m = smf.ols(formula, data=data).fit(cov_type="cluster", cov_kwds={"groups": data["gid"]})
    for k in m.params.index:
        if k == "Intercept":
            continue
        tests.append({"test": label, "regressor": k, "coef": m.params[k], "se": m.bse[k], "n": int(m.nobs), "r2": m.rsquared})
    return m

reg("logit_alpha ~ log_ratio_r", p, "P4(ii) log-odds, all pairs")
reg("logit_alpha ~ log_ratio_r", p[interior], "P4(ii) log-odds, interior alpha")
reg("logit_alpha ~ log_ratio_r + log_ratio_rho", p[interior], "P4(ii) with taste ratio")
reg("logit_alpha ~ ccei_diff", p[interior], "log-odds on CCEI difference")
reg("log_rg_free ~ log_sum_r", p, "P4(iii) collective precision")
reg("log_rg_free ~ log_rg_model", p, "collective precision vs model r_g")
# distance and implied weight (member level: two rows per pair)
long = pd.concat([
    pd.DataFrame({"gid": p.gid, "I": p.I_i, "M": p.M_i, "alpha_own": p.alpha_model, "alpha_free_own": p.alpha_free,
                  "higher_r": (p.r_i >= p.r_j).astype(int), "higher_ccei": (p.ccei_i >= p.ccei_j).astype(int)}),
    pd.DataFrame({"gid": p.gid, "I": 1 - p.I_i, "M": 1 - p.M_i, "alpha_own": 1 - p.alpha_model, "alpha_free_own": 1 - p.alpha_free,
                  "higher_r": (p.r_j >= p.r_i).astype(int), "higher_ccei": (p.ccei_j >= p.ccei_i).astype(int)})
]).dropna(subset=["I"])
reg("I ~ alpha_own + M", long, "distance on model-implied weight")
reg("I ~ alpha_free_own + M", long, "distance on free weight")
reg("I ~ higher_r + M", long, "distance on higher-precision indicator")
reg("I ~ higher_ccei + M", long, "distance on higher-CCEI indicator")
tests = pd.DataFrame(tests)
tests["p_rank_agree"] = ((p.r_i >= p.r_j) == (p.ccei_i >= p.ccei_j)).mean()
tests["mean_alpha_model_higher_ccei"] = long.loc[long.higher_ccei == 1, "alpha_own"].mean()
tests["mean_alpha_model_higher_r"] = long.loc[long.higher_r == 1, "alpha_own"].mean()
tests["mean_alpha_free_higher_ccei"] = long.loc[long.higher_ccei == 1, "alpha_free_own"].mean()
tests["mean_alpha_free_higher_r"] = long.loc[long.higher_r == 1, "alpha_free_own"].mean()
tests["corr_alpha_free_model"] = np.corrcoef(p.alpha_free, p.alpha_model)[0, 1]
tests.to_csv(os.path.join(OUTDIR, "tests_pairs.csv"), index=False)
print(tests.round(3).to_string(index=False))
print(phis.round(3).to_string(index=False))

# ----------------------------------------------------------------- figure
fig, ax = plt.subplots(2, 2, figsize=(9.5, 7.5))
# (a) log r_hat distribution vs calibration
xs = np.linspace(-7, 10, 300)
ax[0, 0].hist(mem.log_r, bins=40, density=True, color="gray", alpha=0.6, label=r"estimated $\log \hat r$")
ax[0, 0].plot(xs, norm.pdf(xs, np.log(12), 3), color="black", lw=1.3, label=r"calibration $N(\log 12, 3^2)$")
ax[0, 0].set_xlabel(r"$\log r$"); ax[0, 0].set_title("(a) Precision: estimates and calibration", fontsize=9)
ax[0, 0].legend(fontsize=7, frameon=False)
# (b) CCEI vs log r_hat (binned)
ax[0, 1].plot(byb.log_r, byb.ccei, "o-", color="black", ms=4, lw=1.2)
ax[0, 1].set_xlabel(r"$\log \hat r$ (decile means)"); ax[0, 1].set_ylabel("mean individual CCEI")
ax[0, 1].set_title("(b) CCEI against estimated precision", fontsize=9)
# (c) share of pairs whose free weight favors member i, by relative precision
pc = p.copy(); pc["bin"] = pd.qcut(pc.log_ratio_r, 10, labels=False, duplicates="drop")
pc["fav_i"] = (pc.alpha_free > 0.5).astype(float)
gb = pc.groupby("bin").agg(x=("log_ratio_r", "mean"), y=("fav_i", "mean"), n=("fav_i", "size"))
ax[1, 0].plot(gb.x, gb.y, "o-", color="black", ms=4, lw=1.1)
ax[1, 0].axhline(0.5, color="gray", lw=0.6, ls=":"); ax[1, 0].axvline(0, color="gray", lw=0.6, ls=":")
ax[1, 0].set_xlabel(r"$\log(\hat r_i/\hat r_j)$ (decile means)"); ax[1, 0].set_ylabel(r"share of pairs with $\hat\alpha_g > \frac{1}{2}$")
ax[1, 0].set_title("(c) Free collective weight and relative precision", fontsize=9)
# (d) log r_g free vs log(r_i + r_j)
p2 = p.copy(); p2["bin"] = pd.qcut(p2.log_sum_r, 12, labels=False, duplicates="drop")
gb2 = p2.groupby("bin").agg(x=("log_sum_r", "mean"), y=("log_rg_free", "mean"))
ax[1, 1].plot(gb2.x, gb2.y, "o", color="black", ms=4)
lim = [min(gb2.x.min(), gb2.y.min()) - 0.5, max(gb2.x.max(), gb2.y.max()) + 0.5]
ax[1, 1].plot(lim, lim, "-.", color="gray", lw=0.8)
ax[1, 1].set_xlabel(r"$\log(\hat r_i + \hat r_j)$"); ax[1, 1].set_ylabel(r"$\log \hat r_g$ (free)")
ax[1, 1].set_title("(d) Collective precision and members' precisions", fontsize=9)
plt.tight_layout(); plt.savefig(os.path.join(OUTDIR, "fig_estimates.pdf")); plt.close()
print("figure saved")
