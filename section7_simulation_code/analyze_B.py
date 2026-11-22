"""
analyze_B.py
============

Summaries and figures for Study B (output/studyB_pairs.csv).

For each transparency level phi, the simulated pairs are analyzed exactly as
the experimental data are in Section 5.1: the member-level panel has two
observations per pair; the higher-CCEI indicator equals one when a member's
CCEI is at least her partner's; and the regressions of Table 3, Columns (1)
and (4), are estimated without controls (there are no covariates in the
simulation), with standard errors clustered at the pair level.

output/studyB_by_phi.csv       one row per phi
output/studyB_identified.csv   interpolated phi matching the empirical estimates
figures/fig_B_main.pdf         distance gap and coefficients against phi
figures/fig_B_weight.pdf       alignment against the implied collective weight
figures/fig_B_quality.pdf      group CCEI and true efficiency by category against phi
"""

import os, sys
import numpy as np, pandas as pd
import statsmodels.formula.api as smf
import matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt
from config import OUT, FIG, EMP

SUF = sys.argv[1] if len(sys.argv) > 1 else ""      # "" baseline, "_loc" robustness
df = pd.read_csv(os.path.join(OUT, "studyB_pairs%s.csv" % SUF))

# ------------------------------------------------------------------ long panel
def to_long(d):
    a = d[["phi", "pair", "ccei_i", "ccei_j", "I_i", "M_i", "alpha", "r_i", "r_j", "ccei_g", "tei"]].copy()
    a.columns = ["phi", "pair", "ccei_own", "ccei_partner", "I", "M", "alpha_own", "r_own", "r_partner", "ccei_g", "tei"]
    b = d[["phi", "pair", "ccei_j", "ccei_i", "I_j", "M_j", "alpha", "r_j", "r_i", "ccei_g", "tei"]].copy()
    b["alpha"] = 1.0 - b["alpha"]
    b.columns = a.columns
    L = pd.concat([a, b], ignore_index=True)
    L["higher"] = (L["ccei_own"] >= L["ccei_partner"]).astype(int)
    L["diff"] = L["ccei_own"] - L["ccei_partner"]
    L["Istar"] = L["I"] - L["M"]
    L["more_precise"] = (L["r_own"] >= L["r_partner"]).astype(int)
    return L

long = to_long(df)
long_def = long.dropna(subset=["I"])

rows = []
for phi, g in long_def.groupby("phi"):
    m1 = smf.ols("I ~ higher + M", data=g).fit(cov_type="cluster", cov_kwds={"groups": g["pair"]})
    m2 = smf.ols("I ~ diff + M", data=g).fit(cov_type="cluster", cov_kwds={"groups": g["pair"]})
    hi, lo = g[g.higher == 1], g[g.higher == 0]
    pairs = df[df.phi == phi]
    # weight on the higher-CCEI member (ties: average of the two members)
    aH = g.loc[g.higher == 1, "alpha_own"].mean()
    aP = g.loc[g.more_precise == 1, "alpha_own"].mean()
    rows.append({
        "phi": phi, "n_pairs": len(pairs), "undefined_share": pairs["I_i"].isna().mean(),
        "Istar_higher": hi["Istar"].mean(), "Istar_lower": lo["Istar"].mean(),
        "gap": lo["Istar"].mean() - hi["Istar"].mean(),
        "beta_higher": m1.params["higher"], "se_higher": m1.bse["higher"], "rho_M1": m1.params["M"],
        "beta_diff": m2.params["diff"], "se_diff": m2.bse["diff"], "rho_M2": m2.params["M"],
        "sd_I": g["I"].std(), "sd_diff": g["diff"].std(), "sd_Istar": g["Istar"].std(),
        "beta_diff_std": m2.params["diff"] * g["diff"].std() / g["I"].std(),
        "alpha_higher_ccei": aH, "alpha_more_precise": aP,
        "p_higher_is_more_precise": (g.loc[g.higher == 1, "more_precise"]).mean(),
        "ccei_i_mean": pairs["ccei_i"].mean(), "ccei_g_mean": pairs["ccei_g"].mean(),
        "tei_mean": pairs["tei"].mean(),
        "corr_align_alpha": np.corrcoef(0.5 - g["Istar"], g["alpha_own"])[0, 1],
    })
    # group quality by category (High = above pooled median of individual CCEI at this phi)
    med = np.median(np.concatenate([pairs["ccei_i"], pairs["ccei_j"]]))
    hi_i, hi_j = pairs["ccei_i"] > med, pairs["ccei_j"] > med
    cat = np.where(hi_i & hi_j, "HH", np.where(hi_i | hi_j, "LH", "LL"))
    for c in ["LL", "LH", "HH"]:
        rows[-1]["gccei_" + c] = pairs.loc[cat == c, "ccei_g"].mean()
        rows[-1]["tei_" + c] = pairs.loc[cat == c, "tei"].mean()
        rows[-1]["n_" + c] = int((cat == c).sum())
by = pd.DataFrame(rows).sort_values("phi")
by.to_csv(os.path.join(OUT, "studyB_by_phi%s.csv" % SUF), index=False)
pd.set_option("display.width", 250)
print(by[["phi", "undefined_share", "Istar_higher", "Istar_lower", "gap", "beta_higher", "se_higher",
          "beta_diff", "se_diff", "beta_diff_std", "alpha_higher_ccei", "alpha_more_precise",
          "p_higher_is_more_precise", "corr_align_alpha"]].round(3).to_string(index=False))
print(by[["phi", "ccei_g_mean", "gccei_LL", "gccei_LH", "gccei_HH", "tei_mean", "tei_LL", "tei_LH", "tei_HH"]].round(3).to_string(index=False))

# ------------------------------------------------------------ identification
def interp_phi(col, target):
    x, y = by["phi"].values, by[col].values
    # y is monotone decreasing in phi for the coefficients; find crossing
    for k in range(len(x) - 1):
        if (y[k] - target) * (y[k + 1] - target) <= 0:
            w = (target - y[k]) / (y[k + 1] - y[k])
            return x[k] + w * (x[k + 1] - x[k])
    return np.nan

def interp_at(col, phi):
    return float(np.interp(phi, by["phi"].values, by[col].values))

ident = []
for lab, col, target in [("Higher CCEI, Col (1)", "beta_higher", EMP["beta_higher_col1"]),
                         ("Higher CCEI, Col (3)", "beta_higher", EMP["beta_higher_col3"]),
                         ("CCEI difference, Col (4)", "beta_diff", EMP["beta_diff_col4"]),
                         ("CCEI difference, Col (6)", "beta_diff", EMP["beta_diff_col6"]),
                         ("Gap in I* (Figure 3)", "gap", EMP["Istar_lower"] - EMP["Istar_higher"])]:
    ph = interp_phi(col, target)
    ident.append({"moment": lab, "empirical": target, "phi": ph,
                  "alpha_higher_ccei": interp_at("alpha_higher_ccei", ph) if np.isfinite(ph) else np.nan,
                  "alpha_more_precise": interp_at("alpha_more_precise", ph) if np.isfinite(ph) else np.nan})
ident = pd.DataFrame(ident)
ident.to_csv(os.path.join(OUT, "studyB_identified%s.csv" % SUF), index=False)
print(ident.round(3).to_string(index=False))

# ------------------------------------------------------------------- figures
fig, ax = plt.subplots(1, 3, figsize=(12.5, 3.6))
ax[0].plot(by.phi, by.Istar_lower, "-", color="black", lw=1.4, label="lower-CCEI member")
ax[0].plot(by.phi, by.Istar_higher, "--", color="black", lw=1.4, label="higher-CCEI member")
ax[0].axhline(EMP["Istar_lower"], color="gray", lw=0.9, ls="-")
ax[0].axhline(EMP["Istar_higher"], color="gray", lw=0.9, ls="--")
ax[0].axhline(0, color="gray", lw=0.5, ls=":")
ax[0].set_xlabel(r"transparency $\phi$"); ax[0].set_ylabel(r"mean $I^*_{ig}=I_{ig}-M_{ig}$")
ax[0].set_title("(a) Placebo-adjusted distance by relative CCEI", fontsize=9)
ax[0].legend(fontsize=7, frameon=False, loc="lower left")
ax[1].plot(by.phi, by.beta_higher, "-", color="black", lw=1.4, label=r"coefficient on Higher CCEI$_i$")
ax[1].plot(by.phi, by.beta_diff, "--", color="black", lw=1.4, label=r"coefficient on CCEI$_i-$CCEI$_j$")
ax[1].axhspan(EMP["beta_higher_col1"], EMP["beta_higher_col3"], color="gray", alpha=0.35, lw=0)
ax[1].axhspan(EMP["beta_diff_col4"], EMP["beta_diff_col6"], color="gray", alpha=0.35, lw=0)
ax[1].axhline(0, color="gray", lw=0.5, ls=":")
ax[1].set_xlabel(r"transparency $\phi$"); ax[1].set_ylabel("coefficient")
ax[1].set_title("(b) Table 3 regressions on simulated data", fontsize=9)
ax[1].legend(fontsize=7, frameon=False, loc="lower left")
# panel (c): implied weights, with the range of phi matched by the empirical moments
phis_ok = ident["phi"].dropna()
if len(phis_ok):
    ax[2].axvspan(phis_ok.min(), phis_ok.max(), color="gray", alpha=0.25, lw=0)
ax[2].plot(by.phi, by.alpha_higher_ccei, "-", color="black", lw=1.4, label="higher-CCEI member")
ax[2].plot(by.phi, by.alpha_more_precise, "--", color="black", lw=1.4, label="more precise member")
ax[2].axhline(0.5, color="gray", lw=0.5, ls=":")
ax[2].axhline(2 / 3, color="gray", lw=0.8, ls="-")
ax[2].set_ylim(0.45, 1.0); ax[2].set_xlabel(r"transparency $\phi$"); ax[2].set_ylabel(r"mean collective weight")
ax[2].set_title("(c) Implied weight on the more rational member", fontsize=9)
ax[2].legend(fontsize=7, frameon=False, loc="upper left")
plt.tight_layout(); plt.savefig(os.path.join(FIG, "fig_B_main%s.pdf" % SUF)); plt.close()

# alignment against implied weight, at two phi values
phi_star = float(ident.loc[ident.moment == "Higher CCEI, Col (3)", "phi"].iloc[0])
if not np.isfinite(phi_star):
    phi_star = float(np.nanmedian(ident["phi"])) if np.isfinite(ident["phi"]).any() else 0.5
phi_near = float(by.phi.iloc[np.argmin(np.abs(by.phi.values - phi_star))])
fig, ax = plt.subplots(1, 2, figsize=(9, 3.6))
for k, (ph, ttl) in enumerate([(phi_near, r"(a) $\phi=%.1f$ (near the identified value)" % phi_near),
                               (1.0, r"(b) $\phi=1$ (full transparency)")]):
    g = long_def[np.isclose(long_def.phi, ph)].copy()
    g["bin"] = pd.cut(g["alpha_own"], bins=np.linspace(0, 1, 11), include_lowest=True)
    gb = g.groupby("bin", observed=True).agg(a=("alpha_own", "mean"), raw=("I", lambda s: 1 - s.mean()),
                                             adj=("Istar", lambda s: 0.5 - s.mean()), n=("I", "size"))
    ax[k].plot(gb.a, gb.raw, "o-", color="black", lw=1.2, ms=4, label=r"$1-I_{ig}$")
    ax[k].plot(gb.a, gb.adj, "s--", color="black", lw=1.2, ms=4, label=r"$\frac{1}{2}-I^*_{ig}$")
    ax[k].plot([0, 1], [0, 1], color="gray", lw=0.8, ls="-.")
    ax[k].set_xlim(0, 1); ax[k].set_ylim(0, 1)
    ax[k].set_xlabel(r"model-implied collective weight $\alpha_{ig}$")
    ax[k].set_title(ttl, fontsize=9); ax[k].legend(fontsize=7, frameon=False, loc="upper left")
ax[0].set_ylabel("alignment of collective choices with member")
plt.tight_layout(); plt.savefig(os.path.join(FIG, "fig_B_weight%s.pdf" % SUF)); plt.close()

fig, ax = plt.subplots(1, 3, figsize=(11, 3.4))
for c, st in [("LL", "-"), ("LH", "--"), ("HH", ":")]:
    ax[0].plot(by.phi, by["gccei_" + c], st, color="black", lw=1.3, label=c.replace("L", "Low").replace("H", "High").replace("LowHigh", "Low-High").replace("LowLow", "Low-Low").replace("HighHigh", "High-High"))
    ax[1].plot(by.phi, by["tei_" + c], st, color="black", lw=1.3)
for c, st in [("LL", "-"), ("LH", "--"), ("HH", ":")]:
    ax[0].axhline(EMP["gccei_" + c], color="gray", lw=0.8, ls=st)
ax[0].set_title("(a) Mean group CCEI by category", fontsize=9); ax[0].set_xlabel(r"transparency $\phi$")
ax[0].legend(fontsize=7, frameon=False, loc="lower right")
ax[1].set_title("(b) Mean true-preference efficiency index", fontsize=9); ax[1].set_xlabel(r"transparency $\phi$")
ax[2].plot(by.phi, by.alpha_higher_ccei, "-", color="black", lw=1.3, label="higher-CCEI member")
ax[2].plot(by.phi, by.alpha_more_precise, "--", color="black", lw=1.3, label="more precise member")
ax[2].axhline(0.5, color="gray", lw=0.5, ls=":")
ax[2].set_title(r"(c) Mean collective weight $\alpha$", fontsize=9); ax[2].set_xlabel(r"transparency $\phi$")
ax[2].legend(fontsize=7, frameon=False, loc="upper left"); ax[2].set_ylim(0.45, 1.0)
plt.tight_layout(); plt.savefig(os.path.join(FIG, "fig_B_quality%s.pdf" % SUF)); plt.close()
print("figures saved; phi near identified value:", phi_near)
