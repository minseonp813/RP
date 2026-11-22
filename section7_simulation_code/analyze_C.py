"""
analyze_C.py
============

Summaries, identification of phi, and figures for the data-based simulation
(output/studyC_pairs.csv).  The simulated pairs are analyzed as in Section
5.1 (two member observations per pair, higher-CCEI indicator with ties to
both, regressions of I on the indicator or the CCEI difference and M_ig,
pair-clustered standard errors).

output/studyC_by_phi.csv, output/studyC_identified.csv,
figures/fig_C_main.pdf, figures/fig_C_weight.pdf, tables/tab_studyC_by_phi.tex,
tables/tab_studyC_ident.tex
"""

import os, sys
import numpy as np, pandas as pd
import statsmodels.formula.api as smf
import matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt
from config import OUT, FIG, EMP

SUF = sys.argv[1] if len(sys.argv) > 1 else ""
df = pd.read_csv(os.path.join(OUT, "studyC_pairs%s.csv" % SUF))
_actual = os.path.join(OUT, "studyC_pairs%s_actual.csv" % SUF)
if os.path.exists(_actual):
    df = pd.concat([df[df.rep > 0], pd.read_csv(_actual)], ignore_index=True)
MED = 0.9806594          # pooled median of individual CCEI in the data (Section 6)
os.makedirs("tables", exist_ok=True)


def to_long(d):
    a = d[["phi", "rep", "t", "ccei_i", "ccei_j", "I_i", "M_i", "alpha", "r_i", "r_j"]].copy()
    a.columns = ["phi", "rep", "t", "c_own", "c_p", "I", "M", "a_own", "r_own", "r_p"]
    a["pair"] = d.index.values
    b = d[["phi", "rep", "t", "ccei_j", "ccei_i", "I_j", "M_j", "alpha", "r_j", "r_i"]].copy()
    b["alpha"] = 1 - b["alpha"]; b.columns = a.columns[:-1]; b["pair"] = d.index.values
    L = pd.concat([a, b], ignore_index=True)
    L["higher"] = (L.c_own >= L.c_p).astype(int); L["diff"] = L.c_own - L.c_p
    L["higher_r"] = (L.r_own >= L.r_p).astype(int); L["Istar"] = L.I - L.M
    return L


rows = []
for (phi, actual), d in df.groupby(["phi", df.rep == 0]):
    L = to_long(d).dropna(subset=["I"])
    m1 = smf.ols("I ~ higher + M", data=L).fit(cov_type="cluster", cov_kwds={"groups": L.pair})
    m2 = smf.ols("I ~ diff + M", data=L).fit(cov_type="cluster", cov_kwds={"groups": L.pair})
    m3 = smf.ols("I ~ higher_r + M", data=L).fit(cov_type="cluster", cov_kwds={"groups": L.pair})
    hi_i, hi_j = d.ccei_i > MED, d.ccei_j > MED
    cat = np.where(hi_i & hi_j, "HH", np.where(hi_i | hi_j, "LH", "LL"))
    rows.append({"phi": phi, "sample": "actual pairs" if actual else "random re-matching", "n_pairs": len(d),
                 "undefined": d.I_i.isna().mean(),
                 "Istar_higher": L.loc[L.higher == 1, "Istar"].mean(), "Istar_lower": L.loc[L.higher == 0, "Istar"].mean(),
                 "gap": L.loc[L.higher == 0, "Istar"].mean() - L.loc[L.higher == 1, "Istar"].mean(),
                 "beta_higher": m1.params["higher"], "se_higher": m1.bse["higher"], "rho_M": m1.params["M"],
                 "beta_diff": m2.params["diff"], "se_diff": m2.bse["diff"],
                 "beta_higher_r": m3.params["higher_r"], "se_higher_r": m3.bse["higher_r"],
                 "sd_I": L.I.std(), "sd_Istar": L.Istar.std(), "sd_diff": L["diff"].std(),
                 "beta_diff_std": m2.params["diff"] * L["diff"].std() / L.I.std(),
                 "alpha_higher_ccei": L.loc[L.higher == 1, "a_own"].mean(),
                 "alpha_higher_r": L.loc[L.higher_r == 1, "a_own"].mean(),
                 "p_Istar_neg_higher": (L.loc[L.higher == 1, "Istar"] < 0).mean(),
                 "corr_align_alpha": np.corrcoef(0.5 - L.Istar, L.a_own)[0, 1],
                 "corr_align_alpha_raw": np.corrcoef(1 - L.I, L.a_own)[0, 1],
                 "ccei_g_mean": d.ccei_g.mean(), "ccei_g_share1": (d.ccei_g >= 1 - 1e-9).mean(),
                 "gccei_LL": d.ccei_g[cat == "LL"].mean(), "gccei_LH": d.ccei_g[cat == "LH"].mean(), "gccei_HH": d.ccei_g[cat == "HH"].mean()})
by = pd.DataFrame(rows).sort_values(["sample", "phi"])
by.to_csv(os.path.join(OUT, "studyC_by_phi%s.csv" % SUF), index=False)
pd.set_option("display.width", 260)
print(by[["phi", "sample", "n_pairs", "undefined", "gap", "beta_higher", "se_higher", "beta_diff", "se_diff", "beta_higher_r",
          "rho_M", "sd_I", "alpha_higher_ccei", "alpha_higher_r", "p_Istar_neg_higher", "corr_align_alpha", "ccei_g_mean",
          "gccei_LL", "gccei_LH", "gccei_HH"]].round(3).to_string(index=False))

rm = by[by["sample"] == "random re-matching"].sort_values("phi")


def interp_phi(col, target):
    x, y = rm.phi.values, rm[col].values
    for k in range(len(x) - 1):
        if (y[k] - target) * (y[k + 1] - target) <= 0 and y[k] != y[k + 1]:
            return x[k] + (target - y[k]) / (y[k + 1] - y[k]) * (x[k + 1] - x[k])
    return np.nan


def at(col, ph):
    return float(np.interp(ph, rm.phi.values, rm[col].values)) if np.isfinite(ph) else np.nan


ident = []
for lab, col, tgt in [("Gap in $I^*$ (Figure 3)", "gap", EMP["Istar_lower"] - EMP["Istar_higher"]),
                      ("Higher CCEI, Col (1)", "beta_higher", EMP["beta_higher_col1"]),
                      ("Higher CCEI, Col (3)", "beta_higher", EMP["beta_higher_col3"]),
                      ("CCEI difference, Col (4)", "beta_diff", EMP["beta_diff_col4"]),
                      ("CCEI difference, Col (6)", "beta_diff", EMP["beta_diff_col6"]),
                      ("Higher $\\hat r$, Col (1) of Table 4", "beta_higher_r", -0.086)]:
    ph = interp_phi(col, tgt)
    ident.append({"moment": lab, "empirical": tgt, "phi": ph, "alpha_higher_ccei": at("alpha_higher_ccei", ph),
                  "alpha_higher_r": at("alpha_higher_r", ph)})
ident = pd.DataFrame(ident); ident.to_csv(os.path.join(OUT, "studyC_identified%s.csv" % SUF), index=False)
print(ident.round(3).to_string(index=False))

# ------------------------------------------------------------------ tables
f3 = lambda x: "" if pd.isna(x) else "%.3f" % x
lines = [r"\begin{tabular}{lcccccccccc}", r"\toprule \hline",
         r"$\phi$ & $\bar I^*_{H}$ & $\bar I^*_{L}$ & $\beta_{\text{Higher}}$ & $\beta_{\text{Diff}}$ & $\beta_{\text{Higher }\hat r}$ & $\rho_M$ & SD($I$) & $\bar\alpha_{H}$ & $\bar\alpha_{\hat r}$ & CCEI$_g$ \\ \midrule"]
for samp in ["random re-matching", "actual pairs"]:
    lines.append(r"\multicolumn{11}{l}{\emph{%s}} \\" % samp.capitalize())
    for _, r in by[by["sample"] == samp].iterrows():
        lines.append("%.2f & %s & %s & %s (%s) & %s (%s) & %s (%s) & %s & %s & %s & %s & %s \\\\" % (
            r.phi, f3(r.Istar_higher), f3(r.Istar_lower), f3(r.beta_higher), f3(r.se_higher), f3(r.beta_diff), f3(r.se_diff),
            f3(r.beta_higher_r), f3(r.se_higher_r), f3(r.rho_M), f3(r.sd_I), f3(r.alpha_higher_ccei), f3(r.alpha_higher_r), f3(r.ccei_g_mean)))
lines.append(r"\midrule")
lines.append("Empirical & %s & %s & %s to %s & %s to %s & $-0.086$ to $-0.048$ & 0.86 to 0.94 & 0.32 & & & 0.924 \\\\" % (
    f3(EMP["Istar_higher"]), f3(EMP["Istar_lower"]), f3(EMP["beta_higher_col1"]), f3(EMP["beta_higher_col3"]), f3(EMP["beta_diff_col4"]), f3(EMP["beta_diff_col6"])))
lines += [r"\hline \bottomrule", r"\end{tabular}"]
open("tables/tab_studyC_by_phi%s.tex" % SUF, "w").write("\n".join(lines) + "\n")
lines = [r"\begin{tabular}{lcccc}", r"\toprule \hline", r"Matched moment & Empirical value & Implied $\phi$ & $\bar\alpha_{H}$ & $\bar\alpha_{\hat r}$ \\ \midrule"]
for _, r in ident.iterrows():
    lines.append("%s & %s & %s & %s & %s \\\\" % (r.moment, f3(r.empirical), f3(r.phi) if np.isfinite(r.phi) else "n.a.", f3(r.alpha_higher_ccei), f3(r.alpha_higher_r)))
lines += [r"\hline \bottomrule", r"\end{tabular}"]
open("tables/tab_studyC_ident%s.tex" % SUF, "w").write("\n".join(lines) + "\n")

# ------------------------------------------------------------------ figures
fig, ax = plt.subplots(1, 3, figsize=(12.5, 3.6))
ax[0].plot(rm.phi, rm.Istar_lower, "-", color="black", lw=1.4, label="lower-CCEI member")
ax[0].plot(rm.phi, rm.Istar_higher, "--", color="black", lw=1.4, label="higher-CCEI member")
ax[0].axhline(EMP["Istar_lower"], color="gray", lw=0.9); ax[0].axhline(EMP["Istar_higher"], color="gray", lw=0.9, ls="--")
ax[0].axhline(0, color="gray", lw=0.5, ls=":"); ax[0].set_xlabel(r"transparency $\phi$"); ax[0].set_ylabel(r"mean $I^*_{ig}$")
ax[0].set_title("(a) Placebo-adjusted distance by relative CCEI", fontsize=9); ax[0].legend(fontsize=7, frameon=False, loc="lower left")
ax[1].plot(rm.phi, rm.beta_higher, "-", color="black", lw=1.4, label=r"on Higher CCEI$_i$")
ax[1].plot(rm.phi, rm.beta_diff, "--", color="black", lw=1.4, label=r"on CCEI$_i-$CCEI$_j$")
ax[1].plot(rm.phi, rm.beta_higher_r, ":", color="black", lw=1.4, label=r"on Higher $\hat r_i$")
ax[1].axhspan(EMP["beta_higher_col1"], EMP["beta_higher_col3"], color="gray", alpha=0.35, lw=0)
ax[1].axhspan(EMP["beta_diff_col4"], EMP["beta_diff_col6"], color="gray", alpha=0.35, lw=0)
ax[1].axhline(0, color="gray", lw=0.5, ls=":"); ax[1].set_xlabel(r"transparency $\phi$"); ax[1].set_ylabel("coefficient")
ax[1].set_title("(b) Coefficients in the Table 3 specification", fontsize=9); ax[1].legend(fontsize=7, frameon=False, loc="lower left")
ok = ident.phi.dropna()
if len(ok):
    ax[2].axvspan(ok.min(), ok.max(), color="gray", alpha=0.25, lw=0)
ax[2].plot(rm.phi, rm.alpha_higher_ccei, "-", color="black", lw=1.4, label="higher-CCEI member")
ax[2].plot(rm.phi, rm.alpha_higher_r, "--", color="black", lw=1.4, label=r"higher-$\hat r$ member")
ax[2].axhline(0.5, color="gray", lw=0.5, ls=":"); ax[2].axhline(2 / 3, color="gray", lw=0.8)
ax[2].set_ylim(0.45, 1.0); ax[2].set_xlabel(r"transparency $\phi$"); ax[2].set_ylabel("mean collective weight")
ax[2].set_title("(c) Implied weight on the more rational member", fontsize=9); ax[2].legend(fontsize=7, frameon=False, loc="upper left")
plt.tight_layout(); plt.savefig(os.path.join(FIG, "fig_C_main%s.pdf" % SUF)); plt.close()

# alignment against the collective weight at the identified phi (nearest grid value) and at phi = 1
phi_star = float(np.nanmedian(ident.phi)) if np.isfinite(ident.phi).any() else 0.2
phi_near = float(rm.phi.iloc[np.argmin(np.abs(rm.phi.values - phi_star))])

def binned(L, col, sign):
    L = L.copy(); L["bin"] = pd.cut(L.a_own, bins=np.linspace(0, 1, 11), include_lowest=True)
    return L.groupby("bin", observed=True).agg(a=("a_own", "mean"), y=(col, lambda s: sign[0] - sign[1] * s.mean()), n=(col, "size"))

slopes = []
fig, ax = plt.subplots(1, 2, figsize=(9, 3.6))
for k, (ph, ttl) in enumerate([(phi_near, r"(a) $\phi=%.2f$ (identified)" % phi_near), (1.0, r"(b) $\phi=1$")]):
    d = df[(np.isclose(df.phi, ph)) & (df.rep > 0)]
    L = to_long(d).dropna(subset=["I"])
    inter = (L.r_own < 9000) & (L.r_p < 9000) & (L.r_own > 0.002) & (L.r_p > 0.002)
    g_all = binned(L, "I", (1, 1)); g_int = binned(L[inter], "I", (1, 1))
    ax[k].plot(g_all.a, g_all.y, "o-", color="black", lw=1.2, ms=4, label="all pairs")
    ax[k].plot(g_int.a, g_int.y, "s--", color="black", lw=1.2, ms=4, label="both precisions interior")
    ax[k].plot([0, 1], [0, 1], color="gray", lw=0.8, ls="-."); ax[k].set_xlim(0, 1); ax[k].set_ylim(0, 1)
    ax[k].set_xlabel(r"model-implied collective weight $\alpha_{ig}$"); ax[k].set_title(ttl, fontsize=9)
    ax[k].legend(fontsize=7, frameon=False, loc="upper left")
    slopes.append({"phi": ph, "slope_raw_all": np.polyfit(L.a_own, 1 - L.I, 1)[0], "slope_raw_interior": np.polyfit(L[inter].a_own, 1 - L[inter].I, 1)[0],
                   "slope_adj_all": np.polyfit(L.a_own, 0.5 - L.Istar, 1)[0], "slope_adj_interior": np.polyfit(L[inter].a_own, 0.5 - L[inter].Istar, 1)[0],
                   "share_interior": inter.mean()})
ax[0].set_ylabel(r"raw alignment $1 - I_{ig}$")
plt.tight_layout(); plt.savefig(os.path.join(FIG, "fig_C_weight%s.pdf" % SUF)); plt.close()
pd.DataFrame(slopes).to_csv(os.path.join(OUT, "studyC_slopes%s.csv" % SUF), index=False)
print(pd.DataFrame(slopes).round(3).to_string(index=False))

# appendix version: raw and placebo-adjusted alignment, all pairs
fig, ax = plt.subplots(1, 2, figsize=(9, 3.6))
for k, (ph, ttl) in enumerate([(phi_near, r"(a) $\phi=%.2f$ (identified)" % phi_near), (1.0, r"(b) $\phi=1$")]):
    L = to_long(df[(np.isclose(df.phi, ph)) & (df.rep > 0)]).dropna(subset=["I"])
    g_raw = binned(L, "I", (1, 1)); g_adj = binned(L, "Istar", (0.5, 1))
    ax[k].plot(g_raw.a, g_raw.y, "o-", color="black", lw=1.2, ms=4, label=r"$1-I_{ig}$")
    ax[k].plot(g_adj.a, g_adj.y, "s--", color="black", lw=1.2, ms=4, label=r"$\frac{1}{2}-I^*_{ig}$")
    ax[k].plot([0, 1], [0, 1], color="gray", lw=0.8, ls="-."); ax[k].set_xlim(0, 1); ax[k].set_ylim(0, 1)
    ax[k].set_xlabel(r"model-implied collective weight $\alpha_{ig}$"); ax[k].set_title(ttl, fontsize=9)
    ax[k].legend(fontsize=7, frameon=False, loc="upper left")
ax[0].set_ylabel("alignment of collective choices with member")
plt.tight_layout(); plt.savefig(os.path.join(FIG, "fig_C_weight_adj%s.pdf" % SUF)); plt.close()
print("figures saved; phi_near =", phi_near)
