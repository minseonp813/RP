"""
figure_weight_comparison.py
===========================

Figures relating alignment (raw, 1 - I_ig, and placebo-adjusted, 1/2 - I*_ig)
to the model-implied collective weight alpha_ig.

figures/fig_weight_compare.pdf (main text)
  (a) experimental subjects (Study C) at the identified phi: raw and adjusted
      alignment for all pairs, and adjusted alignment for pairs whose
      collective precision r_g is at least R_G_MIN (informative collective
      choices);
  (b) calibrated population (Study B) at phi = 0.5: raw and adjusted alignment.

figures/fig_weight_diagnostics.pdf (appendix)
  (a) Study C at the identified phi: adjusted alignment for pairs with
      r_g below and above R_G_MIN;
  (b) counterfactual in which the pair uses the model-implied weight but the
      full-transparency precision r_i + r_j (output/studyC_pairs_fullrg.csv,
      produced by  python study_C_data_based.py 6 0.02 fullrg 0.2,0.5,1.0).

output/weight_mapping_bins.csv, output/weight_mapping_slopes.csv
Usage: python figure_weight_comparison.py [phi_C] [phi_B]
"""

import os, sys
import numpy as np, pandas as pd
import matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt
from config import OUT, FIG

PHI_C = float(sys.argv[1]) if len(sys.argv) > 1 else 0.2
PHI_B = float(sys.argv[2]) if len(sys.argv) > 2 else 0.5
TAG = sys.argv[3] if len(sys.argv) > 3 else ""          # "" (ML estimates) or "_mm" (moment-based estimates)
R_G_MIN = float(sys.argv[4]) if len(sys.argv) > 4 else 30.0   # collective precision above which collective choices are informative
R_M_MIN = float(sys.argv[5]) if len(sys.argv) > 5 else 0.0    # optional: both members' precisions at least this value


def to_long(d):
    a = pd.DataFrame({"a_own": d.alpha, "I": d.I_i, "M": d.M_i, "r_own": d.r_i, "r_p": d.r_j, "r_g": d.r_g})
    b = pd.DataFrame({"a_own": 1 - d.alpha, "I": d.I_j, "M": d.M_j, "r_own": d.r_j, "r_p": d.r_i, "r_g": d.r_g})
    L = pd.concat([a, b], ignore_index=True).dropna(subset=["I"])
    L["raw"] = 1 - L.I
    L["adj"] = 0.5 - (L.I - L.M)
    return L


def binned(L, col):
    L = L.copy(); L["bin"] = pd.cut(L.a_own, bins=np.linspace(0, 1, 11), include_lowest=True)
    g = L.groupby("bin", observed=True).agg(a=("a_own", "mean"), y=(col, "mean"), se=(col, lambda s: s.std() / np.sqrt(len(s))), n=(col, "size"))
    return g[g.n >= 20]


def slope(L, col):
    return float(np.polyfit(L.a_own, L[col], 1)[0])


C = pd.read_csv(os.path.join(OUT, "studyC_pairs%s.csv" % TAG)); C = C[C.rep > 0]
B = pd.read_csv(os.path.join(OUT, "studyB_pairs.csv"))
LC = to_long(C[np.isclose(C.phi, PHI_C)])
LB = to_long(B[np.isclose(B.phi, PHI_B)])
inf = (LC.r_g >= R_G_MIN) & (np.minimum(LC.r_own, LC.r_p) >= R_M_MIN)

bins, slopes = [], []
def record(name, L):
    for col in ("raw", "adj"):
        g = binned(L, col); g["sample"] = name; g["measure"] = col; bins.append(g.reset_index(drop=True))
        slopes.append({"sample": name, "measure": col, "slope": slope(L, col), "n": len(L)})

record("C_all", LC); record("C_informative", LC[inf]); record("C_uninformative", LC[~inf]); record("B_all", LB)

# ---------------- main-text figure
fig, ax = plt.subplots(1, 2, figsize=(9, 3.7), sharey=True)
g = binned(LC, "raw"); ax[0].plot(g.a, g.y, "o-", color="black", lw=1.2, ms=4, label=r"$1-I_{ig}$, all pairs")
g = binned(LC, "adj"); ax[0].plot(g.a, g.y, "s--", color="black", lw=1.2, ms=4, label=r"$\frac{1}{2}-I^*_{ig}$, all pairs")
g = binned(LC[inf], "adj"); ax[0].plot(g.a, g.y, "^-", color="gray", lw=1.4, ms=5, label=r"$\frac{1}{2}-I^*_{ig}$, informative pairs (%d%%)" % round(100 * inf.mean()))
ax[0].set_title(r"(a) Experimental subjects, $\phi=%.2f$" % PHI_C, fontsize=9)
g = binned(LB, "raw"); ax[1].plot(g.a, g.y, "o-", color="black", lw=1.2, ms=4, label=r"$1-I_{ig}$")
g = binned(LB, "adj"); ax[1].plot(g.a, g.y, "s--", color="black", lw=1.2, ms=4, label=r"$\frac{1}{2}-I^*_{ig}$")
ax[1].set_title(r"(b) Calibrated population, $\phi=%.1f$" % PHI_B, fontsize=9)
for k in range(2):
    ax[k].plot([0, 1], [0, 1], color="gray", lw=0.8, ls="-."); ax[k].set_xlim(0, 1); ax[k].set_ylim(0, 1)
    ax[k].set_xlabel(r"model-implied collective weight $\alpha_{ig}$"); ax[k].legend(fontsize=7, frameon=False, loc="upper left")
ax[0].set_ylabel("alignment of collective choices with member")
plt.tight_layout(); plt.savefig(os.path.join(FIG, "fig_weight_compare%s.pdf" % TAG)); plt.close()

# ---------------- appendix diagnostics: (a) experimental subjects, all pairs and informative pairs; (b) counterfactual
fig, ax = plt.subplots(1, 2, figsize=(9, 3.7), sharey=True)
g = binned(LC, "raw"); ax[0].plot(g.a, g.y, "o-", color="black", lw=1.2, ms=4, label=r"$1-I_{ig}$, all pairs")
g = binned(LC, "adj"); ax[0].plot(g.a, g.y, "s--", color="black", lw=1.2, ms=4, label=r"$\frac{1}{2}-I^*_{ig}$, all pairs")
g = binned(LC[inf], "adj"); ax[0].plot(g.a, g.y, "^-", color="gray", lw=1.4, ms=5, label=r"$\frac{1}{2}-I^*_{ig}$, informative pairs (%d%%)" % round(100 * inf.mean()))
g = binned(LC[~inf], "adj"); ax[0].plot(g.a, g.y, "v:", color="gray", lw=1.0, ms=4, label=r"$\frac{1}{2}-I^*_{ig}$, uninformative pairs (%d%%)" % round(100 * (1 - inf.mean())))
ax[0].set_title(r"(a) Experimental subjects, $\phi=%.2f$" % PHI_C, fontsize=9)
fr = os.path.join(OUT, "studyC_pairs_fullrg%s.csv" % TAG)
if os.path.exists(fr):
    F = pd.read_csv(fr); LF = to_long(F[(np.isclose(F.phi, PHI_C)) & (F.rep > 0)])
    record("C_fullrg", LF)
    g = binned(LF, "raw"); ax[1].plot(g.a, g.y, "o-", color="black", lw=1.2, ms=4, label=r"$1-I_{ig}$")
    g = binned(LF, "adj"); ax[1].plot(g.a, g.y, "s--", color="black", lw=1.2, ms=4, label=r"$\frac{1}{2}-I^*_{ig}$")
    ax[1].set_title(r"(b) Counterfactual: $r_g = r_i + r_j$, $\phi=%.2f$" % PHI_C, fontsize=9)
for k in range(2):
    ax[k].plot([0, 1], [0, 1], color="gray", lw=0.8, ls="-."); ax[k].set_xlim(0, 1); ax[k].set_ylim(0, 1)
    ax[k].set_xlabel(r"model-implied collective weight $\alpha_{ig}$"); ax[k].legend(fontsize=6.5, frameon=False, loc="upper left")
ax[0].set_ylabel("alignment of collective choices with member")
plt.tight_layout(); plt.savefig(os.path.join(FIG, "fig_weight_diagnostics%s.pdf" % TAG)); plt.close()

pd.concat(bins, ignore_index=True).to_csv(os.path.join(OUT, "weight_mapping_bins%s.csv" % TAG), index=False)
S = pd.DataFrame(slopes); S.to_csv(os.path.join(OUT, "weight_mapping_slopes%s.csv" % TAG), index=False)
print(S.round(3).to_string(index=False))
print(pd.concat(bins, ignore_index=True).query("sample in ['C_all','C_informative']").round(3).to_string()); print("share informative (C):", round(inf.mean(), 3), "; share of C obs with a member at the lower bound among informative:", round((LC[inf].r_p < 0.01).mean(), 3))
