"""
analyze_A.py
============

Summaries and figures for Study A (output/studyA_pairs.csv).

figures/fig_A_main.pdf      three-panel figure for Section 7.2
figures/fig_A_full.pdf      all cells with 10-90% bands (Online Appendix)
output/studyA_summary.csv   cell x alpha summary table
"""

import os
import numpy as np, pandas as pd
import matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt
from config import OUT, FIG

df = pd.read_csv(os.path.join(OUT, "studyA_pairs.csv"))
df["align_raw"] = 1.0 - df["I_i"]
df["align_adj"] = 0.5 - (df["I_i"] - df["M_i"])

def q10(s): return s.quantile(0.10)
def q90(s): return s.quantile(0.90)

summ = df.groupby(["panel", "cell", "alpha"]).agg(
    align_raw=("align_raw", "mean"), align_raw_q10=("align_raw", q10), align_raw_q90=("align_raw", q90),
    align_adj=("align_adj", "mean"), align_adj_q10=("align_adj", q10), align_adj_q90=("align_adj", q90),
    M_i=("M_i", "mean"), undefined=("I_i", lambda s: s.isna().mean()),
    ccei_i=("ccei_i", "mean"), ccei_j=("ccei_j", "mean"), ccei_g=("ccei_g", "mean"),
    tei=("tei", "mean"), n=("I_i", "size")).reset_index()
summ.to_csv(os.path.join(OUT, "studyA_summary.csv"), index=False)

# Slopes of the mapping (OLS of mean alignment on alpha within each cell)
rows = []
for (p, c), g in summ.groupby(["panel", "cell"]):
    b_raw = np.polyfit(g["alpha"], g["align_raw"], 1)[0]
    b_adj = np.polyfit(g["alpha"], g["align_adj"], 1)[0]
    rows.append({"panel": p, "cell": c, "slope_raw": b_raw, "slope_adj": b_adj,
                 "raw_at_half": float(g.loc[np.isclose(g["alpha"], 0.5), "align_raw"].iloc[0]),
                 "adj_at_half": float(g.loc[np.isclose(g["alpha"], 0.5), "align_adj"].iloc[0]),
                 "mean_ccei_i": g["ccei_i"].mean(), "mean_ccei_j": g["ccei_j"].mean(),
                 "mean_ccei_g": g["ccei_g"].mean(), "mean_tei": g["tei"].mean(),
                 "undefined": g["undefined"].mean()})
slopes = pd.DataFrame(rows)
slopes.to_csv(os.path.join(OUT, "studyA_slopes.csv"), index=False)
print(slopes.round(3).to_string(index=False))

LABELS = {
    ("P", "similar"): r"similar tastes $(\rho_i,\rho_j)=(0.5,0.6)$",
    ("P", "moderate"): r"moderate $(0.3,1.0)$",
    ("P", "diverse"): r"diverse $(0.1,3.0)$",
    ("R", "equal"): r"equal precision $(r_i,r_j)=(30,30)$",
    ("R", "i_precise"): r"$i$ more precise $(100,10)$",
    ("R", "j_precise"): r"$j$ more precise $(10,100)$",
    ("G", "low"): r"$r_g=10$", ("G", "medium"): r"$r_g=60$", ("G", "high"): r"$r_g=300$",
    ("X", "i_precise"): r"diverse tastes, $i$ more precise",
    ("X", "j_precise"): r"diverse tastes, $j$ more precise",
    ("N", "r5"): r"$r_i=r_j=5$", ("N", "r30"): r"$r_i=r_j=30$", ("N", "r300"): r"$r_i=r_j=300$",
}
STYLES = ["-", "--", ":"]

def panel(ax, pnl, measure, title, band=False):
    cells = [c for (p, c) in LABELS if p == pnl]
    for k, c in enumerate(cells):
        g = summ[(summ.panel == pnl) & (summ.cell == c)].sort_values("alpha")
        ax.plot(g["alpha"], g[measure], STYLES[k % 3], color="black", lw=1.3, label=LABELS[(pnl, c)])
        if band:
            ax.fill_between(g["alpha"], g[measure + "_q10"], g[measure + "_q90"], color="gray", alpha=0.12, lw=0)
    ax.plot([0, 1], [0, 1], color="gray", lw=0.8, ls="-.")
    ax.set_xlim(0, 1); ax.set_ylim(0, 1)
    ax.set_xlabel(r"collective weight $\alpha$ on member $i$")
    ax.set_title(title, fontsize=9)
    ax.legend(fontsize=7, loc="upper left", frameon=False)

# Main figure ----------------------------------------------------------------
fig, ax = plt.subplots(2, 2, figsize=(9, 7.2))
panel(ax[0, 0], "P", "align_raw", r"(a) Preference diversity: $E[1-I_{ig}]$")
panel(ax[0, 1], "N", "align_raw", r"(b) Precision of both members: $E[1-I_{ig}]$")
panel(ax[1, 0], "R", "align_raw", r"(c) Rationality diversity: $E[1-I_{ig}]$")
panel(ax[1, 1], "R", "align_adj", r"(d) Rationality diversity: $E[\frac{1}{2} - I^*_{ig}]$")
ax[0, 0].set_ylabel("alignment with member $i$"); ax[1, 0].set_ylabel("alignment with member $i$")
plt.tight_layout(); plt.savefig(os.path.join(FIG, "fig_A_main.pdf")); plt.close()

# Full figure ----------------------------------------------------------------
fig, ax = plt.subplots(5, 2, figsize=(9, 16))
for row, pnl in enumerate(["P", "N", "R", "G", "X"]):
    panel(ax[row, 0], pnl, "align_raw", "Panel %s: raw, $E[1-I_{ig}]$" % pnl, band=True)
    panel(ax[row, 1], pnl, "align_adj", r"Panel %s: placebo-adjusted, $E[\frac{1}{2}-I^*_{ig}]$" % pnl, band=True)
plt.tight_layout(); plt.savefig(os.path.join(FIG, "fig_A_full.pdf")); plt.close()
print("figures saved")
