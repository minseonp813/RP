"""
figure_main_combined.py
=======================

Main-text Figure 9 (combined): top row, the data-based simulation by
transparency (placebo-adjusted distances, Table 3 coefficients, implied
weights); bottom row, alignment against the model-implied weight for the
experimental subjects at the identified phi and for the calibrated population.

Inputs: output/studyC_by_phi<TAG>.csv, output/studyC_identified<TAG>.csv,
        output/weight_mapping_bins<TAG>.csv (from figure_weight_comparison.py)
Output: figures/fig_main_combined<TAG>.pdf
Usage:  python figure_main_combined.py [_mm] [phi_C] [phi_B]
"""

import os, sys
import numpy as np, pandas as pd
import matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt
import matplotlib.gridspec as gridspec
from config import OUT, FIG, EMP

TAG = sys.argv[1] if len(sys.argv) > 1 else "_mm"
PHI_C = float(sys.argv[2]) if len(sys.argv) > 2 else 0.25
PHI_B = float(sys.argv[3]) if len(sys.argv) > 3 else 0.5
BETA_HR = {"_mm": (-0.119, -0.100)}.get(TAG, (-0.086, -0.048))

by = pd.read_csv(os.path.join(OUT, "studyC_by_phi%s.csv" % TAG)); rm = by[by["sample"] == "random re-matching"].sort_values("phi")
ident = pd.read_csv(os.path.join(OUT, "studyC_identified%s.csv" % TAG))
bins = pd.read_csv(os.path.join(OUT, "weight_mapping_bins%s.csv" % TAG))

fig = plt.figure(figsize=(10.5, 6.6))
gs = gridspec.GridSpec(2, 6, figure=fig, hspace=0.5, wspace=0.9)
axA = fig.add_subplot(gs[0, 0:2]); axB = fig.add_subplot(gs[0, 2:4]); axC = fig.add_subplot(gs[0, 4:6])
axD = fig.add_subplot(gs[1, 0:3]); axE = fig.add_subplot(gs[1, 3:6], sharey=axD)
fs = 8.5

# (a) placebo-adjusted distance by relative CCEI
axA.plot(rm.phi, rm.Istar_lower, "-", color="black", lw=1.4, label="lower-CCEI member")
axA.plot(rm.phi, rm.Istar_higher, "--", color="black", lw=1.4, label="higher-CCEI member")
axA.axhline(EMP["Istar_lower"], color="gray", lw=0.9); axA.axhline(EMP["Istar_higher"], color="gray", lw=0.9, ls="--")
axA.axhline(0, color="gray", lw=0.5, ls=":"); axA.set_xlabel(r"transparency $\phi$"); axA.set_ylabel(r"mean $I^*_{ig}$")
axA.set_title("(a) Placebo-adjusted distance", fontsize=fs); axA.legend(fontsize=6.5, frameon=False, loc="lower left")
# (b) coefficients
axB.plot(rm.phi, rm.beta_higher, "-", color="black", lw=1.4, label=r"Higher CCEI$_i$")
axB.plot(rm.phi, rm.beta_diff, "--", color="black", lw=1.4, label=r"CCEI$_i-$CCEI$_j$")
axB.plot(rm.phi, rm.beta_higher_r, ":", color="black", lw=1.4, label=r"Higher $\hat r_i$")
axB.axhspan(EMP["beta_higher_col1"], EMP["beta_higher_col3"], color="gray", alpha=0.35, lw=0)
axB.axhspan(EMP["beta_diff_col4"], EMP["beta_diff_col6"], color="gray", alpha=0.35, lw=0)
axB.axhspan(BETA_HR[0], BETA_HR[1], color="gray", alpha=0.2, lw=0)
axB.axhline(0, color="gray", lw=0.5, ls=":"); axB.set_xlabel(r"transparency $\phi$"); axB.set_ylabel("coefficient")
axB.set_title("(b) Coefficients, Table 3 specification", fontsize=fs); axB.legend(fontsize=6.5, frameon=False, loc="lower left")
# (c) implied weights
ok = ident.phi.dropna()
if len(ok):
    axC.axvspan(ok.min(), ok.max(), color="gray", alpha=0.25, lw=0)
axC.plot(rm.phi, rm.alpha_higher_ccei, "-", color="black", lw=1.4, label="higher-CCEI member")
axC.plot(rm.phi, rm.alpha_higher_r, "--", color="black", lw=1.4, label=r"higher-$\hat r$ member")
axC.axhline(0.5, color="gray", lw=0.5, ls=":"); axC.axhline(2 / 3, color="gray", lw=0.8)
axC.set_ylim(0.45, 1.0); axC.set_xlabel(r"transparency $\phi$"); axC.set_ylabel("mean collective weight")
axC.set_title("(c) Implied weight", fontsize=fs); axC.legend(fontsize=6.5, frameon=False, loc="upper left")

def pl(ax, samp, meas, style, color, lab, ms=4, lw=1.2):
    g = bins[(bins["sample"] == samp) & (bins.measure == meas)]
    ax.plot(g.a, g.y, style, color=color, lw=lw, ms=ms, label=lab)

# (d) experimental subjects
pl(axD, "C_all", "raw", "o-", "black", r"$1-I_{ig}$, all pairs")
pl(axD, "C_all", "adj", "s--", "black", r"$\frac{1}{2}-I^*_{ig}$, all pairs")
pl(axD, "C_informative", "adj", "^-", "gray", r"$\frac{1}{2}-I^*_{ig}$, both precisions $\geq 3$", ms=5, lw=1.4)
axD.set_title(r"(d) Experimental subjects, $\phi=%.2f$" % PHI_C, fontsize=fs)
# (e) calibrated population
pl(axE, "B_all", "raw", "o-", "black", r"$1-I_{ig}$")
pl(axE, "B_all", "adj", "s--", "black", r"$\frac{1}{2}-I^*_{ig}$")
axE.set_title(r"(e) Calibrated population, $\phi=%.1f$" % PHI_B, fontsize=fs)
for ax in (axD, axE):
    ax.plot([0, 1], [0, 1], color="gray", lw=0.8, ls="-."); ax.set_xlim(0, 1); ax.set_ylim(0, 1)
    ax.set_xlabel(r"model-implied collective weight $\alpha_{ig}$"); ax.legend(fontsize=6.5, frameon=False, loc="upper left")
axD.set_ylabel("alignment of collective choices with member")
plt.setp(axE.get_yticklabels(), visible=False)
plt.savefig(os.path.join(FIG, "fig_main_combined%s.pdf" % TAG), bbox_inches="tight"); plt.close()
print("saved", os.path.join(FIG, "fig_main_combined%s.pdf" % TAG))
