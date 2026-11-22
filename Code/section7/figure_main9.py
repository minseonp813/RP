"""
figure_main9.py
===============

Main-text Figure 9 (two panels).
(a) Experimental subjects: the mean collective weight of the higher-CCEI
    member against her mean placebo-adjusted alignment 1/2 - I*, traced out
    by the transparency phi; a small marker notes the empirical alignment of
    Figure 3 and the implied phi and weight.
(b) Calibrated population at phi = 0.5: bin means of raw and placebo-adjusted
    alignment against the model-implied weight (Study B).

Inputs: output/studyC_by_phi<TAG>.csv, output/weight_mapping_bins<TAG>.csv
Output: figures/fig_main9<TAG>.pdf
Usage:  python figure_main9.py [_mm] [phi_B]
"""

import argparse
import hashlib
import json
import os
from pathlib import Path
import numpy as np, pandas as pd
import matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt
from scipy.interpolate import PchipInterpolator
from scipy.optimize import brentq
from config import OUT, FIG, EMP, REFERENCE, RESULTS, ensure_output_dirs

parser = argparse.ArgumentParser(description="Regenerate current Figure 8; --reference uses frozen supplied summaries, not a new simulation.")
parser.add_argument("--reference", action="store_true")
parser.add_argument("--tag", default="_mm")
args = parser.parse_args()
TAG = args.tag
ensure_output_dirs()
input_dir = REFERENCE if args.reference else Path(OUT)
by_path = input_dir / ("studyC_by_phi%s.csv" % TAG)
bins_path = input_dir / ("weight_mapping_bins%s.csv" % TAG if args.reference else "weight_mapping_bins_B.csv")
by = pd.read_csv(by_path); rm = by[by["sample"] == "random re-matching"].sort_values("phi")
bins = pd.read_csv(bins_path)

phi = rm.phi.values; AH = 0.5 - rm.Istar_higher.values; aH = rm.alpha_higher_ccei.values
emp_AH = 0.5 - EMP["Istar_higher"]
pp = np.linspace(phi.min(), phi.max(), 401); fA = PchipInterpolator(phi, AH, extrapolate=False); fW = PchipInterpolator(phi, aH, extrapolate=False)
crossings = [float(brentq(lambda p: fA(p) - emp_AH, lo, hi))
             for lo, hi, a, b in zip(phi[:-1], phi[1:], AH[:-1], AH[1:])
             if (a - emp_AH) * (b - emp_AH) <= 0 and a != b]
crossings = sorted(set(round(p, 12) for p in crossings))
if len(crossings) != 1:
    raise ValueError("Alignment does not identify a unique phi on the simulated grid: %s" % crossings)
phi_star = crossings[0]; w_star = float(fW(phi_star))
fs = 9

fig, ax = plt.subplots(1, 2, figsize=(10, 4.1))
# (a) mapping
ax[0].plot(fA(pp), fW(pp), color="black", lw=1.6)
ax[0].scatter(AH, aH, color="black", s=16, zorder=3)
for p_, x_, y_ in zip(phi, AH, aH):
    if p_ in (0.0, 0.1, 0.2, 0.5, 0.75, 1.0):
        dx, dy = (6, -11) if p_ < 0.75 else (-8, 6)
        ax[0].annotate(r"$\phi=%g$" % p_, (x_, y_), textcoords="offset points", xytext=(dx, dy), fontsize=7.5, ha="left" if p_ < 0.75 else "right")
ax[0].annotate("empirical alignment %.3f\n(Figure 4)" % emp_AH, (emp_AH, w_star), textcoords="offset points", xytext=(10, -22), fontsize=7.5,
               arrowprops=dict(arrowstyle="-", color="0.4", lw=0.7))
ax[0].scatter([emp_AH], [w_star], color="white", edgecolor="black", s=40, marker="D", zorder=4, lw=0.9)
ax[0].set_xlabel(r"mean placebo-adjusted alignment $\frac{1}{2} - I^*_{ig}$ of the higher-CCEI member")
ax[0].set_ylabel("mean collective weight $\\bar\\alpha_H$\nof the higher-CCEI member")
ax[0].set_title("(a) Experimental subjects: alignment and weight as transparency varies", fontsize=fs)
ax[0].set_ylim(0.48, 0.72)
# (b) calibrated population
def pl(samp, meas, style, lab):
    g = bins[(bins["sample"] == samp) & (bins.measure == meas)]
    ax[1].plot(g.a, g.y, style, color="black", lw=1.2, ms=4, label=lab)
pl("B_all", "raw", "o-", r"raw alignment $1-I_{ig}$")
pl("B_all", "adj", "s--", r"placebo-adjusted alignment $\frac{1}{2}-I^*_{ig}$")
ax[1].plot([0, 1], [0, 1], color="gray", lw=0.8, ls="-."); ax[1].set_xlim(0, 1); ax[1].set_ylim(0, 1)
ax[1].set_xlabel(r"model-implied collective weight $\alpha_{ig}$"); ax[1].set_ylabel("alignment of collective choices with member")
ax[1].set_title("(b) Calibrated population: alignment and weight", fontsize=fs)
ax[1].legend(fontsize=7.5, frameon=False, loc="upper left")
name = "fig8_reference" if args.reference else "fig8" + TAG
plt.tight_layout(); plt.savefig(os.path.join(FIG, name + ".pdf"), bbox_inches="tight"); plt.close()
Path(RESULTS, name + "_metadata.json").write_text(json.dumps({
    "source": "frozen supplied summaries; not a fresh simulation" if args.reference else "new simulation summaries",
    "inputs": [{"path": str(p), "sha256": hashlib.sha256(p.read_bytes()).hexdigest()} for p in [by_path, bins_path]],
    "phi": phi_star, "weight_higher_ccei": w_star, "empirical_alignment": emp_AH,
    "interpolation": "PCHIP with a unique bracketed crossing; no extrapolation",
}, indent=2) + "\n")
print("phi* = %.3f, alpha_H = %.3f, empirical alignment %.3f" % (phi_star, w_star, emp_AH))
