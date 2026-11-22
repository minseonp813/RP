"""
figure_ident3d.py
=================

Main-text Figure 9 (alternative): (a) a three-dimensional mapping between
transparency phi, the mean placebo-adjusted distance of the higher-CCEI
member, and the mean collective weight of the higher-CCEI member, from the
data-based simulation; (b) the coefficients on Higher CCEI_i and on
CCEI_i - CCEI_j in the Table 3 specification against phi.

Inputs: output/studyC_by_phi<TAG>.csv, output/studyC_identified<TAG>.csv
Outputs: figures/fig_ident3d<TAG>.pdf (two panels), figures/fig_ident3d_only<TAG>.pdf
         (panel (a) alone), figures/fig_ident2d<TAG>.pdf (two-dimensional
         alternative to panel (a): weight against distance with phi labelled)
Usage:  python figure_ident3d.py [_mm]
"""

import os, sys
import numpy as np, pandas as pd
import matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt
from mpl_toolkits.mplot3d import Axes3D  # noqa: F401
from scipy.interpolate import PchipInterpolator
from config import OUT, FIG, EMP

TAG = sys.argv[1] if len(sys.argv) > 1 else "_mm"
by = pd.read_csv(os.path.join(OUT, "studyC_by_phi%s.csv" % TAG)); rm = by[by["sample"] == "random re-matching"].sort_values("phi")
ident = pd.read_csv(os.path.join(OUT, "studyC_identified%s.csv" % TAG))
phi = rm.phi.values; IH = rm.Istar_higher.values; aH = rm.alpha_higher_ccei.values
emp_IH = EMP["Istar_higher"]
# smooth curves through the grid points
pp = np.linspace(0, 1, 201)
fI = PchipInterpolator(phi, IH); fA = PchipInterpolator(phi, aH)
# phi at which the simulated mean I* of the higher-CCEI member equals the empirical value
phi_star = float(ident.loc[ident.moment.str.contains("Gap"), "phi"].iloc[0]) if ident.moment.str.contains("Gap").any() else np.nan
# direct match on I*_H itself
try:
    cand = pp[np.argmin(np.abs(fI(pp) - emp_IH))]
except Exception:
    cand = phi_star
phi_IH = float(cand); a_IH = float(fA(phi_IH)); I_IH = float(fI(phi_IH))
fs = 8.5


def draw3d(ax):
    from mpl_toolkits.mplot3d.art3d import Poly3DCollection
    zlo, zhi = 0.48, 0.72
    ylo, yhi = -0.08, 0.0
    xs, ys, zs = pp, fI(pp), fA(pp)
    # curtain between the floor projection (phi, I*, zlo) and the curve (phi, I*, alpha)
    verts = [list(zip(xs, ys, zs)) + list(zip(xs[::-1], ys[::-1], np.full_like(xs, zlo)))]
    ax.add_collection3d(Poly3DCollection(verts, facecolor="0.82", edgecolor="none", alpha=0.55))
    ax.plot(xs, ys, np.full_like(xs, zlo), color="0.45", lw=1.0)                       # floor projection
    ax.plot(xs, ys, zs, color="black", lw=1.8, label="simulated mapping")
    ax.scatter(phi, IH, aH, color="black", s=14, depthshade=False)
    for p_, i_, a_ in zip(phi, IH, aH):
        if p_ in (0.0, 0.25, 0.5, 1.0):
            ax.text(p_, i_, a_ + 0.012, r"$\phi=%g$" % p_, fontsize=6.5, ha="center")
    # empirical level of I*_H on the floor; identified point with drop lines
    ax.plot([0, 1], [emp_IH, emp_IH], [zlo, zlo], color="0.2", lw=1.0, ls="--", label=r"empirical mean $I^*$ (Figure 3)")
    ax.plot([phi_IH, phi_IH], [I_IH, I_IH], [zlo, a_IH], color="black", lw=0.9, ls=":")
    ax.plot([phi_IH, 0.0], [I_IH, I_IH], [a_IH, a_IH], color="black", lw=0.9, ls=":")
    ax.scatter([phi_IH], [I_IH], [a_IH], color="black", s=46, marker="D", depthshade=False)
    ax.text(0.0, I_IH, a_IH + 0.008, r"$\bar\alpha_H=%.2f$" % a_IH, fontsize=7, ha="left")
    ax.set_xlim(0, 1); ax.set_ylim(ylo, yhi); ax.set_zlim(zlo, zhi)
    ax.set_xlabel(r"transparency $\phi$", fontsize=8, labelpad=4)
    ax.set_ylabel(r"mean $I^*_{ig}$, higher-CCEI member", fontsize=8, labelpad=8)
    ax.set_zlabel(r"mean weight $\bar\alpha_H$", fontsize=8, labelpad=4)
    ax.tick_params(labelsize=7)
    ax.view_init(elev=26, azim=-62)
    ax.xaxis.pane.fill = False; ax.yaxis.pane.fill = False; ax.zaxis.pane.fill = False
    ax.grid(True, lw=0.3)


# ---------------- two-panel version
fig = plt.figure(figsize=(10, 4.2))
ax1 = fig.add_subplot(1, 2, 1, projection="3d")
draw3d(ax1); ax1.set_title("(a) Transparency, distance, and collective weight", fontsize=fs, pad=2)
ax1.legend(fontsize=6.5, frameon=False, loc="upper left", bbox_to_anchor=(0.0, 0.98))
ax2 = fig.add_subplot(1, 2, 2)
ax2.plot(rm.phi, rm.beta_higher, "-", color="black", lw=1.4, label=r"on Higher CCEI$_i$")
ax2.plot(rm.phi, rm.beta_diff, "--", color="black", lw=1.4, label=r"on CCEI$_i-$CCEI$_j$")
ax2.axhspan(EMP["beta_higher_col1"], EMP["beta_higher_col3"], color="gray", alpha=0.35, lw=0)
ax2.axhspan(EMP["beta_diff_col4"], EMP["beta_diff_col6"], color="gray", alpha=0.35, lw=0)
ax2.axhline(0, color="gray", lw=0.5, ls=":")
ax2.set_xlabel(r"transparency $\phi$"); ax2.set_ylabel("coefficient"); ax2.set_title("(b) Coefficients in the Table 3 specification", fontsize=fs)
ax2.legend(fontsize=7, frameon=False, loc="lower left")
ax2.set_box_aspect(0.78)
plt.tight_layout(); plt.savefig(os.path.join(FIG, "fig_ident3d%s.pdf" % TAG), bbox_inches="tight"); plt.close()

# ---------------- panel (a) alone
fig = plt.figure(figsize=(6.2, 4.6))
ax = fig.add_subplot(1, 1, 1, projection="3d"); draw3d(ax)
ax.legend(fontsize=7, frameon=False, loc="upper left")
plt.savefig(os.path.join(FIG, "fig_ident3d_only%s.pdf" % TAG), bbox_inches="tight"); plt.close()

# ---------------- two-dimensional alternative: weight against distance, phi labelled
fig, ax = plt.subplots(figsize=(5.2, 3.8))
ax.plot(fI(pp), fA(pp), color="black", lw=1.6)
ax.scatter(IH, aH, color="black", s=14, zorder=3)
for p_, i_, a_ in zip(phi, IH, aH):
    if p_ in (0.0, 0.1, 0.2, 0.3, 0.5, 0.75, 1.0):
        ax.annotate(r"$\phi=%g$" % p_, (i_, a_), textcoords="offset points", xytext=(-6, -11), fontsize=7, ha="right")
ax.axvline(emp_IH, color="0.3", lw=0.9, ls="--", label=r"empirical mean $I^*$ (Figure 3)")
ax.scatter([I_IH], [a_IH], color="black", s=45, marker="D", zorder=4)
ax.axhline(a_IH, color="black", lw=0.7, ls=":")
ax.invert_xaxis()
ax.set_xlabel(r"mean placebo-adjusted distance $I^*_{ig}$ of the higher-CCEI member"); ax.set_ylabel(r"mean collective weight $\bar\alpha_H$")
ax.legend(fontsize=7, frameon=False, loc="lower right")
plt.tight_layout(); plt.savefig(os.path.join(FIG, "fig_ident2d%s.pdf" % TAG)); plt.close()
print("phi at which simulated I*_H equals the empirical value: %.3f; alpha_H = %.3f" % (phi_IH, a_IH))
