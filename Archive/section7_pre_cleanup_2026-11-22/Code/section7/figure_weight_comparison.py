"""Bin alignment against collective weights for Study B and, optionally, C.

--b-only writes weight_mapping_bins_B.csv and weight_mapping_slopes_B.csv
without requiring any Study C results. Both measures retain the supplied
10 equal-width bins, minimum 20 observations, and member-level OLS slopes.
"""

import argparse
import hashlib
import json
from pathlib import Path

import numpy as np
import pandas as pd
import matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt
from config import OUT, FIG


def to_long(d):
    a = pd.DataFrame({"a_own": d.alpha, "I": d.I_i, "M": d.M_i, "r_own": d.r_i, "r_p": d.r_j, "r_g": d.r_g})
    b = pd.DataFrame({"a_own": 1 - d.alpha, "I": d.I_j, "M": d.M_j, "r_own": d.r_j, "r_p": d.r_i, "r_g": d.r_g})
    L = pd.concat([a, b], ignore_index=True).dropna(subset=["I"])
    L["raw"] = 1 - L.I
    L["adj"] = 0.5 - (L.I - L.M)
    return L


def binned(L, col):
    L = L.copy()
    L["bin"] = pd.cut(L.a_own, bins=np.linspace(0, 1, 11), include_lowest=True)
    g = L.groupby("bin", observed=True).agg(a=("a_own", "mean"), y=(col, "mean"),
            se=(col, lambda s: s.std() / np.sqrt(len(s))), n=(col, "size"))
    return g[g.n >= 20]


def record(name, L, bins, slopes):
    for col in ("raw", "adj"):
        g = binned(L, col)
        g["sample"], g["measure"] = name, col
        bins.append(g.reset_index(drop=True))
        slope = float(np.polyfit(L.a_own, L[col], 1)[0]) if len(L) > 1 and L.a_own.nunique() > 1 else np.nan
        slopes.append({"sample": name, "measure": col, "slope": slope, "n": len(L)})


def plot_measure(ax, L, measure, style, label):
    g = binned(L, measure)
    ax.plot(g.a, g.y, style, color="black", lw=1.2, ms=4, label=label)


def format_axis(ax, title):
    ax.plot([0, 1], [0, 1], color="gray", lw=0.8, ls="-.")
    ax.set(xlim=(0, 1), ylim=(0, 1), xlabel=r"model-implied collective weight $\alpha_{ig}$", title=title)
    ax.legend(fontsize=7, frameon=False, loc="upper left")


def read_fresh(path):
    metadata = json.loads(path.with_suffix(".json").read_text())
    return pd.read_csv(path), metadata


def main(argv=None):
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--b-only", action="store_true")
    parser.add_argument("--phi-b", type=float, default=0.5)
    parser.add_argument("--phi-c", type=float, default=0.25)
    parser.add_argument("--tag", default="_mm", choices=("_mm", "_mle"))
    parser.add_argument("--r-g-min", type=float, default=0)
    parser.add_argument("--r-m-min", type=float, default=3)
    parser.add_argument("--smoke", action="store_true")
    args = parser.parse_args(argv)
    smoke = "_smoke" if args.smoke else ""
    bpath = Path(OUT) / f"studyB_pairs{smoke}.csv"
    B, bmeta = read_fresh(bpath)
    LB = to_long(B[np.isclose(B.phi, args.phi_b)])
    if LB.empty:
        parser.error("No defined Study B distances at --phi-b.")
    bins, slopes = [], []
    sources = {str(bpath): {"metadata": bmeta, "sha256": hashlib.sha256(bpath.read_bytes()).hexdigest()}}
    record("B_all", LB, bins, slopes)
    Path(FIG).mkdir(parents=True, exist_ok=True)
    if args.b_only:
        suffix = "_B" + smoke
        fig, ax = plt.subplots(figsize=(4.8, 3.7))
        plot_measure(ax, LB, "raw", "o-", r"raw alignment $1-I_{ig}$")
        plot_measure(ax, LB, "adj", "s--", r"adjusted alignment $\frac{1}{2}-I^*_{ig}$")
        format_axis(ax, rf"Calibrated population, $\phi={args.phi_b:g}$")
        ax.set_ylabel("alignment of collective choices with member")
        fig.tight_layout()
        fig.savefig(Path(FIG) / f"fig_weight{suffix}.pdf")
        plt.close(fig)
    else:
        suffix = args.tag + smoke
        cpath = Path(OUT) / f"studyC_pairs{suffix}.csv"
        C, cmeta = read_fresh(cpath)
        if cmeta["arguments"]["estimator"] != args.tag[1:]:
            parser.error("Study C metadata disagrees with --tag.")
        sources[str(cpath)] = {"metadata": cmeta, "sha256": hashlib.sha256(cpath.read_bytes()).hexdigest()}
        LC = to_long(C[np.isclose(C.phi, args.phi_c) & (C.rep > 0)])
        if LC.empty:
            parser.error("No defined Study C random-matching distances at --phi-c.")
        informative = (LC.r_g >= args.r_g_min) & (np.minimum(LC.r_own, LC.r_p) >= args.r_m_min)
        for name, L in (("C_all", LC), ("C_informative", LC[informative]), ("C_uninformative", LC[~informative])):
            record(name, L, bins, slopes)
        fig, axes = plt.subplots(1, 2, figsize=(9, 3.7), sharey=True)
        for ax, L, title in ((axes[0], LC, rf"Experimental subjects, $\phi={args.phi_c:g}$"),
                              (axes[1], LB, rf"Calibrated population, $\phi={args.phi_b:g}$")):
            plot_measure(ax, L, "raw", "o-", r"$1-I_{ig}$")
            plot_measure(ax, L, "adj", "s--", r"$\frac{1}{2}-I^*_{ig}$")
            if ax is axes[0]:
                plot_measure(ax, LC[informative], "adj", "^-", f"informative pairs ({informative.mean():.0%})")
            format_axis(ax, title)
        axes[0].set_ylabel("alignment of collective choices with member")
        fig.tight_layout()
        fig.savefig(Path(FIG) / f"fig_weight_compare{suffix}.pdf")
        plt.close(fig)
        fr = Path(OUT) / f"studyC_pairs_fullrg{suffix}.csv"
        if fr.exists():
            F, fmeta = read_fresh(fr)
            LF = to_long(F[np.isclose(F.phi, args.phi_c) & (F.rep > 0)])
            sources[str(fr)] = {"metadata": fmeta, "sha256": hashlib.sha256(fr.read_bytes()).hexdigest()}
            record("C_fullrg", LF, bins, slopes)
            fig, axes = plt.subplots(1, 2, figsize=(9, 3.7), sharey=True)
            plot_measure(axes[0], LC, "raw", "o-", "raw, all pairs")
            plot_measure(axes[0], LC, "adj", "s--", "adjusted, all pairs")
            plot_measure(axes[0], LC[informative], "adj", "^-", "adjusted, informative")
            plot_measure(axes[0], LC[~informative], "adj", "v:", "adjusted, uninformative")
            plot_measure(axes[1], LF, "raw", "o-", "raw")
            plot_measure(axes[1], LF, "adj", "s--", "adjusted")
            format_axis(axes[0], rf"Experimental subjects, $\phi={args.phi_c:g}$")
            format_axis(axes[1], r"Counterfactual: $r_g=r_i+r_j$")
            axes[0].set_ylabel("alignment of collective choices with member")
            fig.tight_layout()
            fig.savefig(Path(FIG) / f"fig_weight_diagnostics{suffix}.pdf")
            plt.close(fig)
    bin_frame, slope_frame = pd.concat(bins, ignore_index=True), pd.DataFrame(slopes)
    bin_frame.to_csv(Path(OUT) / f"weight_mapping_bins{suffix}.csv", index=False)
    slope_frame.to_csv(Path(OUT) / f"weight_mapping_slopes{suffix}.csv", index=False)
    (Path(OUT) / f"weight_mapping{suffix}.json").write_text(json.dumps({"arguments": vars(args), "sources": sources,
         "binning": "10 equal-width alpha bins; minimum 20 member observations", "slope": "OLS on member observations"}, indent=2) + "\n")
    print(slope_frame.round(6).to_string(index=False))
    print(bin_frame.round(6).to_string(index=False))


if __name__ == "__main__":
    main()
