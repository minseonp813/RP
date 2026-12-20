"""Summarize fresh Study C simulations with estimator-specific targets.

Two observations per pair, ties assigned to both higher-member indicators,
regressions controlling for M, and pair-clustered covariance follow the
supplied analysis. Interpolation reports only crossings within simulated phi.
"""

import argparse
import json
from pathlib import Path

import numpy as np
import pandas as pd
import statsmodels.formula.api as smf
import matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt

from config import OUT, FIG, TBL, EST, EMP
from study_C_data_based import output_suffix

MED = 0.9806594  # pooled experimental CCEI median used in Section 6


def precision_targets(estimator):
    coefficients = pd.read_csv(Path(EST) / f"table4_coefficients_{estimator}.csv")
    return coefficients.loc[coefficients.x == "higher_r"].set_index("col").loc[[1, 2, 3], "b"].to_numpy()


def to_long(d):
    a = d[["phi", "rep", "t", "ccei_i", "ccei_j", "I_i", "M_i", "alpha", "r_i", "r_j"]].copy()
    a.columns = ["phi", "rep", "t", "c_own", "c_p", "I", "M", "a_own", "r_own", "r_p"]
    a["pair"] = np.arange(len(d))
    b = d[["phi", "rep", "t", "ccei_j", "ccei_i", "I_j", "M_j", "alpha", "r_j", "r_i"]].copy()
    b["alpha"] = 1 - b["alpha"]
    b.columns = a.columns[:-1]
    b["pair"] = np.arange(len(d))
    L = pd.concat([a, b], ignore_index=True)
    L["higher"] = (L.c_own >= L.c_p).astype(int)
    L["diff"] = L.c_own - L.c_p
    L["higher_r"] = (L.r_own >= L.r_p).astype(int)
    L["Istar"] = L.I - L.M
    return L


def regression(L, variable):
    X = np.column_stack([np.ones(len(L)), L[variable], L.M])
    if L.pair.nunique() < 2 or len(L) <= 3 or np.linalg.matrix_rank(X) < 3:
        return np.nan, np.nan, np.nan
    m = smf.ols(f"I ~ {variable} + M", data=L).fit(cov_type="cluster", cov_kwds={"groups": L.pair})
    return m.params[variable], m.bse[variable], m.params["M"]


def summarize(df):
    rows = []
    for (phi, actual), d in df.groupby(["phi", df.rep == 0]):
        L = to_long(d).dropna(subset=["I", "M"])
        b1, s1, rho = regression(L, "higher")
        b2, s2, _ = regression(L, "diff")
        b3, s3, _ = regression(L, "higher_r")
        hi_i, hi_j = d.ccei_i > MED, d.ccei_j > MED
        cat = np.where(hi_i & hi_j, "HH", np.where(hi_i | hi_j, "LH", "LL"))
        sd_I = L.I.std()
        rows.append({"phi": phi, "sample": "actual pairs" if actual else "random re-matching", "n_pairs": len(d),
                     "undefined": d.I_i.isna().mean(),
                     "Istar_higher": L.loc[L.higher == 1, "Istar"].mean(),
                     "Istar_lower": L.loc[L.higher == 0, "Istar"].mean(),
                     "gap": L.loc[L.higher == 0, "Istar"].mean() - L.loc[L.higher == 1, "Istar"].mean(),
                     "beta_higher": b1, "se_higher": s1, "rho_M": rho,
                     "beta_diff": b2, "se_diff": s2, "beta_higher_r": b3, "se_higher_r": s3,
                     "sd_I": sd_I, "sd_Istar": L.Istar.std(), "sd_diff": L["diff"].std(),
                     "beta_diff_std": b2 * L["diff"].std() / sd_I if sd_I > 0 else np.nan,
                     "alpha_higher_ccei": L.loc[L.higher == 1, "a_own"].mean(),
                     "alpha_higher_r": L.loc[L.higher_r == 1, "a_own"].mean(),
                     "p_Istar_neg_higher": (L.loc[L.higher == 1, "Istar"] < 0).mean(),
                     "corr_align_alpha": (0.5 - L.Istar).corr(L.a_own) if L.a_own.nunique() > 1 else np.nan,
                     "corr_align_alpha_raw": (1 - L.I).corr(L.a_own) if L.a_own.nunique() > 1 else np.nan,
                     "ccei_g_mean": d.ccei_g.mean(), "ccei_g_share1": (d.ccei_g >= 1 - 1e-9).mean(),
                     **{"gccei_" + c: d.loc[cat == c, "ccei_g"].mean() for c in ("LL", "LH", "HH")}})
    return pd.DataFrame(rows).sort_values(["sample", "phi"])


def interp_phi(rm, column, target):
    xy = rm[["phi", column]].dropna().sort_values("phi")
    for x, y in xy.itertuples(index=False, name=None):
        if np.isclose(y, target, atol=1e-12, rtol=0):
            return float(x)
    values = list(xy.itertuples(index=False, name=None))
    for (x0, y0), (x1, y1) in zip(values, values[1:]):
        if (y0 - target) * (y1 - target) < 0:
            return x0 + (target - y0) / (y1 - y0) * (x1 - x0)
    return np.nan


def identify(by, estimator):
    rm = by[by["sample"] == "random re-matching"].sort_values("phi")
    targets = [("Higher-CCEI mean I* (Figure 4)", "Istar_higher", EMP["Istar_higher"]),
               ("Gap in I* (Figure 4)", "gap", EMP["Istar_lower"] - EMP["Istar_higher"]),
               ("Higher CCEI, Col (1)", "beta_higher", EMP["beta_higher_col1"]),
               ("Higher CCEI, Col (3)", "beta_higher", EMP["beta_higher_col3"]),
               ("CCEI difference, Col (4)", "beta_diff", EMP["beta_diff_col4"]),
               ("CCEI difference, Col (6)", "beta_diff", EMP["beta_diff_col6"])]
    targets += [(f"Higher precision, Col ({k}) of Table 4 ({estimator.upper()})", "beta_higher_r", target)
                for k, target in enumerate(precision_targets(estimator), 1)]
    rows = []
    for label, col, target in targets:
        ph = interp_phi(rm, col, target)
        row = {"moment": label, "empirical": target, "phi": ph, "estimator": estimator,
               "matched": bool(np.isfinite(ph))}
        for column in ("alpha_higher_ccei", "alpha_higher_r"):
            valid = rm[["phi", column]].dropna()
            row[column] = (float(np.interp(ph, valid.phi, valid[column]))
                           if np.isfinite(ph) and len(valid) and valid.phi.min() <= ph <= valid.phi.max() else np.nan)
        rows.append(row)
    return pd.DataFrame(rows)


def write_tables(by, ident, estimator, suffix):
    f3 = lambda x: "" if pd.isna(x) else f"{x:.3f}"
    lines = [r"\begin{tabular}{lcccccccccc}", r"\toprule \hline",
             r"$\phi$ & $\bar I^*_{H}$ & $\bar I^*_{L}$ & $\beta_{\mathrm{Higher}}$ & $\beta_{\mathrm{Diff}}$ & $\beta_{\mathrm{Higher}\ \hat r}$ & $\rho_M$ & SD($I$) & $\bar\alpha_H$ & $\bar\alpha_{\hat r}$ & CCEI$_g$ \\ \midrule"]
    for sample in ("random re-matching", "actual pairs"):
        lines.append(r"\multicolumn{11}{l}{\emph{%s}} \\" % sample.capitalize())
        for r in by[by["sample"] == sample].itertuples(index=False):
            vals = [f"{r.phi:.2f}", f3(r.Istar_higher), f3(r.Istar_lower),
                    f"{f3(r.beta_higher)} ({f3(r.se_higher)})", f"{f3(r.beta_diff)} ({f3(r.se_diff)})",
                    f"{f3(r.beta_higher_r)} ({f3(r.se_higher_r)})", f3(r.rho_M), f3(r.sd_I),
                    f3(r.alpha_higher_ccei), f3(r.alpha_higher_r), f3(r.ccei_g_mean)]
            lines.append(" & ".join(vals) + r" \\")
    lo, hi = min(precision_targets(estimator)), max(precision_targets(estimator))
    lines += [r"\midrule", " & ".join(["Empirical", f3(EMP["Istar_higher"]), f3(EMP["Istar_lower"]),
               f'{EMP["beta_higher_col1"]:.3f} to {EMP["beta_higher_col3"]:.3f}',
               f'{EMP["beta_diff_col4"]:.3f} to {EMP["beta_diff_col6"]:.3f}',
               f"{lo:.3f} to {hi:.3f}", "0.86 to 0.94", "0.32", "", "", "0.924"]) + r" \\",
              r"\hline \bottomrule", r"\end{tabular}"]
    (Path(TBL) / f"tab_studyC_by_phi{suffix}.tex").write_text("\n".join(lines) + "\n")
    lines = [r"\begin{tabular}{lcccc}", r"\toprule \hline",
             r"Matched moment & Empirical value & Implied $\phi$ & $\bar\alpha_H$ & $\bar\alpha_{\hat r}$ \\ \midrule"]
    for r in ident.itertuples(index=False):
        lines.append(" & ".join([r.moment.replace("I*", "$I^*$"), f3(r.empirical),
                                 f3(r.phi) if r.matched else "n.a.", f3(r.alpha_higher_ccei), f3(r.alpha_higher_r)]) + r" \\")
    lines += [r"\hline \bottomrule", r"\end{tabular}"]
    (Path(TBL) / f"tab_studyC_ident{suffix}.tex").write_text("\n".join(lines) + "\n")


def slope(L, adjusted=False):
    if len(L) < 2 or L.a_own.nunique() < 2:
        return np.nan
    return float(np.polyfit(L.a_own, 0.5 - L.Istar if adjusted else 1 - L.I, 1)[0])


def binned(L, adjusted=False):
    L = L.copy()
    L["bin"] = pd.cut(L.a_own, np.linspace(0, 1, 11), include_lowest=True)
    L["alignment"] = 0.5 - L.Istar if adjusted else 1 - L.I
    return L.groupby("bin", observed=True).agg(a=("a_own", "mean"), y=("alignment", "mean"))


def make_figures(df, by, ident, estimator, suffix):
    rm = by[by["sample"] == "random re-matching"].sort_values("phi")
    if rm.empty:
        return
    fig, ax = plt.subplots(1, 3, figsize=(12.5, 3.6))
    for col, style, label in (("Istar_lower", "-", "lower CCEI"), ("Istar_higher", "--", "higher CCEI")):
        ax[0].plot(rm.phi, rm[col], style, color="black", label=label)
        ax[0].axhline(EMP[col], color="gray", ls=style, lw=0.8)
    for col, style, label in (("beta_higher", "-", "higher CCEI"), ("beta_diff", "--", "CCEI difference"),
                              ("beta_higher_r", ":", "higher precision")):
        ax[1].plot(rm.phi, rm[col], style, color="black", label=label)
    ax[1].axhspan(EMP["beta_higher_col1"], EMP["beta_higher_col3"], color="gray", alpha=0.2)
    ax[1].axhspan(EMP["beta_diff_col4"], EMP["beta_diff_col6"], color="gray", alpha=0.2)
    ax[1].axhspan(min(precision_targets(estimator)), max(precision_targets(estimator)), color="gray", alpha=0.2)
    for col, style, label in (("alpha_higher_ccei", "-", "higher CCEI"), ("alpha_higher_r", "--", "higher precision")):
        ax[2].plot(rm.phi, rm[col], style, color="black", label=label)
    ok = ident.phi.dropna()
    if len(ok):
        ax[2].axvspan(ok.min(), ok.max(), color="gray", alpha=0.2)
    ax[2].axhline(2 / 3, color="gray", lw=0.8)
    for a, title, ylabel in zip(ax, ("(a) Placebo-adjusted distance", "(b) Regression coefficients", "(c) Mean collective weight"),
                                (r"mean $I^*$", "coefficient", "mean weight")):
        a.set(xlabel=r"transparency $\phi$", ylabel=ylabel, title=title)
        a.legend(fontsize=7, frameon=False)
    fig.tight_layout()
    fig.savefig(Path(FIG) / f"fig_C_main{suffix}.pdf")
    plt.close(fig)
    target = ident.loc[ident.moment == "Higher-CCEI mean I* (Figure 4)", "phi"].iloc[0]
    selected = []
    if np.isfinite(target):
        selected.append((float(rm.phi.iloc[np.argmin(np.abs(rm.phi.to_numpy() - target))]), "nearest matched phi"))
    for ph in (0.25, 1.0):
        if np.isclose(rm.phi, ph).any() and not any(np.isclose(ph, p) for p, _ in selected):
            selected.append((ph, "simulated phi"))
    if not selected:
        return
    slopes = []
    for adjusted in (False, True):
        fig, axes = plt.subplots(1, len(selected), figsize=(4.5 * len(selected), 3.6), squeeze=False)
        for ax, (ph, label) in zip(axes[0], selected):
            L = to_long(df[np.isclose(df.phi, ph) & (df.rep > 0)]).dropna(subset=["I", "M"])
            interior = (L.r_own < 9000) & (L.r_p < 9000) & (L.r_own > 0.002) & (L.r_p > 0.002)
            for g, style, lab in ((binned(L, adjusted), "o-", "all pairs"),
                                  (binned(L[interior], adjusted), "s--", "both precisions interior")):
                ax.plot(g.a, g.y, style, color="black", label=lab)
            ax.plot([0, 1], [0, 1], color="gray", ls="-.", lw=0.8)
            ax.set(xlim=(0, 1), ylim=(0, 1), xlabel=r"model-implied weight $\alpha$", ylabel="adjusted alignment" if adjusted else "raw alignment",
                   title=f"{label}: {ph:.2f}")
            ax.legend(fontsize=7, frameon=False)
            if not adjusted:
                slopes.append({"phi": ph, "slope_raw_all": slope(L), "slope_raw_interior": slope(L[interior]),
                               "slope_adj_all": slope(L, True), "slope_adj_interior": slope(L[interior], True),
                               "share_interior": interior.mean()})
        fig.tight_layout()
        fig.savefig(Path(FIG) / f'fig_C_weight{"_adj" if adjusted else ""}{suffix}.pdf')
        plt.close(fig)
    pd.DataFrame(slopes).to_csv(Path(OUT) / f"studyC_slopes{suffix}.csv", index=False)


def main(argv=None):
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--estimator", choices=("mm", "mle"), default="mm")
    parser.add_argument("--mode", choices=("base", "fullrg"), default="base")
    parser.add_argument("--smoke", action="store_true")
    parser.add_argument("--input", type=Path, help="Explicit fresh pair CSV; no archived/fresh merging is performed.")
    args = parser.parse_args(argv)
    suffix = output_suffix(args.estimator, args.mode, args.smoke)
    source = args.input or Path(OUT) / f"studyC_pairs{suffix}.csv"
    metadata_path = source.with_suffix(".json")
    metadata = json.loads(metadata_path.read_text())
    if metadata["arguments"]["estimator"] != args.estimator or metadata["arguments"]["mode"] != args.mode:
        parser.error("Simulation metadata does not match --estimator/--mode.")
    if (metadata["arguments"]["max_pairs"] is not None) != args.smoke:
        parser.error("Limited simulations require --smoke; full simulations must omit it.")
    for directory in (OUT, FIG, TBL):
        Path(directory).mkdir(parents=True, exist_ok=True)
    df = pd.read_csv(source)
    by = summarize(df)
    ident = identify(by, args.estimator)
    by.to_csv(Path(OUT) / f"studyC_by_phi{suffix}.csv", index=False)
    ident.to_csv(Path(OUT) / f"studyC_identified{suffix}.csv", index=False)
    write_tables(by, ident, args.estimator, suffix)
    make_figures(df, by, ident, args.estimator, suffix)
    (Path(OUT) / f"studyC_analysis{suffix}.json").write_text(json.dumps({"source": str(source), "simulation": metadata,
        "precision_targets": precision_targets(args.estimator).tolist(), "alignment_target": EMP["Istar_higher"],
        "interpolation": "first observed crossing; no extrapolation", "regressions": "I on indicator/difference and M; pair-clustered covariance"}, indent=2) + "\n")
    print(by.round(3).to_string(index=False))
    print(ident.round(3).to_string(index=False))


if __name__ == "__main__":
    main()
