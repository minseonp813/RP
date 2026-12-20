"""Compare conditional pair-wave phi estimates with fixed MM or MLE members."""

import hashlib
import json
from pathlib import Path

import matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt
from matplotlib.ticker import MaxNLocator, PercentFormatter
import numpy as np
import pandas as pd


DIRECTORY = Path(__file__).resolve().parent
CODE = DIRECTORY.parents[1]
RESULTS = CODE / "results/section7/pair_phi"
OUTPUT = DIRECTORY / "pair_phi"
METHODS = {"mm": "NLLS/MM members", "mle": "Joint MLE members"}
FLAGS = [
    "exact_equal_precision", "profile_flat", "lower_bound", "upper_bound",
    "lr_includes_zero", "lr_includes_one", "lr_full_support",
]


def load_results(method):
    directory = RESULTS / method
    metadata = json.loads((directory / "fit_metadata.json").read_text())
    assert metadata["estimator"] == method
    frames = []
    for filename in ("pair_phi_estimates.csv", "phi_loglik_grid.csv"):
        path = directory / filename
        assert hashlib.sha256(path.read_bytes()).hexdigest() == metadata["output_sha256"][filename]
        types = {"group_id": str}
        if filename == "pair_phi_estimates.csv":
            types.update({"id_i": str, "id_j": str})
            types.update({flag: "boolean" for flag in FLAGS})
        frame = pd.read_csv(path, dtype=types)
        assert not frame.duplicated(["group_id", "t"]).any()
        frames.append(frame.set_index(["group_id", "t"]).sort_index())
    estimates, grid = frames
    assert len(estimates) == 1304 and estimates.index.equals(grid.index)
    assert estimates.index.get_level_values("t").value_counts().to_dict() == {0.0: 652, 1.0: 652}
    assert estimates.index.get_level_values("group_id").nunique() == 652
    assert not estimates[FLAGS].isna().any().any()
    assert estimates.phi_hat.isna().equals(estimates.profile_flat.astype(bool))
    assert estimates.loc[~estimates.profile_flat, "phi_hat"].between(0, 1).all()
    assert not (estimates.exact_equal_precision & ~estimates.profile_flat).any()
    columns = sorted(grid.columns, key=lambda name: float(name.removeprefix("phi_")))
    phis = np.array([float(name.removeprefix("phi_")) for name in columns])
    assert len(phis) == 201 and np.allclose(phis, np.linspace(0, 1, 201))
    grid = grid[columns]
    assert np.isfinite(grid.to_numpy()).all()
    assert (grid.max(axis=1) <= estimates.loglik_max + 1e-7).all()
    return estimates, grid, phis, metadata


def summarize(results):
    rows = []
    for method, (data, _, _, _) in results.items():
        for sample, subset in [
            ("pooled", data),
            ("baseline", data.loc[data.index.get_level_values("t") == 0]),
            ("endline", data.loc[data.index.get_level_values("t") == 1]),
        ]:
            nonflat = ~subset.profile_flat
            count = int(nonflat.sum())
            row = {"method": method, "sample": sample, "n_all": len(subset),
                   "n_nonflat": count, "pct_nonflat_all": 100 * count / len(subset)}
            for label, flags in [
                ("flat", subset.profile_flat),
                ("exact_equal_precision", subset.exact_equal_precision),
                ("numerically_flat_only", subset.profile_flat & ~subset.exact_equal_precision),
                ("lower_bound", subset.lower_bound & nonflat),
                ("upper_bound", subset.upper_bound & nonflat),
                ("lr_full_support", subset.lr_full_support),
            ]:
                total = int(flags.sum())
                row[f"n_{label}"] = total
                row[f"pct_{label}_all"] = 100 * total / len(subset)
                if label in ("lower_bound", "upper_bound"):
                    row[f"pct_{label}_nonflat"] = 100 * total / count if count else np.nan
            row["median_phi_nonflat"] = subset.loc[nonflat, "phi_hat"].median()
            for width in ("span", "measure"):
                column = f"lr_support_{width}"
                row[f"median_{column}_all"] = subset[column].median()
                row[f"median_{column}_nonflat"] = subset.loc[nonflat, column].median()
            row["n_lr_disconnected_nonflat"] = int((nonflat & (subset.lr_support_n_components > 1)).sum())
            rows.append(row)
    return pd.DataFrame(rows)


def comparison_frame(results):
    mm, mle = (results[method][0].reset_index() for method in METHODS)
    comparison = mm.merge(mle, on=["group_id", "t"], suffixes=("_mm", "_mle"), validate="one_to_one")
    assert len(comparison) == 1304
    for member in ("id_i", "id_j"):
        assert comparison[f"{member}_mm"].equals(comparison[f"{member}_mle"])
    comparison["both_nonflat"] = ~comparison.profile_flat_mm & ~comparison.profile_flat_mle
    comparison["phi_mle_minus_mm"] = comparison.phi_hat_mle - comparison.phi_hat_mm
    return comparison


def save_figure(figure, stem):
    figure.savefig(OUTPUT / f"{stem}.pdf")
    figure.savefig(OUTPUT / f"{stem}.png", dpi=180)
    plt.close(figure)


def plot_distributions(results, summary):
    figure, axes = plt.subplots(1, 2, figsize=(12.6, 5.8), sharex=True, sharey=True)
    edges = np.linspace(0, 1, 21)
    maximum = 0
    for axis, (method, title) in zip(axes, METHODS.items()):
        data = results[method][0]
        row = summary.loc[(summary.method == method) & (summary["sample"] == "pooled")].iloc[0]
        values = data.phi_hat.dropna().to_numpy()
        counts, _ = np.histogram(values, bins=edges)
        assert counts.sum() == row.n_nonflat
        maximum = max(maximum, 100 * counts.max() / len(data))
        axis.hist(values, bins=edges, weights=np.full(len(values), 100 / len(data)),
                  color="#47758d", edgecolor="white", linewidth=.45)
        for bound in (0, 1):
            axis.axvline(bound, color="#b33939", linestyle="--", linewidth=1.3)
        for side, x, alignment in [("lower", .055, "left"), ("upper", .945, "right")]:
            axis.text(x, .97,
                      rf"$\phi={0 if side == 'lower' else 1}$: "
                      f"{int(row[f'n_{side}_bound']):,} ({row[f'pct_{side}_bound_all']:.1f}% of all)",
                      transform=axis.transAxes, ha=alignment, va="top", fontsize=8.5, color="#a72f2f")
        median = f"{row.median_phi_nonflat:.3f}" if row.n_nonflat else "undefined"
        axis.text(.5, .73,
                  f"Nonflat: {int(row.n_nonflat):,} | Flat omitted: {int(row.n_flat):,} "
                  f"({row.pct_flat_all:.1f}%)\nMedian among nonflat = {median}\n"
                  f"Full LR support: {int(row.n_lr_full_support):,} ({row.pct_lr_full_support_all:.1f}%)",
                  transform=axis.transAxes, ha="center", va="top", fontsize=9,
                  bbox={"facecolor": "white", "edgecolor": "none", "alpha": .9})
        axis.set_title(title, pad=12)
        axis.set_xlabel(r"Conditional estimate $\widehat{\phi}_g$")
        axis.set_xlim(-.035, 1.035)
        axis.yaxis.set_major_formatter(PercentFormatter(xmax=100, decimals=0))
        axis.yaxis.set_major_locator(MaxNLocator(nbins=6, steps=[1, 2, 5, 10], integer=True))
        axis.grid(axis="y", color="#e8e8e8", linewidth=.7)
        axis.set_axisbelow(True)
    axes[0].set_ylim(0, max(20, 1.45 * maximum))
    axes[0].set_ylabel("Percent of all pair-waves")
    figure.suptitle("Pair-wave transparency estimates with fixed individual parameters", fontsize=15, y=.97)
    figure.text(.5, .91, "1,304 pair-waves per method | 652 pairs, two waves | 18 collective choices per pair-wave",
                ha="center", fontsize=10, color="#444444")
    figure.text(.07, .075, "Flat profiles have no reported point estimate and are omitted from bars; each histogram uses all 1,304 pair-waves as its denominator.",
                fontsize=8.5, color="#444444")
    figure.text(.07, .035, r"Dashed red lines mark $\phi=0$ and $\phi=1$. Both the preference weight and collective precision follow the full model.",
                fontsize=9, color="#444444")
    figure.subplots_adjust(left=.07, right=.98, bottom=.22, top=.81, wspace=.12)
    save_figure(figure, "phi_distributions")


def select_example(data, category):
    if category == "flat":
        candidates = data.loc[data.exact_equal_precision]
        if candidates.empty:
            candidates = data.loc[data.profile_flat]
    elif category == "interior":
        candidates = data.loc[~data.profile_flat & ~data.lower_bound & ~data.upper_bound]
    else:
        candidates = data.loc[~data.profile_flat & (data.lower_bound | data.upper_bound)]
    if candidates.empty:
        return None
    ordered = candidates.sort_values("lr_support_measure", kind="stable")
    return ordered.iloc[len(ordered) // 2]


def plot_examples(results):
    figure, axes = plt.subplots(2, 3, figsize=(13.5, 8))
    for row_number, (method, title) in enumerate(METHODS.items()):
        data, grid, phis, metadata = results[method]
        drop = metadata["lr_cutoff"] / 2
        for column, category in enumerate(("flat", "interior", "boundary")):
            axis = axes[row_number, column]
            row = select_example(data, category)
            if row is None:
                axis.text(.5, .5, f"No {category} profile", ha="center", transform=axis.transAxes)
                axis.set_title(f"{title}: {category}")
                axis.set_xlim(0, 1)
                continue
            relative = grid.loc[row.name].to_numpy() - row.loglik_max
            for lower, upper in json.loads(row.lr_support_components):
                axis.axvspan(lower, upper, color="#47758d", alpha=.08)
            axis.plot(phis, relative, color="#47758d", linewidth=1.6)
            axis.axhline(-drop, color="#b33939", linestyle="--", linewidth=1.1)
            if not row.profile_flat:
                axis.plot(row.phi_hat, 0, marker="o", color="#222222", markersize=4)
            label = ("exact flat" if row.exact_equal_precision else "numerically flat") if category == "flat" else category
            axis.set_title(f"{title}: {label}", fontsize=11)
            group, wave = row.name
            estimate = "undefined" if row.profile_flat else f"{row.phi_hat:.3f}"
            axis.text(.03, .06, f"Pair {group}, {'baseline' if wave == 0 else 'endline'}\n"
                      rf"$\widehat{{\phi}}$ = {estimate}; LR support length = {row.lr_support_measure:.3f}",
                      transform=axis.transAxes, fontsize=8, va="bottom",
                      bbox={"facecolor": "white", "edgecolor": "none", "alpha": .85})
            axis.set_ylim(min(float(relative.min()) - .15, -1.2 * drop), .25)
            axis.set_xlim(0, 1)
            axis.set_xlabel(r"Transparency $\phi$")
            if column == 0:
                axis.set_ylabel(r"Log likelihood minus fitted maximum")
            axis.grid(color="#e8e8e8", linewidth=.6)
            axis.set_axisbelow(True)
    figure.suptitle("Conditional pair-wave likelihood profiles", fontsize=16, y=.98)
    figure.text(.06, .065, r"Dashed red: log-likelihood drop 1.9207 ($2\Delta\ell=3.8415$). Shading: conditional LR support; dot: refined point estimate.",
                fontsize=9, color="#444444")
    figure.text(.06, .025, "Illustrative pair-waves; individual parameters fixed; 18 collective choices each. LR support sets are not bootstrapped confidence intervals.",
                fontsize=9, color="#444444")
    figure.subplots_adjust(left=.06, right=.98, bottom=.15, top=.91, wspace=.25, hspace=.45)
    save_figure(figure, "likelihood_examples")


def write_readme(results, summary, comparison):
    lines = [
        "# Pair-wave transparency diagnostics", "",
        "Both methods estimate phi by conditional maximum likelihood of actual collective choices. "
        "MM and MLE identify the fixed individual-parameter input, not a different collective estimator. "
        "The full model imposes both the preference weight and collective precision as functions of phi; group noise is not freely estimated.", "",
        "Each method uses 1,304 pair-waves: 652 pairs observed twice, with 18 collective choices per pair-wave. "
        "There is no restriction to the smaller revealed-preference-distance regression sample.", "",
        "## Pooled results", "",
        "| Fixed member estimates | Flat | Exact equal precision | phi = 0 | phi = 1 | Median phi, nonflat | Median LR span, nonflat |",
        "|---|---:|---:|---:|---:|---:|---:|",
    ]
    for method, title in METHODS.items():
        row = summary.loc[(summary.method == method) & (summary["sample"] == "pooled")].iloc[0]
        lines.append(f"| {title} | {int(row.n_flat)} ({row.pct_flat_all:.1f}%) | "
                     f"{int(row.n_exact_equal_precision)} | {int(row.n_lower_bound)} | {int(row.n_upper_bound)} | "
                     f"{row.median_phi_nonflat:.3f} | {row.median_lr_support_span_nonflat:.3f} |")
    common = comparison.loc[comparison.both_nonflat]
    lines.extend([
        "", "Boundary and flat percentages use all 1,304 pair-waves. The CSV also reports "
        "boundary percentages among nonflat profiles, separate waves, LR support span and total support length.", "",
        f"Both methods have nonflat profiles in {len(common):,} pair-waves. "
        f"The median absolute point-estimate difference among these is {common.phi_mle_minus_mm.abs().median():.3f}.", "",
        "## Files", "",
        "- [Summary statistics](summary.csv): pooled, baseline, and endline counts and medians for each method.",
        "- [Matched comparison](phi_comparison.csv): one row per pair-wave, with both methods' parameters, flags, support sets, and their point-estimate difference.",
        "- [Distribution PDF](phi_distributions.pdf) and [PNG](phi_distributions.png): common bins and scales. "
        "Flat cases are omitted from bars, while weights retain the all-pair denominator; the plotted percentages therefore sum to less than 100% when flat cases exist.",
        "- [Likelihood examples PDF](likelihood_examples.pdf) and [PNG](likelihood_examples.png): "
        "one flat, interior, and boundary example per method, where available. Exact flat cases are preferred; "
        "within a category, the median support-length case is selected deterministically.",
        "- [Plotting script](../plot_pair_phi.py). Run from Code: `python section7/diagnostics/plot_pair_phi.py`.", "",
        "## Interpretation", "",
        "Equal individual precisions make the full-model likelihood independent of phi. "
        "Numerically flat profiles are also left without a point estimate. Neither kind of flat case is assigned an arbitrary zero. "
        "Boundary estimates and broad likelihood profiles should not be read as precisely measured individual transparency.", "",
        "The conditional LR support set uses the chi-squared-one reference cutoff 3.841458820694124 "
        "(a log-likelihood drop of 1.920729410347062). It may have disconnected components. "
        "Span means the outermost endpoints' difference; total support length sums the components. "
        "These are asymptotic-reference support sets, not bootstrapped confidence intervals. "
        "There are only 18 choices per pair-wave, and individual tastes and precisions are held fixed: first-stage uncertainty is omitted.", "",
        "The empirical histogram is a distribution of fitted conditional estimates, including boundaries and weak profiles; "
        "it is not an estimated population distribution of latent transparency.", "",
        "## Input provenance", "",
    ])
    for method in METHODS:
        metadata = results[method][3]
        lines.extend([
            f"### {METHODS[method]}", "",
            f"- Fixed member source: `{metadata['member_source']}`.",
            f"- Member SHA-256: `{metadata['member_sha256']}`.",
            f"- [Fit metadata](../../../results/section7/pair_phi/{method}/fit_metadata.json).",
            f"- [Pair estimates](../../../results/section7/pair_phi/{method}/pair_phi_estimates.csv) and "
            f"[likelihood grid](../../../results/section7/pair_phi/{method}/phi_loglik_grid.csv).", "",
        ])
    (OUTPUT / "README.md").write_text("\n".join(lines))


def main():
    results = {method: load_results(method) for method in METHODS}
    for _, _, _, metadata in results.values():
        assert np.isclose(metadata["lr_cutoff"], 3.841458820694124)
    OUTPUT.mkdir(parents=True, exist_ok=True)
    plt.rcParams.update({
        "font.size": 10, "axes.titlesize": 12, "axes.labelsize": 11,
        "axes.spines.top": False, "axes.spines.right": False,
        "pdf.fonttype": 42, "ps.fonttype": 42,
    })
    summary = summarize(results)
    comparison = comparison_frame(results)
    summary.to_csv(OUTPUT / "summary.csv", index=False, float_format="%.12g")
    comparison.to_csv(OUTPUT / "phi_comparison.csv", index=False)
    plot_distributions(results, summary)
    plot_examples(results)
    write_readme(results, summary, comparison)
    print(summary.to_string(index=False))
    print(f"Saved pair-wave diagnostics: {OUTPUT}")


if __name__ == "__main__":
    main()
