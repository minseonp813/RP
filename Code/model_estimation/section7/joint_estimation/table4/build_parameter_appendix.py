"""Build the pooled joint-parameter distributions for the current Section 7 appendix."""

import json
from pathlib import Path
import sys

import matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt
from matplotlib.ticker import PercentFormatter
import numpy as np

DIRECTORY = Path(__file__).resolve().parent
sys.path.insert(0, str(DIRECTORY.parent))
from plot_diagnostics import load_results, summarize_parameters


def main():
    output = DIRECTORY / "appendix"
    output.mkdir(exist_ok=True)
    pairs, members, metadata = load_results()
    summary = summarize_parameters(pairs, members, metadata)
    pooled = summary.loc[summary["sample"] == "pooled"].set_index("parameter")
    pooled.to_csv(output / "parameter_summary.csv")

    plt.rcParams.update({"font.size": 14, "axes.titlesize": 16, "axes.labelsize": 14,
                         "xtick.labelsize": 14, "ytick.labelsize": 14,
                         "pdf.fonttype": 42})
    figure, axes = plt.subplots(1, 3, figsize=(11.5, 3.8))
    specifications = [("rho", members, r"(a) Taste $\widehat\rho$"),
                      ("r", members, r"(b) Precision $\widehat r$"),
                      ("phi", pairs, r"(c) Transparency $\widehat\phi$")]
    validation = {}
    for axis, (parameter, data, title) in zip(axes, specifications):
        row = pooled.loc[parameter]
        lower, upper = metadata[f"{parameter}_bounds"]
        # Clipping is restricted to plotting copies and floating-point roundoff.
        values = data[f"{parameter}_hat"].dropna().clip(lower, upper).to_numpy()
        bins = np.geomspace(lower, upper, 36) if parameter == "r" else np.linspace(
            lower, upper, 21 if parameter == "phi" else 41)
        counts, _ = np.histogram(values, bins=bins)
        assert counts.sum() == int(row.n_reported)
        percentages = 100 * counts / len(data)
        axis.hist(values, bins=bins, weights=np.full(len(values), 100 / len(data)),
                  color="#47758d", edgecolor="white", linewidth=.6)
        for bound in (lower, upper):
            axis.axvline(bound, color="#a84032", linestyle="--", linewidth=1.3)
        if parameter == "r":
            axis.set_xscale("log")
            axis.set_xlim(lower / 1.5, upper * 1.5)
            axis.set_xticks([1e-3, 1e-1, 10, 10000])
            axis.set_xlabel(r"$\widehat r$ (log scale)")
        else:
            padding = .035 if parameter == "phi" else .2
            axis.set_xlim(lower - padding, upper + padding)
            axis.set_xticks([0, .25, .5, .75, 1] if parameter == "phi" else [0, 2, 4, 6, 8, 10])
            axis.set_xlabel(r"$\widehat\phi$" if parameter == "phi" else r"$\widehat\rho$")
        axis.set_ylim(0, max(10, 5 * np.ceil(percentages.max() * 1.12 / 5)))
        axis.yaxis.set_major_formatter(PercentFormatter(xmax=100, decimals=0))
        axis.set_ylabel("Percent")
        axis.set_title(title, pad=10)
        axis.grid(axis="y", color="#e5e5e5", linewidth=.7)
        axis.set_axisbelow(True)
        axis.tick_params(axis="x", which="minor", bottom=False)
        validation[parameter] = {"denominator": len(data), "reported": len(values),
                                 "histogram_count": int(counts.sum()),
                                 "histogram_percent_sum": float(percentages.sum())}
    legend = figure.legend([plt.Line2D([0], [0], color="#a84032", linestyle="--", linewidth=1.3)],
                           ["Estimation bounds"], loc="lower center", frameon=False, fontsize=13)
    figure.subplots_adjust(left=.065, right=.99, bottom=.28, top=.83, wspace=.38)
    figure.savefig(output / "parameter_distributions.pdf", bbox_inches="tight")
    figure.savefig(output / "parameter_distributions.png", dpi=200, bbox_inches="tight")

    # Use one bounding box for all three LaTeX subfigures so their axes align.
    legend.set_visible(False)
    for axis in axes:
        axis.set_title("")
        axis.set_position(axes[0].get_position())
    figure.canvas.draw()
    bounds = figure.get_tightbbox(figure.canvas.get_renderer()).padded(.05)
    for axis in axes:
        axis.set_visible(False)
    for axis, (parameter, _, _) in zip(axes, specifications):
        axis.set_visible(True)
        figure.savefig(output / f"parameter_distributions_{parameter}.pdf", bbox_inches=bounds)
        axis.set_visible(False)
    legend.set_visible(True)
    figure.savefig(output / "parameter_distributions_legend.pdf", bbox_inches="tight", pad_inches=0)
    plt.close(figure)

    labels = {"rho": r"Taste $\widehat\rho$", "r": r"Precision $\widehat r$",
              "phi": r"Transparency $\widehat\phi$"}
    lines = [r"\begin{tabular}{lrrrrrr}", r"\toprule",
             r"Parameter & Reported/all & Mean & SD & Median & Lower (\%) & Upper (\%) \\",
             r"\midrule"]
    for parameter in ("rho", "r", "phi"):
        row = pooled.loc[parameter]
        digits = 2 if parameter == "r" else 3
        lines.append(f"{labels[parameter]} & {int(row.n_reported):,}/{int(row.n_all):,} & "
                     f"{row['mean']:,.{digits}f} & {row['sd']:,.{digits}f} & {row['median']:,.{digits}f} & "
                     f"{row.pct_lower_bound_all:.1f} & {row.pct_upper_bound_all:.1f} " + r"\\")
    lines += [r"\bottomrule", r"\end{tabular}"]
    (output / "parameter_summary.tex").write_text("\n".join(lines) + "\n")
    (output / "validation.json").write_text(json.dumps(validation, indent=2) + "\n")
    print("Built joint-parameter distributions and summary table.")


if __name__ == "__main__":
    main()
