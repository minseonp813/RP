"""Summarize and plot individual estimates from NLLS/MM or joint MLE."""

import argparse
import hashlib
import json
from pathlib import Path
import sys

import matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt
from matplotlib.ticker import MaxNLocator, PercentFormatter
import numpy as np
import pandas as pd

DIRECTORY = Path(__file__).resolve().parent
CODE = DIRECTORY.parents[1]
sys.path.insert(0, str(DIRECTORY.parent))
from estimate_model import RHO_LB, RHO_UB, R_LB, R_UB

PARAMETERS = [
    ("rho", "rho_hat", RHO_LB, RHO_UB, "Taste", False),
    ("r", "r_hat", R_LB, R_UB, "Precision", True),
]


def summarize(data):
    rows = []
    for sample, subset in [
        ("pooled", data),
        ("baseline", data.loc[data.t == 0]),
        ("endline", data.loc[data.t == 1]),
    ]:
        for name, column, lower, upper, _, _ in PARAMETERS:
            values = subset[column]
            row = {
                "parameter": name, "sample": sample, "n": len(values),
                "mean": values.mean(), "sd": values.std(ddof=1),
                "min": values.min(),
            }
            for label, probability in [
                ("p01", .01), ("p05", .05), ("p10", .10), ("p25", .25),
                ("median", .50), ("p75", .75), ("p90", .90),
                ("p95", .95), ("p99", .99),
            ]:
                row[label] = values.quantile(probability)
            row.update(max=values.max(), lower_bound=lower, upper_bound=upper)
            for side in ("lower", "upper"):
                count = int(subset[f"{name}_{side}_bound"].sum())
                row[f"n_{side}_bound"] = count
                row[f"pct_{side}_bound"] = 100 * count / len(values)
            rows.append(row)
    return pd.DataFrame(rows)


def plot(data, summary, estimator, source, directory):
    plt.rcParams.update({
        "font.size": 10, "axes.titlesize": 12, "axes.labelsize": 11,
        "axes.spines.top": False, "axes.spines.right": False,
        "pdf.fonttype": 42, "ps.fonttype": 42,
    })
    figure, axes = plt.subplots(1, 2, figsize=(12.6, 5.8))
    for axis, (name, column, lower, upper, title, logarithmic) in zip(
        axes, PARAMETERS
    ):
        row = summary.loc[
            (summary.parameter == name) & (summary["sample"] == "pooled")
        ].iloc[0]
        # exp(log(10)) is slightly above 10 in the source. Clip only the
        # plotting copy so the histogram retains every boundary observation.
        values = data[column].clip(lower, upper).to_numpy()
        edges = (np.geomspace(lower, upper, 36) if logarithmic
                 else np.linspace(lower, upper, 41))
        counts, _ = np.histogram(values, bins=edges)
        assert counts.sum() == len(data)
        axis.hist(values, bins=edges, weights=np.full(len(data), 100 / len(data)),
                  color="#47758d", edgecolor="white", linewidth=.45)
        if logarithmic:
            axis.set_xscale("log")
            axis.set_xlim(lower / 1.45, upper * 1.45)
        else:
            axis.set_xlim(lower - .25, upper + .25)
            axis.set_xticks([0, 1, 2, 4, 6, 8, 10])
        axis.set_ylim(0, max(20, 1.48 * counts.max() / len(data) * 100))
        for bound in (lower, upper):
            axis.axvline(bound, color="#b33939", linestyle="--",
                         linewidth=1.3, zorder=4)
        for side, position, alignment, bound in [
            ("lower", .055, "left", lower), ("upper", .945, "right", upper)
        ]:
            count_label = "at/near" if estimator == "mle" else "observations"
            label = (f"{side.capitalize()} bound = {bound:g}\n"
                     f"{int(row[f'n_{side}_bound']):,} {count_label} "
                     f"({row[f'pct_{side}_bound']:.1f}%)")
            axis.text(position, .97, label, transform=axis.transAxes,
                      ha=alignment, va="top", fontsize=8.5, color="#a72f2f")
        mean_label = (f"{row['mean']:,.0f}" if row["mean"] >= 1000
                      else f"{row['mean']:.3g}")
        axis.text(.5, .70,
                  f"Median = {row['median']:.3g}\n"
                  f"IQR = [{row.p25:.3g}, {row.p75:.3g}]\n"
                  f"Mean = {mean_label}",
                  transform=axis.transAxes, ha="center", va="top", fontsize=9,
                  bbox={"facecolor": "white", "edgecolor": "none", "alpha": .9})
        symbol = r"\rho" if name == "rho" else "r"
        method = ("joint MLE" if estimator == "mle"
                  else ("NLLS" if name == "rho" else "simulated MM"))
        axis.set_title(rf"{title} ({method}): $\widehat{{{symbol}}}$", pad=12)
        axis.set_xlabel(rf"$\widehat{{{symbol}}}$"
                        + (" (logarithmic scale)" if logarithmic else ""))
        axis.yaxis.set_major_formatter(PercentFormatter(xmax=100, decimals=0))
        axis.yaxis.set_major_locator(
            MaxNLocator(nbins=6, steps=[1, 2, 5, 10], integer=True))
        axis.set_axisbelow(True)
        axis.grid(axis="y", color="#e8e8e8", linewidth=.7)
    axes[0].set_ylabel("Percent of individual-waves")
    axes[1].set_ylabel("Percent of individual-waves")
    method = "joint MLE" if estimator == "mle" else "NLLS + simulated MM"
    figure.suptitle(f"Distribution of individual parameter estimates: {method}",
                   fontsize=16, y=.97)
    figure.text(.5, .91,
                f"{len(data):,} individual-waves | "
                f"{data.id.nunique():,} individuals | "
                "18 individual choices per individual-wave",
                ha="center", fontsize=10, color="#444444")
    boundary_note = (
        "Dashed red lines mark bounds; counts include estimates within 0.1% of "
        "each bound. Precision uses equal-width log bins."
        if estimator == "mle" else
        "Dashed red lines mark estimation bounds; boundary mass is retained. "
        "The precision histogram uses equal-width log bins."
    )
    figure.text(.07, .075, boundary_note,
                fontsize=9, color="#444444")
    figure.text(.07, .035,
                f"Source: {source.name}. "
                "These are distributions of fitted estimates, including numerical caps.",
                fontsize=9, color="#444444")
    figure.subplots_adjust(left=.07, right=.98, bottom=.22, top=.81, wspace=.25)
    figure.savefig(directory / "parameter_distributions.pdf")
    figure.savefig(directory / "parameter_distributions.png", dpi=180)
    plt.close(figure)


def write_readme(data, summary, source_hash, estimator, source, directory, metadata):
    pooled = summary.loc[summary["sample"] == "pooled"]
    lines = [
        "# Individual parameter diagnostics", "",
        ("Estimator: joint maximum likelihood for rho and r."
         if estimator == "mle" else
         "Current estimator: NLLS for rho followed by simulated moment matching for r."),
        f"Sample: {len(data):,} individual-waves from {data.id.nunique():,} "
        "individuals, with two waves and 18 individual choices per wave.", "",
        "## Pooled distribution", "",
        "| Parameter | Mean | SD | P25 | Median | P75 | Lower bound | At lower | Upper bound | At upper |",
        "|---|---:|---:|---:|---:|---:|---:|---:|---:|---:|",
    ]
    for row in pooled.itertuples(index=False):
        lines.append(
            f"| {row.parameter} | {row.mean:.4g} | {row.sd:.4g} | "
            f"{row.p25:.4g} | {row.median:.4g} | {row.p75:.4g} | "
            f"{row.lower_bound:g} | {row.n_lower_bound:,} "
            f"({row.pct_lower_bound:.2f}%) | {row.upper_bound:g} | "
            f"{row.n_upper_bound:,} ({row.pct_upper_bound:.2f}%) |"
        )
    lines.extend([
        "", "## Files", "",
        "- [Histogram PDF](parameter_distributions.pdf) and "
        "[PNG preview](parameter_distributions.png): rho on a linear x-axis "
        "and r on a logarithmic x-axis. Bars show percentages, with vertical "
        "dashed lines at both estimation bounds and boundary counts.",
        "- [Summary statistics](parameter_summary.csv): pooled, baseline, and "
        "endline estimates, with sample SD, quantiles, and boundary counts.",
        "- [Generation script]("
        + ("../plot_parameter_distributions.py" if estimator == "mle"
           else "plot_parameter_distributions.py") + "): run with the "
        "Section 7 Python environment; paths are resolved from the script.",
        "", "From Code with the Section 7 environment active:", "",
        "    python section7/diagnostics/plot_parameter_distributions.py"
        + (" --estimator mle" if estimator == "mle" else ""),
        "", "## Interpretation and provenance", "",
        "These are empirical distributions of estimated parameters, not an "
        "assumed or fitted population distribution. Boundary masses reflect "
        "the numerical estimation constraints; the latent values could lie "
        "beyond those constraints. The pooled sample counts individual-waves, "
        "so each person contributes two observations.",
        "",
        "Boundary counts use the estimator's saved flags, checked against "
        "the numerical bounds. "
        + ("Some MM upper-rho estimates exceed 10 by floating-point roundoff. "
           if estimator == "mm" else
           "MLE counts include estimates within 0.1% of a bound. ")
        + "Only the "
        "plotting copy is clipped to the bounds so histogram bins retain "
        "all observations; source estimates are unchanged.",
        "",
        f"Input: {source}",
        f"Input SHA-256: {source_hash}",
        "",
    ])
    if estimator == "mle":
        lines.extend([
            "The one-step fit maximizes the joint likelihood of the 18 "
            "individual choices over rho and r. It uses the existing shifted "
            "and normalized utility, 101 alternatives, 48-node quadrature, "
            "and a fixed 2% uniform tremble. Twenty-four coarse starting "
            "candidates and any supplied member estimates are screened, "
            "then the best candidate initializes one Nelder-Mead optimization. "
            f"This run supplied {len(metadata['initial_members'])} additional "
            f"member-estimate files and allowed {metadata['optimizer_maxiter']} "
            "iterations. MM estimates are starting values only; both parameters "
            "are optimized jointly under the MLE objective.",
            "",
            f"Numerical convergence: {int(data.converged.sum()):,}/{len(data):,}. "
            "Local optimizer convergence does not guarantee a global maximum.",
            "",
            "MLE boundary counts mean within 0.1% of a bound, following the "
            "inherited optimizer convention. Interior near-bound values are "
            "not snapped to the boundary in the histogram.",
            "",
            "Comparison with NLLS/MM changes the criterion and some conventions: "
            "MLE rounds observed shares to the grid and includes 2% trembles; "
            "MM uses unsnapped shares and no trembles in its individual "
            "precision simulation. MM also uses an unshifted NLLS ideal "
            "share, while MLE uses shifted utility throughout. Differences "
            "are not solely an effect of estimating both parameters in one step.",
            "",
            "Data fingerprints, optimizer settings, source hash, timing and "
            "convergence are in the fit metadata beside the input CSV.",
            "",
            "The preserved initial run reproduced the archived MLE but had "
            "one nonconverged fit and 26 likelihoods below the likelihood "
            "at the MM parameter point. Screening the initial MLE and MM "
            "parameters as extra starts and raising the iteration limit "
            "resolved these checks. The preserved baseline is in initial_run "
            "beside the final estimates.",
            "",
            "Additional records: [MM comparison](comparison_to_mm.csv), "
            "[likelihood checks](likelihood_checks.csv), "
            "[selected quadrature checks](quadrature_checks.csv), and "
            "[validation summary](validation_summary.json). "
            "The quadrature check reevaluates selected fitted points at "
            "96 and 192 nodes; it is not a full refit at those node counts.",
            "",
        ])
    else:
        lines.extend([
            "The input is the current documented MM reconstruction used for "
            "Table 4 and the empirical-subject simulations. This diagnostic "
            "does not re-estimate parameters or alter simulation/manuscript outputs.",
            "",
        ])
    (directory / "README.md").write_text("\n".join(lines))


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--estimator", choices=["mm", "mle"], default="mm")
    args = parser.parse_args()
    if args.estimator == "mm":
        source = CODE / "results/section7/estimation/member_estimates_mm.csv"
        metadata_path = source.with_name("member_estimates_mm_metadata.json")
        directory = DIRECTORY
    else:
        source = CODE / "results/section7/mle_individual/estimation/member_estimates.csv"
        metadata_path = source.with_name("member_estimates_metadata.json")
        directory = DIRECTORY / "mle"
    directory.mkdir(parents=True, exist_ok=True)
    data = pd.read_csv(source, dtype={"id": str})
    assert len(data) > 0 and not data.duplicated(["id", "t"]).any()
    assert set(data.t.unique()) == {0, 1}
    metadata = json.loads(metadata_path.read_text())
    source_hash = hashlib.sha256(source.read_bytes()).hexdigest()
    assert source_hash == metadata["output_sha256"]
    for name, column, lower, upper, _, _ in PARAMETERS:
        values = data[column].to_numpy()
        assert np.isfinite(values).all() and (values > 0).all()
        assert ((values >= lower) | np.isclose(values, lower)).all()
        assert ((values <= upper) | np.isclose(values, upper)).all()
        for side, bound in [("lower", lower), ("upper", upper)]:
            if args.estimator == "mle":
                tolerance = metadata["boundary_relative_tolerance"]
                at_bound = (values <= bound * (1 + tolerance) if side == "lower"
                            else values >= bound * (1 - tolerance))
            else:
                at_bound = (np.isclose(values, bound) if name == "rho"
                            else values == bound)
            assert np.array_equal(data[f"{name}_{side}_bound"].to_numpy(),
                                  at_bound)
    summary = summarize(data)
    summary.to_csv(directory / "parameter_summary.csv", index=False,
                   float_format="%.12g")
    plot(data, summary, args.estimator, source, directory)
    write_readme(data, summary, source_hash, args.estimator, source, directory, metadata)
    print(summary.to_string(index=False))


if __name__ == "__main__":
    main()
