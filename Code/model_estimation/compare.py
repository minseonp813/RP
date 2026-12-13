"""Compare the isolated no-tremble refit with the preserved 2% baseline."""

from pathlib import Path
import sys

import matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt
import numpy as np
import pandas as pd
from scipy.stats import norm

ROOT = Path(__file__).resolve().parent
JOINT = ROOT / "section7/joint_estimation"
BASE = ROOT / "baseline"
OUT = ROOT / "comparison"
sys.path.insert(0, str(JOINT))
import plot_alpha_alignment as alignment
import plot_diagnostics as diagnostics


def close_frames(actual, expected, keys, columns):
    """Compare keyed numerical exports, allowing only floating-point noise."""
    a = actual.set_index(keys).sort_index()[columns]
    b = expected.set_index(keys).sort_index()[columns]
    pd.testing.assert_index_equal(a.index, b.index, exact=False)
    np.testing.assert_allclose(a.to_numpy(float), b.to_numpy(float),
                               rtol=1e-9, atol=1e-9, equal_nan=True)


def load(folder):
    diagnostics.RESULTS = folder / "results"
    pairs, members, metadata = diagnostics.load_results()
    weights = alignment.member_weights(pairs, members)
    return pairs, members, metadata, weights


def baseline_checks(pairs, members, weights):
    bins, summary = alignment.summarize(weights)
    markers = alignment.alignment_markers(weights, summary)
    specs = [("binned_mapping.csv", bins, ["sample", "measure", "bin"],
              ["alignment_mean", "alpha_mean", "n", "bin_lower", "bin_upper"]),
             ("mapping_summary.csv", summary, ["sample", "measure"],
              ["n_members", "n_pair_waves", "n_bins", "correlation", "ols_intercept", "ols_slope"]),
             ("alignment_markers.csv", markers, ["measure", "group"],
              ["n_members", "alignment_mean", "alignment_matched_weight"])]
    for name, actual, keys, columns in specs:
        close_frames(actual, pd.read_csv(BASE / "alpha_alignment" / name), keys, columns)
    original = pd.read_csv(BASE / "table4/estimation/table4_coefficients_joint.csv")
    reproduced = pd.read_csv(BASE / "table4_reproduced/estimation/table4_coefficients_joint.csv")
    close_frames(reproduced, original, ["x", "col"], ["b", "se", "N", "M_b", "M_se"])
    baseline_table3 = pd.read_csv(BASE / "table4/estimation/table3_check_joint.csv")
    reproduced_table3 = pd.read_csv(BASE / "table4_reproduced/estimation/table3_check_joint.csv")
    close_frames(reproduced_table3, baseline_table3, ["x", "col"], ["b", "se", "N"])
    return original, baseline_table3, bins, summary, markers


def compare_table(original, table3):
    zero = pd.read_csv(JOINT / "table4/estimation/table4_coefficients_joint.csv")
    close_frames(pd.read_csv(JOINT / "table4/estimation/table3_check_joint.csv"),
                 table3, ["x", "col"], ["b", "se", "N"])
    result = original.merge(zero, on=["x", "col"], suffixes=("_baseline", "_no_tremble"),
                            validate="one_to_one").sort_values("col")
    for scenario in ("baseline", "no_tremble"):
        result[f"p_{scenario}"] = 2 * norm.sf(abs(result[f"b_{scenario}"] / result[f"se_{scenario}"]))
    result["change_b"] = result.b_no_tremble-result.b_baseline
    result["change_se"] = result.se_no_tremble-result.se_baseline
    result.to_csv(OUT / "table4_comparison.csv", index=False)
    labels = ["Higher precision: class FE", "Higher precision: class FE + controls",
              "Higher precision: individual FE + controls", "Log precision ratio: class FE",
              "Log precision ratio: class FE + controls", "Log precision ratio: individual FE + controls"]
    cells = [[str(int(r.col)), labels[k], f"{r.b_baseline:.6f}", f"{r.se_baseline:.6f}",
              f"{r.b_no_tremble:.6f}", f"{r.se_no_tremble:.6f}", f"{r.change_b:+.6f}"]
             for k, r in enumerate(result.itertuples(index=False))]
    fig, ax = plt.subplots(figsize=(14, 3.8))
    ax.axis("off")
    ax.set_title("Table 4: removing uniform-choice lapses", loc="left", fontsize=15, pad=15)
    table = ax.table(cellText=cells, colLabels=["Column", "Specification", "2%: coefficient", "2%: SE",
                     "0%: coefficient", "0%: SE", "Coefficient change"], cellLoc="right",
                     colWidths=[.055, .35, .12, .105, .12, .105, .145], loc="upper center")
    table.auto_set_font_size(False)
    table.set_fontsize(9)
    table.scale(1, 1.65)
    for (row, col), cell in table.get_celld().items():
        cell.set_edgecolor(".85")
        if row == 0:
            cell.set_facecolor("#eaf0f5")
            cell.set_text_props(weight="bold")
        elif row % 2 == 0:
            cell.set_facecolor("#f7f9fb")
        if col == 1:
            cell.set_text_props(ha="left")
    ax.text(0, -.02, "Same six specifications and canonical sample; class-clustered standard errors. "
            "Log precision ratios use each scenario's pooled SD. Exact values and normal-reference p-values are in the CSV.",
            transform=ax.transAxes, fontsize=9, va="top")
    fig.tight_layout()
    fig.savefig(OUT / "table4_comparison.pdf", bbox_inches="tight")
    fig.savefig(OUT / "table4_comparison.png", dpi=180, bbox_inches="tight")
    plt.close(fig)
    return result


def compare_figure(base_weights, base_bins, base_summary, base_markers, zero_weights):
    keys = ["id", "t", "group_id"]
    close_frames(zero_weights, base_weights, keys,
                 ["I_ccei", "M_ccei", "Istar_ccei", "adjusted_alignment", "higher_ccei"])
    missing = zero_weights.loc[zero_weights.alignment_defined & ~zero_weights.in_plot_sample]
    # The existing helpers label alignment_defined jointly with the estimated weight.
    unavailable = zero_weights.loc[zero_weights.I_ccei.notna() & zero_weights.alpha_hat.isna()]
    unavailable.to_csv(OUT / "unidentified_weights.csv", index=False)
    if len(unavailable) or len(missing):
        raise ValueError(f"{len(unavailable)} members have observed alignment but unidentified weights; no imputation or silent sample change is allowed.")
    assert int(zero_weights.in_plot_sample.sum()) == int(base_weights.in_plot_sample.sum()) == 2560
    zero_bins, zero_summary = alignment.summarize(zero_weights)
    zero_markers = alignment.alignment_markers(zero_weights, zero_summary)
    close_frames(zero_markers, base_markers, ["measure", "group"], ["alignment_mean", "n_members"])
    summary = base_summary.merge(zero_summary, on=["sample", "measure"],
                                 suffixes=("_baseline", "_no_tremble"), validate="one_to_one")
    summary.to_csv(OUT / "figure8_comparison.csv", index=False)
    markers = base_markers.merge(zero_markers, on=["measure", "group"],
                                 suffixes=("_baseline", "_no_tremble"), validate="one_to_one")
    markers["weight_change"] = markers.alignment_matched_weight_no_tremble-markers.alignment_matched_weight_baseline
    markers.to_csv(OUT / "figure8_marker_comparison.csv", index=False)
    fig, ax = plt.subplots(figsize=(7.2, 5.4))
    ax.set_axisbelow(True)
    ax.grid(True, color=".88", lw=.6)
    ax.axvline(.5, color=".45", lw=1, ls=":")
    ax.axhline(.5, color=".45", lw=1, ls=":")
    for label, color, marker, bins, fits, diamonds in [
            ("2% uniform choice", "#326b8e", "o", base_bins, base_summary, base_markers),
            ("No uniform choice", "#bb551a", "^", zero_bins, zero_summary, zero_markers)]:
        points = bins.loc[bins["sample"].eq("pooled")]
        fit = fits.loc[fits["sample"].eq("pooled")].iloc[0]
        ax.scatter(points.alpha_mean, points.alignment_mean, s=33, color=color,
                   marker=marker, zorder=3, label=f"{label}: bins")
        x = np.array([0., 1.])
        ax.plot(x, fit.ols_intercept+fit.ols_slope*x, color=color, ls="--", lw=1.4,
                label=f"{label}: fit")
        for d in diamonds.itertuples(index=False):
            ax.scatter(d.alignment_matched_weight, d.alignment_mean, marker="D", s=85,
                       edgecolors=color, facecolors="white" if d.group == "Higher CCEI" else color,
                       linewidths=1.6, zorder=5)
    ax.set(xlabel=r"Estimated utility weight, $\alpha$",
           ylabel=r"Revealed-preference alignment, $\frac{1}{2}-I^*_{ig}$",
           xlim=(-.025, 1.025), ylim=(0, 1), xticks=[0, .25, .5, .75, 1], yticks=[0, .25, .5, .75, 1])
    ax.spines[["top", "right"]].set_visible(False)
    ax.legend(loc="lower right", frameon=False, fontsize=9)
    fig.text(.14, .025, "Diamonds: hollow = higher CCEI; filled = lower CCEI.\n"
             "Observed vertical coordinates are unchanged.", fontsize=8.5)
    fig.subplots_adjust(left=.14, right=.985, bottom=.17, top=.97)
    fig.savefig(OUT / "figure8_overlay.pdf")
    fig.savefig(OUT / "figure8_overlay.png", dpi=180)
    plt.close(fig)
    return summary, markers


def parameter_changes(base, zero):
    bp, bm, bmeta, bw = base
    zp, zm, zmeta, zw = zero
    rows = []
    for scenario, pairs, members, meta in [("baseline", bp, bm, bmeta), ("no_tremble", zp, zm, zmeta)]:
        stats = diagnostics.summarize_parameters(pairs, members, meta)
        stats.insert(0, "scenario", scenario)
        rows.append(stats)
    pd.concat(rows, ignore_index=True).to_csv(OUT / "parameter_summary.csv", index=False)
    changes = bm.merge(zm, on=["id", "t", "group_id", "partner_id"],
                       suffixes=("_baseline", "_no_tremble"), validate="one_to_one")
    for p in ("rho", "r"):
        changes[f"change_{p}"] = changes[f"{p}_hat_no_tremble"]-changes[f"{p}_hat_baseline"]
    changes.to_csv(OUT / "member_parameter_changes.csv", index=False)
    ranks = []
    for pairs in (bp, zp):
        ranks.append(pd.concat([pd.DataFrame({"id": pairs[f"id_{m}"], "t": pairs.t,
                    "higher_r": pairs[f"r_{m}"].ge(pairs[f"r_{other}"])})
                    for m, other in [("i", "j"), ("j", "i")]], ignore_index=True))
    joined = ranks[0].merge(ranks[1], on=["id", "t"], suffixes=("_baseline", "_no_tremble"), validate="one_to_one")
    changed = int(joined.higher_r_baseline.ne(joined.higher_r_no_tremble).sum())
    checks = pd.DataFrame([{"scenario": name, "n_pair_waves": len(p), "n_converged": int(p.converged.sum()),
                "n_flat_phi": int(p.phi_conditionally_flat.sum()), "n_exact_equal_precision": int(p.exact_equal_precision.sum()),
                "n_r_upper_bound": int(m.r_upper_bound.sum()), "n_r_lower_bound": int(m.r_lower_bound.sum()),
                "n_rho_lower_bound": int(m.rho_lower_bound.sum()), "n_rho_upper_bound": int(m.rho_upper_bound.sum()),
                "n_plot_members": int(w.in_plot_sample.sum())}
                for name, p, m, w in [("baseline", bp, bm, bw), ("no_tremble", zp, zm, zw)]])
    checks.to_csv(OUT / "fit_diagnostics.csv", index=False)
    return changed, len(joined), checks


def main():
    OUT.mkdir(exist_ok=True)
    base, zero = load(BASE), load(JOINT)
    assert base[2]["tremble"] == .02 and zero[2]["tremble"] == 0
    original, table3, bins, fit, markers = baseline_checks(base[0], base[1], base[3])
    table = compare_table(original, table3)
    figure, diamonds = compare_figure(base[3], bins, fit, markers, zero[3])
    changed, total, checks = parameter_changes(base, zero)
    lines = ["# Sensitivity to removing uniform-choice lapses", "",
             "All five parameters were re-estimated with uniform-choice probability zero. "
             "Canonical data, utility definition, Gaussian errors, quadrature, bounds and reporting specifications are retained.", "",
             "Baseline Table 4, its Table 3 reconstruction, and Figure 8 numerical exports reproduce within 1e-9. "
             "The no-tremble Table 3 reconstruction is unchanged. Both Figure 8 scenarios use the same 2,560 member-waves; "
             "observed alignments and diamond y-coordinates are unchanged. No missing weights are imputed.", "",
             "## Table 4", "", "| Column | 2% coefficient (SE) | 0% coefficient (SE) | Change | 0% p-value |", "|---|---:|---:|---:|---:|"]
    for r in table.itertuples(index=False):
        lines.append(f"| {int(r.col)} | {r.b_baseline!r} ({r.se_baseline!r}) | {r.b_no_tremble!r} ({r.se_no_tremble!r}) | {r.change_b!r} | {r.p_no_tremble!r} |")
    lines += ["", "## Figure 8", "", "| Statistic | 2% uniform | No uniform |", "|---|---:|---:|"]
    pooled = figure.loc[figure["sample"].eq("pooled")].iloc[0]
    for metric in ("correlation", "ols_intercept", "ols_slope", "n_bins", "n_members"):
        lines.append(f"| {metric} | {pooled[metric+'_baseline']!r} | {pooled[metric+'_no_tremble']!r} |")
    for d in diamonds.itertuples(index=False):
        lines.append(f"| {d.group}: alignment-matched weight | {d.alignment_matched_weight_baseline!r} | {d.alignment_matched_weight_no_tremble!r} |")
    check_lines = ["| " + " | ".join(checks.columns) + " |", "|" + "---|" * len(checks.columns)]
    check_lines += ["| " + " | ".join(map(str, row)) + " |" for row in checks.itertuples(index=False, name=None)]
    lines += ["", "## Parameter changes and numerical checks", "",
              f"Higher-precision classification changes for {changed} of {total} member-waves ({100*changed/total!r}%). "
              "Ties classify both members as higher precision.", "", *check_lines, "",
              "Likelihood levels from the two specifications are different objectives and are not treated as nested-model likelihood-ratio evidence. "
              "These regressions retain the existing class-clustered standard errors; parameter-estimation uncertainty is not bootstrapped. "
              "Figure 8 remains a descriptive relationship that reuses collective choices in fitted weights and observed alignment.", "",
              "Full distributions and boundary counts: `parameter_summary.csv`. Member-level changes: `member_parameter_changes.csv`. "
              "Figures and the table are available as PDF and PNG in this folder.", ""]
    (OUT / "README.md").write_text("\n".join(lines))
    print("Comparison complete:", OUT)


if __name__ == "__main__":
    main()
