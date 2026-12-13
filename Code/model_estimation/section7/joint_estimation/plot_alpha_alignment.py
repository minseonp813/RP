"""Bin observed alignment against collective weights from the joint pair-wave MLE."""

import hashlib
import json
from pathlib import Path

import matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt
import numpy as np
import pandas as pd
from scipy.special import expit

from plot_diagnostics import load_results


DIRECTORY = Path(__file__).resolve().parent
OUTPUT = DIRECTORY / "alpha_alignment"
BAR_STATS = DIRECTORY.parents[1] / "results/figures/ccei_IminusM_by_higher_ccei_stats.csv"
MEASURES = {
    "adjusted_alignment": ("Revealed-preference alignment",
                           r"Revealed-preference alignment, $\frac{1}{2}-I^*_{ig}$"),
}


def member_weights(pairs, members):
    # Equal precisions imply alpha=.5 even when phi itself is unreported.
    alpha = expit(pairs.phi_hat * np.log(pairs.r_i / pairs.r_j))
    alpha = alpha.mask(pairs.exact_equal_precision, .5)
    assert np.allclose(alpha, pairs.alpha_i_hat, equal_nan=True)
    rows = []
    for role in ("i", "j"):
        rows.append(pd.DataFrame({
            "id": pairs[f"id_{role}"], "t": pairs.t, "group_id": pairs.group_id,
            "role": role, "phi_hat": pairs.phi_hat,
            "phi_conditionally_flat": pairs.phi_conditionally_flat,
            "alpha_hat": alpha if role == "i" else 1-alpha,
        }))
    weights = pd.concat(rows, ignore_index=True).merge(
        members[["id", "t", "group_id", "partner_id", "rho_hat", "r_hat",
                 "ccei_i", "ccei_j", "I_ccei", "M_ccei", "Istar_ccei"]],
        on=["id", "t", "group_id"], validate="one_to_one", how="outer", indicator=True)
    assert weights._merge.eq("both").all()
    weights = weights.drop(columns="_merge").sort_values(["group_id", "t", "role"])
    assert np.allclose(weights.Istar_ccei, weights.I_ccei-weights.M_ccei, equal_nan=True)
    weights["raw_alignment"] = 1-weights.I_ccei
    weights["adjusted_alignment"] = .5-weights.Istar_ccei
    weights["alignment_defined"] = weights[list(MEASURES) + ["alpha_hat"]].notna().all(axis=1)
    weights["exact_half_weight"] = weights.alpha_hat.eq(.5)
    weights["in_plot_sample"] = weights.alignment_defined
    weights["higher_ccei"] = weights.ccei_i.ge(weights.ccei_j)
    sums = weights.groupby(["group_id", "t"]).alpha_hat.sum(min_count=2)
    assert np.allclose(sums.dropna(), 1)
    return weights


def summarize(weights):
    bins, summaries = [], []
    complete = weights.loc[weights.in_plot_sample]
    for sample, data in [("pooled", complete), ("baseline", complete.loc[complete.t == 0]),
                         ("endline", complete.loc[complete.t == 1])]:
        codes, edges = pd.qcut(data.alpha_hat, 20, labels=False,
                               duplicates="drop", retbins=True)
        for measure in MEASURES:
            binned = data.assign(bin=codes).groupby("bin").agg(
                alignment_mean=(measure, "mean"), alpha_mean=("alpha_hat", "mean"),
                n=("id", "size"), alignment_min=(measure, "min"),
                alignment_max=(measure, "max"), alpha_min=("alpha_hat", "min"),
                alpha_max=("alpha_hat", "max")).reset_index()
            binned["bin_lower"] = edges[binned.bin.to_numpy()]
            binned["bin_upper"] = edges[binned.bin.to_numpy()+1]
            binned = binned.sort_values("alpha_mean")
            binned["sample"], binned["measure"] = sample, measure
            bins.append(binned)
            slope, intercept = np.polyfit(data.alpha_hat, data[measure], 1)
            correlation = data[measure].corr(data.alpha_hat)
            summaries.append({
                "sample": sample, "measure": measure, "n_members": len(data),
                "n_pair_waves": len(data[["group_id", "t"]].drop_duplicates()),
                "n_bins": len(binned), "n_bin_min": int(binned.n.min()),
                "n_bin_max": int(binned.n.max()), "correlation": correlation,
                "ols_intercept": intercept, "ols_slope": slope,
                "ols_r_squared": correlation**2,
            })
    return pd.concat(bins, ignore_index=True), pd.DataFrame(summaries)


def alignment_markers(weights, summary):
    """Project Figure 4(a)'s simple category means onto the pooled fitted line."""
    defined = weights.loc[weights.alignment_defined]
    reference = pd.read_csv(BAR_STATS).set_index("member")
    markers = []
    for measure in MEASURES:
        fit = summary.loc[(summary["sample"] == "pooled") &
                          (summary.measure == measure)].iloc[0]
        for higher, group in [(True, "Higher CCEI"), (False, "Lower CCEI")]:
            data = defined.loc[defined.higher_ccei == higher]
            distance = float(reference.loc[group, "mean"])
            assert int(reference.loc[group, "n"]) == len(data)
            mean = .5-distance
            markers.append({"measure": measure, "group": group, "n_members": len(data),
                            "reference_distance_mean": distance,
                            "alignment_mean": mean,
                            "alignment_matched_weight": (mean-fit.ols_intercept)/fit.ols_slope})
    return pd.DataFrame(markers)


def plot_mapping(weights, bins, summary, markers):
    complete = weights.loc[weights.in_plot_sample]
    figure, axis = plt.subplots(figsize=(6.2, 4.8))
    for measure, (_, label) in MEASURES.items():
        points = bins.loc[(bins["sample"] == "pooled") & (bins.measure == measure)]
        row = summary.loc[(summary["sample"] == "pooled") & (summary.measure == measure)].iloc[0]
        x = np.array([complete.alpha_hat.min(), complete.alpha_hat.max()])
        axis.set_axisbelow(True)
        axis.grid(True, color=".88", lw=.6)
        axis.axvline(.5, color=".45", lw=1, ls=":", zorder=1)
        axis.axhline(.5, color=".45", lw=1, ls=":", zorder=1)
        axis.plot(x, row.ols_intercept + row.ols_slope*x, color="black",
                  lw=1.3, ls="--", label="Linear fit")
        axis.scatter(points.alpha_mean, points.alignment_mean, s=33,
                     color="#326b8e", zorder=3, label=f"Bin means ({len(points)} bins)")
        for marker in markers.loc[markers.measure == measure].itertuples(index=False):
            axis.scatter(marker.alignment_matched_weight, marker.alignment_mean,
                         marker="D", s=85, edgecolors="#c62828", linewidths=1.6,
                         facecolors="white" if marker.group == "Higher CCEI" else "#c62828",
                         zorder=5, label=f"{marker.group} mean alignment")
        axis.set(ylabel=label,
                 xlabel=r"Estimated utility weight, $\alpha$",
                 xlim=(-.025, 1.025), ylim=(0, 1),
                 xticks=[0, .25, .5, .75, 1], yticks=[0, .25, .5, .75, 1])
        axis.text(.04, .96, f"Correlation = {row.correlation:.3f}\n"
                  f"Linear slope = {row.ols_slope:.3f}",
                  transform=axis.transAxes, va="top", fontsize=10)
        axis.spines[["top", "right"]].set_visible(False)
        axis.legend(loc="lower right", frameon=False, fontsize=9)
    figure.subplots_adjust(left=.14, right=.985, bottom=.15, top=.97)
    figure.savefig(OUTPUT / "alpha_alignment.pdf")
    plt.close(figure)


def main():
    pairs, members, metadata = load_results()
    panel = DIRECTORY.parents[1] / "data/panel_individual.dta"
    assert hashlib.sha256(panel.read_bytes()).hexdigest() == metadata["data_sha256"][panel.name]
    weights = member_weights(pairs, members)
    table3 = pd.read_stata(panel, convert_categoricals=False).query("Ihat_ig.notna()")
    table3_keys = set(zip(table3.id.astype(str), table3.post))
    plot_keys = set(zip(weights.loc[weights.in_plot_sample, "id"], weights.loc[weights.in_plot_sample, "t"]))
    assert plot_keys == table3_keys and len(plot_keys) == 2560
    bins, summary = summarize(weights)
    markers = alignment_markers(weights, summary)
    OUTPUT.mkdir(exist_ok=True)
    weights.to_csv(OUTPUT / "member_weights.csv", index=False)
    bins.to_csv(OUTPUT / "binned_mapping.csv", index=False)
    summary.to_csv(OUTPUT / "mapping_summary.csv", index=False)
    markers.to_csv(OUTPUT / "alignment_markers.csv", index=False)
    plot_mapping(weights, bins, summary, markers)
    sources = [DIRECTORY / "results" / name for name in
               ("pair_estimates.csv", "member_estimates.csv", "fit_metadata.json")]
    sources += [panel, BAR_STATS, Path(__file__), DIRECTORY / "plot_diagnostics.py"]
    provenance = {
        "inputs_and_code_sha256": {str(path): hashlib.sha256(path.read_bytes()).hexdigest()
                                    for path in sources},
        "n_member_waves": len(weights), "n_defined_alignment": int(weights.alignment_defined.sum()),
        "n_missing_alignment": int((~weights.alignment_defined).sum()),
        "n_exact_half_included_with_defined_alignment": int((weights.alignment_defined & weights.exact_half_weight).sum()),
        "n_plot_members": int(weights.in_plot_sample.sum()),
        "n_flat_phi_pairs_with_equal_precision": int((pairs.phi_conditionally_flat & pairs.exact_equal_precision).sum()),
        "weight": "alpha_i=expit(phi*log(r_i/r_j)), alpha_j=1-alpha_i; equal r gives alpha=.5 even if phi unreported",
        "measures": {"adjusted_alignment": ".5-Istar_ccei=.5-(I_ccei-M_ccei)"},
        "panels": 1,
        "embedded_title_and_subtitle": False,
        "binning": "20 target quantile bins of alpha on the Table 3 sample, including exact alpha=.5; duplicate cutpoints removed; ties never split; mean x and y plotted",
        "regression": "Unweighted descriptive OLS alignment on alpha on the full Table 3 sample; no inference or parameter-estimation uncertainty computed",
        "plot_y_limits": [0, 1],
        "plot_grid": True,
        "reference_lines": {"x": .5, "y": .5},
        "fit_line_color": "black",
        "alignment_markers": {
            "sample": "Simple Figure 4(a) category means using all 2,560 defined-alignment member-waves",
            "reference": str(BAR_STATS),
            "classification": "Higher CCEI if ccei_i>=ccei_j; ties both higher",
            "higher_marker": "hollow red diamond", "lower_marker": "filled red diamond",
            "coordinates": "y=.5-simple group mean Istar from Figure 4(a); x=(y-pooled OLS intercept)/pooled OLS slope",
            "interpretation": "Alignment-matched weights, not group mean estimated weights",
        },
        "outputs_sha256": {name: hashlib.sha256((OUTPUT/name).read_bytes()).hexdigest() for name in
                           ("member_weights.csv", "binned_mapping.csv", "mapping_summary.csv",
                            "alignment_markers.csv", "alpha_alignment.pdf")},
    }
    (OUTPUT / "metadata.json").write_text(json.dumps(provenance, indent=2) + "\n")
    pooled = summary.loc[summary["sample"] == "pooled"]
    lines = ["# Empirical alignment against estimated collective weights", "",
             "Weights use the latest five-parameter joint MLE for each pair and wave:", "",
             "    alpha_i = r_i^phi / (r_i^phi + r_j^phi), alpha_j = 1-alpha_i.", "",
             "The member orientation follows the estimated pair's sorted IDs. Both members enter once per wave. "
             f"The {int((pairs.phi_conditionally_flat & pairs.exact_equal_precision).sum())} phi-flat pair-waves with exactly equal precisions have weights .5 independently of phi. "
             "All observations with defined distance remain in the plot, including exact alpha=.5.", "",
             "No group choices are simulated for these plots. The joint MLE uses each pair's actual 36 individual "
             "and 18 collective choices. Alpha is then calculated from those estimates and matched to observed alignment.", "",
             "Observed distances are the same CCEI distances used by analyses 06–09, from data/panel_individual.dta: "
             "I = I_ccei = Ihat_ig; Istar_ccei = I-M_ccei. The single panel uses .5-Istar. "
             "Adjusted alignment is not bounded by [0,1]; all its observations are retained in the calculations. "
             "The displayed y-axis runs from 0 to 1.", "",
             f"The plot retains {int(weights.in_plot_sample.sum()):,} member-waves; "
             f"{int((~weights.alignment_defined).sum())} have undefined observed distances and "
             f"{int((weights.alignment_defined & weights.exact_half_weight).sum())} otherwise-defined rows have exact alpha=.5. "
             "Only undefined distances are excluded from binning and regressions. "
             "Actual undefined distances are not imputed.", "",
             "The horizontal axis is alpha; the vertical axis is observed alignment.", "",
             "| Alignment y | Points | Correlation | Linear fit (x = alpha) |", "|---|---:|---:|---|" ]
    for row in pooled.itertuples(index=False):
        lines.append(f"| {MEASURES[row.measure][0]} | {row.n_bins} | {row.correlation:.4f} | "
                     f"y = {row.ols_intercept:.4f} + {row.ols_slope:.4f} x |")
    lines += ["", "Bins target 20 quantiles of alpha on the full Table 3 sample, including exact alpha=.5. "
              "Ties remain together and duplicate cutpoints are removed. "
              "Coordinates are within-bin means; binned_mapping.csv gives the counts and boundaries. "
              "mapping_summary.csv also reports separate-wave results.", "",
              "Dotted reference lines are at x=.5 and y=.5; the linear fits are black. "
              "Hollow red diamonds mark higher-CCEI mean alignment and filled red diamonds mark lower-CCEI mean alignment. "
              "The diamonds use the simple mean distances in Figure 4(a), calculated from all 2,560 "
              "member-waves with defined alignment, including exact alpha=.5. Their y coordinates are .5 minus "
              "those distance means. CCEI ties count as higher. Each diamond is placed on the pooled fitted line: "
              "x=(mean alignment-intercept)/slope. These x coordinates are alignment-matched weights, "
              "not the groups' actual mean estimated weights. alignment_markers.csv records both coordinates.", "",
              "These are descriptive fits using the same collective choices in the estimated weights and observed alignment. "
              "They are not an independent validation of the model. Complementary member observations imply pooled means of .5. "
              "No standard errors or confidence intervals are reported; the linear relation is a fitted approximation.", "",
              "Run from Code: `python section7/joint_estimation/plot_alpha_alignment.py`.", "",
              "[Plot](alpha_alignment.pdf) · [Member weights](member_weights.csv) · "
              "[Bin means](binned_mapping.csv) · [Summary](mapping_summary.csv) · "
              "[CCEI alignment markers](alignment_markers.csv) · [Provenance](metadata.json)", ""]
    (OUTPUT / "README.md").write_text("\n".join(lines))
    print(summary.to_string(index=False))


if __name__ == "__main__":
    main()
