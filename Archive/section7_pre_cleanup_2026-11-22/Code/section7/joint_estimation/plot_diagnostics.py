"""Summarize five-parameter pair-wave joint fits and compare earlier estimates."""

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
RESULTS = DIRECTORY / "results"
OUTPUT = DIRECTORY / "diagnostics"
MEMBER_SOURCES = {
    "mm": CODE / "results/section7/estimation/member_estimates_mm.csv",
    "mle": CODE / "results/section7/mle_individual/estimation/member_estimates.csv",
}
PAIR_SOURCES = {
    method: CODE / f"results/section7/pair_phi/{method}/pair_phi_estimates.csv"
    for method in MEMBER_SOURCES
}
BOUND_FLAGS = [f"{parameter}_{side}_bound" for parameter in ("rho", "r")
               for side in ("lower", "upper")]
PAIR_FLAGS = [f"{parameter}_{member}_{side}_bound"
              for parameter in ("rho", "r") for member in ("i", "j")
              for side in ("lower", "upper")]
PAIR_FLAGS += ["converged", "phi_conditionally_flat", "exact_equal_precision",
               "phi_lower_bound", "phi_upper_bound"]


def read_csv(path, flags=()):
    columns = pd.read_csv(path, nrows=0).columns
    types = {name: str for name in ("id", "group_id", "id_i", "id_j") if name in columns}
    types.update({name: "boolean" for name in flags if name in columns})
    return pd.read_csv(path, dtype=types)


def load_results():
    metadata = json.loads((RESULTS / "fit_metadata.json").read_text())
    frames = []
    for filename, flags in (("pair_estimates.csv", PAIR_FLAGS),
                            ("member_estimates.csv", [*BOUND_FLAGS, "converged"])):
        path = RESULTS / filename
        assert hashlib.sha256(path.read_bytes()).hexdigest() == metadata["output_sha256"][filename]
        frames.append(read_csv(path, flags))
    pairs, members = frames
    assert len(pairs) == 1304 and len(members) == 2608
    assert not pairs.duplicated(["group_id", "t"]).any()
    assert not members.duplicated(["id", "t"]).any()
    assert pairs.groupby("group_id").size().eq(2).all()
    assert pairs.groupby("t").size().to_dict() == {0.0: 652, 1.0: 652}
    assert members.groupby(["group_id", "t"]).size().eq(2).all()
    assert not pairs[PAIR_FLAGS].isna().any().any()
    assert not members[[*BOUND_FLAGS, "converged"]].isna().any().any()
    assert pairs.phi_hat.isna().equals(pairs.phi_conditionally_flat.astype(bool))
    assert pairs.loc[~pairs.phi_conditionally_flat, "phi_hat"].between(0, 1).all()
    assert not (pairs.exact_equal_precision & ~pairs.phi_conditionally_flat).any()
    assert np.allclose(pairs.loglik_total, pairs[["loglik_i", "loglik_j", "loglik_group"]].sum(axis=1))
    for method in MEMBER_SOURCES:
        assert np.allclose(pairs[f"gain_vs_{method}_start"],
                           pairs.loglik_total - pairs[f"loglik_start_{method}"])
    for member in ("i", "j"):
        matched = pairs.merge(members, left_on=[f"id_{member}", "t"], right_on=["id", "t"],
                              validate="one_to_one", suffixes=("", "_member"))
        assert len(matched) == 1304 and matched.group_id.eq(matched.group_id_member).all()
        for parameter in ("rho", "r"):
            assert np.allclose(matched[f"{parameter}_{member}"], matched[f"{parameter}_hat"])
            for side in ("lower", "upper"):
                assert matched[f"{parameter}_{member}_{side}_bound"].equals(matched[f"{parameter}_{side}_bound"])
    for parameter in ("rho", "r"):
        lower, upper = metadata[f"{parameter}_bounds"]
        assert members[f"{parameter}_hat"].between(lower * (1 - 1e-10), upper * (1 + 1e-10)).all()
    return pairs, members, metadata


def samples(data):
    return [("pooled", data), ("baseline", data.loc[data.t == 0]),
            ("endline", data.loc[data.t == 1])]


def summarize_parameters(pairs, members, metadata):
    rows = []
    for parameter, data in (("rho", members), ("r", members), ("phi", pairs)):
        for sample, subset in samples(data):
            values = subset[f"{parameter}_hat"]
            valid = values.notna()
            row = {"parameter": parameter, "sample": sample, "n_all": len(values),
                   "n_reported": int(valid.sum()), "n_unreported": int((~valid).sum()),
                   "mean": values.mean(), "sd": values.std(ddof=1), "min": values.min()}
            for label, probability in [("p01", .01), ("p05", .05), ("p10", .10), ("p25", .25),
                                       ("median", .5), ("p75", .75), ("p90", .90), ("p95", .95), ("p99", .99)]:
                row[label] = values.quantile(probability)
            row["max"] = values.max()
            row["lower_bound"], row["upper_bound"] = metadata[f"{parameter}_bounds"]
            for side in ("lower", "upper"):
                count = int((subset[f"{parameter}_{side}_bound"] & valid).sum())
                row[f"n_{side}_bound"] = count
                row[f"pct_{side}_bound_all"] = 100 * count / len(values)
                row[f"pct_{side}_bound_reported"] = 100 * count / valid.sum() if valid.any() else np.nan
            rows.append(row)
    return pd.DataFrame(rows)


def compare_members(members):
    comparison = members.copy()
    for method, source in MEMBER_SOURCES.items():
        earlier = read_csv(source, BOUND_FLAGS)
        columns = ["id", "t", "group_id", "rho_hat", "r_hat", *BOUND_FLAGS]
        earlier = earlier[columns].rename(columns={name: f"{name}_{method}" for name in columns if name not in ("id", "t")})
        comparison = comparison.merge(earlier, on=["id", "t"], validate="one_to_one")
        assert len(comparison) == len(members)
        assert comparison.group_id.eq(comparison[f"group_id_{method}"]).all()
        comparison[f"rho_joint_minus_{method}"] = comparison.rho_hat - comparison[f"rho_hat_{method}"]
        comparison[f"log_r_joint_minus_{method}"] = np.log(comparison.r_hat / comparison[f"r_hat_{method}"])
    return comparison


def compare_pairs(pairs):
    comparison = pairs.copy()
    columns = ["group_id", "t", "id_i", "id_j", "rho_i", "r_i", "rho_j", "r_j", "phi_hat",
               "profile_flat", "exact_equal_precision", "loglik_max", "lower_bound", "upper_bound",
               "lr_support_span", "lr_support_measure", "lr_full_support"]
    for method, source in PAIR_SOURCES.items():
        earlier = read_csv(source, ["profile_flat", "exact_equal_precision", "lower_bound", "upper_bound", "lr_full_support"])
        earlier = earlier[columns].rename(columns={name: f"{name}_conditional_{method}" for name in columns if name not in ("group_id", "t")})
        comparison = comparison.merge(earlier, on=["group_id", "t"], validate="one_to_one")
        assert len(comparison) == len(pairs)
        for member in ("i", "j"):
            assert comparison[f"id_{member}"].equals(comparison[f"id_{member}_conditional_{method}"])
        comparison[f"both_phi_reported_{method}"] = comparison.phi_hat.notna() & comparison[f"phi_hat_conditional_{method}"].notna()
        comparison[f"phi_joint_minus_conditional_{method}"] = comparison.phi_hat - comparison[f"phi_hat_conditional_{method}"]
    return comparison


def summarize_fits(pairs, members, metadata):
    rows = []
    for sample, subset in samples(pairs):
        member_subset = members if sample == "pooled" else members.loc[members.t == (0 if sample == "baseline" else 1)]
        row = {"sample": sample, "n_pairs": len(subset), "n_members": len(member_subset),
               "n_converged": int(subset.converged.sum()), "pct_converged": 100 * subset.converged.mean(),
               "n_phi_conditionally_flat": int(subset.phi_conditionally_flat.sum()),
               "n_exact_equal_precision": int(subset.exact_equal_precision.sum()),
               "n_no_successful_starts": int(subset.n_successful_starts.eq(0).sum()),
               "selected_start_counts": json.dumps(subset.selected_start.value_counts().to_dict(), sort_keys=True)}
        for parameter in ("rho", "r"):
            for side in ("lower", "upper"):
                row[f"n_{parameter}_{side}_bound_members"] = int(member_subset[f"{parameter}_{side}_bound"].sum())
        lower, upper = metadata["phi_bounds"]
        tolerance = metadata["phi_boundary_tolerance"]
        optimizer_flags = {"lower": subset.phi_optimizer.le(lower + tolerance),
                           "upper": subset.phi_optimizer.ge(upper - tolerance)}
        for side in ("lower", "upper"):
            row[f"n_phi_{side}_bound_optimizer"] = int(optimizer_flags[side].sum())
            row[f"n_phi_{side}_bound_reported"] = int((subset[f"phi_{side}_bound"] & subset.phi_hat.notna()).sum())
        columns = ["loglik_i", "loglik_j", "loglik_group", "loglik_total", "loglik_start_mm", "loglik_start_mle",
                   "gain_vs_mm_start", "gain_vs_mle_start", "nit", "nfev", "n_starts", "n_successful_starts"]
        for column in columns:
            values = subset[column]
            for statistic, value in [("mean", values.mean()), ("median", values.median()),
                                     ("min", values.min()), ("max", values.max()), ("sum", values.sum())]:
                row[f"{column}_{statistic}"] = value
        for method in MEMBER_SOURCES:
            row[f"n_gain_vs_{method}_start_negative_1e7"] = int(subset[f"gain_vs_{method}_start"].lt(-1e-7).sum())
        for check in ("phi", "stationarity"):
            column = f"{check}_polish_rounds"
            if column in subset:
                row[f"n_{check}_polish_restarted"] = int(subset[column].gt(0).sum())
                row[f"{column}_max"] = subset[column].max()
                row[f"n_{check}_polish_exhausted"] = int(subset[f"{check}_polish_exhausted"].sum())
        rows.append(row)
    return pd.DataFrame(rows)


def plot_distributions(pairs, members, summary, metadata):
    figure, axes = plt.subplots(1, 3, figsize=(17, 5.8))
    specifications = [("rho", members, r"Taste $\widehat{\rho}$", False),
                      ("r", members, r"Precision $\widehat{r}$", True),
                      ("phi", pairs, r"Transparency $\widehat{\phi}$", False)]
    for axis, (parameter, data, title, logarithmic) in zip(axes, specifications):
        row = summary.loc[(summary.parameter == parameter) & (summary["sample"] == "pooled")].iloc[0]
        lower, upper = metadata[f"{parameter}_bounds"]
        values = data[f"{parameter}_hat"].dropna().clip(lower, upper).to_numpy()
        edges = np.geomspace(lower, upper, 36) if logarithmic else np.linspace(lower, upper, 21 if parameter == "phi" else 41)
        counts, _ = np.histogram(values, bins=edges)
        assert counts.sum() == row.n_reported
        axis.hist(values, bins=edges, weights=np.full(len(values), 100 / len(data)),
                  color="#47758d", edgecolor="white", linewidth=.45)
        if logarithmic:
            axis.set_xscale("log")
            axis.set_xlim(lower / 1.45, upper * 1.45)
        else:
            padding = .035 if parameter == "phi" else .25
            axis.set_xlim(lower - padding, upper + padding)
        axis.set_ylim(0, max(20, 1.48 * counts.max() / len(data) * 100))
        for bound in (lower, upper):
            axis.axvline(bound, color="#b33939", linestyle="--", linewidth=1.3)
        for side, position, alignment in [("lower", .055, "left"), ("upper", .945, "right")]:
            axis.text(position, .97, f"{side.capitalize()} bound = {row[side + '_bound']:g}\n"
                      f"{int(row['n_' + side + '_bound']):,} at/near ({row['pct_' + side + '_bound_all']:.1f}%)",
                      transform=axis.transAxes, ha=alignment, va="top", fontsize=8.5, color="#a72f2f")
        note = f"Median = {row['median']:.3g}\nIQR = [{row.p25:.3g}, {row.p75:.3g}]"
        if parameter == "phi":
            note += f"\nUnreported: {int(row.n_unreported):,} ({100 * row.n_unreported / row.n_all:.1f}%)"
        axis.text(.5, .69, note, transform=axis.transAxes, ha="center", va="top", fontsize=9,
                  bbox={"facecolor": "white", "edgecolor": "none", "alpha": .9})
        axis.set_title(title, pad=12)
        symbol = {"rho": r"\rho", "r": "r", "phi": r"\phi"}[parameter]
        axis.set_xlabel(rf"$\widehat{{{symbol}}}$" + (" (logarithmic scale)" if logarithmic else ""))
        axis.set_ylabel("Percent of all " + ("pair-waves" if parameter == "phi" else "member-waves"))
        axis.yaxis.set_major_formatter(PercentFormatter(xmax=100, decimals=0))
        axis.yaxis.set_major_locator(MaxNLocator(nbins=6, steps=[1, 2, 5, 10], integer=True))
        axis.grid(axis="y", color="#e8e8e8", linewidth=.7)
        axis.set_axisbelow(True)
    figure.suptitle("Joint estimation of member tastes, precisions, and pair transparency", fontsize=16, y=.97)
    figure.text(.5, .91, "1,304 pair-waves | 2,608 member-waves | 54 choices per pair-wave: 18 per member and 18 collective",
                ha="center", fontsize=10, color="#444444")
    figure.text(.06, .075, "Dashed lines: estimation bounds. Member counts use 0.1% relative tolerance; transparency uses the saved absolute tolerance.",
                fontsize=9, color="#444444")
    figure.text(.06, .035, "Unreported transparency has a flat likelihood with member parameters held fixed; this check is not a joint likelihood profile. All-pair denominator retained.",
                fontsize=9, color="#444444")
    figure.subplots_adjust(left=.06, right=.98, bottom=.22, top=.81, wspace=.27)
    figure.savefig(OUTPUT / "parameter_distributions.pdf")
    figure.savefig(OUTPUT / "parameter_distributions.png", dpi=180)
    plt.close(figure)


def write_readme(pairs, summary, fits, member_comparison, pair_comparison, metadata):
    pooled = fits.loc[fits["sample"] == "pooled"].iloc[0]
    lines = ["# Five-parameter joint-estimation diagnostics", "",
             "One joint maximum-likelihood estimator fits rho_i, r_i, rho_j, r_j, and phi to 54 observed choices per pair-wave: "
             "18 individual choices from each member and 18 collective choices. The full model ties group precision to the member precisions and phi. "
             "MM and prior individual MLE supply starting families and comparison values; they are not separate joint estimators.", "",
             f"Sample: {len(pairs):,} pair-waves (652 pairs, two waves), with 2,608 updated member-wave estimates. "
             "Collective choices therefore contribute to the updated member estimates.", "",
             "## Pooled estimates", "",
             "| Parameter | Reported / all | Median | IQR | At/near lower | At/near upper |",
             "|---|---:|---:|---:|---:|---:|"]
    for row in summary.loc[summary["sample"] == "pooled"].itertuples(index=False):
        lines.append(f"| {row.parameter} | {row.n_reported:,} / {row.n_all:,} | {row.median:.4g} | "
                     f"[{row.p25:.4g}, {row.p75:.4g}] | {row.n_lower_bound:,} ({row.pct_lower_bound_all:.1f}%) | "
                     f"{row.n_upper_bound:,} ({row.pct_upper_bound_all:.1f}%) |")
    lines.extend(["", f"Selected-fit numerical convergence: {int(pooled.n_converged):,}/{int(pooled.n_pairs):,}. "
                  "Optimizer convergence is not a guarantee of a global maximum."])
    if "refinement_source" in metadata:
        previous = metadata["refinement_source"]["configuration"]
        lines.extend(["", "The final continuation reoptimized all 1,304 selected best points from the earlier multi-start run, "
                      f"using tighter L-BFGS-B tolerances (ftol {metadata['optimizer_ftol']:g}, gtol {metadata['optimizer_gtol']:g}). "
                      "Earlier candidate points remained eligible. The inherited MM/MLE start families and original numerical settings "
                      f"(ftol {previous['optimizer_ftol']:g}, gtol {previous['optimizer_gtol']:g}) are preserved in the metadata's "
                      "refinement_source configuration. Fixed-nuisance phi-slice and stationarity checks can restart all five parameters; "
                      "their restart and exhaustion counts are in the fit summary."])
    lines.extend(["", "## Comparisons", ""])
    for method, title in (("mm", "NLLS/MM"), ("mle", "prior individual MLE")):
        common = pair_comparison.loc[pair_comparison[f"both_phi_reported_{method}"]]
        lines.append(f"- Against {title}: median absolute member-rho change = "
                     f"{member_comparison[f'rho_joint_minus_{method}'].abs().median():.4g}; "
                     f"median absolute log-precision change = {member_comparison[f'log_r_joint_minus_{method}'].abs().median():.4g}. "
                     f"In {len(common):,} pair-waves with both phi estimates reported, median absolute phi change = "
                     f"{common[f'phi_joint_minus_conditional_{method}'].abs().median():.4g}.")
        lines.append(f"- Full-likelihood gain from the saved feasible {method.upper()}-start benchmark: "
                     f"median {pooled[f'gain_vs_{method}_start_median']:.4g}, "
                     f"minimum {pooled[f'gain_vs_{method}_start_min']:.4g}; "
                     f"{int(pooled[f'n_gain_vs_{method}_start_negative_1e7']):,} below -1e-7.")
    lines.extend(["", "Likelihood gains compare points evaluated under the same full joint likelihood, not the original MM objective. "
                  "Earlier phi estimates condition on fixed member parameters; the new estimates update all five parameters. "
                  "Differences in phi are not differences between two joint estimators.", "",
                  "## Files", "",
                  "- [Parameter distributions PDF](parameter_distributions.pdf) and [PNG](parameter_distributions.png): "
                  "rho and precision pool both members; phi uses pair-waves. Precision uses a logarithmic axis. "
                  "Bound lines and counts retain boundary mass. Plotting copies alone are clipped for floating-point roundoff.",
                  "- [Parameter summary](parameter_summary.csv): pooled and separate-wave moments, quantiles, unreported counts, and bound counts. "
                  "Percentages use all observations; separate reported-only percentages are also supplied.",
                  "- [Member comparisons](member_comparison.csv): updated estimates and fixed NLLS/MM and refined individual-MLE estimates, matched by member and wave.",
                  "- [Pair comparisons](pair_comparison.csv): joint estimates and earlier fixed-member conditional-phi estimates, matched by pair and wave. "
                  "Earlier conditional LR summaries are retained solely as earlier-result columns.",
                  "- [Fit summary](fit_summary.csv): convergence, selected starts, boundary counts, likelihood components, and full-likelihood gains by wave.",
                  "- [Plotting script](../plot_diagnostics.py): from Code, run `python section7/joint_estimation/plot_diagnostics.py`.", "",
                  "## Interpretation", "",
                  "These are empirical distributions of fitted points, not estimates of a latent population distribution. "
                  "Numerical caps and weak identification can create boundary concentrations. Saved member flags use relative bound tolerance "
                  f"{metadata['boundary_relative_tolerance']:g}; phi flags use absolute tolerance {metadata['phi_boundary_tolerance']:g}.", "",
                  "A missing reported phi means the phi likelihood was flat with the selected member parameters held fixed. "
                  "The raw optimizer coordinate remains in phi_optimizer. This conditional flatness check does not reoptimize the four member parameters "
                  "and is not a joint profile-likelihood identification assessment. It does not establish that joint phi uncertainty is zero or infinite. "
                  "When phi is unreported and member precisions differ, its implied weight and group precision are also unreported; "
                  "their raw optimizer values remain separate fields. A fixed-nuisance phi-slice check used to improve starting points is likewise not a joint profile interval. "
                  "Unreported cases are omitted from phi bars while the all-pair denominator is retained.", "",
                  "No joint profile likelihoods, confidence sets, standard errors, or bootstrap uncertainty are computed here. "
                  "The 54 observations per pair-wave and local optimization warrant care when interpreting point estimates.", "",
                  "## Provenance", "",
                  "- [Joint pair estimates](../results/pair_estimates.csv), [member estimates](../results/member_estimates.csv), "
                  "and [fit metadata](../results/fit_metadata.json). Input output hashes are verified before generating diagnostics."])
    for label, source in {**{f"member_{k}": v for k, v in MEMBER_SOURCES.items()},
                          **{f"conditional_phi_{k}": v for k, v in PAIR_SOURCES.items()}}.items():
        lines.append(f"- {label}: `{source.relative_to(CODE)}`; SHA-256 `{hashlib.sha256(source.read_bytes()).hexdigest()}`.")
    (OUTPUT / "README.md").write_text("\n".join(lines) + "\n")


def main():
    pairs, members, metadata = load_results()
    summary = summarize_parameters(pairs, members, metadata)
    member_comparison = compare_members(members)
    pair_comparison = compare_pairs(pairs)
    fits = summarize_fits(pairs, members, metadata)
    OUTPUT.mkdir(parents=True, exist_ok=True)
    for name, frame in [("parameter_summary", summary), ("member_comparison", member_comparison),
                        ("pair_comparison", pair_comparison), ("fit_summary", fits)]:
        frame.to_csv(OUTPUT / f"{name}.csv", index=False, float_format="%.12g")
    plt.rcParams.update({"font.size": 10, "axes.titlesize": 12, "axes.labelsize": 11,
                         "axes.spines.top": False, "axes.spines.right": False,
                         "pdf.fonttype": 42, "ps.fonttype": 42})
    plot_distributions(pairs, members, summary, metadata)
    write_readme(pairs, summary, fits, member_comparison, pair_comparison, metadata)
    print(summary.to_string(index=False))
    print(f"Saved joint-estimation diagnostics: {OUTPUT}")


if __name__ == "__main__":
    main()
