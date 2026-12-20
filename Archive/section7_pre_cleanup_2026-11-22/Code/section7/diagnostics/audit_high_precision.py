"""Identify upper-bound MLE fits and audit their individual choice patterns."""

import hashlib
import json
from pathlib import Path
import sys

import numpy as np
import pandas as pd

DIRECTORY = Path(__file__).resolve().parent
CODE = DIRECTORY.parents[1]
sys.path.insert(0, str(DIRECTORY.parent))
import estimate_model as em

SOURCE = CODE / "results/section7/mle_individual/estimation/member_estimates.csv"
OUTPUT = DIRECTORY / "mle/high_precision"


def main():
    OUTPUT.mkdir(parents=True, exist_ok=True)
    members = pd.read_csv(SOURCE, dtype={"id": str})
    metadata = json.loads(SOURCE.with_name("member_estimates_metadata.json").read_text())
    assert hashlib.sha256(SOURCE.read_bytes()).hexdigest() == metadata["output_sha256"]
    for name, expected in metadata["data_sha256"].items():
        assert hashlib.sha256((CODE / "data" / name).read_bytes()).hexdigest() == expected
    raw, _ = em.load_data()
    choices = raw.loc[raw.game_type == 1].copy()
    assert choices.groupby(["id", "t"]).round_number.agg(["count", "nunique"]).eq(18).all().all()
    ax, ay = choices.intercept_x, choices.intercept_y
    x, y = choices.coord_x, choices.coord_y
    # Integer KRW arithmetic avoids false violations at exactly equal payoffs.
    choices["fosd_raw"] = (ay - ax) * (x - y) > 0
    choices["fosd_grid"] = (
        (ay - ax) * (ax * choices.idx - ay * (100 - choices.idx)) > 0
    )
    cost = x / ax + y / ay
    swap_cost = y / ax + x / ay
    choices["swap_saving_fraction"] = 1 - swap_cost / cost
    choices["fosd_saving_gt_01"] = choices.fosd_raw & (choices.swap_saving_fraction > .01)
    choices["fosd_saving_gt_05"] = choices.fosd_raw & (choices.swap_saving_fraction > .05)
    choices["fosd_saving_gt_10"] = choices.fosd_raw & (choices.swap_saving_fraction > .10)
    expensive = np.where(ax < ay, x, y)
    choices["expensive_payoff_share"] = expensive / (x + y)
    choices["fosd_expensive_share_gt_06"] = (
        choices.fosd_raw & (choices.expensive_payoff_share > .6)
    )
    choices["corner"] = (x == 0) | (y == 0)
    choices["expensive_corner"] = choices.corner & choices.fosd_raw
    choices["cheap_corner"] = (
        ((y == 0) & (ax > ay)) | ((x == 0) & (ay > ax))
    )
    choices["equal_payoffs_1krw"] = (x - y).abs() <= 1
    choices["budget_midpoint_1krw"] = (
        ((x - ax / 2).abs() <= 1) & ((y - ay / 2).abs() <= 1)
    )
    choices["payoff_gap_krw"] = (x - y).abs()

    indicators = [
        "fosd_raw", "fosd_grid", "fosd_saving_gt_01", "fosd_saving_gt_05",
        "fosd_saving_gt_10", "fosd_expensive_share_gt_06", "corner",
        "expensive_corner", "cheap_corner", "equal_payoffs_1krw",
        "budget_midpoint_1krw",
    ]
    counts = choices.groupby(["id", "t"])[indicators].sum().add_suffix("_n").reset_index()
    roster = members.merge(counts, on=["id", "t"], validate="one_to_one")
    high = roster.loc[roster.r_upper_bound == 1].copy()
    high["wave"] = high.t.map({0: "baseline", 1: "endline"})
    high = high.sort_values(["id", "t"])
    high.to_csv(OUTPUT / "high_precision_member_waves.csv", index=False)
    people = high.groupby("id").agg(
        high_precision_waves=("t", "size"),
        waves_with_fosd=("fosd_raw_n", lambda s: int((s > 0).sum())),
        fosd_choices=("fosd_raw_n", "sum"),
        expensive_corner_choices=("expensive_corner_n", "sum"),
    )
    people.to_csv(OUTPUT / "high_precision_people.csv")

    rows = choices.merge(
        high[["id", "t", "rho_hat", "r_hat", "rho_lower_bound"]],
        on=["id", "t"], how="inner", validate="many_to_one",
    ).sort_values(["id", "t", "round_number"])
    rows["tremble_posterior"] = np.nan
    rows["fosd_dominated_on_model_grid"] = False
    for _, group in rows.groupby(["id", "t"], sort=False):
        budgets = group[["ax", "ay"]].to_numpy()
        utility = em.utility(em.grid_payoffs(budgets), group.rho_hat.iloc[0])
        indices = group.idx.to_numpy(dtype=int)
        r = group.r_hat.iloc[0]
        logp = np.array([
            em.loglik_given_U(utility[t:t + 1], indices[t:t + 1], r)
            for t in range(len(group))
        ])
        rows.loc[group.index, "tremble_posterior"] = np.exp(em.LOG_TREMBLE - logp)
        # Check actual FOSD domination by another AVAILABLE model-grid point,
        # not just the larger continuous budget set.
        k = np.arange(101)
        gx = group.intercept_x.to_numpy()[:, None] * k
        gy = group.intercept_y.to_numpy()[:, None] * (100 - k)
        lo, hi = np.minimum(gx, gy), np.maximum(gx, gy)
        selected_lo = lo[np.arange(len(group)), indices, None]
        selected_hi = hi[np.arange(len(group)), indices, None]
        dominated = ((lo >= selected_lo) & (hi >= selected_hi)
                     & ((lo > selected_lo) | (hi > selected_hi))).any(axis=1)
        rows.loc[group.index, "fosd_dominated_on_model_grid"] = dominated
    rows.to_csv(OUTPUT / "high_precision_choices.csv", index=False)

    subsets = [
        ("all", roster), ("not_upper_bound", roster.loc[roster.r_upper_bound == 0]),
        ("r_at_upper_bound", high), ("r_ge_1000", roster.loc[roster.r_hat >= 1000]),
        ("r_ge_5000", roster.loc[roster.r_hat >= 5000]),
        ("upper_r_lower_rho", high.loc[high.rho_lower_bound == 1]),
        ("upper_r_other_rho", high.loc[high.rho_lower_bound == 0]),
    ]
    summary = []
    for name, group in subsets:
        summary.append({
            "sample": name, "n_member_waves": len(group), "n_people": group.id.nunique(),
            "rho_median": group.rho_hat.median(), "ccei_mean": group.ccei_i.mean(),
            "any_fosd_n": int((group.fosd_raw_n > 0).sum()),
            "fosd_choices_n": int(group.fosd_raw_n.sum()),
            "any_fosd_saving_gt_01_n": int((group.fosd_saving_gt_01_n > 0).sum()),
            "any_fosd_saving_gt_05_n": int((group.fosd_saving_gt_05_n > 0).sum()),
            "any_fosd_saving_gt_10_n": int((group.fosd_saving_gt_10_n > 0).sum()),
            "any_fosd_expensive_share_gt_06_n": int((group.fosd_expensive_share_gt_06_n > 0).sum()),
            "any_expensive_corner_n": int((group.expensive_corner_n > 0).sum()),
            "all_cheap_corners_n": int((group.cheap_corner_n == 18).sum()),
            "all_corners_n": int((group.corner_n == 18).sum()),
            "all_equal_payoffs_1krw_n": int((group.equal_payoffs_1krw_n == 18).sum()),
            "all_budget_midpoints_1krw_n": int((group.budget_midpoint_1krw_n == 18).sum()),
            "rho_lower_n": int(group.rho_lower_bound.sum()),
        })
    table = pd.DataFrame(summary)
    table.to_csv(OUTPUT / "summary.csv", index=False)
    dominated = rows.loc[rows.fosd_raw]
    result = {
        "definition": "r >= 9990, within 0.1% of the upper bound 10000",
        "high_member_waves": len(high), "high_people": high.id.nunique(),
        "high_both_waves_people": int((people.high_precision_waves == 2).sum()),
        "high_with_fosd_member_waves": int((high.fosd_raw_n > 0).sum()),
        "high_with_fosd_people": int((people.waves_with_fosd > 0).sum()),
        "high_without_fosd_member_waves": int((high.fosd_raw_n == 0).sum()),
        "high_individual_choices": len(rows), "raw_fosd_choices": len(dominated),
        "model_grid_fosd_choices": int(rows.fosd_grid.sum()),
        "raw_fosd_median_payoff_gap_krw": dominated.payoff_gap_krw.median(),
        "raw_fosd_median_swap_saving_pct": 100 * dominated.swap_saving_fraction.median(),
        "raw_fosd_tremble_posterior_gt_half_n": int((dominated.tremble_posterior > .5).sum()),
        "raw_fosd_also_dominated_on_model_grid_n": int(
            (rows.fosd_raw & rows.fosd_dominated_on_model_grid).sum()),
        "source_sha256": metadata["output_sha256"],
        "audit_source_sha256": hashlib.sha256(Path(__file__).read_bytes()).hexdigest(),
        "data_sha256": metadata["data_sha256"],
    }
    (OUTPUT / "summary.json").write_text(json.dumps(result, indent=2) + "\n")
    lines = [
        "# High-precision individual MLE audit", "",
        f"High precision means r >= 9,990 (the existing upper-bound flag). "
        f"There are {len(high)} member-waves from {high.id.nunique()} people; "
        f"{result['high_both_waves_people']} people are high in both waves.",
        "",
        "High r is not itself a problem. Repeated choices close to the fitted "
        "utility optimum, including a stable cheap-corner or midpoint rule, "
        "can legitimately give a high precision estimate.",
        "",
        f"Among these {len(high)} member-waves, "
        f"{int((high.cheap_corner_n == 18).sum())} choose the cheaper-security "
        f"corner in all 18 rounds, {int((high.corner_n == 18).sum())} choose "
        f"a corner in every round, and {int(high.rho_lower_bound.sum())} "
        "also have rho near its lower bound. Which corner is chosen matters "
        "for consistency with the symmetric expected-utility model.",
        "",
        f"Of these {len(high)} member-waves, "
        f"{result['high_with_fosd_member_waves']} have at least one strictly "
        f"FOSD-dominated raw choice and "
        f"{result['high_without_fosd_member_waves']} have none. "
        f"The violating high-r waves belong to "
        f"{result['high_with_fosd_people']} distinct people.",
        "",
        "With two equally likely states, a raw FOSD violation buys more payoff "
        "in the strictly more expensive security. Swapping state payoffs "
        "preserves the payoff distribution at a lower cost, permitting a "
        "strict improvement. This differs from componentwise dominance and "
        "from GARP/CCEI. The sign test uses raw integer KRW amounts, without "
        "snapping choices. Model-grid counts are reported separately.",
        "",
        "Violation size matters: the median raw violation among high-r choices "
        f"has a payoff imbalance of {result['raw_fosd_median_payoff_gap_krw']:.0f} "
        "KRW and a state-swap saving of "
        f"{result['raw_fosd_median_swap_saving_pct']:.3f}% of expenditure. "
        "The summary includes 1%, 5%, and 10% swap-saving thresholds and "
        "a more-than-60%-of-payoffs-in-the-expensive-state criterion.",
        "",
        "Posterior tremble probability is (.02/101) divided by the fitted "
        "choice probability. This is a model-based responsibility, not an "
        "observed classification. A high-r fit can accommodate an unlikely "
        "choice through the tremble mixture. Small violations may instead "
        "receive high probability from the random-utility component. The "
        "finite model grid can omit a continuously feasible dominating choice.",
        "",
        "Counts show association, not that dominated choices caused a large "
        "r. No counterfactual re-estimation was performed.",
        "",
        "## Files", "",
        "- [Member-wave roster](high_precision_member_waves.csv): all high-r "
        "IDs/waves, estimates, CCEI, and choice-pattern counts.",
        "- [Person roster](high_precision_people.csv): unique IDs with the "
        "number of high-r and violating waves.",
        "- [Round-level audit](high_precision_choices.csv): raw choices, "
        "dominance/severity flags, grid checks, and tremble responsibilities.",
        "- [Summary by subgroup and high-r threshold](summary.csv).",
        "- [Summary and source fingerprints](summary.json).",
        "- [Generation script](../../audit_high_precision.py).", "",
        "Equal-payoff and budget-midpoint counts allow 1 KRW of rounding "
        "per payoff; all-corner and cheap-corner counts use exact zero "
        "payoffs. These are distinct choice rules.", "",
        "From Code with the Section 7 environment active:", "",
        "    python section7/diagnostics/audit_high_precision.py", "",
    ]
    (OUTPUT / "README.md").write_text("\n".join(lines))
    print(json.dumps(result, indent=2))
    print(table.to_string(index=False))


if __name__ == "__main__":
    main()
