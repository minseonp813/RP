"""Plot observed CCEI by precision quantiles from the saved joint estimates."""

from pathlib import Path

import matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt
import numpy as np
import pandas as pd

from plot_diagnostics import load_results


OUTPUT = Path(__file__).resolve().parent / "table4/appendix"


def main():
    _, members, _ = load_results()
    # Keep precision ties together; duplicate upper quantiles collapse.
    members["quantile"] = pd.qcut(members.r_hat, 10, labels=False, duplicates="drop")
    groups = members.groupby("quantile").agg(
        n=("id", "size"), mean_ccei=("ccei_i", "mean"),
        r_min=("r_hat", "min"), r_max=("r_hat", "max")).reset_index(drop=True)
    boundaries = np.r_[0, groups.n.cumsum().to_numpy()] / len(members) * 100
    groups["percentile_lower"] = np.rint(boundaries[:-1]).astype(int)
    groups["percentile_upper"] = np.rint(boundaries[1:]).astype(int)
    groups["percentile_group"] = [f"{lo}-{hi}" for lo, hi in
        zip(groups.percentile_lower, groups.percentile_upper)]
    OUTPUT.mkdir(parents=True, exist_ok=True)
    groups.to_csv(OUTPUT / "precision_ccei_quantiles.csv", index=False)

    figure, axis = plt.subplots(figsize=(6.2, 4.5))
    positions = np.arange(len(groups))
    axis.plot(positions, groups.mean_ccei, marker="o", color="#1f4e79", lw=1.4, ms=5)
    for x, mean in zip(positions, groups.mean_ccei):
        axis.annotate(f"{mean:.3f}", (x, mean), xytext=(0, 8),
                      textcoords="offset points", ha="center", fontsize=9)
    axis.set_xticks(positions, groups.percentile_group)
    axis.set_xlabel(r"Empirical percentile group of estimated precision $\hat r_m$", labelpad=9)
    axis.set_ylabel("Mean individual CCEI")
    axis.set_ylim(.70, 1.0)
    axis.set_yticks(np.arange(.70, 1.001, .05))
    axis.grid(axis="y", color=".88", lw=.6)
    axis.set_axisbelow(True)
    axis.spines[["top", "right"]].set_visible(False)
    figure.tight_layout()
    figure.savefig(OUTPUT / "precision_ccei_quantiles.pdf")
    plt.close(figure)
    print(groups.to_string(index=False))
    for side in ("lower", "upper"):
        count = int(members[f"r_{side}_bound"].sum())
        print(f"Precision at {side} bound: {count}/{len(members)} = {100*count/len(members):.4f}%")


if __name__ == "__main__":
    main()
