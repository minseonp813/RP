"""Validated readers and parameter summaries for current joint-estimation outputs."""

import hashlib
import json
from pathlib import Path

import numpy as np
import pandas as pd

DIRECTORY = Path(__file__).resolve().parent
RESULTS = DIRECTORY / "results"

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
    for method in ("mm", "mle"):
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
