"""
table_precision_distance.py
===========================

Re-estimates Table 3 of the paper with the structural precision estimates in
place of the CCEI, using the paper's specification exactly: the 2,560
member-waves with defined distance, M_ig as a control, class
fixed effects in Columns (1)-(2) and (4)-(5), individual fixed effects in
Columns (3) and (6), the paper's control sets, and class-clustered standard
errors.  Columns (1)-(3) use the higher-precision indicator (r_hat_i >= r_hat_j);
Columns (4)-(6) use log(r_hat_i / r_hat_j), standardized.  The script first
reproduces the paper's Table 3 as a check.

Outputs: estimation/tables/tab_precision_table3.tex, estimation/table3_check.csv,
         estimation/tables/tab_both_proxies.tex (CCEI and precision entered together)
"""

import argparse
import json
import os
from pathlib import Path
import numpy as np, pandas as pd
import statsmodels.api as sm
from config import DATA, EST, TBL, ensure_output_dirs

parser = argparse.ArgumentParser(description=__doc__)
parser.add_argument("--estimator", choices=["mm", "mle", "joint"], default="mm")
parser.add_argument("--members", type=Path)
args = parser.parse_args()
ensure_output_dirs()
D = EST; T = TBL
SUFFIX = "_" + args.estimator
default_members = {
    "mm": Path(EST) / "member_estimates_mm.csv",
    "mle": Path(EST) / "member_estimates.csv",
    "joint": Path(__file__).resolve().parent / "joint_estimation/results/member_estimates.csv",
}
members_path = args.members or default_members[args.estimator]

pi = pd.read_stata(DATA / "panel_individual.dta", convert_categoricals=False).copy()
pi["id"] = pi["id"].astype(str); pi["t"] = pi["post"].astype(float)
mem = pd.read_csv(members_path); mem["id"] = mem["id"].astype(str)
mem = mem[["id", "t", "rho_hat", "r_hat", "group_id"]].rename(columns={"group_id": "gid_est"})
d = pi.merge(mem, on=["id", "t"], how="left", validate="one_to_one")
# partner's estimates
partner = mem.rename(columns={"id": "partner_id", "rho_hat": "rho_hat_j", "r_hat": "r_hat_j"}).drop(columns="gid_est")
d["partner_id"] = d["partner_id"].astype(str)
d = d.merge(partner, on=["partner_id", "t"], how="left", validate="many_to_one")
assert d.r_hat.notna().all() and d.r_hat_j.notna().all()

d["higher_r"] = (d.r_hat >= d.r_hat_j).astype(float)
d["log_ratio_r"] = np.log(d.r_hat / d.r_hat_j)
log_ratio_sd = float(d.log_ratio_r.std())
d["log_ratio_r_sd"] = d.log_ratio_r / log_ratio_sd
d["higher_ccei"] = d["HighCCEI_both_high"].astype(float)
d["ccei_gap"] = d["ccei_gap_ij"].astype(float)

# balanced sample as in the do-file
d = d[d.I_ccei.notna() & d.M_ccei.notna()].copy()   # 2,560 member-waves as in Table 3
d["cls"] = d["class"].astype(int)

group = "mathscore_i mathscore_diff height_i height_diff outgoing_i outgoing_diff opened_i opened_diff agreeable_i agreeable_diff conscientious_i conscientious_diff stable_i stable_diff female_i_male_j male_i_female_j".split()
group_nog = [v for v in group if v not in ("female_i_male_j", "male_i_female_j")]
friend = "inclass_n_friends_i inclass_n_diff inclass_popularity_i inclass_pop_diff".split()
missing = "mathscore_diff_missing outgoing_diff_missing opened_diff_missing agreeable_diff_missing conscientious_diff_missing stable_diff_missing".split()
share = "corner_share_i corner_share_diff mid_share_i mid_share_diff".split()
for v in group + friend + missing + share:
    d[v] = d[v].astype(float).fillna(0.0)


def ols_fe(y, X, fe, cluster):
    """OLS with absorbed fixed effects (within transformation) and cluster-robust SE."""
    df = pd.concat([y, X], axis=1)
    dm = df - df.groupby(fe).transform("mean")
    Xm = dm[X.columns].values; ym = dm[y.name].values
    keep = Xm.std(axis=0) > 1e-12
    Xk = Xm[:, keep]
    beta = np.linalg.lstsq(Xk, ym, rcond=None)[0]
    e = ym - Xk @ beta
    XtX_inv = np.linalg.pinv(Xk.T @ Xk)
    meat = np.zeros((Xk.shape[1], Xk.shape[1]))
    for g in np.unique(cluster):
        idx = cluster == g
        s = Xk[idx].T @ e[idx]
        meat += np.outer(s, s)
    G = len(np.unique(cluster)); N, K = Xk.shape
    # fixed effects are nested within clusters (class, or individual), so, as in
    # reghdfe, they do not enter the degrees-of-freedom correction
    adj = G / (G - 1) * (N - 1) / (N - K)
    V = adj * XtX_inv @ meat @ XtX_inv
    b = pd.Series(np.nan, index=X.columns); se = pd.Series(np.nan, index=X.columns)
    b[X.columns[keep]] = beta; se[X.columns[keep]] = np.sqrt(np.diag(V))
    r2 = 1 - (e ** 2).sum() / ((ym - ym.mean()) ** 2).sum()
    return b, se, N, r2


def spec(xvar, col):
    if col == 1:
        return [xvar, "M_ccei"], "cls"
    if col == 2:
        return [xvar, "M_ccei"] + group + friend + missing + share, "cls"
    return [xvar, "M_ccei"] + group_nog + friend + missing + share, "id"


from scipy.stats import norm as _norm
def stars(b, se):
    p = 2 * (1 - _norm.cdf(abs(b / se)))
    return "$^{**}$" if p < 0.01 else "$^{*}$" if p < 0.05 else "$^{+}$" if p < 0.1 else ""

def fmt(b):
    v = "%.3f" % b
    return "0.000" if v == "-0.000" else v

def run_table(xvars, fname, labels, show_controls=True):
    cols = []
    for xvar in xvars:
        for c in (1, 2, 3):
            rhs, fe = spec(xvar, c)
            b, se, N, r2 = ols_fe(d["I_ccei"], d[rhs], d[fe], d["cls"].values)
            cols.append({"x": xvar, "col": c, "b": b, "se": se, "N": N, "r2": r2, "fe": "Class" if fe == "cls" else "Individual"})
    show = xvars + ["M_ccei"]
    if show_controls:
        show += ["mathscore_i", "mathscore_diff", "inclass_popularity_i", "inclass_pop_diff"]
    lines = [r"\begin{tabular}{l" + "c" * len(cols) + "}", r"\toprule \hline",
             "Dependent variable: $I_{ig}$ & " + " & ".join("(%d)" % (k + 1) for k in range(len(cols))) + r" \\",
             r"\multicolumn{%d}{l}{\hspace{1em} Mean: 0.5, SD: 0.32} \\ \midrule" % (len(cols) + 1)]
    for v in show:
        bb = []; ss = []
        for c in cols:
            if v in c["b"].index and not np.isnan(c["b"][v]):
                bb.append(fmt(c["b"][v]) + stars(c["b"][v], c["se"][v])); ss.append("(%.3f)" % c["se"][v])
            else:
                bb.append(""); ss.append("")
        if all(x == "" for x in bb):
            continue
        lines.append("%s & %s \\\\" % (labels.get(v, v), " & ".join(bb)))
        lines.append(" & %s \\\\" % " & ".join(ss))
    lines.append(r"\midrule")
    lines.append("N & " + " & ".join("%d" % c["N"] for c in cols) + r" \\")
    lines.append("Within R-squared & " + " & ".join("%.3f" % c["r2"] for c in cols) + r" \\")
    lines.append("Fixed effects & " + " & ".join(c["fe"] for c in cols) + r" \\")
    lines.append("Individual and friendship controls & " + " & ".join("X" if c["col"] > 1 else "" for c in cols) + r" \\")
    lines.append("Corner/midpoint share controls & " + " & ".join("X" if c["col"] > 1 else "" for c in cols) + r" \\")
    lines += [r"\hline \bottomrule", r"\end{tabular}"]
    open(os.path.join(T, fname), "w").write("\n".join(lines) + "\n")
    return cols


labels = {"higher_ccei": "Higher CCEI$_i$", "ccei_gap": "CCEI$_i-$CCEI$_j$", "higher_r": "Higher $\\hat r_i$",
          "log_ratio_r_sd": "$\\log(\\hat r_i/\\hat r_j)$, standardized", "M_ccei": "$M_{ig}$",
          "mathscore_i": "Math score$_i$", "mathscore_diff": "Math score$_{diff}$",
          "inclass_popularity_i": "In-degree$_i$", "inclass_pop_diff": "In-degree$_{diff}$"}

# check: reproduce Table 3
chk = run_table(["higher_ccei", "ccei_gap"], "tab_table3_check" + SUFFIX + ".tex", labels)
pd.DataFrame([{"x": c["x"], "col": c["col"], "b": c["b"][c["x"]], "se": c["se"][c["x"]], "N": c["N"], "r2_within": c["r2"]} for c in chk]).to_csv(os.path.join(D, "table3_check" + SUFFIX + ".csv"), index=False)
print("Table 3 check (paper: -0.096/-0.081/-0.090; -0.249/-0.227/-0.214):")
print(pd.read_csv(os.path.join(D, "table3_check" + SUFFIX + ".csv")).round(3).to_string(index=False))

# main: structural precision
main = run_table(["higher_r", "log_ratio_r_sd"], "tab_precision_table3" + SUFFIX + "_compact.tex", labels, show_controls=False)
table4 = pd.DataFrame([{"x": c["x"], "col": k + 1, "b": c["b"][c["x"]], "se": c["se"][c["x"]], "M_b": c["b"]["M_ccei"], "M_se": c["se"]["M_ccei"], "N": c["N"], "r2_within": c["r2"]} for k, c in enumerate(main)])
table4.to_csv(os.path.join(D, "table4_coefficients" + SUFFIX + ".csv"), index=False)
Path(D, "table4_metadata" + SUFFIX + ".json").write_text(json.dumps({"estimator": args.estimator, "members_source": str(members_path.resolve()), "panel_source": str((DATA / "panel_individual.dta").resolve()), "precision_standardization": "sample SD before excluding undefined distances", "precision_standardization_sd": log_ratio_sd, "precision_standardization_n": len(pi), "precision_uses_collective_choices": args.estimator == "joint", "r_squared": "within fixed effects", "cluster": "class", "fe_nested_in_cluster_df": True, "significance_reference": "normal"}, indent=2) + "\n")
print("Structural precision:")
print(pd.DataFrame([{"x": c["x"], "col": c["col"], "b": c["b"][c["x"]], "se": c["se"][c["x"]], "N": c["N"], "r2": c["r2"]} for c in main]).round(3).to_string(index=False))

# both proxies together (appendix)
lines = [r"\begin{tabular}{lcccccc}", r"\toprule \hline",
         r"Dependent variable: $I_{ig}$ & (1) & (2) & (3) & (4) & (5) & (6) \\ \midrule"]
res = []
for pair_ in [("higher_ccei", "higher_r"), ("ccei_gap", "log_ratio_r_sd")]:
    for c in (1, 2, 3):
        rhs, fe = spec(pair_[0], c); rhs = [pair_[0], pair_[1]] + rhs[1:]
        b, se, N, r2 = ols_fe(d["I_ccei"], d[rhs], d[fe], d["cls"].values)
        res.append((pair_, c, b, se, N, r2, fe))
for v in ["higher_ccei", "higher_r", "ccei_gap", "log_ratio_r_sd", "M_ccei"]:
    bb = []; ss = []
    for (pr, c, b, se, N, r2, fe) in res:
        if v in b.index and not np.isnan(b[v]):
            bb.append(fmt(b[v]) + stars(b[v], se[v])); ss.append("(%.3f)" % se[v])
        else:
            bb.append(""); ss.append("")
    lines.append("%s & %s \\\\" % (labels[v], " & ".join(bb))); lines.append(" & %s \\\\" % " & ".join(ss))
lines.append(r"\midrule")
lines.append("N & " + " & ".join("%d" % r[4] for r in res) + r" \\")
lines.append("Within R-squared & " + " & ".join("%.3f" % r[5] for r in res) + r" \\")
lines.append("Fixed effects & " + " & ".join("Class" if r[6] == "cls" else "Individual" for r in res) + r" \\")
lines.append("Controls & " + " & ".join("X" if r[1] > 1 else "" for r in res) + r" \\")
lines += [r"\hline \bottomrule", r"\end{tabular}"]
open(os.path.join(T, "tab_both_proxies" + SUFFIX + ".tex"), "w").write("\n".join(lines) + "\n")
print("both proxies:")
for (pr, c, b, se, N, r2, fe) in res:
    print(pr, c, "%.3f (%.3f)  %.3f (%.3f)" % (b[pr[0]], se[pr[0]], b[pr[1]], se[pr[1]]))
print("SD used to standardize log ratio (all member-waves):", round(log_ratio_sd, 3), " corr(higher_r, higher_ccei) =", round(float(np.corrcoef(d.higher_r, d.higher_ccei)[0, 1]), 3))
