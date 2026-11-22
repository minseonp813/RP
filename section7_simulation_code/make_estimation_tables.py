"""
make_estimation_tables.py
=========================

LaTeX tables for the structural-estimation memo, from the outputs of
estimate_model.py, estimate_phi_profile.py, analyze_estimates.py, and
study_B_estimated_population.py.  Written to estimation/tables/.
"""

import os
import numpy as np, pandas as pd
import statsmodels.formula.api as smf
from scipy.stats import norm

D = "estimation"; T = os.path.join(D, "tables"); os.makedirs(T, exist_ok=True)
mem = pd.read_csv(os.path.join(D, "member_estimates.csv"))
pairs = pd.read_csv(os.path.join(D, "pair_estimates.csv"))
phis_joint = pd.read_csv(os.path.join(D, "phi_estimates.csv"))
phis_prof = pd.read_csv(os.path.join(D, "phi_profile_estimates.csv"))
est0 = pd.read_csv("output/studyB_estimated_population.csv")
est1 = pd.read_csv("output/studyB_estimated_population_tremble.csv")
f3 = lambda x: "%.3f" % x
f2 = lambda x: "%.2f" % x

# Table 1: member-level distributions ------------------------------------------
mem["log_r"] = np.log(mem.r_hat)
q = [.1, .25, .5, .75, .9]
rows = [("Estimated $\\log \\hat r_m$", mem.log_r), ("Estimated $\\hat\\rho_m$", mem.rho_hat), ("Individual CCEI", mem.ccei_i)]
lines = [r"\begin{tabular}{lccccccc}", r"\toprule \hline",
         r" & p10 & p25 & p50 & p75 & p90 & Mean & SD \\ \midrule"]
for name, s in rows:
    lines.append("%s & %s \\\\" % (name, " & ".join(f2(v) for v in [s.quantile(k) for k in q] + [s.mean(), s.std()])))
lines.append("Calibrated $\\log r$, $N(\\log 12, 3^2)$ & %s \\\\" % " & ".join(f2(v) for v in [norm.ppf(k, np.log(12), 3) for k in q] + [np.log(12), 3.0]))
lines.append("Calibrated $\\rho$, $\\log\\rho \\sim N(\\log 0.6, 1.5^2)$ & %s & & \\\\" % " & ".join(f2(np.exp(norm.ppf(k, np.log(0.6), 1.5))) for k in q))
lines.append(r"\midrule")
lines.append("\\multicolumn{8}{l}{Share of $\\hat r_m$ at the upper bound ($10^4$): %s; at the lower bound ($10^{-3}$): %s} \\\\" % (f3(mem.r_capped.mean()), f3((mem.r_hat <= 0.00101).mean())))
lines.append("\\multicolumn{8}{l}{Share of $\\hat\\rho_m$ at the lower bound ($0.005$, risk neutral): %s; at the upper bound ($10$): %s} \\\\" % (f3((mem.rho_hat <= 0.0051).mean()), f3((mem.rho_hat >= 9.99).mean())))
lines.append("\\multicolumn{8}{l}{Correlation of $\\log \\hat r_m$ with CCEI$_m$: %s (Spearman %s); across-wave correlation of $\\log \\hat r_m$: %s, of CCEI: %s} \\\\" % (
    f3(np.corrcoef(mem.log_r, mem.ccei_i)[0, 1]), f3(mem[["r_hat", "ccei_i"]].corr("spearman").iloc[0, 1]),
    f3(mem.pivot_table(index="id", columns="t", values="log_r").corr().iloc[0, 1]),
    f3(mem.pivot_table(index="id", columns="t", values="ccei_i").corr().iloc[0, 1])))
lines += [r"\hline \bottomrule", r"\end{tabular}"]
open(os.path.join(T, "tab_est_members.tex"), "w").write("\n".join(lines) + "\n")

# Table 2: CCEI by decile of r_hat ------------------------------------------------
mem["dec"] = pd.qcut(mem.log_r, 10, labels=False, duplicates="drop")
byb = mem.groupby("dec").agg(lr=("log_r", "mean"), r=("r_hat", "median"), ccei=("ccei_i", "mean"), sh1=("ccei_i", lambda s: (s >= 1 - 1e-9).mean()), n=("ccei_i", "size"))
lines = [r"\begin{tabular}{lcccc}", r"\toprule \hline", r"Decile of $\hat r_m$ & Median $\hat r_m$ & Mean CCEI & Share CCEI $=1$ & $N$ \\ \midrule"]
for d, r in byb.iterrows():
    lines.append("%d & %s & %s & %s & %d \\\\" % (d + 1, "%.3g" % r.r, f3(r.ccei), f3(r.sh1), r.n))
lines += [r"\hline \bottomrule", r"\end{tabular}"]
open(os.path.join(T, "tab_est_ccei_by_r.tex"), "w").write("\n".join(lines) + "\n")

# Table 3: distance regressions --------------------------------------------------
p = pairs.copy(); p["gid"] = p.group_id.astype(str)
def mk(d, i):
    return pd.DataFrame({"gid": d.gid, "I": d.I_i if i else 1 - d.I_i, "M": d.M_i if i else 1 - d.M_i,
                         "hi_c": ((d.ccei_i >= d.ccei_j) if i else (d.ccei_j >= d.ccei_i)).astype(int),
                         "hi_r": ((d.r_i >= d.r_j) if i else (d.r_j >= d.r_i)).astype(int),
                         "cd": (d.ccei_i - d.ccei_j) if i else (d.ccei_j - d.ccei_i),
                         "dlogr": np.log(d.r_i / d.r_j) if i else np.log(d.r_j / d.r_i),
                         "rn": ((d.rho_i <= 0.0051) if i else (d.rho_j <= 0.0051)).astype(int),
                         "rn_p": ((d.rho_j <= 0.0051) if i else (d.rho_i <= 0.0051)).astype(int)})
L = pd.concat([mk(p, True), mk(p, False)]).dropna(subset=["I"])
L["dlogr_sd"] = L.dlogr / L.dlogr.std()
specs = [("(1)", "I ~ hi_c + M"), ("(2)", "I ~ hi_r + M"), ("(3)", "I ~ hi_c + hi_r + M"), ("(4)", "I ~ cd + M"),
         ("(5)", "I ~ dlogr_sd + M"), ("(6)", "I ~ cd + dlogr_sd + M"), ("(7)", "I ~ hi_c + rn + rn_p + M")]
fits = [smf.ols(f, data=L).fit(cov_type="cluster", cov_kwds={"groups": L.gid}) for _, f in specs]
labels = {"hi_c": "Higher CCEI$_i$", "hi_r": "Higher $\\hat r_i$", "cd": "CCEI$_i-$CCEI$_j$", "dlogr_sd": "$\\log(\\hat r_i/\\hat r_j)$, standardized",
          "rn": "Risk-neutral type, own", "rn_p": "Risk-neutral type, partner", "M": "$M_{ig}$"}
lines = [r"\begin{tabular}{l" + "c" * len(specs) + "}", r"\toprule \hline",
         "Dependent variable: $I_{ig}$ & " + " & ".join(s[0] for s in specs) + r" \\ \midrule"]
for var in ["hi_c", "hi_r", "cd", "dlogr_sd", "rn", "rn_p", "M"]:
    c = []; s = []
    for m in fits:
        if var in m.params.index:
            c.append(f3(m.params[var])); s.append("(%s)" % f3(m.bse[var]))
        else:
            c.append(""); s.append("")
    lines.append("%s & %s \\\\" % (labels[var], " & ".join(c)))
    lines.append(" & %s \\\\" % " & ".join(s))
lines.append(r"\midrule")
lines.append("Observations & " + " & ".join("%d" % m.nobs for m in fits) + r" \\")
lines.append("$R^2$ & " + " & ".join(f3(m.rsquared) for m in fits) + r" \\")
lines += [r"\hline \bottomrule", r"\end{tabular}"]
open(os.path.join(T, "tab_est_distance.tex"), "w").write("\n".join(lines) + "\n")

# Table 4: free collective weights -------------------------------------------------
p["hi_r_is_i"] = p.r_i >= p.r_j
p["a_hiR"] = np.where(p.hi_r_is_i, p.alpha_free, 1 - p.alpha_free)
p["a_hiC"] = np.where(p.ccei_i >= p.ccei_j, p.alpha_free, 1 - p.alpha_free)
p["taste_gap"] = np.abs(np.log(p.rho_i / p.rho_j)); p["nocap"] = (p.r_i < 9000) & (p.r_j < 9000)
one_rn = (p.rho_i <= 0.0051) ^ (p.rho_j <= 0.0051)
p["a_rn"] = np.where(p.rho_i <= 0.0051, p.alpha_free, 1 - p.alpha_free)
subs = [("All pair-waves", np.ones(len(p), bool)), ("Neither $\\hat r$ at the upper bound", p.nocap),
        ("$|\\log(\\hat\\rho_i/\\hat\\rho_j)| > 1$", p.taste_gap > 1), ("Interior $\\hat\\alpha_g \\in (0.01, 0.99)$", (p.alpha_free > 0.01) & (p.alpha_free < 0.99))]
lines = [r"\begin{tabular}{lcccccc}", r"\toprule \hline",
         r"Sample & $N$ & $\hat\alpha_g<0.01$ & $\hat\alpha_g>0.99$ & $\bar\alpha_{\hat r\text{-higher}}$ & $\Pr(\alpha_{\hat r\text{-higher}}>\frac12)$ & $\bar\alpha_{\text{CCEI-higher}}$ \\ \midrule"]
for lab, m in subs:
    g = p[m]
    lines.append("%s & %d & %s & %s & %s & %s & %s \\\\" % (lab, len(g), f3((g.alpha_free < 0.01).mean()), f3((g.alpha_free > 0.99).mean()),
                                                           f3(g.a_hiR.mean()), f3((g.a_hiR > 0.5).mean()), f3(g.a_hiC.mean())))
lines.append(r"\midrule")
lines.append("\\multicolumn{7}{l}{Pairs with exactly one risk-neutral type (%d): mean $\\hat\\alpha_g$ of that member %s} \\\\" % (one_rn.sum(), f3(p.loc[one_rn, "a_rn"].mean())))
lines.append("\\multicolumn{7}{l}{Median free collective precision $\\hat r_g$: %s; OLS of $\\log \\hat r_g$ on $\\log(\\hat r_i+\\hat r_j)$: slope %s} \\\\" % (
    "%.0f" % p.rg_free.median(), f3(np.polyfit(np.log(p.r_i + p.r_j), np.log(p.rg_free), 1)[0])))
lines += [r"\hline \bottomrule", r"\end{tabular}"]
open(os.path.join(T, "tab_est_alpha.tex"), "w").write("\n".join(lines) + "\n")

# Table 5: phi ------------------------------------------------------------------------
def interp(df, col, target):
    x, y = df.phi.values, df[col].values
    for k in range(len(x) - 1):
        if (y[k] - target) * (y[k + 1] - target) <= 0 and y[k] != y[k + 1]:
            w = (target - y[k]) / (y[k + 1] - y[k]); return x[k] + w * (x[k + 1] - x[k])
    return np.nan
def at(df, col, ph):
    return float(np.interp(ph, df.phi.values, df[col].values)) if np.isfinite(ph) else np.nan
lines = [r"\begin{tabular}{llccc}", r"\toprule \hline",
         r"Approach & Matched moment (empirical value) & $\hat\phi$ & Mean $\alpha$ of higher-CCEI member & Note \\ \midrule"]
pj = phis_joint[phis_joint["sample"] == "all"].iloc[0]; pp = phis_prof[phis_prof["sample"] == "all"].iloc[0]
lines.append("Joint MLE, $r_g$ tied to $\\phi$ & collective-choice likelihood & %s & & profile bimodal; maximum at the bound \\\\" % f2(pj.phi_hat))
lines.append("Profile MLE, $r_g$ free per pair & collective-choice likelihood & %s & & increasing in $\\phi$ up to the bound \\\\" % f2(pp.phi_hat))
for lab, df in [("Indirect inference, estimated population", est0), ("Indirect inference, estimated population, 2\\% trembles", est1)]:
    for mlab, col, tgt in [("gap in $I^*$ (0.079)", "gap", 0.079), ("coefficient on Higher CCEI ($-0.090$ to $-0.096$)", "beta_higher", -0.093),
                           ("coefficient on CCEI difference ($-0.214$ to $-0.249$)", "beta_diff", -0.23)]:
        ph = interp(df, col, tgt)
        lines.append("%s & %s & %s & %s & \\\\" % (lab if mlab.startswith("gap") else "", mlab, f2(ph) if np.isfinite(ph) else "n.a.", f3(at(df, "alpha_higher_ccei", ph)) if np.isfinite(ph) else ""))
lines.append(r"\midrule")
lines.append("Section 7.2, calibrated population & five moments & 0.39 to 0.69 & 0.65 to 0.69 & baseline random-utility model \\\\")
lines.append("Section 7.2, location noise variant & five moments & 0.22 to 0.55 & 0.55 to 0.61 & Online Appendix \\\\")
lines += [r"\hline \bottomrule", r"\end{tabular}"]
open(os.path.join(T, "tab_est_phi.tex"), "w").write("\n".join(lines) + "\n")

# Table 6: estimated-population simulation by phi ------------------------------------------
lines = [r"\begin{tabular}{lcccccccc}", r"\toprule \hline",
         r"$\phi$ & Gap in $I^*$ & $\beta_{\text{Higher}}$ & $\beta_{\text{Diff}}$ & $\rho_M$ & SD($I$) & CCEI$_i$ mean & CCEI$_g$ mean & $\bar\alpha_H$ \\ \midrule"]
for lab, df in [("Without trembles", est0), ("With 2\\% trembles", est1)]:
    lines.append("\\multicolumn{9}{l}{\\emph{%s}} \\\\" % lab)
    for _, r in df.iterrows():
        lines.append("%.2f & %s & %s (%s) & %s (%s) & %s & %s & %s & %s & %s \\\\" % (r.phi, f3(r.gap), f3(r.beta_higher), f3(r.se_higher), f3(r.beta_diff), f3(r.se_diff), f3(r.rho_M), f3(r.sd_I), f3(r.ccei_i_mean), f3(r.ccei_g_mean), f3(r.alpha_higher_ccei)))
lines.append(r"\midrule")
lines.append("Empirical & 0.079 & $-0.096$ to $-0.090$ & $-0.249$ to $-0.214$ & 0.86 to 0.94 & 0.321 & 0.916 & 0.924 & \\\\")
lines += [r"\hline \bottomrule", r"\end{tabular}"]
open(os.path.join(T, "tab_est_pop_sim.tex"), "w").write("\n".join(lines) + "\n")
print("tables written")
