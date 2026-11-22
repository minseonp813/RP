"""
make_tables.py
==============

Writes the LaTeX tables used in Section 7.2, the Online Appendix, and the
simulation-details document from the CSV outputs of calibrate.py,
analyze_A.py, and analyze_B.py.

tables/tab_calibration.tex     simulated vs empirical moments
tables/tab_studyA_slopes.tex   slopes of the alpha-to-distance mapping by cell
tables/tab_studyB_by_phi.tex   Study B summary by phi
tables/tab_studyB_ident.tex    identified phi and implied weights
"""

import os, sys
import numpy as np, pandas as pd
from config import OUT, EMP
SUF = sys.argv[1] if len(sys.argv) > 1 else ""

os.makedirs("tables", exist_ok=True)

def f3(x):
    return "" if pd.isna(x) else "%.3f" % x

# 1. Calibration ---------------------------------------------------------------
mom = pd.read_csv(os.path.join(OUT, "calibration_moments.csv"))
lines = [r"\begin{tabular}{lcc}", r"\toprule \hline", r"Moment & Simulated & Empirical \\ \midrule"]
for _, r in mom.iterrows():
    lines.append("%s & %s & %s \\\\" % (r["moment"], f3(r["simulated"]), f3(r["empirical"])))
lines += [r"\hline \bottomrule", r"\end{tabular}"]
open("tables/tab_calibration.tex", "w").write("\n".join(lines) + "\n")

# 2. Study A slopes ------------------------------------------------------------
sl = pd.read_csv(os.path.join(OUT, "studyA_slopes.csv"))
desc = {("P", "similar"): ("Preference diversity", "similar tastes, $(\\rho_i,\\rho_j)=(0.5,0.6)$, $r_i=r_j=30$"),
        ("P", "moderate"): ("", "moderate, $(0.3,1.0)$"),
        ("P", "diverse"): ("", "diverse, $(0.1,3.0)$"),
        ("N", "r5"): ("Precision of both members", "$(\\rho_i,\\rho_j)=(0.3,1.0)$, $r_i=r_j=5$"),
        ("N", "r30"): ("", "$r_i=r_j=30$"),
        ("N", "r300"): ("", "$r_i=r_j=300$"),
        ("R", "equal"): ("Rationality diversity", "$(\\rho_i,\\rho_j)=(0.3,1.0)$, $(r_i,r_j)=(30,30)$"),
        ("R", "i_precise"): ("", "$(r_i,r_j)=(100,10)$"),
        ("R", "j_precise"): ("", "$(r_i,r_j)=(10,100)$"),
        ("G", "low"): ("Collective precision", "$(0.3,1.0)$, $r_i=r_j=30$, $r_g=10$"),
        ("G", "medium"): ("", "$r_g=60$"),
        ("G", "high"): ("", "$r_g=300$"),
        ("X", "i_precise"): ("Diverse tastes and precisions", "$(0.1,3.0)$, $(r_i,r_j)=(100,10)$"),
        ("X", "j_precise"): ("", "$(r_i,r_j)=(10,100)$")}
order = list(desc.keys())
lines = [r"\begin{tabular}{llcccccccc}", r"\toprule \hline",
         r"Panel & Cell & \multicolumn{2}{c}{Slope in $\alpha$} & \multicolumn{2}{c}{Value at $\alpha=\frac{1}{2}$} & CCEI$_i$ & CCEI$_j$ & CCEI$_g$ & Eff. \\",
         r" & & raw & adj. & raw & adj. & & & & \\ \midrule"]
for key in order:
    r = sl[(sl.panel == key[0]) & (sl.cell == key[1])]
    if len(r) == 0:
        continue
    r = r.iloc[0]
    lines.append("%s & %s & %s & %s & %s & %s & %s & %s & %s & %s \\\\" % (
        desc[key][0], desc[key][1], f3(r.slope_raw), f3(r.slope_adj), f3(r.raw_at_half), f3(r.adj_at_half),
        f3(r.mean_ccei_i), f3(r.mean_ccei_j), f3(r.mean_ccei_g), f3(r.mean_tei)))
lines += [r"\hline \bottomrule", r"\end{tabular}"]
open("tables/tab_studyA_slopes.tex", "w").write("\n".join(lines) + "\n")

# 3. Study B by phi ------------------------------------------------------------
by = pd.read_csv(os.path.join(OUT, "studyB_by_phi%s.csv" % SUF)).sort_values("phi")
lines = [r"\begin{tabular}{lccccccccccc}", r"\toprule \hline",
         r"$\phi$ & $\bar I^*_{H}$ & $\bar I^*_{L}$ & $\beta_{\text{Higher}}$ & $\beta_{\text{Diff}}$ & $\rho_M$ & SD($I$) & $\bar\alpha_{H}$ & $\bar\alpha_{P}$ & $\Pr(H=P)$ & CCEI$_g$ & $\text{Eff}_g$ \\ \midrule"]
for _, r in by.iterrows():
    lines.append("%.1f & %s & %s & %s (%s) & %s (%s) & %s & %s & %s & %s & %s & %s & %s \\\\" % (
        r.phi, f3(r.Istar_higher), f3(r.Istar_lower), f3(r.beta_higher), f3(r.se_higher),
        f3(r.beta_diff), f3(r.se_diff), f3(r.rho_M1), f3(r.sd_I), f3(r.alpha_higher_ccei),
        f3(r.alpha_more_precise), f3(r.p_higher_is_more_precise), f3(r.ccei_g_mean), f3(r.tei_mean)))
lines.append(r"\midrule")
lines.append("Empirical & %s & %s & %s to %s & %s to %s & %s & %s & & & & %s & \\\\" % (
    f3(EMP["Istar_higher"]), f3(EMP["Istar_lower"]), f3(EMP["beta_higher_col1"]), f3(EMP["beta_higher_col3"]),
    f3(EMP["beta_diff_col4"]), f3(EMP["beta_diff_col6"]), "0.86 to 0.94", "0.32", "0.92"))
lines += [r"\hline \bottomrule", r"\end{tabular}"]
open("tables/tab_studyB_by_phi%s.tex" % SUF, "w").write("\n".join(lines) + "\n")

# group quality by category
lines = [r"\begin{tabular}{lcccccc}", r"\toprule \hline",
         r"$\phi$ & \multicolumn{3}{c}{Mean group CCEI} & \multicolumn{3}{c}{Mean true-preference efficiency} \\",
         r" & Low--Low & Low--High & High--High & Low--Low & Low--High & High--High \\ \midrule"]
for _, r in by.iterrows():
    lines.append("%.1f & %s & %s & %s & %s & %s & %s \\\\" % (
        r.phi, f3(r.gccei_LL), f3(r.gccei_LH), f3(r.gccei_HH), f3(r.tei_LL), f3(r.tei_LH), f3(r.tei_HH)))
lines.append(r"\midrule")
lines.append("Empirical (CCEI$_g$; CEIV$_g$) & %s & %s & %s & %s & %s & %s \\\\" % (
    f3(EMP["gccei_LL"]), f3(EMP["gccei_LH"]), f3(EMP["gccei_HH"]), f3(EMP["gceiv_LL"]), f3(EMP["gceiv_LH"]), f3(EMP["gceiv_HH"])))
lines += [r"\hline \bottomrule", r"\end{tabular}"]
open("tables/tab_studyB_quality%s.tex" % SUF, "w").write("\n".join(lines) + "\n")

# 4. Identification ------------------------------------------------------------
idf = pd.read_csv(os.path.join(OUT, "studyB_identified%s.csv" % SUF))
lines = [r"\begin{tabular}{lcccc}", r"\toprule \hline",
         r"Matched moment & Empirical value & Implied $\phi$ & $\bar\alpha_{H}$ & $\bar\alpha_{P}$ \\ \midrule"]
for _, r in idf.iterrows():
    lines.append("%s & %s & %s & %s & %s \\\\" % (r.moment, f3(r.empirical), f3(r.phi),
                                                 f3(r.alpha_higher_ccei), f3(r.alpha_more_precise)))
lines += [r"\hline \bottomrule", r"\end{tabular}"]
open("tables/tab_studyB_ident%s.tex" % SUF, "w").write("\n".join(lines) + "\n")
print("tables written")
