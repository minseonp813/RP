"""
calibrate.py
============

Documents the calibration of the population used in Study B and in the donor
pool of Study A.  Simulates individual datasets for the calibrated
population, compares the distribution of individual CCEI and of the
risk-aversion measure with the empirical targets, and tabulates the mapping
from precision r to expected CCEI.

Outputs
-------
output/calibration_moments.csv   simulated vs. empirical moments
output/ccei_by_precision.csv     E[CCEI | r] on a grid of r
figures/fig_calibration.pdf      CDF of simulated individual CCEI and E[CCEI | r]
"""

import os, warnings
import numpy as np, pandas as pd
import matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt

from config import *
from dgp import draw_budgets, individual_choices, risk_aversion
from rpd_core import ccei

warnings.filterwarnings("ignore")
os.makedirs(OUT, exist_ok=True); os.makedirs(FIG, exist_ok=True)
rng = np.random.default_rng(20261107)

# 1. Calibrated population ----------------------------------------------------
n = 4000
rho, r = draw_population(rng, n)
cc, ra = np.empty(n), np.empty(n)
for b in range(n):
    A, P = draw_budgets(rng, K)
    X, _ = individual_choices(rng, rho[b], r[b], A, M)
    cc[b], ra[b] = ccei(X, P), risk_aversion(X, P)

mom = pd.DataFrame({
    "moment": ["CCEI mean", "CCEI sd", "CCEI p10", "CCEI p50", "CCEI p90",
               "share CCEI = 1", "RA mean", "RA sd", "RA p10", "RA p90"],
    "simulated": [cc.mean(), cc.std(), np.quantile(cc, .1), np.median(cc),
                  np.quantile(cc, .9), (cc >= 1 - 1e-9).mean(),
                  ra.mean(), ra.std(), np.quantile(ra, .1), np.quantile(ra, .9)],
    "empirical": [EMP["ccei_mean"], EMP["ccei_sd"], EMP["ccei_p10"], EMP["ccei_p50"],
                  1.000, np.nan, EMP["ra_mean"], EMP["ra_sd"], 0.117, 0.473],
})
mom.to_csv(os.path.join(OUT, "calibration_moments.csv"), index=False)
print(mom.round(3).to_string(index=False))

# 2. E[CCEI | r] ---------------------------------------------------------------
rgrid = np.exp(np.linspace(np.log(0.25), np.log(2000), 16))
rows = []
for rv in rgrid:
    vals = []
    for b in range(300):
        rh = np.exp(rng.normal(np.log(RHO_MED), RHO_LOGSD))
        A, P = draw_budgets(rng, K)
        X, _ = individual_choices(rng, rh, rv, A, M)
        vals.append(ccei(X, P))
    rows.append({"r": rv, "ccei_mean": np.mean(vals), "ccei_sd": np.std(vals),
                 "ccei_p10": np.quantile(vals, .1), "ccei_p90": np.quantile(vals, .9)})
byr = pd.DataFrame(rows)
byr.to_csv(os.path.join(OUT, "ccei_by_precision.csv"), index=False)
print(byr.round(3).to_string(index=False))

# 3. Figure --------------------------------------------------------------------
fig, ax = plt.subplots(1, 2, figsize=(9, 3.6))
xs = np.sort(cc); ax[0].plot(xs, np.arange(1, n + 1) / n, color="black", lw=1.4)
for q, lab in [(.1, "p10"), (.5, "p50")]:
    ax[0].axvline(EMP["ccei_" + lab], color="gray", ls="--", lw=0.9)
ax[0].axvline(EMP["ccei_mean"], color="gray", ls=":", lw=0.9)
ax[0].set_xlabel("individual CCEI"); ax[0].set_ylabel("CDF (simulated)")
ax[0].set_title("(a) Simulated CCEI; empirical p10, mean, p50 (vertical)", fontsize=9)
ax[0].set_xlim(0.5, 1.0)
ax[1].plot(byr["r"], byr["ccei_mean"], color="black", lw=1.4)
ax[1].fill_between(byr["r"], byr["ccei_p10"], byr["ccei_p90"], color="gray", alpha=0.25, lw=0)
ax[1].set_xscale("log"); ax[1].set_xlabel("precision $r$"); ax[1].set_ylabel("CCEI")
ax[1].set_title("(b) E[CCEI | r] (line) and 10-90% range (band)", fontsize=9)
plt.tight_layout(); plt.savefig(os.path.join(FIG, "fig_calibration.pdf")); plt.close()
print("saved figures/fig_calibration.pdf")
