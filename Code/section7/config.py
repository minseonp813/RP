"""
config.py
=========

Common settings for the Section 7 simulations.  All scripts import from here
so that the calibrated population, the grid, and the number of rounds are
identical across studies.
"""

import os
from pathlib import Path
import numpy as np

# Choice environment ---------------------------------------------------------
M = 101            # grid points per budget line
K = 18             # rounds per individual dataset and per collective dataset

# Calibrated population (Section 7.2, Online Appendix) -----------------------
# tastes:      log rho ~ N(log RHO_MED, RHO_LOGSD)
# precisions:  log r   ~ N(log R_MED,   R_LOGSD)
RHO_MED, RHO_LOGSD = 0.6, 1.5
R_MED, R_LOGSD = 12.0, 3.0
# location-noise robustness model (Online Appendix): log r ~ N(log R_MED_LOC, R_LOGSD_LOC)
R_MED_LOC, R_LOGSD_LOC = 90.0, 1.8
# collective implementation noise (share units) in the "loc2" variant, calibrated to the group CCEI
SIGMA_G_LOC = 0.18

# Empirical targets taken from Table 1 of the paper (pooled over waves) -------
EMP = {
    "ccei_mean": 0.916, "ccei_sd": 0.127, "ccei_p10": 0.753, "ccei_p50": 0.977,
    "ra_mean": 0.310, "ra_sd": 0.134,
    # Table 3, Columns (1) and (4) (class FE) and (3), (6) (individual FE)
    "beta_higher_col1": -0.096, "beta_higher_col3": -0.090,
    "beta_diff_col4": -0.249, "beta_diff_col6": -0.214,
    # Figure 3 (class-adjusted placebo-adjusted distance I - M)
    "Istar_higher": -0.034, "Istar_lower": 0.045,
    # Figure 7 (class-adjusted mean group CCEI and CEIV by category)
    "gccei_LL": 0.883, "gccei_LH": 0.927, "gccei_HH": 0.961,
    "gceiv_LL": 0.904, "gceiv_LH": 0.942, "gceiv_HH": 0.954,
}

# Output locations -----------------------------------------------------------
ROOT = Path(__file__).resolve().parent.parent
DATA = ROOT / "data"
REFERENCE = Path(__file__).resolve().parent / "reference"
RESULTS = Path(os.environ.get("SECTION7_RESULTS", ROOT / "results" / "section7")).resolve()
OUT = str(RESULTS / "output")
FIG = str(RESULTS / "figures")
EST = str(RESULTS / "estimation")
TBL = str(RESULTS / "tables")


def ensure_output_dirs():
    for path in (OUT, FIG, EST, TBL, Path(EST) / "tables"):
        Path(path).mkdir(parents=True, exist_ok=True)


def draw_population(rng, n, noise="ru"):
    """n independent (rho, r) draws from the calibrated population."""
    rho = np.exp(rng.normal(np.log(RHO_MED), RHO_LOGSD, size=n))
    if noise == "ru":
        r = np.exp(rng.normal(np.log(R_MED), R_LOGSD, size=n))
    else:   # "loc" and "loc2" share the same population
        r = np.exp(rng.normal(np.log(R_MED_LOC), R_LOGSD_LOC, size=n))
    return rho, r
