"""Canonical data and current joint-estimation Table 4 output paths."""

import os
from pathlib import Path

ROOT = Path(__file__).resolve().parent.parent
DATA = ROOT / "data"
RESULTS = Path(os.environ.get("SECTION7_RESULTS", Path(__file__).resolve().parent
                              / "joint_estimation" / "table4")).resolve()
OUT = str(RESULTS / "output")
FIG = str(RESULTS / "figures")
EST = str(RESULTS / "estimation")
TBL = str(RESULTS / "tables")


def ensure_output_dirs():
    for path in (EST, TBL):
        Path(path).mkdir(parents=True, exist_ok=True)
