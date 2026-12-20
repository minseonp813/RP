"""Run the Section 7 workflow from the verified main replication package.

Reference checks regenerate saved summaries and use archived MLE estimates.
The missing historical moment estimator has a separately named reconstruction.
"""

import argparse
import os
from pathlib import Path
import subprocess
import sys

MODULES = Path(__file__).resolve().parent / "section7"
sys.path.insert(0, str(MODULES))
from config import REFERENCE, RESULTS, ensure_output_dirs


def run(script, arguments=()):
    env = os.environ.copy()
    env["SECTION7_RESULTS"] = str(RESULTS)
    env.setdefault("MPLCONFIGDIR", str(RESULTS / ".matplotlib"))
    env.setdefault("NUMBA_CACHE_DIR", str(RESULTS / ".numba"))
    subprocess.run([sys.executable, str(MODULES / script), *arguments],
                   cwd=MODULES, env=env, check=True)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("stage", choices=["check", "estimate-mm-reconstructed", "estimate-mle", "estimate-pair-phi",
                                         "table4", "simulate-c", "analyze-c", "simulate-b",
                                         "weight-diagnostics", "figure8", "validate"])
    args, extra = parser.parse_known_args()
    if extra and args.stage in {"check", "validate"}:
        parser.error(f"{args.stage} takes no additional arguments")
    ensure_output_dirs()
    if args.stage == "check":
        run("rpd_core.py")
        run("table_precision_distance.py", ["--estimator", "mle", "--members",
                                           str(REFERENCE / "member_estimates_mle.csv")])
        run("figure_main9.py", ["--reference"])
        run("validate_results.py")
    elif args.stage == "figure8":
        run("figure_main9.py", extra)
    else:
        scripts = {"estimate-mm-reconstructed": "estimate_mm_reconstructed.py",
                   "estimate-mle": "estimate_model.py", "estimate-pair-phi": "estimate_pair_phi.py",
                   "table4": "table_precision_distance.py",
                   "simulate-c": "study_C_data_based.py", "analyze-c": "analyze_C.py",
                   "simulate-b": "study_B_matching.py", "weight-diagnostics": "figure_weight_comparison.py",
                   "validate": "validate_results.py"}
        run(scripts[args.stage], extra)


if __name__ == "__main__":
    main()
