"""Generate and verify the current model estimation results."""

import argparse
import os
from pathlib import Path
import subprocess
import sys

CURRENT = Path(__file__).resolve().parent / "model_estimation"
MODULES = CURRENT / "section7"


def run(script, arguments=()):
    env = os.environ.copy()
    cache = CURRENT / ".cache"
    env.update({"PYTHONDONTWRITEBYTECODE": "1", "OPENBLAS_NUM_THREADS": "1",
                "OMP_NUM_THREADS": "1", "VECLIB_MAXIMUM_THREADS": "1",
                "MPLCONFIGDIR": str(cache / "matplotlib"),
                "XDG_CACHE_HOME": str(cache)})
    env.pop("SECTION7_RESULTS", None)
    logs = CURRENT / "logs"
    logs.mkdir(exist_ok=True)
    logfile = logs / f"{Path(script).stem}.log"
    print(f"Running {script}; log: {logfile}", flush=True)
    with logfile.open("w") as stream:
        result = subprocess.run([sys.executable, str(MODULES / script), *arguments],
                                cwd=MODULES, env=env, stdout=stream,
                                stderr=subprocess.STDOUT)
    if result.returncode:
        print("\n".join(logfile.read_text().splitlines()[-30:]), file=sys.stderr)
        raise SystemExit(result.returncode)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("stage", nargs="?", default="outputs",
                        choices=["outputs", "estimate-joint", "table4", "alignment",
                                 "parameters", "precision-ccei", "validate", "check"])
    args, extra = parser.parse_known_args()
    scripts = {"estimate-joint": "joint_estimation/estimate_joint.py",
               "table4": "table_precision_distance.py",
               "alignment": "joint_estimation/plot_alpha_alignment.py",
               "parameters": "joint_estimation/table4/build_parameter_appendix.py",
               "precision-ccei": "joint_estimation/plot_precision_ccei.py",
               "validate": "../audit.py",
               "check": "../audit.py"}
    if args.stage == "outputs":
        if extra:
            parser.error("outputs takes no additional arguments")
        for stage in ("table4", "alignment", "parameters", "precision-ccei"):
            run(scripts[stage])
    else:
        run(scripts[args.stage], extra)


if __name__ == "__main__":
    main()
