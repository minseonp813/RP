"""Study B random matching with the supplied population and choice seeds.

The default runs only phi=.5, needed for the current main figure. Each pair
has 18 individual and 18 collective rounds; 30 placebo donors are sampled
from 300. True-preference efficiency is omitted because it is not used by
the alignment figure. Smaller runs receive a separate _smoke suffix.
"""

import argparse
import hashlib
import json
from pathlib import Path
import time

import numpy as np
import pandas as pd

from config import OUT, draw_population
from common import make_donor_pool, run_parallel


def main(argv=None):
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--phis", default="0.5", help="Comma-separated transparency values in [0,1].")
    parser.add_argument("--pairs", type=int, default=10000)
    parser.add_argument("--workers", type=int, default=2)
    parser.add_argument("--noise", choices=("ru", "loc", "loc2"), default="ru")
    args = parser.parse_args(argv)
    phis = sorted(set(float(p) for p in args.phis.split(",")))
    if args.pairs < 1 or args.workers < 1 or any(not 0 <= p <= 1 for p in phis):
        parser.error("Pairs and workers must be positive; phi must be in [0,1].")
    mode = {"ru": "model", "loc": "model_loc", "loc2": "model_loc2"}[args.noise]
    suffix = {"ru": "", "loc": "_loc", "loc2": "_loc2"}[args.noise]
    if args.pairs < 10000:
        suffix += "_smoke"
    started = time.time()
    frames = []
    for phi in phis:
        # Preserve the supplied seed and draw order, including donor generation
        # before the population draw. The full 10,000-pair run is unchanged.
        rng = np.random.default_rng(8000)
        donors = make_donor_pool(rng, 300, phi=phi, noise=args.noise)
        rho, r = draw_population(rng, 2 * args.pairs, noise=args.noise)
        jobs = [(5_000_000 + b, {"rho_i": rho[2 * b], "rho_j": rho[2 * b + 1],
                 "r_i": r[2 * b], "r_j": r[2 * b + 1], "mode": mode,
                 "phi": phi, "n_donors_use": 30, "compute_tei": False,
                 "extra": {"phi": phi, "pair": b}}) for b in range(args.pairs)]
        frames.append(pd.DataFrame(run_parallel(jobs, donors, n_workers=args.workers, chunksize=50)))
        print(f"phi={phi:.2f} done ({(time.time() - started) / 60:.1f} min elapsed)", flush=True)
    destination = Path(OUT) / f"studyB_pairs{suffix}.csv"
    destination.parent.mkdir(parents=True, exist_ok=True)
    frame = pd.concat(frames, ignore_index=True)
    frame.to_csv(destination, index=False)
    directory = Path(__file__).resolve().parent
    metadata = {"status": "fresh run of supplied Study B model; main-figure alignment outputs",
                "arguments": vars(args), "phis": phis, "population_seed": 8000,
                "pair_seed_base": 5_000_000, "donor_pool": 300, "donors_per_pair": 30,
                "compute_tei": False, "n_pairs": len(frame),
                "source_sha256": {name: hashlib.sha256((directory / name).read_bytes()).hexdigest()
                                  for name in ("study_B_matching.py", "config.py", "common.py", "dgp.py", "rpd_core.py")},
                "output_sha256": hashlib.sha256(destination.read_bytes()).hexdigest(),
                "elapsed_seconds": time.time() - started}
    destination.with_suffix(".json").write_text(json.dumps(metadata, indent=2) + "\n")
    print(f"Study B saved: {len(frame)} pair observations to {destination}", flush=True)


if __name__ == "__main__":
    main()
