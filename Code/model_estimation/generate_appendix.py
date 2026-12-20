"""Regenerate appendix exhibits and adopt validated zero-uniform manuscript assets."""

import argparse
import hashlib
import json
import os
from pathlib import Path
import shutil
import subprocess
import sys

ROOT = Path(__file__).resolve().parent
JOINT = ROOT / "section7/joint_estimation"


def sha256(path):
    return hashlib.sha256(path.read_bytes()).hexdigest()


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--manuscript", type=Path,
                        default=ROOT.parents[2] / "OverleafGit/Group Decision")
    parser.add_argument("--copy-only", action="store_true",
                        help="Adopt already regenerated assets without rerunning generators.")
    args = parser.parse_args()
    sys.path.insert(0, str(JOINT))
    from plot_diagnostics import load_results
    pairs, members, metadata = load_results()
    assert metadata["tremble"] == 0
    assert len(pairs) == 1304 and pairs.converged.all()
    assert (pairs.loc[pairs.phi_conditionally_flat, "exact_equal_precision"]).all()
    record = ROOT / "adoption"
    record.mkdir(exist_ok=True)
    environment = os.environ.copy()
    environment.update(PYTHONDONTWRITEBYTECODE="1", OPENBLAS_NUM_THREADS="1",
                       OMP_NUM_THREADS="1", VECLIB_MAXIMUM_THREADS="1",
                       MPLCONFIGDIR=str(ROOT / "cache/matplotlib"),
                       XDG_CACHE_HOME=str(ROOT / "cache"))
    generators = [JOINT / "table4/build_parameter_appendix.py",
                  JOINT / "plot_precision_ccei.py"]
    for script in ([] if args.copy_only else generators):
        logfile = record / f"{script.stem}.log"
        with logfile.open("w") as output:
            subprocess.run([sys.executable, str(script)], cwd=ROOT, env=environment,
                           stdout=output, stderr=subprocess.STDOUT, check=True)
        print(logfile.read_text())
    mapping = {
        JOINT / "table4/tables/tab_precision_table3_joint_compact.tex":
            args.manuscript / "tables_2025/section7/tab_precision_table3_joint_compact.tex",
        JOINT / "alpha_alignment/alpha_alignment.pdf":
            args.manuscript / "figures_2025/section7/alpha_alignment_joint.pdf",
        JOINT / "table4/appendix/parameter_distributions.pdf":
            args.manuscript / "figures_2025/section7/parameter_distributions_joint.pdf",
        JOINT / "table4/appendix/precision_ccei_quantiles.pdf":
            args.manuscript / "figures_2025/section7/precision_ccei_quantiles_joint.pdf",
        JOINT / "table4/appendix/parameter_summary.tex":
            args.manuscript / "tables_2025/section7/parameter_summary_joint.tex",
    }
    for panel in ("rho", "r", "phi", "legend"):
        mapping[JOINT / f"table4/appendix/parameter_distributions_{panel}.pdf"] = (
            args.manuscript / f"figures_2025/section7/parameter_distributions_joint_{panel}.pdf"
        )
    copied = []
    for source, target in mapping.items():
        assert source.is_file() and target.parent.is_dir()
        shutil.copy2(source, target)
        assert sha256(source) == sha256(target)
        copied.append({"source": str(source), "target": str(target), "sha256": sha256(source)})
    manifest = {
        "model": "Gaussian random utility with uniform-choice probability zero",
        "tremble": metadata["tremble"],
        "n_pair_waves": len(pairs), "n_member_waves": len(members),
        "n_converged": int(pairs.converged.sum()),
        "n_flat_phi": int(pairs.phi_conditionally_flat.sum()),
        "n_flat_phi_with_equal_precision": int((pairs.phi_conditionally_flat & pairs.exact_equal_precision).sum()),
        "input_sha256": {str(JOINT / "results" / name): sha256(JOINT / "results" / name)
                         for name in ["pair_estimates.csv", "member_estimates.csv", "fit_metadata.json"]},
        "generator_sha256": {str(script): sha256(script) for script in [*generators, JOINT / "plot_diagnostics.py"]},
        "appendix_histogram_checks": json.loads((JOINT / "table4/appendix/validation.json").read_text()),
        "adopted_assets": copied,
    }
    (record / "exhibit_manifest.json").write_text(json.dumps(manifest, indent=2) + "\n")
    print(json.dumps(manifest, indent=2))


if __name__ == "__main__":
    main()
