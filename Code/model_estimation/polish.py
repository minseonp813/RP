"""Polish flagged completed zero-tremble fits without changing the objective."""

import argparse
import json
from pathlib import Path
import shutil
import sys
import time

import numpy as np
import pandas as pd
from scipy.optimize import minimize


def flagged(row):
    return (not row["converged"] or row["projected_gradient_max"] > 1e-3
            or row["conditional_phi_potential_gain"] > 1e-6)


def encode(record):
    return json.dumps(record, default=lambda value: value.item(), allow_nan=False)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--root", type=Path, default=Path(__file__).resolve().parent)
    parser.add_argument("--maxiter", type=int, default=500)
    args = parser.parse_args()
    root = args.root.resolve()
    folder = root / "section7/joint_estimation/results"
    sys.path[:0] = [str(folder.parent), str(root / "section7")]
    import estimate_joint as ej
    import estimate_model as em
    import estimate_pair_phi as ep

    configuration = json.loads((folder / "run_configuration.json").read_text())
    assert em.TREMBLE == configuration["tremble"] == 0
    checkpoint = folder / "checkpoint.jsonl"
    records = [json.loads(line) for line in checkpoint.read_text().splitlines() if line]
    keys = [(record["row"]["group_id"], record["row"]["t"]) for record in records]
    assert len(records) == len(set(keys)) == 1304
    assert len(pd.read_csv(folder / "pair_estimates.csv")) == 1304
    targets = [index for index, record in enumerate(records) if flagged(record["row"])]
    if not targets:
        print("No flagged fits require polishing.")
        return
    snapshot = root / "initial_fit"
    if not snapshot.exists():
        shutil.copytree(folder, snapshot)
    original_metadata = json.loads((folder / "fit_metadata.json").read_text())
    before_hashes = {name: ep.sha256(folder / name) for name in
                     ("run_configuration.json", "checkpoint.jsonl", "pair_estimates.csv")}
    raw, keep = em.load_data()
    jobs = {(job["group_id"], job["t"]): job for job in ej.prepare_jobs(raw, keep)}
    assert set(jobs) == set(keys)
    details, started = [], time.monotonic()
    for index in targets:
        old = records[index]
        key = keys[index]
        job = {**jobs[key], "previous_starts": old["starts"]}
        row, starts = ej.fit_joint(job, maxiter=args.maxiter)
        slsqp_status = None
        if (not row["converged"] and row["projected_gradient_max"] <= 1e-3
                and row["conditional_phi_potential_gain"] <= 1e-6):
            model = ej.JointLikelihood(job)
            point = np.clip(np.r_[np.log([row[name] for name in
                                          ("rho_i", "r_i", "rho_j", "r_j")]),
                                  row["phi_optimizer"]], ej.LOWER, ej.UPPER)
            initial = float(model.components(point).sum())
            result = minimize(model.value_gradient, point, jac=True, method="SLSQP",
                              bounds=ej.BOUNDS, options={"maxiter": 1000, "ftol": 1e-11})
            final = float(model.components(result.x).sum())
            slsqp_status = {"success": bool(result.success), "status": int(result.status),
                            "message": str(result.message), "initial_loglik": initial,
                            "final_loglik": final if np.isfinite(final) else None}
            if np.isfinite(final) and final >= initial - 1e-9:
                candidate = {"group_id": key[0], "t": key[1],
                             "start": "postfit_slsqp", "family": "joint_polish",
                             "initial_loglik": initial, "final_loglik": final,
                             "retained_loglik": final, "converged": bool(result.success),
                             "status": int(result.status), "message": str(result.message),
                             "nit": int(result.nit), "nfev": int(result.nfev),
                             "inherited": False, "optimizer_method": "SLSQP",
                             "optimizer_ftol": 1e-11, "optimizer_gtol": None}
                for prefix, values in (("initial", ej.unpack(point)), ("final", ej.unpack(result.x))):
                    candidate.update({f"{prefix}_{name}": float(value) for name, value in
                                      zip(("rho_i", "r_i", "rho_j", "r_j", "phi"), values)})
                job["previous_starts"] = [*starts, candidate]
                row, starts = ej.fit_joint(job, maxiter=args.maxiter)
        assert row["loglik_total"] >= old["row"]["loglik_total"] - 1e-7
        row = {name: None if pd.isna(value) else value for name, value in row.items()}
        records[index] = {"row": row, "starts": starts}
        details.append({"group_id": key[0], "t": key[1],
                        "before_converged": old["row"]["converged"],
                        "after_converged": row["converged"],
                        "before_loglik": old["row"]["loglik_total"],
                        "after_loglik": row["loglik_total"],
                        "projected_gradient_max": row["projected_gradient_max"],
                        "phi_slice_potential_gain": row["conditional_phi_potential_gain"],
                        "slsqp": slsqp_status})
        print(encode(details[-1]), flush=True)
    temporary = checkpoint.with_suffix(".tmp")
    temporary.write_text("".join(encode(record) + "\n" for record in records))
    temporary.replace(checkpoint)
    elapsed = time.monotonic() - started
    ej.write_results(records, keep, folder, configuration, elapsed, len(records) - len(targets))
    provenance = {"method": "Existing joint fit with current zero-tremble candidate histories; SLSQP only for residual small-gradient non-success flags; no forced convergence flags",
                  "initial_snapshot": str(snapshot), "previous_file_sha256": before_hashes,
                  "previous_estimation_elapsed_seconds": original_metadata.get("elapsed_seconds_current_invocation"),
                  "elapsed_seconds": elapsed, "targeted_pair_waves": len(targets),
                  "remaining_flagged_pair_waves": sum(flagged(record["row"]) for record in records),
                  "details": details}
    (folder / "postfit_polish.json").write_text(json.dumps(provenance, indent=2,
        default=lambda value: value.item(), allow_nan=False) + "\n")
    metadata_path = folder / "fit_metadata.json"
    metadata = json.loads(metadata_path.read_text())
    metadata["postfit_polish"] = provenance
    metadata_path.write_text(json.dumps(metadata, indent=2,
        default=lambda value: value.item(), allow_nan=False) + "\n")
    assert ep.sha256(folder / "run_configuration.json") == before_hashes["run_configuration.json"]
    print(f"Polished {len(targets)} flagged pair-waves; {provenance['remaining_flagged_pair_waves']} remain flagged.")


if __name__ == "__main__":
    main()
