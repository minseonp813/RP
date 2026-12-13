"""Joint pair-wave likelihood for 18 + 18 individual and 18 group choices."""

from pathlib import Path
import sys
import json
import argparse
from functools import partial
from multiprocessing import Pool
import time

import numpy as np
import pandas as pd
from scipy.optimize import minimize
from scipy.special import erfcx, log_ndtr, logsumexp

DIRECTORY = Path(__file__).resolve().parent
sys.path.insert(0, str(DIRECTORY.parent))
import estimate_model as em
import estimate_pair_phi as ep

LOWER = np.array([np.log(em.RHO_LB), np.log(em.R_LB),
                  np.log(em.RHO_LB), np.log(em.R_LB), 0.])
UPPER = np.array([np.log(em.RHO_UB), np.log(em.R_UB),
                  np.log(em.RHO_UB), np.log(em.R_UB), 1.])
BOUNDS = list(zip(LOWER, UPPER))


def unpack(theta):
    parameters = np.exp(np.asarray(theta[:4]))
    parameters = np.clip(parameters,
                         [em.RHO_LB, em.R_LB, em.RHO_LB, em.R_LB],
                         [em.RHO_UB, em.R_UB, em.RHO_UB, em.R_UB])
    return (*parameters, float(theta[4]))


def probabilities_and_score(v, chosen):
    """Same Gaussian-grid likelihood as em.loglik_given_U; expose dLL/dV."""
    rounds = len(chosen)
    differences = v[np.arange(rounds), chosen, None] - v
    z = em.E_NODES[None, :, None] + differences[:, None, :]
    logcdf = log_ndtr(z)
    logcdf[np.arange(rounds), :, chosen] = 0.
    log_integrand = logcdf.sum(axis=2) + em.LOGW[None, :]
    log_ru = logsumexp(log_integrand, axis=1)
    log_probability = np.logaddexp(em.LOG_1M_TREMBLE + log_ru, em.LOG_TREMBLE)

    # Stable inverse Mills ratio, including very negative utility gaps.
    mills = np.empty_like(z)
    negative = z < 0
    mills[negative] = np.sqrt(2 / np.pi) / erfcx(-z[negative] / np.sqrt(2))
    mills[~negative] = np.exp(-.5 * z[~negative] ** 2
                             - .5 * np.log(2 * np.pi) - log_ndtr(z[~negative]))
    mills[np.arange(rounds), :, chosen] = 0.
    node_weight = np.exp(log_integrand - log_ru[:, None])
    score = -(node_weight[:, :, None] * mills).sum(axis=1)
    score[np.arange(rounds), chosen] = -score.sum(axis=1)
    responsibility = np.exp(em.LOG_1M_TREMBLE + log_ru - log_probability)
    score *= responsibility[:, None]
    return log_probability, score


class JointLikelihood:
    def __init__(self, job):
        self.job = job
        self.xi = em.grid_payoffs(job["budgets_i"])
        self.xj = em.grid_payoffs(job["budgets_j"])
        self.xg = em.grid_payoffs(job["budgets"])
        self.xig = np.concatenate([self.xi, self.xg])
        self.xjg = np.concatenate([self.xj, self.xg])
        self.chosen = np.concatenate([job["indices_i"], job["indices_j"],
                                      job["indices"]])

    def components(self, theta):
        rhoi, ri, rhoj, rj, phi = unpack(theta)
        alpha, rg = em.weight_precision(ri, rj, phi)
        li = em.loglik_given_U(em.utility(self.xi, rhoi), self.job["indices_i"], ri)
        lj = em.loglik_given_U(em.utility(self.xj, rhoj), self.job["indices_j"], rj)
        ug = alpha * em.utility(self.xg, rhoi) + (1 - alpha) * em.utility(self.xg, rhoj)
        lg = em.loglik_given_U(ug, self.job["indices"], rg)
        return np.array([li, lj, lg])

    def value_gradient(self, theta):
        rhoi, ri, rhoj, rj, phi = unpack(theta)
        ui = em.utility(self.xig, rhoi)
        uj = em.utility(self.xjg, rhoj)
        step = 1e-5
        dui = (em.utility(self.xig, rhoi * np.exp(step))
               - em.utility(self.xig, rhoi * np.exp(-step))) / (2 * step)
        duj = (em.utility(self.xjg, rhoj * np.exp(step))
               - em.utility(self.xjg, rhoj * np.exp(-step))) / (2 * step)
        alpha, rg = em.weight_precision(ri, rj, phi)
        ug = alpha * ui[18:] + (1 - alpha) * uj[18:]
        vi, vj, vg = np.sqrt(ri) * ui[:18], np.sqrt(rj) * uj[:18], np.sqrt(rg) * ug
        logp, score = probabilities_and_score(np.vstack([vi, vj, vg]), self.chosen)
        gi, gj, gg = score[:18], score[18:36], score[36:]
        gradient = np.zeros(5)
        gradient[0] = np.sum(gi * np.sqrt(ri) * dui[:18])
        gradient[2] = np.sum(gj * np.sqrt(rj) * duj[:18])
        gradient[1] = np.sum(gi * .5 * vi)
        gradient[3] = np.sum(gj * .5 * vj)
        gradient[0] += np.sum(gg * np.sqrt(rg) * alpha * dui[18:])
        gradient[2] += np.sum(gg * np.sqrt(rg) * (1 - alpha) * duj[18:])

        ratio = np.log(ri / rj)
        da = alpha * (1 - alpha) * np.array([phi, -phi, ratio])
        variance = 1 / rg
        variance_derivative = 2 * (alpha / ri - (1 - alpha) / rj) * da
        variance_derivative[:2] -= np.array([alpha ** 2 / ri, (1 - alpha) ** 2 / rj])
        dlogrg = -variance_derivative / variance
        for k, parameter in enumerate([1, 3, 4]):
            derivative = np.sqrt(rg) * (
                da[k] * (ui[18:] - uj[18:]) + .5 * ug * dlogrg[k])
            gradient[parameter] += np.sum(gg * derivative)
        return -float(logp.sum()), -gradient


def prepare_jobs(raw, keep):
    individual = {key: (budgets, indices)
                  for key, budgets, indices in em.member_arrays(raw)}
    mm, _, _ = ep.prepare_jobs(raw, keep, "mm")
    mle, _, _ = ep.prepare_jobs(raw, keep, "mle")
    mm_lookup = {(job["group_id"], job["t"]): job for job in mm}
    conditional = {
        name: pd.read_csv(ep.ROOT / "results/section7/pair_phi" / name
                          / "pair_phi_estimates.csv", dtype={"group_id": str})
        .set_index(["group_id", "t"])
        for name in ["mm", "mle"]
    }
    for name in conditional:
        folder = ep.ROOT / "results/section7/pair_phi" / name
        metadata = json.loads((folder / "fit_metadata.json").read_text())
        if ep.sha256(folder / "pair_phi_estimates.csv") != metadata["output_sha256"]["pair_phi_estimates.csv"]:
            raise ValueError(f"Conditional starting fits do not match metadata: {name}")
    baseline = pd.read_csv(DIRECTORY.parents[1] / "baseline/results/pair_estimates.csv",
                           dtype={"group_id": str}).set_index(["group_id", "t"])
    for job in mle:
        key = (job["group_id"], job["t"])
        job["mm"] = {name: mm_lookup[key][name]
                     for name in ["rho_i", "r_i", "rho_j", "r_j"]}
        job["budgets_i"], job["indices_i"] = individual[(job["id_i"], job["t"])]
        job["budgets_j"], job["indices_j"] = individual[(job["id_j"], job["t"])]
        row = baseline.loc[key]
        job["baseline_joint"] = np.r_[
            np.log(row[["rho_i", "r_i", "rho_j", "r_j"]].to_numpy(dtype=float)),
            float(row["phi_optimizer"])]
        job["conditional_phi"] = {
            name: conditional[name].loc[key, "phi_hat"] for name in ["mm", "mle"]
        }
    return mle


def starting_points(job):
    points = []
    seen = set()
    for family in ["mle", "mm"]:
        estimates = job if family == "mle" else job["mm"]
        logs = np.log([estimates[name] for name in ["rho_i", "r_i", "rho_j", "r_j"]])
        conditional = job["conditional_phi"][family]
        phis = [0., .5, 1.] + ([float(conditional)] if np.isfinite(conditional) else [])
        for phi in phis:
            theta = np.clip(np.r_[logs, phi], LOWER, UPPER)
            key = tuple(np.round(theta, 12))
            if key not in seen:
                seen.add(key)
                points.append((f"{family}_phi_{phi:.9g}", family, theta))
    theta = np.clip(job["baseline_joint"], LOWER, UPPER)
    if tuple(np.round(theta, 12)) not in seen:
        points.append(("baseline_joint", "baseline_joint", theta))
    return points


def fit_joint(job, maxiter=500):
    model = JointLikelihood(job)
    starts = []
    candidates = []
    def optimize(label, family, theta):
        initial = model.components(theta).sum()
        result = minimize(model.value_gradient, theta, jac=True, method="L-BFGS-B",
                          bounds=BOUNDS, options={"maxiter": maxiter,
                                                  "ftol": 1e-13, "gtol": 1e-7,
                                                  "maxls": 40})
        final = model.components(result.x).sum()
        use_optimized = np.isfinite(final) and final >= initial - 1e-9
        chosen = result.x if use_optimized else theta
        likelihood = final if use_optimized else initial
        starts.append({
            "group_id": job["group_id"], "t": job["t"],
            "start": label, "family": family, "initial_loglik": initial,
            "final_loglik": final, "retained_loglik": likelihood,
            "converged": bool(result.success and use_optimized),
            "status": int(result.status), "message": str(result.message),
            "nit": int(result.nit), "nfev": int(result.nfev),
            "inherited": False, "optimizer_ftol": 1e-13, "optimizer_gtol": 1e-7,
        })
        for prefix, values in [("initial", unpack(theta)), ("final", unpack(result.x))]:
            starts[-1].update({f"{prefix}_{name}": float(value) for name, value in
                               zip(["rho_i", "r_i", "rho_j", "r_j", "phi"], values)})
        candidates.append((float(likelihood), chosen, len(starts) - 1))

    if "previous_starts" in job:
        for previous in job["previous_starts"]:
            start = dict(previous)
            start.update(inherited=True)
            start.setdefault("optimizer_ftol", 1e-10)
            start.setdefault("optimizer_gtol", 1e-5)
            prefix = ("final" if np.isfinite(start["final_loglik"])
                      and start["final_loglik"] >= start["initial_loglik"] - 1e-9
                      else "initial")
            values = [start[f"{prefix}_{name}"]
                      for name in ["rho_i", "r_i", "rho_j", "r_j", "phi"]]
            theta = np.clip(np.r_[np.log(values[:4]), values[4]], LOWER, UPPER)
            likelihood = float(model.components(theta).sum())
            if abs(likelihood - start["retained_loglik"]) > 1e-7:
                raise ValueError("Imported candidate likelihood changed.")
            starts.append(start)
            candidates.append((likelihood, theta, len(starts) - 1))
        _, theta, _ = max(candidates, key=lambda entry: entry[0])
        optimize("checkpoint_refinement", "joint_polish", theta)
    else:
        for label, family, theta in starting_points(job):
            optimize(label, family, theta)
    phi_rounds = stationarity_rounds = 0
    for polish in range(7):
        best_likelihood = max(candidate[0] for candidate in candidates)
        equivalent = [candidate for candidate in candidates
                      if candidate[0] >= best_likelihood - 1e-8]
        maximum, theta, selected = max(
            equivalent, key=lambda entry: (starts[entry[2]]["converged"], entry[0]))
        rho_i, r_i, rho_j, r_j, phi = unpack(theta)
        components = model.components(theta)
        alpha, rg = em.weight_precision(r_i, r_j, phi)
        conditional_job = {
            "group_id": job["group_id"], "t": job["t"],
            "id_i": job["id_i"], "id_j": job["id_j"],
            "rho_i": rho_i, "r_i": r_i, "rho_j": rho_j, "r_j": r_j,
            "budgets": job["budgets"], "indices": job["indices"],
        }
        # This is a fixed-nuisance slice, NOT a joint/profile likelihood interval.
        conditional, _ = ep.fit_pair(conditional_job, np.linspace(0, 1, 101))
        gain = conditional["loglik_max"] - components[2]
        score = model.value_gradient(theta)[1].copy()
        score[(theta <= LOWER + 1e-7) & (score > 0)] = 0.
        score[(theta >= UPPER - 1e-7) & (score < 0)] = 0.
        if polish == 6:
            break
        if gain > 1e-6 and not conditional["profile_flat"]:
            improved = theta.copy()
            improved[4] = conditional["phi_hat"]
            phi_rounds += 1
            optimize(f"phi_slice_polish_{phi_rounds}", "joint_polish", improved)
        elif np.abs(score).max() > 1e-3:
            # Relative-function convergence can leave a feasible improving direction.
            probes = [theta]
            snapped = theta.copy()
            toward_lower = (theta - LOWER < 1e-4) & (score > 0)
            toward_upper = (UPPER - theta < 1e-4) & (score < 0)
            snapped[toward_lower] = LOWER[toward_lower]
            snapped[toward_upper] = UPPER[toward_upper]
            probes.append(snapped)
            direction = -score / np.abs(score).max()
            probes.extend(np.clip(theta + step * direction, LOWER, UPPER)
                          for step in [.0001, .001, .01, .03, .1])
            improved = max(probes, key=lambda point: model.components(point).sum())
            stationarity_rounds += 1
            optimize(f"stationarity_polish_{stationarity_rounds}", "joint_polish", improved)
        else:
            break
    flat = conditional["profile_flat"]
    score = model.value_gradient(theta)[1].copy()
    score[(theta <= LOWER + 1e-7) & (score > 0)] = 0.
    score[(theta >= UPPER - 1e-7) & (score < 0)] = 0.
    baseline = {
        family: max(start["initial_loglik"] for start in starts if start["family"] == family)
        for family in ["mle", "mm"]
    }
    row = {
        "group_id": job["group_id"], "t": job["t"],
        "id_i": job["id_i"], "id_j": job["id_j"],
        "rho_i": rho_i, "r_i": r_i, "rho_j": rho_j, "r_j": r_j,
        "phi_optimizer": phi, "phi_hat": np.nan if flat else phi,
        "alpha_i_optimizer": alpha, "rg_optimizer": rg,
        "alpha_i_hat": alpha if not flat or r_i == r_j else np.nan,
        "rg_hat": rg if not flat or r_i == r_j else np.nan,
        "loglik_i": components[0], "loglik_j": components[1],
        "loglik_group": components[2], "loglik_total": components.sum(),
        "loglik_start_mle": baseline["mle"], "loglik_start_mm": baseline["mm"],
        "gain_vs_mle_start": components.sum() - baseline["mle"],
        "gain_vs_mm_start": components.sum() - baseline["mm"],
        "converged": starts[selected]["converged"],
        "status": starts[selected]["status"], "message": starts[selected]["message"],
        "nit": starts[selected]["nit"], "nfev": starts[selected]["nfev"],
        "n_starts": len(starts), "n_successful_starts": sum(s["converged"] for s in starts),
        "n_likelihood_equivalent_starts": len(equivalent),
        "selected_start": starts[selected]["start"],
        "projected_gradient_max": float(np.abs(score).max()),
        "phi_conditionally_flat": flat,
        "conditional_phi_loglik_range": conditional["loglik_range"],
        "conditional_phi_max": conditional["phi_hat"],
        "conditional_phi_potential_gain": conditional["loglik_max"] - components[2],
        "phi_polish_rounds": phi_rounds,
        "phi_polish_exhausted": bool(gain > 1e-6),
        "stationarity_polish_rounds": stationarity_rounds,
        "stationarity_polish_exhausted": bool(np.abs(score).max() > 1e-3),
        "exact_equal_precision": r_i == r_j,
        "phi_lower_bound": bool(not flat and phi <= 1e-6),
        "phi_upper_bound": bool(not flat and phi >= 1 - 1e-6),
    }
    for role in ["i", "j"]:
        for name, lower, upper in [("rho", em.RHO_LB, em.RHO_UB),
                                    ("r", em.R_LB, em.R_UB)]:
            value = row[f"{name}_{role}"]
            row[f"{name}_{role}_lower_bound"] = bool(value <= lower * 1.001)
            row[f"{name}_{role}_upper_bound"] = bool(value >= upper * .999)
    return row, starts


def write_results(records, keep, output, configuration, elapsed, resumed):
    pairs = pd.DataFrame([record["row"] for record in records])
    pairs = pairs.sort_values(["group_id", "t"]).reset_index(drop=True)
    starts = pd.DataFrame([start for record in records for start in record["starts"]])
    member_rows = []
    for pair in pairs.itertuples(index=False):
        for role in ["i", "j"]:
            row = {"id": getattr(pair, f"id_{role}"), "t": pair.t,
                   "rho_hat": getattr(pair, f"rho_{role}"),
                   "r_hat": getattr(pair, f"r_{role}"), "converged": pair.converged}
            for name in ["rho", "r"]:
                for side in ["lower", "upper"]:
                    row[f"{name}_{side}_bound"] = getattr(pair, f"{name}_{role}_{side}_bound")
            member_rows.append(row)
    members = pd.DataFrame(member_rows).merge(
        keep, on=["id", "t"], how="left", validate="one_to_one")
    if pairs.duplicated(["group_id", "t"]).any() or len(members) != len(keep):
        raise ValueError("Joint result coverage differs from the canonical sample.")
    filenames = ["pair_estimates.csv", "member_estimates.csv", "optimizer_starts.csv"]
    for frame, filename in zip([pairs, members, starts], filenames):
        frame.to_csv(output / filename, index=False)
    metadata = {
        **configuration, "estimator": "Joint five-parameter pair-wave maximum likelihood",
        "n_pairs": int(pairs.group_id.nunique()), "n_pair_waves": len(pairs),
        "n_members": len(members), "n_individual_choices": 36 * len(pairs),
        "n_group_choices": 18 * len(pairs), "n_unique_choices": 54 * len(pairs),
        "n_converged": int(pairs.converged.sum()),
        "phi_conditionally_flat_count": int(pairs.phi_conditionally_flat.sum()),
        "input_uncertainty": "All five parameters are jointly estimated; no bootstrap intervals computed",
        "phi_missing_interpretation": "Fixed-nuisance phi slice flat at the fitted four member parameters; not a nuisance-profile confidence interval",
        "elapsed_seconds_current_invocation": elapsed, "resumed_pair_waves": resumed,
        "output_sha256": {filename: ep.sha256(output / filename) for filename in filenames},
    }
    (output / "fit_metadata.json").write_text(json.dumps(metadata, indent=2) + "\n")
    print(pairs[["rho_i", "r_i", "rho_j", "r_j", "phi_hat", "loglik_total"]].describe().to_string(),
          flush=True)
    print(f"Converged {pairs.converged.sum()}/{len(pairs)}; "
          f"fixed-nuisance flat phi {pairs.phi_conditionally_flat.sum()}", flush=True)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--workers", type=int, default=4)
    parser.add_argument("--maxiter", type=int, default=500)
    parser.add_argument("--output-dir", type=Path, default=DIRECTORY / "results")
    parser.add_argument("--resume", action="store_true",
                        help="Reuse completed pairs from the matching checkpoint.")
    parser.add_argument("--refine-from", type=Path,
                        help="Continue all prior multistart candidates from a saved results folder.")
    args = parser.parse_args()
    if args.workers < 1 or args.maxiter < 1:
        parser.error("workers and maxiter must be positive")
    output = args.output_dir.resolve()
    output.mkdir(parents=True, exist_ok=True)
    sources = {
        "members_mm": ep.member_source("mm")[0],
        "members_mle": ep.member_source("mle")[0],
        **{f"conditional_phi_{name}": ep.ROOT / "results/section7/pair_phi" / name
           / "pair_phi_estimates.csv" for name in ["mm", "mle"]},
    }
    configuration = {
        "rho_bounds": [em.RHO_LB, em.RHO_UB], "r_bounds": [em.R_LB, em.R_UB],
        "phi_bounds": [0, 1], "boundary_relative_tolerance": .001,
        "phi_boundary_tolerance": 1e-6, "tremble": em.TREMBLE,
        "quadrature_nodes": len(em.NODES), "grid_alternatives": em.M,
        "group_noise": "Model-implied from jointly estimated individual precisions and phi; no free group noise",
        "optimizer": "L-BFGS-B; original MM/MLE multistarts plus original joint estimate reevaluated under zero tremble",
        "maxiter_per_start": args.maxiter, "optimizer_ftol": 1e-13,
        "optimizer_gtol": 1e-7, "utility_log_rho_derivative_step": 1e-5,
        "gradient": "Analytic Gaussian probability score and chain rule; central difference only for normalized-utility taste derivative",
        "conditional_phi_slice_grid_points": 101,
        "conditional_phi_flat_range_tolerance": ep.FLAT_TOLERANCE,
        "phi_slice_refinement": "If a better fixed-nuisance phi point is found, restart all five parameters; at most six combined phi/stationarity rounds",
        "phi_slice_refinement_gain_tolerance": 1e-6,
        "stationarity_refinement_projected_gradient_tolerance": 1e-3,
        "joint_refinement_max_rounds": 6,
        "sources": {name: {"path": str(path), "sha256": ep.sha256(path)}
                    for name, path in sources.items()},
        "data_sha256": {name: ep.sha256(ep.DATA / name)
                        for name in ["base_raw.dta", "end_raw.dta", "panel_individual.dta"]},
        "source_sha256": {
            "estimate_joint.py": ep.sha256(__file__),
            "estimate_model.py": ep.sha256(em.__file__),
            "estimate_pair_phi.py": ep.sha256(ep.__file__),
        },
    }
    previous = {}
    if args.refine_from:
        previous_folder = args.refine_from.resolve()
        prior = json.loads((previous_folder / "run_configuration.json").read_text())
        for name in ["rho_bounds", "r_bounds", "phi_bounds", "tremble", "quadrature_nodes",
                     "grid_alternatives", "sources", "data_sha256"]:
            if prior[name] != configuration[name]:
                raise ValueError(f"Refinement objective or input differs: {name}")
        for name in ["estimate_model.py", "estimate_pair_phi.py"]:
            if prior["source_sha256"][name] != configuration["source_sha256"][name]:
                raise ValueError(f"Refinement likelihood source differs: {name}")
        prior_metadata = json.loads((previous_folder / "fit_metadata.json").read_text())
        for filename, digest in prior_metadata["output_sha256"].items():
            if ep.sha256(previous_folder / filename) != digest:
                raise ValueError(f"Refinement source output changed: {filename}")
        previous_records = [json.loads(line) for line in
                            (previous_folder / "checkpoint.jsonl").read_text().splitlines() if line]
        previous = {(record["row"]["group_id"], record["row"]["t"]): record["starts"]
                    for record in previous_records}
        if len(previous) != len(previous_records):
            raise ValueError("Duplicate refinement checkpoint records.")
        configuration["refinement_source"] = {
            "path": str(previous_folder), "configuration": prior,
            "sha256": {name: ep.sha256(previous_folder / name) for name in
                       ["run_configuration.json", "fit_metadata.json", "checkpoint.jsonl"]},
        }
    config_path = output / "run_configuration.json"
    checkpoint = output / "checkpoint.jsonl"
    records = []
    if args.resume:
        if json.loads(config_path.read_text()) != configuration:
            raise ValueError("Checkpoint settings or source fingerprints differ; choose a new output folder.")
        if checkpoint.exists():
            records = [json.loads(line) for line in checkpoint.read_text().splitlines() if line]
    elif checkpoint.exists():
        raise ValueError("Existing checkpoint: use --resume or choose another --output-dir.")
    else:
        config_path.write_text(json.dumps(configuration, indent=2) + "\n")
    completed = {(record["row"]["group_id"], record["row"]["t"]) for record in records}
    if len(completed) != len(records):
        raise ValueError("Duplicate pair-wave checkpoint records.")
    raw, keep = em.load_data()
    jobs = prepare_jobs(raw, keep)
    if previous:
        if set(previous) != {(job["group_id"], job["t"]) for job in jobs}:
            raise ValueError("Refinement coverage differs from the current sample.")
        for job in jobs:
            job["previous_starts"] = previous[(job["group_id"], job["t"])]
    pending = [job for job in jobs if (job["group_id"], job["t"]) not in completed]
    resumed = len(records)
    print(f"Joint fits: {len(jobs)} pair-waves; {resumed} resumed; "
          f"{len(pending)} pending; 54 choices per pair-wave", flush=True)
    started = time.time()
    with checkpoint.open("a") as stream, Pool(args.workers) as pool:
        worker = partial(fit_joint, maxiter=args.maxiter)
        for row, starts in pool.imap(worker, pending, chunksize=1):
            row = {name: None if pd.isna(value) else value for name, value in row.items()}
            record = {"row": row, "starts": starts}
            encoded = json.dumps(record, default=lambda value: value.item(), allow_nan=False)
            stream.write(encoded + "\n")
            stream.flush()
            records.append(record)
            if len(records) % 25 == 0 or len(records) == len(jobs):
                print(f"Joint fits completed: {len(records)}/{len(jobs)}; "
                      f"elapsed {(time.time()-started)/60:.1f} min", flush=True)
    write_results(records, keep, output, configuration, time.time() - started, resumed)


if __name__ == "__main__":
    main()
