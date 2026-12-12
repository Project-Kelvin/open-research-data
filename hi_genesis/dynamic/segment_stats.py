"""Per-segment evaluations, generations, time taken and hypervolume stats for dynamic runs.

Writes one CSV per source (genesis, hi, rl) with a row per (topology, segment).
Online evaluations count emulator evaluations for GENESIS and HI-GENESIS, and RL episodes.
Intervals are 95% BCa bootstrap intervals of the mean; ci_hv is their half-width.
HV uses one normalisation and reference point across both topologies, computed jointly over
all GENESIS and HI-GENESIS runs and segments, excluding points with latency 50000. RL has no
Pareto fronts, so its HV columns are empty; its generations are the episodes used.
"""

import argparse
import csv
from pathlib import Path

import numpy as np
import pandas as pd
from pymoo.indicators.hv import HV
from scipy import stats

ROOT = Path(__file__).resolve().parent
TOPOLOGIES = ["milan", "25n50e"]
SOURCES = ["genesis", "hi", "rl"]
STATS = ["generations", "time_taken", "hv"]
EXCLUDED_LATENCY = 50000


def read_info(path: Path) -> dict:
    info = {}
    for line in path.read_text().splitlines():
        key, sep, value = line.partition(":")
        if sep:
            info[key.strip()] = value.strip()
    return info


def max_generation(path: Path) -> int:
    data = pd.read_csv(path, skipinitialspace=True)
    return int(data.loc[data["method"].str.strip() != "emulator", "generation"].max())


def final_front(path: Path, generation: int) -> list[tuple[float, float]]:
    pfs = pd.read_csv(path, skipinitialspace=True)
    pfs = pfs[pfs["generation"] == generation]
    return list(zip(pfs["ar"].astype(float), pfs["latency"].astype(float)))


def load_genesis(topology: str) -> list[dict]:
    runs = []
    for run_dir in sorted((ROOT / topology / "genesis").iterdir()):
        for seg_dir in run_dir.iterdir():
            if not seg_dir.is_dir():
                continue
            info = read_info(seg_dir / "experiment.txt")
            data = pd.read_csv(seg_dir / "data.csv", skipinitialspace=True)
            last = data.iloc[-1]
            generations = max_generation(seg_dir / "data.csv")
            runs.append(
                {
                    "segment": int(seg_dir.name.rsplit("_", 1)[1]),
                    "generations": generations,
                    "online_evaluations": int(
                        data["method"].str.strip().eq("emulator").sum()
                    ),
                    "converged": bool(
                        last["max_ar"] >= float(info["Minimum Acceptance Rate"])
                        and last["max_latency"] <= float(info["Maximum Latency"])
                    ),
                    "time_taken": float(info["Time taken"]),
                    "pf": final_front(seg_dir / "pfs.csv", generations),
                }
            )
    return runs


def load_hi(topology: str) -> list[dict]:
    runs = []
    for run_dir in sorted((ROOT / topology / "hi" / "data").iterdir()):
        for seg_dir in run_dir.iterdir():
            required = ["fitness.csv", "pfs.csv", "experiment.txt"]
            if not (seg_dir.is_dir() and all((seg_dir / f).exists() for f in required)):
                continue
            info = read_info(seg_dir / "experiment.txt")
            fitness = pd.read_csv(seg_dir / "fitness.csv", skipinitialspace=True)
            generations = int(
                fitness.loc[fitness["method"].str.strip() != "emulator", "generation"].max()
            )
            runs.append(
                {
                    "segment": int(seg_dir.name.rsplit("_", 1)[1]),
                    "generations": generations,
                    "online_evaluations": int(
                        fitness["method"].str.strip().eq("emulator").sum()
                    ),
                    "converged": int(info["Qualified Individuals"]) >= 1,
                    "time_taken": float(info["Time taken"]),
                    "pf": final_front(seg_dir / "pfs.csv", generations),
                }
            )
    return runs


def load_rl(topology: str) -> list[dict]:
    files = sorted((ROOT / topology / "rl").glob("*/experiments.csv"))
    df = pd.concat([pd.read_csv(f) for f in files], ignore_index=True)
    return [
        {
            "segment": int(r.segment),
            "generations": int(r.episodes_used),
            "online_evaluations": int(r.episodes_used),
            "converged": str(r.converged).lower() == "true",
            "time_taken": float(r.total_execution_time),
            "pf": [],
        }
        for r in df.itertuples()
    ]


def add_hv(runs: list[dict]) -> None:
    fronts = [[p for p in r["pf"] if p[1] != EXCLUDED_LATENCY] for r in runs]
    points = np.array([p for front in fronts for p in front])
    if not len(points):
        for r in runs:
            r["hv"] = None
        return
    all_ars = points[:, 0]
    all_latencies = points[:, 1]
    ar_min, ar_max = all_ars.min(), all_ars.max()
    latency_min, latency_max = all_latencies.min(), all_latencies.max()
    if ar_min == ar_max or latency_min == latency_max:
        raise ValueError("Cannot normalise hypervolume with a zero objective range")
    normalised_ars = (all_ars - ar_min) / (ar_max - ar_min)
    normalised_latencies = (all_latencies - latency_min) / (latency_max - latency_min)
    nadir_ar = -1 * normalised_ars.min() * 0.90
    nadir_latency = normalised_latencies.max() * 1.10

    indicator = HV(ref_point=np.array([nadir_ar, nadir_latency]))
    for r, front in zip(runs, fronts):
        norm = np.array(
            [
                (-1 * (ar - ar_min) / (ar_max - ar_min),
                 (latency - latency_min) / (latency_max - latency_min))
                for ar, latency in front
            ]
        ).reshape(-1, 2)
        r["hv"] = float(indicator(norm) or 0.0)


def bootstrap_ci(values: list[float]) -> tuple[float, float]:
    arr = np.asarray(values, dtype=float)
    if len(arr) < 2 or np.ptp(arr) == 0:
        return float(arr[0]), float(arr[0])
    res = stats.bootstrap(
        (arr,), np.mean, confidence_level=0.95, n_resamples=10000, method="BCa", random_state=42
    )
    return max(0.0, float(res.confidence_interval.low)), float(res.confidence_interval.high)


def describe(name: str, values: list[float] | None, with_ci: bool = False) -> dict:
    out = {}
    if not values:
        keys = [f"{k}_{name}" for k in ["mean", "median", "std_deviation", "q1", "q3", "iqr", "max", "min"]]
        return {k: "" for k in keys + [f"{name}_upper_lower"] + (["ci_hv"] if name == "hv" else [])}
    arr = np.asarray(values, dtype=float)
    q1, q3 = np.quantile(arr, [0.25, 0.75])
    low, high = bootstrap_ci(values)
    out[f"mean_{name}"] = round(float(arr.mean()), 2)
    out[f"median_{name}"] = round(float(np.median(arr)), 2)
    out[f"std_deviation_{name}"] = round(float(np.std(arr)), 2)
    out[f"q1_{name}"] = round(float(q1), 2)
    out[f"q3_{name}"] = round(float(q3), 2)
    out[f"iqr_{name}"] = round(float(q3 - q1), 2)
    out[f"{name}_upper_lower"] = f"{round(low, 2)}-{round(high, 2)}"
    out[f"max_{name}"] = round(float(arr.max()), 2)
    out[f"min_{name}"] = round(float(arr.min()), 2)
    if name == "hv":
        out["ci_hv"] = round((high - low) / 2, 2)
    return out


def summarise(topology: str, runs: list[dict]) -> list[dict]:
    rows = []
    for segment in sorted({r["segment"] for r in runs}):
        group = [r for r in runs if r["segment"] == segment]
        converged = sum(r["converged"] for r in group)
        hvs = [r["hv"] for r in group if r["hv"] is not None]
        row = {"topology": topology, "segment": segment, "runs": len(group)}
        row["online_evaluations_total"] = sum(r["online_evaluations"] for r in group)
        row |= describe("generations", [r["generations"] for r in group])
        row |= {"converged_number": converged, "convergence_percent": round(100 * converged / len(group), 2)}
        row |= describe("time_taken", [r["time_taken"] for r in group])
        row |= describe("hv", hvs)
        rows.append(row)
    return rows


COLUMNS = [
    "runs", "online_evaluations_total", "mean_generations", "median_generations",
    "max_generations", "min_generations",
    "q1_generations", "q3_generations", "iqr_generations", "generations_upper_lower",
    "std_deviation_generations", "converged_number", "convergence_percent", "mean_time_taken",
    "median_time_taken", "std_deviation_time_taken", "q1_time_taken", "q3_time_taken",
    "iqr_time_taken", "time_taken_upper_lower", "max_time_taken", "min_time_taken", "mean_hv",
    "median_hv", "std_deviation_hv", "q1_hv", "q3_hv", "iqr_hv", "ci_hv", "hv_upper_lower",
    "max_hv", "min_hv",
]
LOADERS = {"genesis": load_genesis, "hi": load_hi, "rl": load_rl}


def load_runs() -> dict[str, dict[str, list[dict]]]:
    runs_by = {
        source: {topology: LOADERS[source](topology) for topology in TOPOLOGIES}
        for source in SOURCES
    }
    add_hv([
        run
        for source in ("genesis", "hi")
        for topology in TOPOLOGIES
        for run in runs_by[source][topology]
    ])
    for topology in TOPOLOGIES:
        add_hv(runs_by["rl"][topology])
    return runs_by


def main() -> None:
    parser = argparse.ArgumentParser()
    parser.add_argument("-o", "--output-dir", type=Path, default=ROOT)
    args = parser.parse_args()

    runs_by = load_runs()

    for source in SOURCES:
        rows = []
        for topology in TOPOLOGIES:
            rows += summarise(topology, runs_by[source][topology])
        path = args.output_dir / f"segment_stats_{source}.csv"
        with path.open("w", newline="") as f:
            writer = csv.DictWriter(f, ["topology", "segment"] + COLUMNS, lineterminator="\n")
            writer.writeheader()
            writer.writerows(rows)
        print(f"Wrote {len(rows)} rows to {path}")


if __name__ == "__main__":
    main()
