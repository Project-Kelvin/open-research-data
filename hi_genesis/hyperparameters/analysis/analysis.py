from __future__ import annotations

import scipy.stats as stats
import csv
import re
from collections import defaultdict
from dataclasses import dataclass
from pathlib import Path
from statistics import mean, median
import numpy as np

QUALIFIED_INDIVIDUALS_PATTERN = re.compile(r"Qualified Individuals:\s*(\d+)")
TIME_TAKEN_PATTERN = re.compile(r"Time taken:\s*([\d.]+)")
CSV_HEADERS = [
    "runs",
    "mean_generations",
    "median_generations",
    "max_generations",
    "min_generations",
    "q1_generations",
    "q3_generations",
    "iqr_generations",
    "generations_upper_lower",
    "std_deviation_generations",
    "converged_number",
    "convergence_percent",
    "mean_time_taken",
    "std_deviation_time_taken",
    "q1_time_taken",
    "q3_time_taken",
    "iqr_time_taken",
    "time_taken_upper_lower",
]
CX_HEADERS = ["cxpb"]
MUTATION_HEADERS = ["mutpb", "indpb"]
DOM_THRESH_HEADERS = ["dom_thresh"]


@dataclass(frozen=True)
class MutationRunRecord:
    mutation_pb: float
    individual_pb: float
    generations: int
    converged: bool
    time_taken: float

@dataclass(frozen=True)
class CxRunRecord:
    cxpb: float
    generations: int
    converged: bool
    time_taken: float

def parse_dir_name(dir_name: str, run_type: str) -> tuple[float, float]:
    parts = dir_name.split("_")
    if len(parts) < 3:
        raise ValueError(f"Directory name has too few parts: {dir_name}")

    val = re.compile(r"([\d\.]+)")
    if run_type == "cx":
        cxPb_match = val.search(parts[9])
        cx: float = float(cxPb_match.group(1)) if cxPb_match else 0.0

        return cx, 0.0  # Return 0.0 for individual_pb since it's not applicable for cx runs
    elif run_type == "dt":
        dom_threshold_match = val.search(parts[10])
        dom_threshold: float = float(dom_threshold_match.group(1)) if dom_threshold_match else 0.0

        return dom_threshold, 0.0  # Return 0.0 for individual_pb since it's not applicable for dt runs
    else:
        mutationPb_match = val.search(parts[7])
        indPb_match = val.search(parts[8])
        mutationPb: float = float(mutationPb_match.group(1)) if mutationPb_match else 0.0
        indPb: float = float(indPb_match.group(1)) if indPb_match else 0.0

        return mutationPb, indPb


def parse_generations(data_csv_path: Path) -> int:
    max_generation = 0
    with data_csv_path.open("r", newline="", encoding="utf-8") as file_handle:
        reader = csv.DictReader(file_handle, skipinitialspace=True)
        for row in reader:
            generation_str = (row.get("generation") or "").strip()
            if not generation_str:
                continue
            max_generation = max(max_generation, int(float(generation_str)))

    if max_generation == 0:
        raise ValueError(f"No generation values found in {data_csv_path}")
    return max_generation


def parse_converged(experiment_txt_path: Path) -> bool:
    content = experiment_txt_path.read_text(encoding="utf-8")
    match = QUALIFIED_INDIVIDUALS_PATTERN.search(content)
    if not match:
        raise ValueError(
            f"Could not find 'Qualified Individuals' in {experiment_txt_path}"
        )

    qualified_individuals = int(match.group(1))
    return qualified_individuals >= 1


def parse_time_taken(experiment_txt_path: Path) -> float:
    content = experiment_txt_path.read_text(encoding="utf-8")
    match = TIME_TAKEN_PATTERN.search(content)
    if not match:
        raise ValueError(f"Could not find 'Time taken' in {experiment_txt_path}")

    time_taken = float(match.group(1))
    return time_taken


def collect_runs(base_dir: Path, runType: str) -> list[CxRunRecord | MutationRunRecord]:
    runs: list[CxRunRecord | MutationRunRecord] = []
    for entry in sorted(base_dir.iterdir()):
        if not entry.is_dir():
            continue

        data_csv = entry / "fitness.csv"
        experiment_txt = entry / "experiment.txt"
        if not data_csv.exists() or not experiment_txt.exists():
            continue

        mutation_pb, individual_pb = parse_dir_name(entry.name, runType)
        generations = parse_generations(data_csv)
        converged = parse_converged(experiment_txt)
        time_taken = parse_time_taken(experiment_txt)

        if runType == "cx":
            runs.append(
                CxRunRecord(
                    cxpb=mutation_pb,
                    generations=generations,
                    converged=converged,
                    time_taken=time_taken,
                )
            )
        elif runType == "dt":
            runs.append(
                CxRunRecord(
                    cxpb=mutation_pb,
                    generations=generations,
                    converged=converged,
                    time_taken=time_taken,
                )
            )
        else:
            runs.append(
                MutationRunRecord(
                    mutation_pb=mutation_pb,
                    individual_pb=individual_pb,
                    generations=generations,
                    converged=converged,
                    time_taken=time_taken,
                )
            )

    return runs


def bootstrap_ci(data: list[float]) -> tuple[float, float]:
    """Return a reproducible 95% BCa bootstrap interval for the mean."""
    if not data:
        raise ValueError("Cannot calculate a confidence interval for empty data")
    if len(data) == 1 or len(set(data)) == 1:
        value = round(float(data[0]), 2)
        return value, value

    result = stats.bootstrap(
        (np.asarray(data, dtype=float),),
        statistic=np.mean,
        confidence_level=0.95,
        n_resamples=10000,
        method="BCa",
        random_state=42,
    )
    lo = float(result.confidence_interval.low)
    hi = float(result.confidence_interval.high)
    if not np.isfinite(lo) or not np.isfinite(hi):
        raise ValueError("BCa bootstrap could not calculate finite confidence bounds")
    return round(max(lo, 0.0), 2), round(hi, 2)


def summarize(runs: list[CxRunRecord | MutationRunRecord], runType: str) -> list[dict[str, float | int | str]]:
    if runType == "cx":
        grouped: dict[float, list[CxRunRecord]] = defaultdict(list)
    else:
        grouped: dict[tuple[float, float], list[MutationRunRecord]] = defaultdict(list)
    for run in runs:
        if runType == "cx" or runType == "dt":
            grouped[run.cxpb].append(run)
        else:
            grouped[(run.mutation_pb, run.individual_pb)].append(run)

    summary: list[dict[str, float | int | str]] = []
    for key, group_runs in sorted(grouped.items()):
        generations = sorted(r.generations for r in group_runs)
        run_count = len(group_runs)
        times_taken = sorted(r.time_taken for r in group_runs)

        converged_count = sum(1 for r in group_runs if r.converged)
        convergence_percent = (converged_count / run_count) * 100

        time_lo, time_hi = bootstrap_ci(times_taken)
        if converged_count:
            gen_lo, gen_hi = bootstrap_ci(generations)
            generations_upper_lower = f"{gen_lo}-{gen_hi}"
        else:
            generations_upper_lower = "N/A (0% converged)"

        data = {
            "runs": run_count,
            "mean_generations": round(mean(generations), 2),
            "median_generations": median(generations),
            "max_generations": max(generations),
            "min_generations": min(generations),
            "q1_generations": round(np.quantile(generations, 0.25), 2),
            "q3_generations": round(np.quantile(generations, 0.75), 2),
            "iqr_generations": round(
                np.quantile(generations, 0.75) - np.quantile(generations, 0.25), 2
            ),
            "generations_upper_lower": generations_upper_lower,
            "std_deviation_generations": round(
                np.std(generations) if len(generations) > 1 else 0.0, 2
            ),
            "converged_number": converged_count,
            "convergence_percent": round(convergence_percent, 2),
            "mean_time_taken": round(mean(times_taken), 2),
            "std_deviation_time_taken": round(
                np.std(times_taken) if len(times_taken) > 1 else 0.0, 2
            ),
            "q1_time_taken": round(np.quantile(times_taken, 0.25), 2),
            "q3_time_taken": round(np.quantile(times_taken, 0.75), 2),
            "iqr_time_taken": round(
                np.quantile(times_taken, 0.75) - np.quantile(times_taken, 0.25), 2
            ),
            "time_taken_upper_lower": f"{time_lo}-{time_hi}",
        }
        if runType == "cx":
            data.update({"cxpb": key})
        elif runType == "dt":
            data.update({"dom_thresh": key})
        else:
            mutation_pb, individual_pb = key
            data.update({"mutpb": mutation_pb, "indpb": individual_pb})
        summary.append(
            data
        )

    return summary


def write_csv(rows: list[dict[str, float | int | str]], output_path: Path, runType: str) -> None:
    with output_path.open("w", newline="", encoding="utf-8") as file_handle:
        if runType == "cx":
            fieldnames = CX_HEADERS + CSV_HEADERS
        elif runType == "dt":
            fieldnames = DOM_THRESH_HEADERS + CSV_HEADERS
        else:
            fieldnames = MUTATION_HEADERS + CSV_HEADERS
        writer = csv.DictWriter(file_handle, fieldnames=fieldnames)
        writer.writeheader()
        writer.writerows(rows)


def process_dataset(base_dir: Path, output_path: Path, runType: str) -> None:
    runs = collect_runs(base_dir, runType)
    if not runs:
        raise SystemExit(f"No run folders found in {base_dir}")

    summary = summarize(runs, runType)
    write_csv(summary, output_path, runType)
    print(f"Saved {len(summary)} grouped rows to {output_path}")


def main() -> None:
    process_dataset(Path("cx"), Path("cx.csv"), "cx")
    process_dataset(Path("dom_thresh"), Path("dom_thresh.csv"), "dt")
    process_dataset(Path("mutation"), Path("mutation.csv"), "mutation")


if __name__ == "__main__":
    main()
