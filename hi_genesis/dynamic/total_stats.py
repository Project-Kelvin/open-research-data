"""Summarise the 12-segment totals for each dynamic experiment run.

Run with: poetry run python total_stats.py

The run identifier is the directory suffix, not the RL CSV's internal ``run``
column. GENESIS/HI generations are the maximum non-emulator generation in
each segment; RL uses episodes, following segment_stats.py. Time is summed
from the recorded segment times, in seconds.

The summary uses population standard deviation and 95% BCa bootstrap
intervals for the mean (10,000 resamples, seed 42). Mann-Whitney tests are
two-sided, unpaired and Holm-adjusted across the three algorithm pairs
separately for each topology and metric.
"""

import argparse
from itertools import combinations
from pathlib import Path

import numpy as np
import pandas as pd
from scipy.stats import mannwhitneyu

from segment_stats import ROOT, SOURCES, TOPOLOGIES, bootstrap_ci, max_generation, read_info

SEGMENTS = set(range(12))
RUNS = set(range(20))
METRICS = ("total_generations", "total_time_seconds")
LABELS = {"genesis": "GENESIS", "hi": "HiGENESIS", "rl": "RL"}


def run_id(path: Path) -> int:
    return int(path.name.rsplit("_", 1)[1])


def collect_run(run_dir: Path, source: str) -> tuple[int, float]:
    segments = {}
    if source == "rl":
        data = pd.read_csv(run_dir / "experiments.csv")
        for row in data.itertuples(index=False):
            segment = int(row.segment)
            if segment in segments:
                raise ValueError(f"{run_dir}: duplicate segment {segment}")
            segments[segment] = (int(row.episodes_used), float(row.total_execution_time))
    else:
        for segment_dir in sorted(p for p in run_dir.iterdir() if p.is_dir()):
            segment = int(segment_dir.name.rsplit("_", 1)[1])
            if segment in segments:
                raise ValueError(f"{run_dir}: duplicate segment {segment}")
            data_file = "data.csv" if source == "genesis" else "fitness.csv"
            segments[segment] = (
                max_generation(segment_dir / data_file),
                float(read_info(segment_dir / "experiment.txt")["Time taken"]),
            )
    if set(segments) != SEGMENTS:
        raise ValueError(f"{run_dir}: expected segments 0-11, found {sorted(segments)}")
    values = np.asarray(list(segments.values()), dtype=float)
    if not np.isfinite(values).all() or (values < 0).any():
        raise ValueError(f"{run_dir}: counts and times must be finite and non-negative")
    return int(values[:, 0].sum()), float(values[:, 1].sum())


def collect_totals(root: Path) -> pd.DataFrame:
    rows = []
    for topology in TOPOLOGIES:
        for source in SOURCES:
            source_dir = root / topology / source
            if source == "hi":
                source_dir /= "data"
            run_dirs = [p for p in source_dir.iterdir() if p.is_dir()]
            ids = [run_id(p) for p in run_dirs]
            if set(ids) != RUNS or len(ids) != len(RUNS):
                raise ValueError(f"{source_dir}: expected unique run IDs 0-19, found {sorted(ids)}")
            for path in sorted(run_dirs, key=run_id):
                generations, seconds = collect_run(path, source)
                rows.append({
                    "topology": topology,
                    "algorithm": source,
                    "run": run_id(path),
                    "segments": len(SEGMENTS),
                    "total_generations": generations,
                    "total_time_seconds": seconds,
                })
    return pd.DataFrame(rows)


def summarise(totals: pd.DataFrame) -> pd.DataFrame:
    rows = []
    for (topology, algorithm), group in totals.groupby(["topology", "algorithm"], sort=False):
        for metric in METRICS:
            values = group[metric].to_numpy(dtype=float)
            q1, q3 = np.quantile(values, [0.25, 0.75])
            low, high = bootstrap_ci(values.tolist())
            rows.append({
                "topology": topology, "algorithm": algorithm, "metric": metric,
                "runs": len(values), "mean": np.mean(values), "median": np.median(values),
                "std_population": np.std(values), "q1": q1, "q3": q3, "iqr": q3 - q1,
                "mean_ci_95_low": low, "mean_ci_95_high": high,
            })
    return pd.DataFrame(rows)


def holm_adjust(p_values: list[float]) -> list[float]:
    adjusted = [0.0] * len(p_values)
    maximum = 0.0
    for rank, index in enumerate(sorted(range(len(p_values)), key=p_values.__getitem__)):
        maximum = max(maximum, (len(p_values) - rank) * p_values[index])
        adjusted[index] = min(1.0, maximum)
    return adjusted


def test_log(totals: pd.DataFrame) -> str:
    lines = [
        "Mann-Whitney U tests on 12-segment run totals",
        "Two-sided, independent samples; SciPy method=asymptotic (tie correction).",
        "U is for the first algorithm; p-values are Holm-adjusted across three pairs",
        "within each topology and metric. Significance level: 0.05.",
        "RL count is episodes, not generations; cross-algorithm counts are not equivalent.",
        "Times are recorded segment execution times summed in seconds.",
        "",
    ]
    for topology in TOPOLOGIES:
        for metric in METRICS:
            lines.append(f"{topology} / {metric}")
            results = []
            for first, second in combinations(SOURCES, 2):
                x = totals.loc[(totals.topology == topology) & (totals.algorithm == first), metric]
                y = totals.loc[(totals.topology == topology) & (totals.algorithm == second), metric]
                result = mannwhitneyu(x, y, alternative="two-sided", method="asymptotic")
                results.append((first, second, len(x), len(y), result.statistic, result.pvalue))
            adjusted = holm_adjust([result[-1] for result in results])
            for (first, second, n1, n2, statistic, p), adjusted_p in zip(results, adjusted):
                lines.append(
                    f"  {LABELS[first]} vs {LABELS[second]} (n={n1}, {n2}): "
                    f"U={statistic:.6g}, p={p:.12g}, Holm p={adjusted_p:.12g}, "
                    f"significant={'yes' if adjusted_p <= 0.05 else 'no'}"
                )
            lines.append("")
    return "\n".join(lines)


def main() -> None:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("-o", "--output-dir", type=Path, default=ROOT)
    args = parser.parse_args()
    totals = collect_totals(ROOT)
    summary = summarise(totals)
    log = test_log(totals)
    totals.to_csv(args.output_dir / "run_totals.csv", index=False)
    summary.to_csv(args.output_dir / "run_totals_summary.csv", index=False)
    (args.output_dir / "run_totals_tests.log").write_text(log)
    print(f"Wrote {len(totals)} run totals, {len(summary)} summary rows and test log to {args.output_dir}")


if __name__ == "__main__":
    main()
