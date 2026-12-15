"""Repeated-measures tests of HiGENESIS final sigma and rejection point across segments.

Run with: poetry run python segment_effect_tests.py

Segments of one run are dependent, so each configuration x parameter is tested with a
Friedman test (blocks = runs, conditions = the 12 segments, shown as 1-12) and effect size
Kendall's W = chi2 / (N (k - 1)). The four omnibus p-values are reported unadjusted.
Friedman needs complete blocks, so runs missing any segment's value are dropped.

Post-hoc: Wilcoxon signed-rank tests between consecutive segments (later minus earlier,
zero differences dropped) with matched-pairs rank-biserial correlation
r = (W+ - W-) / (W+ + W-); r > 0 means the later segment tends to be higher. Both raw and
Holm-adjusted p-values (across the 11 comparisons of each configuration x parameter) are given.
Pairs without any non-zero difference are reported as n/a.
"""

import argparse
import warnings
from pathlib import Path

import numpy as np
from scipy.stats import friedmanchisquare, rankdata, wilcoxon

from plot_parameters import ROOT, TOPOLOGIES, load_datasets
from test import holm_adjust

PARAMETERS = {"sigma": "Final sigma", "rejection": "Final rejection point"}


def complete_matrix(datasets: dict, topology: str, attribute: str) -> tuple[np.ndarray, list[int]]:
    """Runs x segments matrix, keeping only runs with every segment recorded."""
    by_run: dict[int, dict[int, float | None]] = {}
    for segment, runs in datasets[topology].items():
        for run in runs:
            by_run.setdefault(run.number, {})[segment] = getattr(run, attribute)
    dropped = sorted(n for n, v in by_run.items() if any(x is None for x in v.values()))
    kept = [n for n in sorted(by_run) if n not in dropped]
    matrix = np.array([[by_run[n][s] for s in sorted(by_run[n])] for n in kept], dtype=float)
    return matrix, dropped


def kendall_w(matrix: np.ndarray) -> dict:
    n, k = matrix.shape
    if np.ptp(matrix) == 0:
        return {"n": n, "k": k, "chi2": 0.0, "p": 1.0, "w": 0.0}
    result = friedmanchisquare(*matrix.T)
    return {"n": n, "k": k, "chi2": float(result.statistic), "p": float(result.pvalue),
            "w": float(result.statistic / (n * (k - 1)))}


def paired(earlier: np.ndarray, later: np.ndarray) -> dict:
    diff = later - earlier
    nonzero = diff[diff != 0]
    if not len(nonzero):
        return {"n_nonzero": 0, "p": None, "r": None}
    ranks = rankdata(np.abs(nonzero))
    w_plus, w_minus = ranks[nonzero > 0].sum(), ranks[nonzero < 0].sum()
    p = wilcoxon(nonzero, alternative="two-sided").pvalue
    return {"n_nonzero": len(nonzero), "p": float(p), "r": float((w_plus - w_minus) / (w_plus + w_minus))}


def run_tests(datasets: dict) -> dict:
    results = {}
    for topology in TOPOLOGIES:
        for attribute in PARAMETERS:
            matrix, dropped = complete_matrix(datasets, topology, attribute)
            rows = [{"pair": (s + 1, s + 2)} | paired(matrix[:, s], matrix[:, s + 1])
                    for s in range(matrix.shape[1] - 1)]
            tested = [row for row in rows if row["p"] is not None]
            for row, adjusted in zip(tested, holm_adjust([row["p"] for row in tested])):
                row["holm_p"] = float(adjusted)
            results[(topology, attribute)] = {
                "omnibus": kendall_w(matrix), "dropped": dropped, "pairs": rows,
            }
    return results


def w_magnitude(w: float) -> str:
    return "negligible" if w < 0.1 else "small" if w < 0.3 else "medium" if w < 0.5 else "large"


def format_log(results: dict) -> str:
    lines = [
        "Repeated-measures tests across segments 1-12, per configuration and parameter",
        "Omnibus: Friedman test (blocks = runs); effect size Kendall's W (tie-corrected chi2).",
        "Omnibus p-values are unadjusted; significance level 0.05.",
        "W guide: <0.1 negligible, <0.3 small, <0.5 medium, otherwise large.",
        "Post-hoc: consecutive-segment Wilcoxon signed-rank (later - earlier), rank-biserial r;",
        "Holm adjustment across the 11 comparisons of each configuration x parameter.",
        "Runs with any missing segment value are dropped from that configuration x parameter.",
        "",
    ]
    for (topology, attribute), data in results.items():
        o = data["omnibus"]
        lines.append(f"{TOPOLOGIES[topology]} / {PARAMETERS[attribute]}")
        lines.append(
            f"  Friedman (n={o['n']} runs, k={o['k']}): chi2={o['chi2']:.3f}, p={o['p']:.4g}, "
            f"Kendall's W={o['w']:.3f} ({w_magnitude(o['w'])}), "
            f"significant={'yes' if o['p'] <= 0.05 else 'no'}"
        )
        if data["dropped"]:
            lines.append(f"  Dropped runs (missing values): {data['dropped']}")
        for row in data["pairs"]:
            label = f"Segment {row['pair'][0]:>2} -> {row['pair'][1]:>2}"
            if row["p"] is None:
                lines.append(f"    {label}: n/a (no non-zero differences)")
            else:
                lines.append(
                    f"    {label} (non-zero pairs={row['n_nonzero']}): p={row['p']:.4g}, "
                    f"Holm p={row['holm_p']:.4g}, r={row['r']:+.3f}, "
                    f"significant={'yes' if row['holm_p'] <= 0.05 else 'no'}"
                )
        lines.append("")
    return "\n".join(lines)


def main() -> None:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("-o", "--output", type=Path, default=ROOT / "segment_effect_tests.log")
    args = parser.parse_args()
    with warnings.catch_warnings():
        warnings.simplefilter("ignore", UserWarning)
        datasets = load_datasets(ROOT)
    args.output.write_text(format_log(run_tests(datasets)))
    print(f"Wrote {args.output}")


if __name__ == "__main__":
    main()
