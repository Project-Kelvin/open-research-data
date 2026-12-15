"""Mann-Whitney U tests of HiGENESIS final sigma and rejection point, Milan E vs 25N50E.

Run with: poetry run python parameter_tests.py

Each of the 12 segments (shown as 1-12) is tested separately, using the final values
recorded in experiment.txt for the 20 runs per topology. Runs with missing values are
dropped. Tests are two-sided and unpaired (SciPy asymptotic method, tie-corrected,
since many rejection points are tied at zero). p-values are Holm-adjusted across the
12 segments separately for each parameter. A12 is P(Milan < 25N50E) + 0.5 P(tie).
"""

import argparse
import warnings
from pathlib import Path

import numpy as np
from scipy.stats import mannwhitneyu

from plot_parameters import ROOT, load_datasets
from test import a12_magnitude, holm_adjust, vargha_delaney_a12

FIRST, SECOND = "milan", "25n50e"
PARAMETERS = {"sigma": "Final sigma", "rejection": "Final rejection point"}


def compare(first: list[float], second: list[float]) -> dict:
    result = mannwhitneyu(first, second, alternative="two-sided", method="asymptotic")
    a12 = vargha_delaney_a12(first, second)
    return {
        "n": (len(first), len(second)),
        "medians": (float(np.median(first)), float(np.median(second))),
        "u": float(result.statistic),
        "p": float(result.pvalue),
        "a12": float(a12),
    }


def run_tests(datasets: dict) -> dict[str, list[dict]]:
    results = {}
    for attribute in PARAMETERS:
        rows = []
        for segment in sorted(datasets[FIRST]):
            samples = [
                [v for run in datasets[topology][segment] if (v := getattr(run, attribute)) is not None]
                for topology in (FIRST, SECOND)
            ]
            rows.append({"segment": segment + 1} | compare(*samples))
        for row, adjusted in zip(rows, holm_adjust([row["p"] for row in rows])):
            row["holm_p"] = float(adjusted)
        results[attribute] = rows
    return results


def format_log(results: dict[str, list[dict]]) -> str:
    lines = [
        "Mann-Whitney U tests: HiGENESIS Milan E vs 25N50E, final values per segment",
        "Two-sided, independent samples; SciPy method=asymptotic (tie correction).",
        "Runs with missing final values are dropped (n shows runs used).",
        "Holm-adjusted across the 12 segments within each parameter; significance level 0.05.",
        "U is for Milan E. A12 = P(Milan E < 25N50E) + 0.5 P(tie); >0.5 means Milan E tends lower.",
        "",
    ]
    for attribute, title in PARAMETERS.items():
        lines.append(title)
        for row in results[attribute]:
            lines.append(
                f"  Segment {row['segment']:>2} (n={row['n'][0]}, {row['n'][1]}): "
                f"median {row['medians'][0]:.4g} vs {row['medians'][1]:.4g}, "
                f"U={row['u']:.1f}, p={row['p']:.4g}, Holm p={row['holm_p']:.4g}, "
                f"A12={row['a12']:.3f} ({a12_magnitude(row['a12'])}), "
                f"significant={'yes' if row['holm_p'] <= 0.05 else 'no'}"
            )
        lines.append("")
    return "\n".join(lines)


def main() -> None:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("-o", "--output", type=Path, default=ROOT / "parameter_tests.log")
    args = parser.parse_args()
    with warnings.catch_warnings():
        warnings.simplefilter("ignore", UserWarning)
        datasets = load_datasets(ROOT)
    args.output.write_text(format_log(run_tests(datasets)))
    print(f"Wrote {args.output}")


if __name__ == "__main__":
    main()
