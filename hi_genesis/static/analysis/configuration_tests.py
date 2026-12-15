"""Compare HiGENESIS final sigma and rejection point across Milan A, B and C.

Run from the static directory with: poetry run python -m analysis.configuration_tests

The three configurations are separate experiments with 20 independent runs each, so
the runs are not repeated measures and Friedman/Wilcoxon signed-rank tests do not
apply. The independent-sample analogues are used instead:
  1. Kruskal-Wallis omnibus test with epsilon-squared effect size, H / (n - 1).
  2. Pairwise two-sided Mann-Whitney U tests (asymptotic, tie-corrected) with the
     Vargha-Delaney A12 effect size, Holm-adjusted across the 3 pairs per parameter.
"""

import argparse
from itertools import combinations
from pathlib import Path

import numpy as np
from scipy.stats import kruskal, mannwhitneyu

from analysis.final_parameter_distributions import DATASETS, PROJECT_DIR, load_dataset
from analysis.test import a12_magnitude, holm_adjust, vargha_delaney_a12

PARAMETERS = {"sigma": ("Final sigma", 0), "rejection": ("Final rejection point", 1)}
ALPHA = 0.05


def epsilon_squared(h: float, n: int) -> float:
    return h / (n - 1)


def epsilon_magnitude(value: float) -> str:
    if value < 0.01:
        return "negligible"
    if value < 0.08:
        return "weak"
    if value < 0.26:
        return "moderate"
    return "strong"


def omnibus(samples: dict[str, list[float]]) -> dict:
    values = list(samples.values())
    n = sum(len(v) for v in values)
    if len({x for v in values for x in v}) == 1:
        return {"n": n, "h": 0.0, "p": 1.0, "epsilon2": 0.0}
    result = kruskal(*values)
    return {
        "n": n,
        "h": float(result.statistic),
        "p": float(result.pvalue),
        "epsilon2": epsilon_squared(float(result.statistic), n),
    }


def pairwise(samples: dict[str, list[float]]) -> list[dict]:
    rows = []
    for first, second in combinations(samples, 2):
        x, y = samples[first], samples[second]
        result = mannwhitneyu(x, y, alternative="two-sided", method="asymptotic")
        rows.append({
            "pair": (first, second),
            "medians": (float(np.median(x)), float(np.median(y))),
            "u": float(result.statistic),
            "p": float(result.pvalue),
            "a12": float(vargha_delaney_a12(x, y)),
        })
    for row, adjusted in zip(rows, holm_adjust([row["p"] for row in rows])):
        row["holm_p"] = float(adjusted)
    return rows


def run_tests(datasets: dict[str, list[tuple[float, float]]]) -> dict[str, dict]:
    results = {}
    for attribute, (_, index) in PARAMETERS.items():
        samples = {title: [run[index] for run in runs] for title, runs in datasets.items()}
        results[attribute] = {"omnibus": omnibus(samples), "pairs": pairwise(samples)}
    return results


def format_log(results: dict[str, dict]) -> str:
    lines = [
        "Static HiGENESIS final parameters: Milan A vs Milan B vs Milan C",
        "Runs are independent across configurations, so independent-sample tests are used.",
        "Omnibus: Kruskal-Wallis, effect size epsilon^2 = H/(n-1) "
        "(<0.01 negligible, <0.08 weak, <0.26 moderate, else strong); unadjusted, alpha 0.05.",
        "Post-hoc: two-sided Mann-Whitney U (asymptotic, tie-corrected), Holm-adjusted across "
        "the 3 pairs per parameter.",
        "A12 = P(first < second) + 0.5 P(tie); >0.5 means the first configuration tends lower.",
        "",
    ]
    for attribute, (label, _) in PARAMETERS.items():
        omni = results[attribute]["omnibus"]
        lines += [
            f"== {label} ==",
            f"Kruskal-Wallis: n={omni['n']}, H={omni['h']:.3f}, p={omni['p']:.4g}, "
            f"epsilon^2={omni['epsilon2']:.3f} ({epsilon_magnitude(omni['epsilon2'])}), "
            f"significant={'yes' if omni['p'] < ALPHA else 'no'}",
            "Pairwise Mann-Whitney U:",
        ]
        for row in results[attribute]["pairs"]:
            first, second = row["pair"]
            lines.append(
                f"  {first} vs {second}: medians={row['medians'][0]:.4g} vs {row['medians'][1]:.4g}, "
                f"U={row['u']:.1f}, p={row['p']:.4g}, Holm p={row['holm_p']:.4g}, "
                f"A12={row['a12']:.3f} ({a12_magnitude(row['a12'])}), "
                f"significant={'yes' if row['holm_p'] < ALPHA else 'no'}"
            )
        lines.append("")
    return "\n".join(lines)


def main() -> None:
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument("--output", type=Path, default=PROJECT_DIR / "configuration_tests.log")
    args = parser.parse_args()
    datasets = {
        title: load_dataset(PROJECT_DIR / "data" / name) for name, title in DATASETS.items()
    }
    text = format_log(run_tests(datasets))
    args.output.write_text(text, encoding="utf-8")
    print(text)


if __name__ == "__main__":
    main()
