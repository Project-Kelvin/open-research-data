"""Statistical tests for dynamic HiGENESIS vs GENESIS and RL on milan and 25n50e.

Tests are run separately for every segment of each topology (20 runs per segment for
HiGENESIS, GENESIS and RL). HV is normalised jointly over all segments and topologies of
HiGENESIS and GENESIS, excluding points with latency 50000. Fisher, pairwise log-rank and
Mann-Whitney p-values are Holm-corrected separately within each topology; the omnibus test
is excluded.

1. Fisher's exact test + Haldane-corrected OR (convergence): HiGENESIS vs GENESIS, vs RL
2. Log-rank test (generations, non-converged runs right-censored): HiGENESIS vs GENESIS
3. Vargha-Delaney A12 (generations restricted to budget 100): HiGENESIS vs GENESIS
4. Mann-Whitney U (hypervolume): HiGENESIS vs GENESIS, HV normalised jointly over both
"""

import numpy as np
import pandas as pd
from lifelines.statistics import logrank_test
from scipy.stats import fisher_exact, mannwhitneyu

from segment_stats import TOPOLOGIES, load_runs

HI = "hi"
LABELS = {"hi": "HiGENESIS", "genesis": "GENESIS", "rl": "RL"}


def haldane_or(a, b, c, d):
    """Odds ratio; +0.5 on every cell only when some cell is zero."""
    if 0 in (a, b, c, d):
        a, b, c, d = a + 0.5, b + 0.5, c + 0.5, d + 0.5
    return (a * d) / (b * c)


def vargha_delaney_a12(x, y):
    """P(x < y) + 0.5 P(x == y); A12 > 0.5 means x tends to be smaller."""
    x, y = np.asarray(x), np.asarray(y)
    if not len(x) or not len(y):
        raise ValueError("A12 requires at least one observation in each group")
    wins = (x[:, None] < y[None, :]).sum()
    ties = (x[:, None] == y[None, :]).sum()
    return (wins + 0.5 * ties) / (len(x) * len(y))


def restricted_generations(runs):
    return np.minimum(np.where(runs["converged"], runs["generations"], 100), 100)


def holm_adjust(p_values):
    p_values = np.asarray(p_values, dtype=float)
    order = np.argsort(p_values)
    adjusted = np.empty(len(p_values))
    running_max = 0.0
    for rank, index in enumerate(order):
        running_max = max(running_max, (len(p_values) - rank) * p_values[index])
        adjusted[index] = min(1.0, running_max)
    return adjusted


def a12_magnitude(a12):
    mag = abs(a12 - 0.5)
    if mag < 0.06:
        return "negligible"
    if mag < 0.14:
        return "small"
    if mag < 0.21:
        return "medium"
    return "large"


def load():
    runs_by = load_runs()
    return {
        topology: {source: pd.DataFrame(runs[topology]) for source, runs in runs_by.items()}
        for topology in TOPOLOGIES
    }


def logrank(hi, gen):
    if not (hi["converged"].any() or gen["converged"].any()):
        return "n/a (no events in either group)"
    res = logrank_test(
        hi["generations"],
        gen["generations"],
        event_observed_A=hi["converged"],
        event_observed_B=gen["converged"],
    )
    return f"chi2={res.test_statistic:.3f}, p={res.p_value:.4g}"


def main():
    data = load()
    fisher_tests = []
    logrank_tests = []
    mannwhitney_tests = []
    for topo in TOPOLOGIES:
        for seg in sorted(data[topo][HI]["segment"].unique()):
            d = {s: df[df["segment"] == seg] for s, df in data[topo].items()}
            hi, gen, rl = d[HI], d["genesis"], d["rl"]
            for other_name, other in (("GENESIS", gen), ("RL", rl)):
                a, c = int(hi["converged"].sum()), int(other["converged"].sum())
                fisher_tests.append((
                    (topo, seg, other_name),
                    fisher_exact([
                        [a, len(hi) - a],
                        [c, len(other) - c],
                    ]).pvalue,
                ))
            _, p = mannwhitneyu(
                hi["hv"].astype(float).values,
                gen["hv"].astype(float).values,
                alternative="two-sided",
            )
            mannwhitney_tests.append(((topo, seg), p))
            if hi["converged"].any() or gen["converged"].any():
                result = logrank_test(
                    hi["generations"], gen["generations"],
                    event_observed_A=hi["converged"],
                    event_observed_B=gen["converged"],
                )
                logrank_tests.append(((topo, seg), result.p_value))
    fisher_adjusted = {}
    logrank_adjusted = {}
    mannwhitney_adjusted = {}
    family_sizes = {}
    for topo in TOPOLOGIES:
        topology_fisher = [item for item in fisher_tests if item[0][0] == topo]
        topology_logrank = [item for item in logrank_tests if item[0][0] == topo]
        topology_mannwhitney = [
            item for item in mannwhitney_tests if item[0][0] == topo
        ]
        fisher_adjusted.update(zip(
            (key for key, _ in topology_fisher),
            holm_adjust([p for _, p in topology_fisher]),
        ))
        logrank_adjusted.update(zip(
            (key for key, _ in topology_logrank),
            holm_adjust([p for _, p in topology_logrank]),
        ))
        mannwhitney_adjusted.update(zip(
            (key for key, _ in topology_mannwhitney),
            holm_adjust([p for _, p in topology_mannwhitney]),
        ))
        family_sizes[topo] = (
            len(topology_fisher),
            len(topology_logrank),
            len(topology_mannwhitney),
        )

    for topo in TOPOLOGIES:
        segments = sorted(data[topo][HI]["segment"].unique())
        print("=" * 72)
        print(f"TOPOLOGY {topo}")
        print("=" * 72)
        for seg in segments:
            d = {s: df[df["segment"] == seg] for s, df in data[topo].items()}
            hi, gen, rl = d[HI], d["genesis"], d["rl"]
            print(f"\n-- {topo} / segment {seg} --")

            a, n_hi = int(hi["converged"].sum()), len(hi)
            for other in ["genesis", "rl"]:
                oth = d[other]
                c, n_o = int(oth["converged"].sum()), len(oth)
                _, p = fisher_exact([[a, n_hi - a], [c, n_o - c]])
                print(
                    f"  Fisher  HiGENESIS ({a}/{n_hi}) vs {LABELS[other]} ({c}/{n_o}): "
                    f"p={p:.4g}, OR(Haldane)={haldane_or(a, n_hi - a, c, n_o - c):.2f} | "
                    f"Holm-adjusted p={fisher_adjusted[(topo, seg, LABELS[other])]:.12g}"
                )

            logrank_result = logrank(hi, gen)
            if (topo, seg) in logrank_adjusted:
                logrank_result += (
                    f" | Holm-adjusted p={logrank_adjusted[(topo, seg)]:.12g}"
                )
            print(f"  Log-rank HiGENESIS vs GENESIS: {logrank_result}")

            hg = restricted_generations(hi)
            gg = restricted_generations(gen)
            a12 = vargha_delaney_a12(hg, gg)
            print(
                f"  A12 generations (all runs, restricted to 100; n={len(hg)} vs {len(gg)}): "
                f"{a12:.3f} ({a12_magnitude(a12)}; >0.5 favors HiGENESIS)"
            )

            hv_h = hi["hv"].astype(float).values
            hv_g = gen["hv"].astype(float).values
            u, p = mannwhitneyu(hv_h, hv_g, alternative="two-sided")
            a12 = vargha_delaney_a12(hv_h, hv_g)
            print(
                f"  Mann-Whitney U HV (n={len(hv_h)} vs {len(hv_g)}): U={u:.1f}, p={p:.4g}, "
                f"A12={a12:.3f} ({a12_magnitude(a12)}; <0.5 means HiGENESIS higher HV) | "
                f"Holm-adjusted p={mannwhitney_adjusted[(topo, seg)]:.12g}"
            )

    for topo in TOPOLOGIES:
        fisher_size, logrank_size, mannwhitney_size = family_sizes[topo]
        print(
            f"\nHolm-Bonferroni correction ({topo}): Fisher m={fisher_size}, "
            f"pairwise log-rank m={logrank_size}, Mann-Whitney m={mannwhitney_size}; "
            "omnibus excluded. "
            "Adjusted p <= 0.05 is significant."
        )


if __name__ == "__main__":
    main()
