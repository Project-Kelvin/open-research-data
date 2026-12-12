"""
Convergence and generations-to-converge analysis for GENESIS vs BEGA / GAHA
across topologies (dc, milan, 25n50e).

Expects a CSV with one row per run:
    algorithm,topology,generations,converged,time_taken

Non-converged runs are treated as right-censored at the generation budget
(e.g. 100), not dropped and not treated as if 100 were a true convergence
value. This matters for both the log-rank test and the Cox model below.

Install deps:
    pip install lifelines pandas scipy --break-system-packages
"""

import pandas as pd
import numpy as np
import matplotlib.pyplot as plt
from pathlib import Path
from itertools import combinations
from scipy.stats import fisher_exact
from lifelines import KaplanMeierFitter, CoxPHFitter
from lifelines.statistics import multivariate_logrank_test, logrank_test

plt.rcParams["font.family"] = "serif"
plt.rcParams["font.serif"] = ["Liberation Serif"]  # or 'Nimbus Roman'
plt.rcParams["figure.constrained_layout.use"] = True


# ---------------------------------------------------------------------------
# Config
# ---------------------------------------------------------------------------
CSV_PATH = "aggregation.csv"  # one row per run
REFERENCE_ID = "higenesis_easy"  # sigma value used as baseline (no perturbation)
BASELINES = ["higenesis_medium", "higenesis_hardest"]  # sigma values to compare REFERENCE_ID against


def haldane_or(a, b, c, d):
    """Odds ratio with Haldane-Anscombe continuity correction (+0.5 to each
    cell) applied only when at least one cell is zero. Avoids inf/nan ORs
    when a group has 0% or 100% convergence."""
    if 0 in (a, b, c, d):
        a, b, c, d = a + 0.5, b + 0.5, c + 0.5, d + 0.5
    return (a * d) / (b * c)


def vargha_delaney_a12(x, y):
    """P(x < y) + 0.5 P(x == y); values above 0.5 favor x."""
    m, n = len(x), len(y)
    if not m or not n:
        raise ValueError("A12 requires at least one observation in each group")
    wins = sum(1 for xi in x for yi in y if xi < yi)
    ties = sum(1 for xi in x for yi in y if xi == yi)
    return (wins + 0.5 * ties) / (m * n)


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


def pairwise_holm_adjustments(df):
    groups = df["id"].unique()
    pairs = list(combinations(groups, 2))
    fisher_p = []
    logrank_p = []
    for first, second in pairs:
        ref, other = (df[df["id"] == group] for group in (first, second))
        converged_a, converged_b = ref["converged"], other["converged"]
        fisher_p.append(fisher_exact([
            [converged_a.sum(), len(converged_a) - converged_a.sum()],
            [converged_b.sum(), len(converged_b) - converged_b.sum()],
        ]).pvalue)
        result = logrank_test(
            ref["generations"], other["generations"],
            event_observed_A=converged_a, event_observed_B=converged_b,
        )
        logrank_p.append(result.p_value)
    return (
        {frozenset(pair): p for pair, p in zip(pairs, holm_adjust(fisher_p))},
        {frozenset(pair): p for pair, p in zip(pairs, holm_adjust(logrank_p))},
    )


def a12_magnitude(a12):
    mag = abs(a12 - 0.5)
    if mag < 0.06:
        return "negligible"
    elif mag < 0.14:
        return "small"
    elif mag < 0.21:
        return "medium"
    return "large"


def main():
    df = pd.read_csv(CSV_PATH)
    df["converged"] = df["converged"].astype(bool)
    fisher_adjusted, logrank_adjusted = pairwise_holm_adjustments(df)
    pairwise_count = len(fisher_adjusted)

    # -----------------------------------------------------------------
    # 1. Convergence rate: Fisher's exact test + effect sizes
    # -----------------------------------------------------------------
    print("=" * 72)
    print("1. CONVERGENCE RATE — Fisher's exact test + effect sizes")
    print("=" * 72)
    counts = df.groupby("id")["converged"].agg(["sum", "count"])
    print(counts.rename(columns={"sum": "converged", "count": "n"}))

    for p in BASELINES + [REFERENCE_ID]:
        for s in BASELINES + [REFERENCE_ID]:
            if p == s:
                continue
            ref = df[df.id == p]["converged"]
            p_ref = ref.mean()
            a, b = ref.sum(), len(ref) - ref.sum()

            oth = df[df.id == s]["converged"]
            p_oth = oth.mean()
            c, d = oth.sum(), len(oth) - oth.sum()

            table = [[a, b], [c, d]]
            _, p_fisher = fisher_exact(table)

            risk_diff = p_ref - p_oth
            rel_risk = p_ref / p_oth if p_oth > 0 else np.inf
            odds = haldane_or(a, b, c, d)

            print(
                f"  {p} ({p_ref:.0%}) vs {s} ({p_oth:.0%}): "
                f"Fisher p={p_fisher:.6f} | risk diff={risk_diff:+.2f} | "
                f"RR={rel_risk:.2f} | OR(Haldane)={odds:.2f} | "
                f"Holm-adjusted p={fisher_adjusted[frozenset((p, s))]:.12g}"
            )

    # -----------------------------------------------------------------
    # 2. Generations-to-converge: log-rank test (handles censoring)
    # -----------------------------------------------------------------
    print("\n" + "=" * 72)
    print("2. LOG-RANK TEST — generations-to-converge, censored at budget")
    print("=" * 72)

    result = multivariate_logrank_test(
        df["generations"],
        df["id"],
        df["converged"],
    )
    print("OMNIBUS log-rank test across all algorithms:")
    print(f"chi2={result.test_statistic:.3f}, p={result.p_value:.6f}")

    for p in BASELINES + [REFERENCE_ID]:
        for s in BASELINES + [REFERENCE_ID]:
            if p == s:
                continue
            ref = df[df.id == p]
            oth = df[df.id == s]
            result = logrank_test(
                ref["generations"],
                oth["generations"],
                event_observed_A=ref["converged"],
                event_observed_B=oth["converged"],
            )
            print(
                f"  {p} vs {s}: "
                f"chi2={result.test_statistic:.3f}, p={result.p_value:.6f} | "
                f"Holm-adjusted p={logrank_adjusted[frozenset((p, s))]:.12g}"
            )

    print(
        f"Holm-Bonferroni correction: Fisher m={pairwise_count}, "
        f"pairwise log-rank m={pairwise_count}; omnibus excluded. "
        "Reversed comparisons count once; adjusted p <= 0.05 is significant."
    )

    # -----------------------------------------------------------------
    # 3. Kaplan-Meier median generations-to-converge
    # -----------------------------------------------------------------
    print("\n" + "=" * 72)
    print("3. KAPLAN-MEIER median generations-to-converge")
    print("=" * 72)
    for algo in df["id"].unique():
        a_sub = df[df.id == algo]
        kmf = KaplanMeierFitter()
        kmf.fit(a_sub["generations"], event_observed=a_sub["converged"])
        median = kmf.median_survival_time_
        print(
            f"  {algo}: KM median = {median} "
            f"(converged {a_sub['converged'].sum()}/{len(a_sub)})"
        )

    # -----------------------------------------------------------------
    # 4. Hazard ratio via Cox proportional hazards (skip on perfect separation)
    # -----------------------------------------------------------------
    print("\n" + "=" * 72)
    print("4. HAZARD RATIO — Cox proportional hazards model")
    print("=" * 72)

    for p in BASELINES + [REFERENCE_ID]:
        for s in BASELINES + [REFERENCE_ID]:
            if p == s:
                continue
            ref = df[df.id == p]
            oth = df[df.id == s]
            pair = pd.concat([ref, oth])
            pair["is_other"] = (pair.id == s).astype(int)

            ref_conv = pair.loc[pair.id == p, "converged"]
            oth_conv = pair.loc[pair.id == s, "converged"]
            # if (
            #     ref_conv.nunique() <= 1
            #     or oth_conv.nunique() <= 1
            #     and (oth_conv.sum() == 0 or ref_conv.sum() == len(ref_conv))
            # ):
            #     # near-complete separation (e.g. 20/20 vs 0/20) makes the HR
            #     # a numerical artifact rather than a real estimate
            #     print(
            #         f"  {p} vs {s}: skipped — convergence rate "
            #         f"perfectly/near-perfectly separates the groups "
            #         f"({p} {ref_conv.sum()}/{len(ref_conv)}, "
            #         f"{s} {oth_conv.sum()}/{len(oth_conv)}). "
            #         f"Report the risk difference from section 1 instead."
            #     )
            #     continue

            cph = CoxPHFitter()
            cph.fit(
                pair[["generations", "converged", "is_other"]],
                duration_col="generations",
                event_col="converged",
            )
            hr = np.exp(cph.params_["is_other"])
            ci_low, ci_high = np.exp(cph.confidence_intervals_.loc["is_other"])
            p_val = cph.summary.loc["is_other", "p"]
            print(
                f"  {p} vs {s}: HR={hr:.3f} "
                f"(95% CI {ci_low:.3f}-{ci_high:.3f}), p={p_val:.4f} "
                f"[HR<1 means {s} converges more slowly than {p}]"
            )

    # -----------------------------------------------------------------
    # 5. Vargha-Delaney A12 on all generations restricted to the budget
    # -----------------------------------------------------------------
    print("\n" + "=" * 72)
    print("5. VARGHA-DELANEY A12 — all runs, generations restricted to 100 (secondary)")
    print("=" * 72)

    for p in BASELINES + [REFERENCE_ID]:
        ref = restricted_generations(df[df.id == p])
        for s in BASELINES + [REFERENCE_ID]:
            if p == s:
                continue
            oth = restricted_generations(df[df.id == s])
            a12 = vargha_delaney_a12(ref, oth)
            print(
                f"  {p} vs {s}: A12={a12:.3f} "
                f"({a12_magnitude(a12)} effect; A12>0.5 favors {p})"
            )

    _df = pd.read_csv(CSV_PATH)
    _df["converged"] = _df["converged"].astype(bool)
    _df["generations"] = _df["generations"].astype(int)
    plot_km_curves(_df)


def plot_km_curves(df, out_path="km_plot.pdf"):
    """Plot survival curves and 95% confidence intervals for each group."""
    with plt.rc_context({
        "font.family": "serif",
        "font.serif": ["Liberation Serif", "DejaVu Serif"],
        "font.size": 10,
        "xtick.labelsize": 9,
        "ytick.labelsize": 9,
        "legend.fontsize": 9,
        "pdf.fonttype": 42,
        "figure.constrained_layout.use": False,
    }):
        fig, ax = plt.subplots(figsize=(3.5, 2.9))
        fig.subplots_adjust(left=0.16, right=0.97, bottom=0.27, top=0.98)
        colors = plt.rcParamsDefault["axes.prop_cycle"].by_key()["color"]

        for index, value in enumerate(sorted(df["id"].unique())):
            runs = df[df["id"] == value]
            if value == "higenesis_easy":
                value = "Milan A"
            elif value == "higenesis_medium":
                value = "Milan B"
            elif value == "higenesis_hardest":
                value = "Milan C"
            kmf = KaplanMeierFitter()
            kmf.fit(
                runs["generations"],
                event_observed=runs["converged"],
                label=value,
                timeline=range(101),
            )
            kmf.plot_survival_function(
                ax=ax, color=colors[index], ci_show=True, ci_alpha=0.12, linewidth=1
            )

        ax.set_xlabel("Generations")
        ax.set_ylabel("Proportion not yet converged")
        ax.set_ylim(0, 1.02)
        ax.set_xlim(0, 100)
        ax.set_xticks([0, 25, 50, 75, 100])
        ax.set_yticks([0, 0.25, 0.5, 0.75, 1])
        ax.grid(alpha=0.25, linewidth=0.4)
        ax.tick_params(length=2, pad=2)
        ax.legend(
            title="Network Configurations",
            title_fontsize=8,
            loc="upper center",
            bbox_to_anchor=(0.5, -0.22),
            ncol=6,
            frameon=False,
            handlelength=1.5,
            columnspacing=0.8,
            handletextpad=0.4,
            borderpad=0,
        )

        fig.savefig(out_path)
        plt.close(fig)
    print(f"\nKM plot saved to {out_path}")


def plot_main():
    project_dir = Path(__file__).resolve().parents[1]
    df = pd.read_csv(project_dir / CSV_PATH)
    plot_km_curves(df, project_dir / "km_plot.pdf")


if __name__ == "__main__":
    main()
