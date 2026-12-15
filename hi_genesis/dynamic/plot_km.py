"""Kaplan-Meier curves of generations-to-converge for HiGENESIS and GENESIS per segment.

Same layout as plot_pfs.py: side-by-side topology sections, 6 rows x 2 segments each.
Non-converged runs are right-censored at their final generation. RL is omitted because it
never converges, so its curve would be flat at 1.
"""

import matplotlib.pyplot as plt
from lifelines import KaplanMeierFitter

from plot_pfs import COLORS, COLS, ROWS, SOURCES, TOPO_NAMES
from segment_stats import LOADERS, TOPOLOGIES

MAX_GENERATIONS = 100


def main() -> None:
    fig = plt.figure(figsize=(16, 15), layout="constrained")
    subfigs = fig.subfigures(1, len(TOPOLOGIES), wspace=0.02)
    first = None
    for subfig, topology in zip(subfigs, TOPOLOGIES):
        runs = {s: LOADERS[s](topology) for s in SOURCES}
        segments = sorted({r["segment"] for r in runs["hi"]})
        axes = subfig.subplots(ROWS, COLS, sharex=True, sharey=True)
        subfig.suptitle(f"\n{TOPO_NAMES[topology]}\n", fontsize=34)
        for ax, seg in zip(axes.flat, segments):
            for source, label in SOURCES.items():
                group = [r for r in runs[source] if r["segment"] == seg]
                kmf = KaplanMeierFitter()
                kmf.fit(
                    [r["generations"] for r in group],
                    event_observed=[r["converged"] for r in group],
                    timeline=range(MAX_GENERATIONS + 1),
                    label=label,
                )
                kmf.plot_survival_function(
                    ax=ax, color=COLORS[source], ci_show=True, linewidth=3, legend=False
                )
            ax.set_title(f"Segment {seg + 1}")
            ax.set_xlabel("")
            ax.set_xlim(0, MAX_GENERATIONS)
            ax.set_ylim(0, 1.02)
            ax.grid(alpha=0.3, linewidth=1)
        subfig.supylabel("Proportion not yet converged", fontsize=32)
        subfig.supxlabel("Generations", fontsize=32)
        axes[0, 0].set_xticks([0, 50, 100])
        axes[0, 0].set_yticks([0, 0.5, 1])
        first = first or axes[0, 0]
    handles, labels = [], []
    for source, label in SOURCES.items():
        handles.append(plt.Line2D([], [], color=COLORS[source], linewidth=4))
        labels.append(label)
    fig.legend(handles, labels, loc="outside upper center", ncol=2)
    for ext in ("png", "pdf"):
        fig.savefig(f"km_plots.{ext}", dpi=600 if ext == "png" else 300)
    print("Wrote km_plots.png/.pdf")


if __name__ == "__main__":
    main()
