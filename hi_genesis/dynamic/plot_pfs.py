"""Final-generation Pareto fronts of HiGENESIS and GENESIS per segment.

One figure with side-by-side topology sections, 6 rows x 2 segments each.
Points with latency 50000 are excluded.
"""

import matplotlib.pyplot as plt

from segment_stats import EXCLUDED_LATENCY, LOADERS, TOPOLOGIES

TOPO_NAMES = {"milan": "Milan E", "25n50e": "25N50E"}
SOURCES = {"genesis": "GENESIS", "hi": "HiGENESIS"}
COLORS = {"genesis": "#1f77b4", "hi": "#ff7f0e"}
COLS = 2
ROWS = 6

# Sized so text is ~6-7 pt when scaled to an IEEE single column (3.5 in).
plt.rcParams.update(
    {
        "font.family": "serif",
        "font.serif": ["Liberation Serif", "DejaVu Serif"],
        "pdf.fonttype": 42,
        "font.size": 30,
        "axes.titlesize": 30,
        "axes.labelsize": 32,
        "xtick.labelsize": 28,
        "ytick.labelsize": 28,
        "legend.fontsize": 30,
        "axes.linewidth": 2,
    }
)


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
                pts = [
                    p
                    for r in runs[source] if r["segment"] == seg
                    for p in r["pf"] if p[1] != EXCLUDED_LATENCY
                ]
                ax.scatter(
                    [p[0] for p in pts],
                    [p[1] for p in pts],
                    s=40,
                    linewidths=0,
                    alpha=0.6,
                    color=COLORS[source],
                    label=label,
                )
            ax.set_title(f"Segment {seg + 1}")
            ax.grid(alpha=0.3, linewidth=1)
        subfig.supylabel("Median Traffic Latency (ms)", fontsize=32)
        subfig.supxlabel("Acceptance Ratio", fontsize=32)
        axes[0, 0].set_xticks([0, 0.5, 1])
        axes[0, 0].set_yticks([0, 100, 200])
        axes[0, 0].set_ylim(0, 200)
        first = first or axes[0, 0]
    handles, labels = first.get_legend_handles_labels()
    fig.legend(handles, labels, loc="outside upper center", ncol=2, markerscale=1.5)
    for ext in ("png", "pdf"):
        fig.savefig(f"pareto_fronts.{ext}", dpi=600 if ext == "png" else 300)
    print("Wrote pareto_fronts.png/.pdf")


if __name__ == "__main__":
    main()
