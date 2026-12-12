"""Plot the Milan hyperparameter convergence experiments."""

from pathlib import Path

import matplotlib.pyplot as plt
from matplotlib.lines import Line2D
from lifelines import KaplanMeierFitter
import pandas as pd


PROJECT_DIR = Path(__file__).resolve().parents[1]
DATA_DIR = PROJECT_DIR
OUTPUT = PROJECT_DIR / "hyperparameter_km"
SCENARIOS = (("easy", "Milan A"), ("hard", "Milan B"), ("hardest", "Milan C"))
PARAMETERS = ("rp", "sigma")
COLORS = plt.rcParamsDefault["axes.prop_cycle"].by_key()["color"]


def create_figure():
    """Create six KM survival plots, including 95% confidence intervals."""
    data = {
        (scenario, parameter): pd.read_csv(DATA_DIR / scenario / parameter / "aggregation.csv")
        for scenario, _ in SCENARIOS
        for parameter in PARAMETERS
    }
    values = {
        parameter: sorted(
            set().union(*(set(data[scenario, parameter]["id"]) for scenario, _ in SCENARIOS))
        )
        for parameter in PARAMETERS
    }

    with plt.rc_context({
        "font.family": "serif",
        "font.serif": ["Liberation Serif", "DejaVu Serif"],
        "font.size": 8,
        "axes.titlesize": 8,
        "xtick.labelsize": 7,
        "ytick.labelsize": 7,
        "legend.fontsize": 7,
        "pdf.fonttype": 42,
    }):
        fig, axes = plt.subplots(2, 3, figsize=(3.5, 3.7), sharey=True)
        fig.subplots_adjust(left=0.16, right=0.96, bottom=0.20, top=0.935, wspace=0.35, hspace=0.95)

        for row, parameter in enumerate(PARAMETERS):
            for col, (scenario, title) in enumerate(SCENARIOS):
                ax = axes[row, col]
                frame = data[scenario, parameter]
                for index, value in enumerate(values[parameter]):
                    runs = frame[frame["id"] == value]
                    if runs.empty:
                        continue
                    kmf = KaplanMeierFitter()
                    kmf.fit(
                        runs["generations"],
                        event_observed=runs["converged"],
                        timeline=range(101),
                    )
                    kmf.plot_survival_function(
                        ax=ax,
                        ci_show=True,
                        ci_alpha=0.12,
                        color=COLORS[index],
                        linewidth=1,
                        legend=False,
                    )
                if row == 0:
                    ax.set_title(title, pad=3)
                ax.set_xlim(0, 100)
                ax.set_ylim(0, 1.02)
                ax.set_xlabel("")
                if parameter == "sigma":
                    ax.set_xscale("symlog", linthresh=1)
                    ax.set_xticks([0, 1, 10, 100], labels=["0", "1", "10", "100"])
                    ax.xaxis.set_minor_locator(plt.NullLocator())
                else:
                    ax.set_xticks([0, 50, 100])
                ax.set_yticks([0, 0.5, 1])
                ax.grid(alpha=0.25, linewidth=0.4)
                ax.tick_params(length=2, pad=1)

            handles = [
                Line2D([0], [0], color=COLORS[i], linewidth=1)
                for i in range(len(values[parameter]))
            ]
            fig.legend(
                handles,
                [f"{value:g}" for value in values[parameter]],
                title="Rejection Point" if parameter == "rp" else r"$\sigma$",
                title_fontsize=8,
                loc="center",
                bbox_to_anchor=(0.56, 0.562 if row == 0 else 0.049),
                ncol=len(handles),
                frameon=False,
                handlelength=1.5,
                columnspacing=0.8,
                handletextpad=0.3,
                borderpad=0,
            )

        fig.text(0.04, 0.492, "Proportion not yet converged", rotation=90, va="center", ha="center")
        for ax in axes.flat:
            ax.tick_params(labelbottom=True)
        fig.text(0.56, 0.627, "Generations", ha="center", va="center")
        fig.text(0.56, 0.124, "Generations (symlog)", ha="center", va="center")
        return fig


def main():
    fig = create_figure()
    for extension in ("pdf", "png"):
        path = OUTPUT.with_suffix(f".{extension}")
        fig.savefig(path, dpi=300)
        print(f"Saved {path}")
    plt.close(fig)


if __name__ == "__main__":
    main()
