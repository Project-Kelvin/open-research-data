"""Plot the final sigma and rejection point recorded for each run."""

import math
from pathlib import Path

import matplotlib.pyplot as plt
import numpy as np


PROJECT_DIR = Path(__file__).resolve().parents[1]
DATASETS = {
    "higenesis_easy": "Milan A",
    "higenesis_medium": "Milan B",
    "higenesis_hardest": "Milan C",
}


def load_parameters(path: Path) -> tuple[float, float]:
    values: dict[str, float] = {}
    for line in path.read_text(encoding="utf-8").splitlines():
        key, separator, value = line.partition(":")
        if separator and key in ("Sigma", "Rejection Rate"):
            number = float(value.strip())
            if not math.isfinite(number):
                raise ValueError(f"Non-finite {key} in {path}")
            if key in values and values[key] != number:
                raise ValueError(f"Conflicting {key} values in {path}")
            values[key] = number
    missing = {"Sigma", "Rejection Rate"} - values.keys()
    if missing:
        raise ValueError(f"Missing {', '.join(sorted(missing))} in {path}")
    return values["Sigma"], values["Rejection Rate"]


def load_dataset(directory: Path) -> list[tuple[float, float]]:
    run_dirs = sorted(path for path in directory.iterdir() if path.is_dir())
    if len(run_dirs) != 20:
        raise ValueError(f"Expected 20 runs in {directory}, found {len(run_dirs)}")
    return [load_parameters(path / "experiment.txt") for path in run_dirs]


def plot_distributions(
    datasets: dict[str, list[tuple[float, float]]], output: Path
) -> None:
    with plt.rc_context({
        "font.family": "serif",
        "font.serif": ["Liberation Serif", "DejaVu Serif"],
        "font.size": 16,
        "axes.labelsize": 18,
        "xtick.labelsize": 16,
        "ytick.labelsize": 16,
        "pdf.fonttype": 42,
    }):
        fig, axes = plt.subplots(1, 2, figsize=(8, 4), layout="constrained")
        rng = np.random.default_rng(42)
        for index, (ax, ylabel) in enumerate(zip(axes, ("Final σ", "Final Rejection Point"))):
            samples = [[run[index] for run in runs] for runs in datasets.values()]
            ax.boxplot(
                samples, positions=range(1, len(samples) + 1), widths=0.5,
                showfliers=False, patch_artist=True,
                boxprops={"facecolor": "#c8dce9", "edgecolor": "#355c75"},
                medianprops={"color": "black", "linewidth": 1.5},
                whiskerprops={"color": "#355c75"},
                capprops={"color": "#355c75"},
            )
            for position, sample in enumerate(samples, 1):
                offsets = rng.permutation(np.linspace(-0.2, 0.2, len(sample)))
                ax.scatter(position + offsets, sample, s=22, color="#0072B2", alpha=0.8, zorder=3)
            ax.set_xticks(range(1, len(datasets) + 1), list(datasets))
            ax.set_xlabel("Network Configuration")
            ax.set_ylabel(ylabel)
            ax.set_ylim(bottom=-0.04 * ax.get_ylim()[1])
            ax.grid(axis="y", alpha=0.25)
            ax.set_axisbelow(True)
        fig.savefig(output)
        plt.close(fig)


def main() -> None:
    datasets = {
        title: load_dataset(PROJECT_DIR / "data" / name)
        for name, title in DATASETS.items()
    }
    output = PROJECT_DIR / "final_parameter_distributions.pdf"
    plot_distributions(datasets, output)
    print(f"Saved {output}")


if __name__ == "__main__":
    main()
