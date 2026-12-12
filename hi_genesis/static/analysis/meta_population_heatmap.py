"""Plot meta-population size across the recorded fitness generations."""

import csv
from dataclasses import dataclass
from pathlib import Path

import matplotlib.pyplot as plt
import numpy as np
from matplotlib.colors import BoundaryNorm, ListedColormap
from matplotlib.patches import Patch
from matplotlib.ticker import MaxNLocator


PROJECT_DIR = Path(__file__).resolve().parents[1]
DATASETS = {
    "higenesis_easy": "Milan A",
    "higenesis_medium": "Milan B",
    "higenesis_hardest": "Milan C",
}


@dataclass
class Run:
    number: int
    sizes: dict[int, int]

    @property
    def end_generation(self) -> int:
        return max(self.sizes)


def load_run(directory: Path) -> Run:
    number = int(directory.name.rsplit("_", 1)[-1])
    root_sizes: dict[int, int] = {}
    with (directory / "root.csv").open(newline="", encoding="utf-8") as file:
        for row in csv.DictReader(file):
            root_generation = int(row["root_generation"])
            size = int(row["meta_pop_size"])
            if root_generation < 1 or size < 1:
                raise ValueError(f"Invalid root generation or population size in {directory}")
            if root_generation in root_sizes and root_sizes[root_generation] != size:
                raise ValueError(f"Conflicting population sizes for root generation {root_generation} in {directory}")
            root_sizes[root_generation] = size

    sizes: dict[int, int] = {}
    with (directory / "fitness.csv").open(newline="", encoding="utf-8") as file:
        for row in csv.DictReader(file):
            if row["method"] == "emulator":
                continue
            generation = int(row["generation"])
            root_generation = int(row["root_generation"])
            if generation < 1 or generation in sizes:
                raise ValueError(f"Invalid or duplicate fitness generation {generation} in {directory}")
            if root_generation not in root_sizes:
                raise ValueError(f"Missing root generation {root_generation} in {directory}")
            sizes[generation] = root_sizes[root_generation]
    if not sizes:
        raise ValueError(f"No fitness generations in {directory}")

    return Run(number, sizes)


def load_dataset(directory: Path) -> list[Run]:
    runs = [load_run(path) for path in directory.iterdir() if path.is_dir()]
    if len(runs) != 20 or len({run.number for run in runs}) != 20:
        raise ValueError(f"Expected 20 distinct runs in {directory}, found {len(runs)}")
    return sorted(runs, key=lambda run: (run.end_generation, run.number))


def plot_datasets(datasets: dict[str, list[Run]], output: Path) -> None:
    max_generation = max(run.end_generation for runs in datasets.values() for run in runs)
    sizes = sorted({size for runs in datasets.values() for run in runs for size in run.sizes.values()})
    colors = ["#0072B2", "#E69F00", "#009E73", "#CC79A7", "#56B4E9", "#D55E00"]
    if len(sizes) > len(colors):
        raise ValueError(f"Not enough distinct colours for population sizes: {sizes}")
    size_indices = {size: index for index, size in enumerate(sizes)}

    with plt.rc_context({
        "font.family": "serif",
        "font.serif": ["Liberation Serif", "DejaVu Serif"],
        "font.size": 22,
        "axes.titlesize": 24,
        "axes.labelsize": 24,
        "xtick.labelsize": 21,
        "legend.fontsize": 21,
        "pdf.fonttype": 42,
    }):
        fig, axes = plt.subplots(1, len(datasets), figsize=(12, 6), layout="constrained")
        cmap = ListedColormap(colors[:len(sizes)]).with_extremes(bad="white")
        norm = BoundaryNorm(np.arange(len(sizes) + 1) - 0.5, cmap.N)
        for ax, (title, runs) in zip(np.atleast_1d(axes), datasets.items()):
            values = np.full((len(runs), max_generation), np.nan)
            for row, run in enumerate(runs):
                for generation, size in run.sizes.items():
                    values[row, generation - 1] = size_indices[size]
            ax.imshow(
                values, cmap=cmap, norm=norm, interpolation="nearest",
                aspect="auto", extent=(0.5, max_generation + 0.5, len(runs) - 0.5, -0.5),
            )
            ax.set_title(title)
            ax.set_xlabel("Generation")
            ax.set_yticks([])
            ax.xaxis.set_major_locator(MaxNLocator(nbins=5, integer=True))
        axes[0].set_ylabel("Run (sorted by no. of generations)")
        fig.legend(
            handles=[Patch(facecolor=colors[index], label=str(size)) for index, size in enumerate(sizes)],
            title="Meta population size", loc="outside lower center", ncol=len(sizes),
            frameon=False,
        )
        fig.savefig(output)
        plt.close(fig)


def main() -> None:
    datasets = {
        title: load_dataset(PROJECT_DIR / "data" / name)
        for name, title in DATASETS.items()
    }
    output = PROJECT_DIR / "meta_population_heatmaps.pdf"
    plot_datasets(datasets, output)
    print(f"Saved {output}")


if __name__ == "__main__":
    main()
