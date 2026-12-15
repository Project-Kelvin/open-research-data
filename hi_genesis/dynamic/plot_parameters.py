"""Plot HiGENESIS final parameters and meta-population histories by segment.

Run from any directory with the dynamic Poetry environment:
    poetry run python plot_parameters.py

Each 3.5-inch-wide PDF contains Milan E and 25N50E, with segments displayed as 1-12.
Boxplots show the recorded final experiment.txt values and individual runs.
Heatmap rows are runs sorted by their last fitness generation; colours map
recorded root-generation population sizes to non-emulator fitness generations.
All heatmaps share a symmetric-log generation scale across segments and topologies.
White cells are unrecorded generations, not zero population sizes. Missing
final parameters and missing population histories are explicitly indicated.
"""

import csv
import sys
import warnings
from dataclasses import dataclass
from pathlib import Path

import matplotlib.pyplot as plt
import numpy as np
from matplotlib.colors import BoundaryNorm, ListedColormap
from matplotlib.patches import Patch

ROOT = Path(__file__).resolve().parent
sys.path.insert(0, str(ROOT.parent))
from static.analysis.final_parameter_distributions import load_parameters
from static.analysis.meta_population_heatmap import load_run

TOPOLOGIES = {"milan": "Milan E", "25n50e": "25N50E"}
SEGMENTS = set(range(12))
RUNS = set(range(20))
COLORS = ["#0072B2", "#E69F00", "#009E73", "#CC79A7", "#56B4E9", "#D55E00"]
MISSING_COLOR = "#a62929"


@dataclass
class SegmentRun:
    number: int
    sigma: float | None
    rejection: float | None
    sizes: dict[int, int | None]

    @property
    def end_generation(self) -> int:
        return max(self.sizes)


def load_segment(directory: Path, number: int) -> SegmentRun:
    experiment = directory / "experiment.txt"
    keys = {
        line.partition(":")[0].strip()
        for line in experiment.read_text(encoding="utf-8").splitlines()
    }
    if not keys.intersection({"Sigma", "Rejection Rate"}):
        warnings.warn(f"Missing sigma and rejection rate in {experiment}", stacklevel=2)
        sigma, rejection = None, None
    else:
        sigma, rejection = load_parameters(experiment)

    with (directory / "root.csv").open(newline="", encoding="utf-8") as file:
        root_rows = list(csv.DictReader(file))
    if root_rows:
        sizes = load_run(directory).sizes
    else:
        warnings.warn(f"Missing meta-population history in {directory / 'root.csv'}", stacklevel=2)
        sizes = {}
        with (directory / "fitness.csv").open(newline="", encoding="utf-8") as file:
            for row in csv.DictReader(file):
                if row["method"].strip() == "emulator":
                    continue
                generation = int(row["generation"])
                if generation < 1 or generation in sizes:
                    raise ValueError(f"Invalid or duplicate fitness generation in {directory}")
                sizes[generation] = None
        if not sizes:
            raise ValueError(f"No fitness generations in {directory}")
    return SegmentRun(number, sigma, rejection, sizes)


def load_datasets(root: Path) -> dict[str, dict[int, list[SegmentRun]]]:
    datasets = {}
    for topology in TOPOLOGIES:
        directory = root / topology / "hi" / "data"
        run_dirs = [path for path in directory.iterdir() if path.is_dir()]
        run_numbers = [int(path.name.rsplit("_", 1)[1]) for path in run_dirs]
        if set(run_numbers) != RUNS or len(run_numbers) != len(RUNS):
            raise ValueError(f"Expected unique run IDs 0-19 in {directory}: {run_numbers}")
        segments = {segment: [] for segment in sorted(SEGMENTS)}
        for run_dir, number in sorted(zip(run_dirs, run_numbers), key=lambda item: item[1]):
            paths = [path for path in run_dir.iterdir() if path.is_dir()]
            ids = [int(path.name.rsplit("_", 1)[1]) for path in paths]
            if set(ids) != SEGMENTS or len(ids) != len(SEGMENTS):
                raise ValueError(f"Expected unique segments 0-11 in {run_dir}: {ids}")
            for path, segment in zip(paths, ids):
                segments[segment].append(load_segment(path, number))
        datasets[topology] = segments
    return datasets


STYLE = {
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


def plot_parameter(
    datasets: dict[str, dict[int, list[SegmentRun]]], attribute: str, ylabel: str, output: Path
) -> None:
    all_values = [
        value
        for segments in datasets.values()
        for runs in segments.values()
        for run in runs
        if (value := getattr(run, attribute)) is not None
    ]
    if not all_values:
        raise ValueError(f"No recorded values for {attribute}")
    ymax = max(all_values)
    with plt.rc_context(STYLE):
        fig = plt.figure(figsize=(16, 15), layout="constrained")
        subfigs = fig.subfigures(1, len(TOPOLOGIES), wspace=0.02)
        rng = np.random.default_rng(42)
        for subfig, (topology, title) in zip(subfigs, TOPOLOGIES.items()):
            axes = subfig.subplots(6, 2, sharey=True)
            subfig.suptitle(title, fontsize=34)
            for segment, ax in enumerate(axes.flat):
                runs = datasets[topology][segment]
                values = [value for run in runs if (value := getattr(run, attribute)) is not None]
                if values:
                    ax.boxplot(
                        [values], positions=[1], widths=0.5, showfliers=False, patch_artist=True,
                        boxprops={"facecolor": "#c8dce9", "edgecolor": "#355c75"},
                        medianprops={"color": "black", "linewidth": 1},
                        whiskerprops={"color": "#355c75"}, capprops={"color": "#355c75"},
                    )
                    offsets = rng.permutation(np.linspace(-0.2, 0.2, len(values)))
                    ax.scatter(1 + offsets, values, s=90, color="#0072B2", alpha=0.8, zorder=3)
                ax.set_title(f"Segment {segment + 1}")
                if len(values) != len(runs):
                    ax.text(0.98, 0.98, f"n={len(values)}/{len(runs)}", transform=ax.transAxes,
                            ha="right", va="top", fontsize=24, color=MISSING_COLOR)
                ax.set_xticks([])
                ax.set_ylim(-0.04 * ymax, 1.08 * ymax if ymax else 1)
                ax.grid(axis="y", alpha=0.25)
                ax.set_axisbelow(True)
            subfig.supylabel(ylabel)
        fig.savefig(output)
        plt.close(fig)


def plot_heatmaps(datasets: dict[str, dict[int, list[SegmentRun]]], output: Path) -> None:
    all_runs = [run for segments in datasets.values() for runs in segments.values() for run in runs]
    sizes = sorted({size for run in all_runs for size in run.sizes.values() if size is not None})
    if not sizes or len(sizes) > len(COLORS):
        raise ValueError(f"Cannot assign colours to meta-population sizes: {sizes}")
    indices = {size: index for index, size in enumerate(sizes)}
    has_missing = any(size is None for run in all_runs for size in run.sizes.values())
    palette = COLORS[:len(sizes)] + ([MISSING_COLOR] if has_missing else [])
    cmap = ListedColormap(palette).with_extremes(bad="white")
    norm = BoundaryNorm(np.arange(len(palette) + 1) - 0.5, cmap.N)
    max_gen = max(run.end_generation for run in all_runs)
    ticks = []
    tick = 1
    while tick <= max_gen:
        ticks.append(tick)
        tick *= 10
    if ticks[-1] != max_gen:
        ticks.append(max_gen)
    with plt.rc_context(STYLE):
        fig = plt.figure(figsize=(16, 15), layout="constrained")
        subfigs = fig.subfigures(1, len(TOPOLOGIES), wspace=0.02)
        for subfig, (topology, title) in zip(subfigs, TOPOLOGIES.items()):
            axes = subfig.subplots(6, 2)
            subfig.suptitle(title, fontsize=34)
            for segment, ax in enumerate(axes.flat):
                runs = sorted(datasets[topology][segment], key=lambda run: (run.end_generation, run.number))
                values = np.full((len(runs), max_gen), np.nan)
                for row, run in enumerate(runs):
                    for generation, size in run.sizes.items():
                        values[row, generation - 1] = len(sizes) if size is None else indices[size]
                ax.imshow(
                    values, cmap=cmap, norm=norm, interpolation="nearest", aspect="auto",
                    extent=(0.5, max_gen + 0.5, len(runs) - 0.5, -0.5),
                )
                ax.set_title(f"Segment {segment + 1}")
                missing = sum(any(size is None for size in run.sizes.values()) for run in runs)
                if missing:
                    ax.text(0.98, 0.98, f"missing={missing}", transform=ax.transAxes,
                            ha="right", va="top", fontsize=24, color=MISSING_COLOR)
                ax.set_yticks([])
                ax.set_xscale("symlog", linthresh=1)
                ax.set_xticks(ticks, labels=[str(tick) for tick in ticks])
                ax.set_xlim(0.5, max_gen + 0.5)
            subfig.supxlabel("Generation (symlog scale)")
            subfig.supylabel("Run (sorted by length)")
        handles = [Patch(facecolor=COLORS[index], label=str(size)) for index, size in enumerate(sizes)]
        if has_missing:
            handles.append(Patch(facecolor=MISSING_COLOR, label="Missing history"))
        fig.legend(handles=handles, title="Meta population size", loc="outside lower center",
                   ncol=4 if has_missing else len(handles), frameon=False)
        fig.savefig(output, dpi=600)
        plt.close(fig)


def main() -> None:
    datasets = load_datasets(ROOT)
    plot_parameter(datasets, "rejection", "Final Rejection Point", ROOT / "rejection_points.pdf")
    plot_parameter(datasets, "sigma", "Final σ", ROOT / "sigma.pdf")
    plot_heatmaps(datasets, ROOT / "meta_population_heatmaps.pdf")
    print(f"Saved three PDFs in {ROOT}")


if __name__ == "__main__":
    main()
