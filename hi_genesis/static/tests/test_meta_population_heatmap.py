import csv
import tempfile
import unittest
from pathlib import Path
from unittest.mock import patch

from matplotlib.figure import Figure
from analysis.meta_population_heatmap import Run, load_dataset, load_run, plot_datasets


def write_csv(path, fieldnames, rows):
    with path.open("w", newline="", encoding="utf-8") as file:
        writer = csv.DictWriter(file, fieldnames=fieldnames)
        writer.writeheader()
        writer.writerows(rows)


def make_run(base, number, roots, fitness, qualified=1):
    directory = base / f"experiment_{number}"
    directory.mkdir()
    write_csv(directory / "root.csv", ["root_generation", "meta_pop_size"], roots)
    write_csv(directory / "fitness.csv", ["method", "generation", "root_generation"], fitness)
    (directory / "experiment.txt").write_text(f"Qualified Individuals: {qualified}\n")
    return directory


class HeatmapDataTests(unittest.TestCase):
    def test_maps_root_sizes_to_fitness_generations_and_ignores_emulator(self):
        with tempfile.TemporaryDirectory() as tmp:
            path = make_run(
                Path(tmp), 3,
                [{"root_generation": 1, "meta_pop_size": 5},
                 {"root_generation": 1, "meta_pop_size": 5},
                 {"root_generation": 2, "meta_pop_size": 3}],
                [{"method": "surrogate", "generation": 1, "root_generation": 1},
                 {"method": "surrogate", "generation": 2, "root_generation": 1},
                 {"method": "surrogate", "generation": 4, "root_generation": 2},
                 {"method": "emulator", "generation": 5, "root_generation": 2}],
                qualified=0,
            )
            run = load_run(path)
            self.assertEqual(run.sizes, {1: 5, 2: 5, 4: 3})
            self.assertEqual(run.end_generation, 4)

    def test_conflicting_root_sizes_fail(self):
        with tempfile.TemporaryDirectory() as tmp:
            path = make_run(
                Path(tmp), 0,
                [{"root_generation": 1, "meta_pop_size": 5},
                 {"root_generation": 1, "meta_pop_size": 3}],
                [{"method": "surrogate", "generation": 1, "root_generation": 1}],
            )
            with self.assertRaisesRegex(ValueError, "Conflicting population sizes"):
                load_run(path)

    def test_sorts_twenty_runs_by_last_generation(self):
        with tempfile.TemporaryDirectory() as tmp:
            base = Path(tmp)
            for number in range(20):
                make_run(
                    base, number, [{"root_generation": 1, "meta_pop_size": 4}],
                    [{"method": "surrogate", "generation": 20 - number, "root_generation": 1}],
                )
            self.assertEqual([run.number for run in load_dataset(base)], list(reversed(range(20))))

    def test_combined_plot_uses_discrete_shared_colors_without_markers(self):
        datasets = {
            "A": [Run(0, {1: 1, 2: 5})],
            "B": [Run(1, {1: 5})],
            "C": [Run(2, {1: 1})],
        }
        with patch.object(Figure, "savefig", autospec=True) as savefig:
            plot_datasets(datasets, Path("unused.pdf"))
        figure = savefig.call_args.args[0]
        self.assertEqual(len(figure.axes), 3)
        self.assertEqual([ax.get_title() for ax in figure.axes], ["A", "B", "C"])
        self.assertTrue(all(len(ax.get_yticks()) == 0 for ax in figure.axes))
        self.assertTrue(all(not ax.collections and not ax.lines for ax in figure.axes))
        self.assertEqual([text.get_text() for text in figure.legends[0].get_texts()], ["1", "5"])
        images = [ax.images[0] for ax in figure.axes]
        self.assertEqual(images[0].cmap.N, 2)
        self.assertEqual(images[0].get_array()[0].tolist(), [0, 1])
        self.assertEqual(images[1].get_array()[0, 0], 1)
        self.assertTrue(images[1].get_array().mask[0, 1])


if __name__ == "__main__":
    unittest.main()
