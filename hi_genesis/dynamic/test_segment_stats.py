import unittest
from pathlib import Path
from tempfile import TemporaryDirectory
from unittest.mock import patch

from matplotlib.axes import Axes
from matplotlib.figure import Figure
import matplotlib.pyplot as plt

import plot_pfs
import segment_stats
import test as statistical_tests


class SharedHypervolumeTests(unittest.TestCase):
    def test_normalisation_is_shared_across_topologies_and_scripts(self):
        fronts = {
            "genesis": {"milan": [(0.2, 10)], "25n50e": [(1.0, 110)]},
            "hi": {"milan": [(0.6, 20)], "25n50e": [(0.8, 40)]},
            "rl": {"milan": [], "25n50e": []},
        }
        loaders = {
            source: lambda topology, source=source: [{"pf": fronts[source][topology]}]
            for source in fronts
        }
        with patch.object(segment_stats, "LOADERS", loaders):
            runs = segment_stats.load_runs()
            test_data = statistical_tests.load()

        self.assertAlmostEqual(runs["hi"]["milan"][0]["hv"], 0.5)
        self.assertAlmostEqual(runs["hi"]["25n50e"][0]["hv"], 0.6)
        self.assertEqual(runs["rl"]["milan"][0]["hv"], None)
        for source in ("genesis", "hi"):
            for topology in segment_stats.TOPOLOGIES:
                self.assertAlmostEqual(
                    runs[source][topology][0]["hv"], test_data[topology][source]["hv"][0]
                )

    def test_excluded_latency_does_not_affect_bounds_or_fronts(self):
        baseline = [{"pf": [(0.25, 10), (0.5, 20)]}]
        runs = [
            {"pf": [(0.25, 10), (0.5, 20), (1.0, 50000)]},
            {"pf": [(0.9, 50000)]},
        ]
        segment_stats.add_hv(baseline)
        segment_stats.add_hv(runs)
        self.assertAlmostEqual(runs[0]["hv"], baseline[0]["hv"])
        self.assertEqual(runs[1]["hv"], 0.0)
        self.assertEqual(len(runs[0]["pf"]), 3)

    def test_no_usable_points_and_zero_range(self):
        runs = [{"pf": [(1.0, 50000)]}]
        segment_stats.add_hv(runs)
        self.assertIsNone(runs[0]["hv"])
        with self.assertRaisesRegex(ValueError, "zero objective range"):
            segment_stats.add_hv([{"pf": [(0.5, 10), (0.5, 20), (1.0, 50000)]}])

    def test_plot_uses_final_generation_without_excluded_latency(self):
        with TemporaryDirectory() as directory:
            data = Path(directory) / "data.csv"
            fronts = Path(directory) / "pfs.csv"
            data.write_text("method,generation\nsurrogate,1\nsurrogate,2\nemulator,3\n")
            fronts.write_text(
                "generation,ar,latency\n1,0.1,40\n2,0.5,60\n"
                "2,0.8,50000\n3,1.0,80\n"
            )
            generation = segment_stats.max_generation(data)
            loaders = {
                source: lambda topology: [
                    {"segment": 0, "pf": segment_stats.final_front(fronts, generation)}
                ]
                for source in plot_pfs.SOURCES
            }
            scatter = Axes.scatter
            plotted = []

            def capture(ax, x, y, *args, **kwargs):
                plotted.append((list(x), list(y)))
                return scatter(ax, x, y, *args, **kwargs)

            try:
                with (
                    patch.object(plot_pfs, "LOADERS", loaders),
                    patch.object(Figure, "savefig"),
                    patch.object(Axes, "scatter", autospec=True, side_effect=capture),
                ):
                    plot_pfs.main()
            finally:
                plt.close("all")
            self.assertEqual(plotted, [([0.5], [60.0])] * 4)


class OnlineEvaluationTests(unittest.TestCase):
    def test_loaders_count_emulator_evaluations_and_rl_episodes(self):
        with TemporaryDirectory() as directory:
            root = Path(directory)
            genesis = root / "milan/genesis/run_1/segment_0"
            genesis.mkdir(parents=True)
            (genesis / "experiment.txt").write_text(
                "Minimum Acceptance Rate: 0.8\nMaximum Latency: 100\nTime taken: 12\n"
            )
            (genesis / "data.csv").write_text(
                "method,generation,max_ar,max_latency\n"
                "surrogate,1,0.9,90\nemulator,2,0.9,90\nemulator,3,0.9,90\n"
            )
            (genesis / "pfs.csv").write_text("generation,ar,latency\n1,0.9,90\n")

            hi = root / "milan/hi/data/run_1/segment_0"
            hi.mkdir(parents=True)
            (hi / "experiment.txt").write_text(
                "Qualified Individuals: 1\nTime taken: 15\n"
            )
            (hi / "fitness.csv").write_text(
                "method,generation\nsurrogate,1\nemulator,1\nemulator,1\nemulator,1\n"
            )
            (hi / "pfs.csv").write_text("generation,ar,latency\n1,0.9,90\n")

            rl = root / "milan/rl/run_1"
            rl.mkdir(parents=True)
            (rl / "experiments.csv").write_text(
                "segment,episodes_used,converged,total_execution_time\n0,7,true,21\n"
            )

            with patch.object(segment_stats, "ROOT", root):
                genesis_run = segment_stats.load_genesis("milan")[0]
                hi_run = segment_stats.load_hi("milan")[0]
                rl_run = segment_stats.load_rl("milan")[0]

            genesis_run["hv"] = None
            self.assertEqual(genesis_run["online_evaluations"], 2)
            self.assertEqual(hi_run["online_evaluations"], 3)
            self.assertEqual(rl_run["online_evaluations"], 7)
            self.assertEqual(
                segment_stats.summarise("milan", [genesis_run])[0][
                    "online_evaluations_total"
                ],
                2,
            )


if __name__ == "__main__":
    unittest.main()
