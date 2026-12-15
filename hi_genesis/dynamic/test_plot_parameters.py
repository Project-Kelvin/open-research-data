import tempfile
import unittest
import warnings
from pathlib import Path
from unittest.mock import patch

from matplotlib.figure import Figure

import plot_parameters as plots


class PlotParameterTests(unittest.TestCase):
    def test_load_segment_maps_root_generations_and_marks_missing_data(self):
        with tempfile.TemporaryDirectory() as tmp:
            directory = Path(tmp) / "segment_0"
            directory.mkdir()
            (directory / "experiment.txt").write_text("Sigma: 2\nRejection Rate: 0.1\n")
            (directory / "root.csv").write_text(
                "root_generation,meta_pop_size\n1,10\n1,10\n2,5\n"
            )
            (directory / "fitness.csv").write_text(
                "method,generation,root_generation\n"
                "surrogate,1,1\nsurrogate,2,2\nemulator,3,2\n"
            )
            run = plots.load_segment(directory, 18)
            self.assertEqual((run.number, run.sigma, run.rejection), (18, 2, 0.1))
            self.assertEqual(run.sizes, {1: 10, 2: 5})

            (directory / "experiment.txt").write_text("Qualified Individuals: 0\n")
            (directory / "root.csv").write_text("root_generation,meta_pop_size\n")
            with warnings.catch_warnings(record=True) as caught:
                warnings.simplefilter("always")
                run = plots.load_segment(directory, 18)
            self.assertEqual(len(caught), 2)
            self.assertIsNone(run.sigma)
            self.assertIsNone(run.rejection)
            self.assertEqual(run.sizes, {1: None, 2: None})

    def test_plots_show_both_topologies_all_segments_and_gaps(self):
        datasets = {
            topology: {
                segment: [
                    plots.SegmentRun(0, 3.0, 0.02, {1: 2, 2: 4}),
                    plots.SegmentRun(1, None, None, {1: None}),
                ]
                for segment in sorted(plots.SEGMENTS)
            }
            for topology in plots.TOPOLOGIES
        }
        datasets["milan"][0][0].sizes[5] = 4
        with patch.object(Figure, "savefig", autospec=True) as savefig:
            plots.plot_parameter(datasets, "rejection", "Final Rejection Point", Path("unused.pdf"))
        figure = savefig.call_args.args[0]
        self.assertEqual(figure.get_size_inches().tolist(), [16.0, 15.0])
        self.assertEqual(len(figure.axes), 24)
        self.assertEqual(figure.axes[0].get_title(), "Segment 1")
        self.assertEqual(figure.axes[11].get_title(), "Segment 12")
        self.assertEqual(figure.axes[12].get_title(), "Segment 1")
        self.assertEqual(figure.axes[0].texts[0].get_text(), "n=1/2")
        self.assertEqual(figure.axes[0].collections[0].get_offsets()[:, 1].tolist(), [0.02])

        with patch.object(Figure, "savefig", autospec=True) as savefig:
            plots.plot_heatmaps(datasets, Path("unused.pdf"))
        figure = savefig.call_args.args[0]
        self.assertEqual(figure.get_size_inches().tolist(), [16.0, 15.0])
        self.assertEqual(len(figure.axes), 24)
        self.assertEqual(figure.axes[11].get_title(), "Segment 12")
        self.assertEqual(figure.axes[0].texts[0].get_text(), "missing=1")
        self.assertTrue(all(ax.get_xlim() == (0.5, 5.5) for ax in figure.axes))
        self.assertTrue(all(ax.get_xscale() == "symlog" for ax in figure.axes))
        self.assertTrue(all(ax.get_xticks().tolist() == [1, 5] for ax in figure.axes))
        self.assertEqual(savefig.call_args.kwargs["dpi"], 600)
        self.assertEqual([text.get_text() for text in figure.legends[0].get_texts()],
                         ["2", "4", "Missing history"])
        image = figure.axes[0].images[0].get_array()
        self.assertEqual(image[0, 0], 2)
        self.assertTrue(image.mask[0, 1])
        self.assertEqual(image[1, 0], 0)
        self.assertEqual(image[1, 1], 1)
        self.assertTrue(image.mask[1, 2])
        self.assertEqual(image[1, 4], 1)
        self.assertTrue(figure.axes[1].images[0].get_array().mask[1, 4])


if __name__ == "__main__":
    unittest.main()
