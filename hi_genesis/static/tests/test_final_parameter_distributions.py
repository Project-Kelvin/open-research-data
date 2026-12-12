import tempfile
import unittest
from pathlib import Path
from unittest.mock import patch

from matplotlib.figure import Figure

from analysis.final_parameter_distributions import load_parameters, plot_distributions


class FinalParameterTests(unittest.TestCase):
    def test_reads_exact_final_fields(self):
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp) / "experiment.txt"
            path.write_text(
                "Rejection Rate: 0.03\nSigma: 9.24\n"
                "Rejection Rate: 0.03\nSigma: 9.24\nMeta Sigma: 100\n",
                encoding="utf-8",
            )
            self.assertEqual(load_parameters(path), (9.24, 0.03))

    def test_rejects_missing_conflicting_and_nonfinite_values(self):
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp) / "experiment.txt"
            for contents in (
                "Sigma: 2\n",
                "Sigma: 2\nSigma: 3\nRejection Rate: 0.1\n",
                "Sigma: nan\nRejection Rate: 0.1\n",
            ):
                with self.subTest(contents=contents):
                    path.write_text(contents, encoding="utf-8")
                    with self.assertRaises(ValueError):
                        load_parameters(path)

    def test_plots_both_values_for_each_run(self):
        datasets = {
            "Milan A": [(1.0, 0.1), (2.0, 0.2)],
            "Milan B": [(3.0, 0.3)],
            "Milan C": [(4.0, 0.4)],
        }
        with patch.object(Figure, "savefig", autospec=True) as savefig:
            plot_distributions(datasets, Path("unused.pdf"))
        figure = savefig.call_args.args[0]
        axes = figure.axes
        self.assertEqual([axis.get_ylabel() for axis in axes], ["Final sigma", "Final rejection point"])
        for index, axis in enumerate(axes):
            actual = [list(points.get_offsets()[:, 1]) for points in axis.collections]
            expected = [[run[index] for run in runs] for runs in datasets.values()]
            self.assertEqual(actual, expected)


if __name__ == "__main__":
    unittest.main()
