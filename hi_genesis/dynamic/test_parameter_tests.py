import unittest

import plot_parameters as plots
import parameter_tests


def make(values):
    return [plots.SegmentRun(i, v, v, {1: 1}) for i, v in enumerate(values)]


class ParameterTests(unittest.TestCase):
    def test_drops_missing_values_and_adjusts_across_segments(self):
        datasets = {
            "milan": {s: make(range(10)) for s in plots.SEGMENTS},
            "25n50e": {s: make(range(100, 110)) for s in plots.SEGMENTS},
        }
        datasets["25n50e"][0][0].sigma = None
        results = parameter_tests.run_tests(datasets)
        first = results["sigma"][0]
        self.assertEqual((first["segment"], first["n"], first["u"], first["a12"]), (1, (10, 9), 0.0, 1.0))
        self.assertEqual(results["rejection"][0]["n"], (10, 10))
        self.assertAlmostEqual(results["rejection"][0]["holm_p"], min(1, 12 * results["rejection"][0]["p"]))
        self.assertEqual(results["rejection"][-1]["segment"], 12)
        self.assertEqual(parameter_tests.format_log(results).count("Holm p="), 24)

    def test_all_tied_values_do_not_crash(self):
        result = parameter_tests.compare([0.0] * 20, [0.0] * 20)
        self.assertEqual(result["a12"], 0.5)


if __name__ == "__main__":
    unittest.main()
