import unittest

import numpy as np
from scipy.stats import friedmanchisquare

import plot_parameters as plots
import segment_effect_tests as tests


def datasets_from(values_by_topology):
    return {
        topology: {
            s: [plots.SegmentRun(r, v[r][s], v[r][s], {1: 1}) for r in range(len(v))]
            for s in range(12)
        }
        for topology, v in values_by_topology.items()
    }


class SegmentEffectTests(unittest.TestCase):
    def test_drops_incomplete_runs_and_computes_kendall_w(self):
        rng = np.random.default_rng(0)
        base = [[float(s) + rng.normal(0, 0.1) for s in range(12)] for _ in range(20)]
        other = [[0.0] * 12 for _ in range(20)]
        data = {"milan": base, "25n50e": [row[:] for row in base]}
        datasets = datasets_from(data)
        datasets["25n50e"][3][7].sigma = None
        matrix, dropped = tests.complete_matrix(datasets, "25n50e", "sigma")
        self.assertEqual((matrix.shape, dropped), ((19, 12), [7]))
        result = tests.kendall_w(np.array(base))
        self.assertAlmostEqual(result["w"], 1.0)
        self.assertAlmostEqual(result["chi2"], friedmanchisquare(*np.array(base).T).statistic)
        self.assertEqual(tests.kendall_w(np.array(other))["w"], 0.0)

    def test_rank_biserial_sign_and_all_zero_pairs(self):
        earlier = np.array([0.0, 0.0, 0.0, 1.0, 2.0])
        later = np.array([0.0, 1.0, 2.0, 3.0, 4.0])
        up = tests.paired(earlier, later)
        self.assertEqual((up["n_nonzero"], up["r"]), (4, 1.0))
        self.assertEqual(tests.paired(later, earlier)["r"], -1.0)
        self.assertIsNone(tests.paired(earlier, earlier)["p"])

    def test_log_has_four_independent_omnibus_results_and_holm_on_pairs(self):
        rng = np.random.default_rng(1)
        data = {t: [[rng.normal() for _ in range(12)] for _ in range(20)] for t in plots.TOPOLOGIES}
        results = tests.run_tests(datasets_from(data))
        log = tests.format_log(results)
        self.assertEqual(log.count("Friedman (n="), 4)
        self.assertEqual(len(results), 4)
        pairs = results[("milan", "sigma")]["pairs"]
        self.assertEqual(len(pairs), 11)
        self.assertGreaterEqual(min(p["holm_p"] - p["p"] for p in pairs), 0)


if __name__ == "__main__":
    unittest.main()
