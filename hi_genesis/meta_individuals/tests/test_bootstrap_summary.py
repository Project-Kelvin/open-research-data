import unittest

import numpy as np
from scipy import stats

from analysis.analysis import CSV_HEADERS_AGGREGATION, CSV_HEADERS_SUMMARY, RunRecord, bootstrap_ci, summarize


class BootstrapSummaryTests(unittest.TestCase):
    def test_bootstrap_matches_bca_and_constant_cases(self):
        values = [1, 1, 2, 3, 5, 8, 20]
        result = stats.bootstrap(
            (np.asarray(values, dtype=float),),
            statistic=np.mean,
            confidence_level=0.95,
            n_resamples=10000,
            method="BCa",
            random_state=42,
        )
        expected = (
            round(max(float(result.confidence_interval.low), 0.0), 2),
            round(float(result.confidence_interval.high), 2),
        )
        self.assertEqual(bootstrap_ci(values), expected)
        self.assertEqual(bootstrap_ci(values), bootstrap_ci(values))
        self.assertEqual(bootstrap_ci([4]), (4.0, 4.0))
        self.assertEqual(bootstrap_ci([4, 4]), (4.0, 4.0))
        with self.assertRaises(ValueError):
            bootstrap_ci([])

    def test_summary_and_censored_runs(self):
        runs = [
            RunRecord("1", 1, True, 2.0, [], 0.5),
            RunRecord("1", 2, True, 4.0, [], 0.6),
            RunRecord("1", 10, False, 8.0, [], 0.9),
            RunRecord("2", 100, False, 4.0, [], 0.5),
            RunRecord("2", 100, False, 4.0, [], 0.5),
        ]
        summary, aggregation = summarize(runs)
        self.assertEqual(set(summary[0]), set(CSV_HEADERS_SUMMARY))
        self.assertEqual(set(aggregation[0]), set(CSV_HEADERS_AGGREGATION))
        self.assertEqual(summary[0]["generations_upper_lower"], "{}-{}".format(*bootstrap_ci([1, 2, 10])))
        self.assertEqual(summary[0]["time_taken_upper_lower"], "{}-{}".format(*bootstrap_ci([2, 4, 8])))
        self.assertEqual(summary[0]["hv_upper_lower"], "{}-{}".format(*bootstrap_ci([0.5, 0.6, 0.9])))
        self.assertEqual(summary[1]["generations_upper_lower"], "N/A (0% converged)")
        self.assertEqual(summary[1]["time_taken_upper_lower"], "4.0-4.0")
        self.assertEqual(len(aggregation), len(runs))


if __name__ == "__main__":
    unittest.main()
