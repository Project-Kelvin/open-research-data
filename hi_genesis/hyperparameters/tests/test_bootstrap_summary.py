import unittest

import numpy as np
from scipy import stats

from analysis.analysis import CxRunRecord, MutationRunRecord, bootstrap_ci, summarize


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

    def test_summary_grouping_and_nonconvergence(self):
        for run_type in ("cx", "dt", "mutation"):
            with self.subTest(run_type=run_type):
                def make_run(parameter, generations, converged, time):
                    if run_type == "mutation":
                        return MutationRunRecord(parameter, 0.5, generations, converged, time)
                    return CxRunRecord(parameter, generations, converged, time)

                runs = [
                    make_run(0.2, 1, True, 2),
                    make_run(0.2, 2, True, 4),
                    make_run(0.2, 10, False, 8),
                    make_run(0.5, 100, False, 4),
                    make_run(0.5, 100, False, 4),
                ]
                summary = summarize(runs, run_type)
                self.assertEqual(summary[0]["generations_upper_lower"], "{}-{}".format(*bootstrap_ci([1, 2, 10])))
                self.assertEqual(summary[0]["time_taken_upper_lower"], "{}-{}".format(*bootstrap_ci([2, 4, 8])))
                self.assertEqual(summary[1]["generations_upper_lower"], "N/A (0% converged)")
                self.assertEqual(summary[1]["time_taken_upper_lower"], "4.0-4.0")
                self.assertNotIn("ci_generations", summary[0])
                self.assertNotIn("ci_time_taken", summary[0])
                self.assertIn({"cx": "cxpb", "dt": "dom_thresh", "mutation": "mutpb"}[run_type], summary[0])


if __name__ == "__main__":
    unittest.main()
