import unittest

from analysis.configuration_tests import epsilon_squared, omnibus, pairwise, run_tests


class ConfigurationTests(unittest.TestCase):
    def test_identical_values_give_no_effect(self):
        result = omnibus({"A": [0.0] * 5, "B": [0.0] * 5, "C": [0.0] * 5})
        self.assertEqual((result["p"], result["epsilon2"]), (1.0, 0.0))

    def test_epsilon_squared(self):
        self.assertAlmostEqual(epsilon_squared(5.9, 60), 0.1)

    def test_separated_groups_are_significant_with_extreme_a12(self):
        samples = {"A": [1.0, 2, 3, 4, 5, 6], "B": [1.5, 2.5, 3.5, 4.5, 5.5, 6.5],
                   "C": [10.0, 11, 12, 13, 14, 15]}
        rows = pairwise(samples)
        self.assertEqual([row["pair"] for row in rows], [("A", "B"), ("A", "C"), ("B", "C")])
        self.assertEqual(rows[1]["a12"], 1.0)
        self.assertLess(rows[1]["holm_p"], 0.05)
        self.assertGreater(rows[0]["holm_p"], 0.05)

    def test_run_tests_uses_sigma_then_rejection_columns(self):
        runs = {name: [(s, r) for s, r in zip(range(i, i + 6), [0.1 * i] * 6)]
                for i, name in enumerate(("A", "B", "C"))}
        results = run_tests(runs)
        self.assertEqual(set(results), {"sigma", "rejection"})
        self.assertEqual(results["sigma"]["pairs"][0]["medians"], (2.5, 3.5))


if __name__ == "__main__":
    unittest.main()
