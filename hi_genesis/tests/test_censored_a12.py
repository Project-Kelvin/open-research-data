import importlib.util
import sys
import unittest
from pathlib import Path

import pandas as pd


ROOT = Path(__file__).resolve().parents[1]
SCRIPTS = [
    ROOT / "dynamic/test.py",
    ROOT / "static/analysis/test.py",
    ROOT / "meta_individuals/analysis/test.py",
    *sorted(ROOT.glob("genesis_hyperparameter_evaluation/*/*/analysis/test.py")),
]


def load_script(path):
    sys.path.insert(0, str(path.parent))
    try:
        spec = importlib.util.spec_from_file_location("experiment_test", path)
        module = importlib.util.module_from_spec(spec)
        spec.loader.exec_module(module)
        return module
    finally:
        sys.path.pop(0)


class CensoredA12Tests(unittest.TestCase):
    def test_budget_and_direction(self):
        faster = pd.DataFrame({"generations": [5, 25], "converged": [True, False]})
        slower = pd.DataFrame({"generations": [20, 100], "converged": [True, False]})
        for path in SCRIPTS:
            with self.subTest(script=path):
                module = load_script(path)
                x = module.restricted_generations(faster)
                y = module.restricted_generations(slower)
                self.assertEqual(list(x), [5, 100])
                self.assertEqual(module.vargha_delaney_a12(x, y), 0.625)
                self.assertEqual(module.vargha_delaney_a12(y, x), 0.375)

    def test_both_fail_and_budget_ties(self):
        failed = pd.DataFrame({"generations": [3, 100], "converged": [False, False]})
        at_budget = pd.DataFrame({"generations": [100, 120], "converged": [True, True]})
        for path in SCRIPTS:
            with self.subTest(script=path):
                module = load_script(path)
                x = module.restricted_generations(failed)
                y = module.restricted_generations(at_budget)
                self.assertEqual(list(x), [100, 100])
                self.assertEqual(list(y), [100, 100])
                self.assertEqual(module.vargha_delaney_a12(x, x), 0.5)
                self.assertEqual(module.vargha_delaney_a12(x, y), 0.5)

    def test_holm_step_down_and_pairwise_families(self):
        expected = [0.03, 0.06, 0.06]
        for path in SCRIPTS:
            with self.subTest(script=path):
                module = load_script(path)
                self.assertEqual(
                    list(module.holm_adjust([0.01, 0.04, 0.03])),
                    expected,
                )
                if hasattr(module, "pairwise_holm_adjustments"):
                    df = pd.DataFrame({
                        "id": ["a", "a", "b", "b", "c", "c"],
                        "generations": [1, 2, 2, 3, 5, 6],
                        "converged": [True] * 6,
                    })
                    fisher, logrank = module.pairwise_holm_adjustments(df)
                    self.assertEqual(len(fisher), 3)
                    self.assertEqual(len(logrank), 3)


if __name__ == "__main__":
    unittest.main()
