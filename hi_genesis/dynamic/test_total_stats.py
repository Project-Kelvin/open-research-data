import unittest
from pathlib import Path
from tempfile import TemporaryDirectory

import numpy as np
import pandas as pd

import total_stats


class TotalStatsTests(unittest.TestCase):
    def test_run_totals_and_missing_or_duplicate_segments(self):
        with TemporaryDirectory() as directory:
            root = Path(directory)
            for source, data_file in (("genesis", "data.csv"), ("hi", "fitness.csv")):
                run = root / source
                for segment in range(12):
                    path = run / f"segment_{segment}"
                    path.mkdir(parents=True)
                    (path / data_file).write_text(
                        f"method,generation\nsurrogate,{segment + 1}\nemulator,99\n"
                    )
                    (path / "experiment.txt").write_text(f"Time taken: {segment + 0.5}\n")
                self.assertEqual(total_stats.collect_run(run, source), (78, 72.0))

            rl = root / "rl"
            rl.mkdir()
            path = rl / "experiments.csv"
            rows = "segment,episodes_used,total_execution_time,run\n" + "".join(
                f"{segment},{segment + 1},{segment + 0.5},0\n" for segment in range(12)
            )
            path.write_text(rows)
            self.assertEqual(total_stats.collect_run(rl, "rl"), (78, 72.0))
            path.write_text(rows + "0,1,1,0\n")
            with self.assertRaisesRegex(ValueError, "duplicate segment"):
                total_stats.collect_run(rl, "rl")
            path.write_text("\n".join(rows.splitlines()[:-1]) + "\n")
            with self.assertRaisesRegex(ValueError, "expected segments"):
                total_stats.collect_run(rl, "rl")

    def test_summary_and_pairwise_tests(self):
        rows = []
        for topology in total_stats.TOPOLOGIES:
            for algorithm in total_stats.SOURCES:
                for run in range(20):
                    rows.append({
                        "topology": topology, "algorithm": algorithm, "run": run,
                        "total_generations": run if algorithm != "rl" else 100,
                        "total_time_seconds": run + 1,
                    })
        totals = pd.DataFrame(rows)
        summary = total_stats.summarise(totals)
        first = summary.iloc[0]
        self.assertEqual(len(summary), 12)
        self.assertEqual(first["mean"], 9.5)
        self.assertAlmostEqual(first["std_population"], np.std(np.arange(20)))
        self.assertEqual(first["iqr"], 9.5)
        self.assertLess(first["mean_ci_95_low"], first["mean"])
        self.assertGreater(first["mean_ci_95_high"], first["mean"])
        rl = summary[(summary.algorithm == "rl") & (summary.metric == "total_generations")].iloc[0]
        self.assertEqual((rl["mean_ci_95_low"], rl["mean_ci_95_high"]), (100, 100))
        self.assertEqual(total_stats.holm_adjust([0.03, 0.01, 0.04]), [0.06, 0.03, 0.06])
        log = total_stats.test_log(totals)
        self.assertEqual(log.count("Holm p="), 12)
        self.assertIn("RL count is episodes", log)


if __name__ == "__main__":
    unittest.main()
