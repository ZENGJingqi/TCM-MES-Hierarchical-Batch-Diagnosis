"""Synthetic checks for receipt eligibility, batch weighting and seed averaging."""
import unittest

import pandas as pd

from analysis.evaluation.day_components import production_components, receipt_metrics


class DayComponents(unittest.TestCase):
    def test_last_receipt_and_equal_batch_weight(self):
        observations = [
            ("a", "2025-12-01", 2), ("a", "2025-12-02", 4),
            ("b", "2025-12-05", 5), ("c", "2025-12-06", 10),
            ("d", "2025-12-08", 3), ("d", "2025-12-18", 11),
            ("test", "2026-01-01", 4),
        ]
        tab = receipt_metrics("example", observations)
        pooled = tab[tab.period == "Jan–Jul"].set_index("reference")
        self.assertEqual(pooled.loc["Daily median", "bias"], 1)
        self.assertEqual(pooled.loc["Daily mean", "bias"], 2)

    def test_unequal_days_and_opposite_seed_errors(self):
        batches = pd.DataFrame(dict(id=[1, 2, 3], outcome=[1, 3, 5],
                                    mes_production_date=["2026-03-01"] * 2 + ["2026-03-10"]))
        qc = pd.DataFrame(dict(obs=pd.to_datetime(["2026-02-01"] * 31),
                               mes_date=pd.NaT, invalid_observation_before_production=False,
                               target=3.0))
        predictions = pd.concat([
            batches.assign(model=model, seed=seed, prediction=batches.outcome + shift)
            for model, seed, shift in [("graph", 1, 1), ("graph", 2, -1), ("ridge", 1, 0)]
        ])
        table, _ = production_components(batches, predictions, qc, "graph", "ridge", draws=100)
        pooled = table[table.period == "Mar–Jul"].set_index("series")
        self.assertAlmostEqual(pooled.loc["Observed", "within"], 2 / 3)
        self.assertAlmostEqual(pooled.loc["Observed", "day"], 2)
        self.assertEqual(pooled.loc["graph", "rmse"], 1)
        self.assertEqual(pooled.loc["graph", "within"], 0)
