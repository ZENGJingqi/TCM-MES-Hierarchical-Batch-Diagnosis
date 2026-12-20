"""Synthetic checks for material coverage and original-rate training membership."""
import unittest

import numpy as np
import pandas as pd

from analysis.material_traceability.recorded_rates import historical_fills, summarize
from analysis.monthly import recorded_members, original_summary


class RecordedRates(unittest.TestCase):
    def setUp(self):
        self.register = pd.DataFrame({
            "lot": ["first", "second", "observed", "filled"],
            "discard_kg": [0., 2., 1., np.nan], "rate_pct": [0., .04, .02, np.nan],
            "export_kg": [0., 2., 1., 1.], "export_rate_pct": [0., .04, .02, .02]})
        self.batches = pd.DataFrame({"id": ["a", "b", "c", "d"],
                                    "mes_production_date": pd.to_datetime(
                                        ["2025-04-01", "2025-05-01", "2025-05-02", "2025-05-02"])})
        self.lots = pd.DataFrame({"material": ["yam"] * 4 + ["extract"],
                                  "lot": list(self.register.lot) + ["filled"],
                                  "value": [0., .04, .02, .02, 1.]})
        self.links = pd.DataFrame({"id": list("aabbbc"),
                                   "material": ["yam", "extract"] + ["yam"] * 4,
                                   "lot": ["filled", "filled", "first", "first", "second", "observed"]})

    def test_observed_mean_and_zero_survive(self):
        self.assertEqual(historical_fills(self.register), {"filled"})
        out = summarize(self.batches, self.links, self.lots, self.register)
        self.assertEqual(out["monthly"].yam.tolist(), [0, 2])
        self.assertEqual(out["monthly"].extract.tolist(), [1, 0])
        self.assertEqual(out["coverage"].set_index("material").loc["yam", "shared_lots"], 2)
        self.assertEqual(len(out["yam_links"]), 3)
        rates = out["batch_rates"].set_index("id")
        self.assertEqual(rates.had_fill.tolist(), [1, 0, 0, 0])
        np.testing.assert_allclose(rates.yam_rate, [np.nan, .02, .02, np.nan])

    def test_discordance_requires_review(self):
        for k in ("export_kg", "export_rate_pct", "discard_kg"):
            bad = self.register.copy()
            bad.loc[3, k] = .9
            with self.assertRaises(ValueError):
                historical_fills(bad)
        with self.assertRaises(ValueError):
            summarize(self.batches, self.links, pd.concat([self.lots, self.lots]), self.register)

    def test_mixed_link_does_not_silently_drop_one_lot(self):
        self.links.loc[len(self.links)] = ["a", "yam", "first"]
        with self.assertRaises(ValueError):
            summarize(self.batches, self.links, self.lots, self.register)

    def test_same_exclusion_across_months_and_no_qc_change(self):
        audit = summarize(self.batches, self.links, self.lots, self.register)["batch_rates"]
        frame = self.batches.set_index("id").assign(history=9., yam_rate=999.)
        roles = pd.DataFrame({"id": list("abca"), "month": ["jan"] * 3 + ["feb"],
                              "role": ["training", "training", "evaluation", "training"]})
        data, keep = recorded_members(frame, roles, audit)
        self.assertEqual(keep.id.tolist(), ["b", "c"])
        self.assertTrue(data.history.equals(frame.history))
        self.assertEqual(data.loc["b", "yam_rate"], .02)
        roles.loc[0, "role"] = "evaluation"
        with self.assertRaises(ValueError):
            recorded_members(frame, roles, audit)

    def test_pool_by_batches(self):
        a = original_summary([dict(month=str(k), model="original", seed=0, train_n=10,
                                   n=k, mae_min=k) for k in (1, 3)])
        self.assertEqual(a.iloc[-1].mae_min, 2.5)
        self.assertEqual(a.iloc[-1].n, 4)
        self.assertTrue(pd.isna(a.iloc[-1].train_n))


if __name__ == "__main__":
    unittest.main()
