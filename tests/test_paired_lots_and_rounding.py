"""Synthetic checks for Tables S20 and S21. No study records required."""
import unittest

import numpy as np
import pandas as pd
from scipy.stats import rankdata

from analysis.evaluation import rounding
from analysis.material_traceability.paired_lot_association import compare, _statistics


class PairedLots(unittest.TestCase):
    @staticmethod
    def records():
        rng = np.random.default_rng(128)
        meta = pd.DataFrame({
            "id": np.arange(270),
            "mes_production_date": pd.date_range("2000-01-01", periods=270),
            "disintegration_issue": rng.integers(0, 2, 270)})
        # Every fifth batch contributes to the monthly background only.
        ids = np.flatnonzero(meta.id % 5 != 0)
        batch = np.r_[ids, ids[:40]]
        lots = np.r_[ids % 37, (ids[:40] + 2) % 37]
        rates = rng.uniform(.01, 1, 37)
        edges = pd.DataFrame({"id": batch, "lot": lots, "value": rates[lots]})
        checked = pd.DataFrame({"lot": np.arange(37), "verified_rate_pct": rates})
        return meta, edges, checked, pd.DataFrame({"id": ids[10:]})

    def test_rank_adjustment(self):
        values = np.array([[1, 1, 2, 3, 4, 5], [2, 1, 3, 3, 5, 4], [2, 1, 3, 3, 5, 4]])
        flags = np.array([.3, .2, .1, .5, .4, .2])
        bg = np.array([.2, .3, .1, .4, .1, .3])
        x = np.column_stack([np.ones(6), rankdata(bg)])
        ranks = rankdata(np.vstack([values, flags]), axis=1).T
        residuals = ranks - x @ np.linalg.lstsq(x, ranks, rcond=None)[0]
        r, v = np.corrcoef(residuals.T)[:2, -1]
        np.testing.assert_allclose(_statistics(values, flags, bg), [r, v, v-r, v, v-r])

    def test_shared_links_and_paired_draws(self):
        tables = self.records()
        result = compare(*tables, draws=40)
        self.assertEqual(result["coverage"].links.tolist(), [256, 236])
        for row in result["associations"].itertuples():
            if row.measure == "verified_minus_original":
                np.testing.assert_allclose([row.estimate, row.lot_low, row.lot_high,
                                            row.joint_low, row.joint_high], 0, atol=1e-14)
        shuffled = compare(*(t.iloc[::-1] for t in tables), draws=40)
        pd.testing.assert_frame_equal(result["associations"], shuffled["associations"])

    def test_duplicate_edges_and_loss_of_lots(self):
        meta, edges, checked, subset = self.records()
        with self.assertRaises(ValueError):
            compare(meta, pd.concat([edges, edges.iloc[:1]]), checked, subset, draws=5)
        with self.assertRaises(ValueError):
            compare(meta, edges, checked, subset.iloc[:3], draws=5)


class Rounding(unittest.TestCase):
    def test_round_each_seed_keep_fractional_outcome(self):
        raw, rounded = rounding._losses(np.array([[8.49, 9.50]]), np.array([9.25]))
        self.assertAlmostEqual(raw[0], .505)
        self.assertEqual(rounded[0], 1.0)

    def test_history_and_contrast_direction(self):
        dates = pd.to_datetime(["2000-03-06", "2000-03-14"])
        batches = pd.DataFrame({"id": ["a", "b"], "mes_production_date": dates, "outcome": [10, 10]})
        pred = pd.DataFrame([(i, m, s, 10.49 if m == "PC-CGAT" else 10.50)
                             for i in batches.id for m in rounding.DIRECT
                             for s in ([0] if m == "Ridge regression" else [7, 19, 43, 71, 101])],
                            columns=["id", "model", "seed", "prediction"])
        qc = pd.DataFrame({"obs": ["2000-02-01"]*40 + ["2000-03-05"],
                           "target": [10]*40 + [12], "mes_date": pd.NaT,
                           "invalid_observation_before_production": False})
        out = rounding.compare(batches, pred, qc, draws=100)
        self.assertEqual(out["references"].mean_matches.iloc[0], 2)
        rows = out["pooled"].set_index("model")
        self.assertEqual(rows.loc["Ridge regression", "gain"], -.5)
        self.assertEqual(rows.loc["Ridge regression", "vs_median"], 1)
        self.assertEqual(rows.loc["PC-CGAT", "rounded"], 0)
        self.assertAlmostEqual(out["table2"].vs_graph.iloc[0], -.49)
        with self.assertRaises(ValueError):
            rounding.compare(batches, pred.iloc[:-1], qc, draws=100)


if __name__ == "__main__":
    unittest.main()
