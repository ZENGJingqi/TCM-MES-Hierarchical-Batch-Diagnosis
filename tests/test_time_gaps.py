"""Synthetic paired evaluation tests. No production records required."""
import unittest

import numpy as np
import pandas as pd

from analysis.evaluation.time_gaps import gap_ranking, median_comparison


class TimeGaps(unittest.TestCase):
    def setUp(self):
        self.b = pd.DataFrame(dict(id=range(6), outcome=[1, 2, 3, 3, 2, 2.5],
                                   mes_production_date=pd.to_datetime(
                                       ["2026-03-02"] * 2 + ["2026-03-09"] * 2 + ["2026-03-16"] * 2),
                                   observed_ids=["a", "a", "b;c", "b;c", "a", "a"]))
        self.p = pd.concat([pd.DataFrame(dict(id=range(6), model="graph", seed=k, prediction=v))
                            for k, v in [(1, [1, 2, 3, 3, 2, 2]), (2, [3, 1, 3, 3, 2, 2])]])

    def test_lot_eligibility_ties_and_seed_averaging(self):
        t = gap_ranking(self.b, self.p, draws=100).set_index(["cohort", "gap"])
        self.assertEqual(t.loc[("All", "All gaps"), "pairs"], 3)
        self.assertEqual(t.loc[("Same lot", "All gaps"), "pairs"], 2)
        self.assertEqual(t.loc[("All", "Other nonzero"), "pairs"], 1)
        self.assertEqual(t.loc[("All", ">0"), "concordance"], .5)
        self.assertTrue(np.isnan(t.loc[("All", "1"), "lower"]))

    def test_missing_prediction(self):
        with self.assertRaises(ValueError):
            gap_ranking(self.b, self.p.iloc[:-1])

    def test_median_replay_and_paired_losses(self):
        qc = pd.DataFrame(dict(obs=pd.Timestamp("2026-01-30"), mes_date=pd.NaT,
                               target=[2.] * 30 + [33.], invalid_observation_before_production=False))
        t = median_comparison(self.b, self.p, qc, graph="graph", draws=100)
        self.assertAlmostEqual(t.iloc[0].gain, 1/6)
        self.assertAlmostEqual(t.iloc[1].reference_mae, 4/12)
        self.assertEqual(t.iloc[0].weeks, 3)
