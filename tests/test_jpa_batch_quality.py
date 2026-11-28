"""Data-free checks of timing, fixed-model correction, and graph edge controls."""
from pathlib import Path
import sys
import unittest

import numpy as np
import pandas as pd

sys.path.insert(0, str(Path(__file__).resolve().parents[1] / "analysis" / "jpa_batch_quality"))
from paired import MEANS, TARGET, predictions
from production_history import daily_reference
from yam_evidence import verified_rate_percent


def batches(n):
    rng = np.random.default_rng(5)
    df = pd.DataFrame(rng.normal(size=(n, len(MEANS))), columns=MEANS)
    df["history"] = 8.0
    df["weight_delta_sd_mg"] = rng.normal(size=n)
    df["yam_rate"] = rng.uniform(size=n)
    df["yam_rate_whole"] = df.yam_rate * 0.5
    df[TARGET] = df.history + df.yam_rate
    df["rates"] = [[x] for x in df.yam_rate_whole]
    df["source_n"] = 1
    df["source_min"] = df["source_max"] = df.yam_rate_whole
    return df


class QualityChecks(unittest.TestCase):
    def test_production_day_boundary(self):
        day = pd.Timestamp("2026-03-01")
        ages = [74]*30 + [14,75]
        frame = pd.DataFrame({"obs":[day-pd.Timedelta(days=i) for i in ages],
                              "mes_date":pd.NaT,"target":[8]*30+[60,80],
                              "invalid_observation_before_production":False})
        result = daily_reference([day],frame).iloc[0]
        self.assertEqual(result.history_n_used,30)
        self.assertEqual(result.history,8)

    def test_fixed_and_refitted_comparators(self):
        d = batches(12)
        out = predictions(d.iloc[:8],d.iloc[8:])
        self.assertFalse(np.allclose(out["fixed_verified"],out["verified_refit"]))
        same = d.assign(yam_rate_whole=d.yam_rate)
        ref = predictions(same.iloc[:8],same.iloc[8:])
        for key in ("fixed_verified","verified_refit"):
            np.testing.assert_allclose(ref[key],ref["original"],atol=1e-12)

    def test_missing_charge_evidence(self):
        self.assertIsNone(verified_rate_percent([])[0])

    def test_graph_edge_control(self):
        from graph import prepare_graphs, fit_graph
        import torch
        torch.set_num_threads(1)
        train, test = batches(8), batches(4)
        a = prepare_graphs(train,test,True,True)
        b = prepare_graphs(train,test,True,False)
        for left,right in zip(a,b):
            np.testing.assert_array_equal(left["product"].x,right["product"].x)
            self.assertGreater(left["yam","to","process"].edge_index.size(1),0)
            self.assertEqual(right["yam","to","process"].edge_index.size(1),0)
        result, first = fit_graph(a,(train[TARGET]-train.history).to_numpy(),7)
        cut, second = fit_graph(b,(train[TARGET]-train.history).to_numpy(),7)
        self.assertEqual(first,second)
        for output in (cut,result):
            self.assertEqual(output[80].shape,(len(test),))
            self.assertTrue(np.isfinite(output[80]).all())


if __name__ == "__main__":
    unittest.main()
