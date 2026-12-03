"""Small synthetic checks for paired evaluation, without manufacturing records."""
import unittest
import pandas as pd

from analysis.evaluation.batch_contrasts import MODELS, summarize


def example():
    rows = []
    for model in MODELS:
        for seed in ([0] if model in MODELS[:2] else [7, 19]):
            for i, y in enumerate([1, 2, 2, 3, 5, 6]):
                day = "2000-01-01" if i < 4 else "2000-02-01"
                pred = y if i < 4 else -y
                if model == "QC":
                    pred = 1
                elif model == "ExtraTreesRegressor" and seed == 19:
                    pred *= -2
                elif model == "pc_cgat_visible_cut":
                    pred += 1
                rows.append((i, day, 1 if i < 4 else 2, y, model, seed, pred))
    return pd.DataFrame(rows, columns=["id", "mes_production_date", "source_n",
                                      "outcome", "model", "seed", "prediction"])


class TestContrasts(unittest.TestCase):
    def test_weights_ties_and_seed_averaging(self):
        scores, lots = summarize(example().sample(frac=1, random_state=42))
        pooled = scores[scores.period == "Pooled"].set_index("weight")
        self.assertEqual(pooled.loc["Pair", "pairs"], 6)
        self.assertEqual(pooled.loc["Pair", "ridge_direct"], 5 / 6)
        self.assertEqual(pooled.loc["Day", "ridge_direct"], 0.5)
        self.assertEqual(pooled.loc["Pair", "QC"], 0.5)
        self.assertEqual(pooled.loc["Pair", "ExtraTreesRegressor"], 0.5)
        groups = lots[lots.period == "Pooled"]
        self.assertEqual(groups.batches.tolist(), [4, 2])
        self.assertEqual(groups.edge_gain_min.tolist(), [1, -1])

    def test_incomplete_or_duplicated_predictions(self):
        data = example()
        for invalid in [data.iloc[1:], pd.concat([data, data.iloc[:1]])]:
            with self.assertRaises(ValueError):
                summarize(invalid)

    def test_no_eligible_pairs(self):
        with self.assertRaises(ValueError):
            summarize(example().assign(outcome=1))
