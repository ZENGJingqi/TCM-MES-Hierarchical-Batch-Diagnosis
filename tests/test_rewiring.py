import unittest
import pandas as pd
import numpy as np
import torch
from analysis.graph_models.graph import graph_batch, PERMUTATIONS
from analysis.graph_models.rewiring import variants, collect, aggregate
from analysis.tabular_models.paired import TARGET


class RewiringTest(unittest.TestCase):
    def test_fixed_summaries_and_denominator(self):
        data = pd.DataFrame(dict(id=list("abcd"), rates=[[1.], [2.], [3., 4.], [5.]],
                                 source_n=[1, 1, 2, 1], observed_ids=["A", "B", "C;D", "E"],
                                 mes_production_date=pd.to_datetime(["2026-03-01"]*3 + ["2026-03-02"]),
                                 history=[8.]*4))
        data[TARGET] = 8.
        graph = graph_batch(data, np.zeros((4, 6)), np.arange(16).reshape(4, 4), 0, 1, True, True)
        batch, flags = variants(data, graph)
        for g in batch.to_data_list()[1:]:
            torch.testing.assert_close(g["product"].x, graph["product"].x)
            self.assertEqual(g["yam", "to", "process"].edge_index[1].tolist(), [1, 0, 2, 2, 3])
        rows = []
        collect(rows, data, "visible", 7, np.array([0.]*4 + [1., 1., 0., 0.]*len(PERMUTATIONS)), flags)
        _, summary = aggregate(pd.concat(rows))
        self.assertTrue((summary.delta == .5).all())
        self.assertTrue((summary.mean_changed == 2).all())
        with self.assertRaises(ValueError):
            variants(data.drop(columns="observed_ids"), graph)
