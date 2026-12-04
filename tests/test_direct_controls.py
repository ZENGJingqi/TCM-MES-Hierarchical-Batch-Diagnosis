import unittest

import numpy as np
import pandas as pd
import torch
from torch_geometric.nn import GATConv

from analysis.graph_models.direct_controls import compare_days, summarize
from analysis.graph_models.graph import freeze_uniform_attention


class DirectControls(unittest.TestCase):
    def test_uniform_inference(self):
        op = GATConv(2, 3, heads=2, add_self_loops=False)
        freeze_uniform_attention(op)
        op.eval()
        edges = torch.tensor([[0, 1, 2], [1, 1, 2]])
        _, (_, weights) = op(torch.eye(3, 2), edges, return_attention_weights=True)
        torch.testing.assert_close(weights, torch.tensor([[.5, .5], [.5, .5], [1., 1.]]))
        self.assertFalse(op.att_src.requires_grad)
        self.assertTrue(op.lin.weight.requires_grad)

    def test_direct_pair_weighting(self):
        dates = pd.to_datetime(["2026-03-01"] * 3 + ["2026-03-02"] * 2 + ["2026-03-03"])
        y = np.array([7., 8., 8., 9., 10., 10.])
        other = np.array([8., 7., 7., 9., 9., 10.])
        rows = list(compare_days(dates, y, y, other, y != other))
        result = next(summarize(pd.DataFrame(rows).assign(model="Graph", month="2026-03")))
        self.assertEqual((result["n"], result["pairs"]), (6, 3))
        self.assertEqual(result["mae"], 0.)
        self.assertAlmostEqual(result["swapped"], 4/6)
        self.assertAlmostEqual(result["rank_swapped"], .5/3)
        self.assertEqual(result["rank"], 1.)
