"""Synthetic checks of the batch-specific paths used in PC-CGAT."""
import unittest

import numpy as np
import pandas as pd
import torch

from analysis.graph_models.graph import graph_batch, graph_class


class TestGraphRoutes(unittest.TestCase):
    def graph(self, visible, linked):
        rows = pd.DataFrame({"source_n": [1, 2], "rates": [[0.1], [0.1, 0.3]]})
        summaries = np.array([[0.1, 0.1, 0.1, 1], [0.2, 0.1, 0.3, 2]])
        return graph_batch(rows, np.zeros((2, 6)), summaries, 0., 1., visible, linked)

    def test_disjoint_lots_and_matched_inputs(self):
        for visible in (False, True):
            full, cut = [self.graph(visible, flag) for flag in (True, False)]
            key = ("yam", "to", "process")
            self.assertEqual(full[key].edge_index.tolist(), [[0, 1, 2], [0, 1, 1]])
            self.assertEqual(cut[key].edge_index.shape, (2, 0))
            self.assertEqual(full.metadata(), cut.metadata())
            for k in full.edge_types:
                if k != key:
                    torch.testing.assert_close(full[k].edge_index, cut[k].edge_index)
            for k in full.node_types:
                torch.testing.assert_close(full[k].x, cut[k].x)
            self.assertEqual(full["product"].x.shape[1], 4 if visible else 1)

    def test_cut_blocks_individual_rates_with_summaries_fixed(self):
        for visible in (False, True):
            graph = self.graph(visible, False)
            with torch.random.fork_rng(devices=[]), torch.no_grad():
                torch.manual_seed(7)
                model = graph_class(graph.metadata()).eval()
                expected = model(graph)["regression_prediction"]
                graph["yam"].x.add_(10)
                torch.testing.assert_close(model(graph)["regression_prediction"], expected)
