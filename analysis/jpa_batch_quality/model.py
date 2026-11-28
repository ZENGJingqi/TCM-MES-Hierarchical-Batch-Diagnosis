from __future__ import annotations

import torch
from torch import nn
from torch_geometric.nn import HeteroConv, Linear, GATConv


class PCCGATPhase2Model(nn.Module):
    def __init__(self, metadata: tuple[list[str], list[tuple[str, str, str]]], hidden_channels: int = 32, dropout: float = 0.1):
        super().__init__()
        node_types, edge_types = metadata
        self.hidden_channels = hidden_channels
        self.encoders = nn.ModuleDict({node_type: Linear(-1, hidden_channels) for node_type in node_types})

        self.conv1 = HeteroConv(
            {
                edge_type: GATConv((-1, -1), hidden_channels, heads=2, concat=False, dropout=dropout, add_self_loops=False)
                for edge_type in edge_types
            },
            aggr="mean",
        )
        self.conv2 = HeteroConv(
            {
                edge_type: GATConv((-1, -1), hidden_channels, heads=1, concat=False, dropout=dropout, add_self_loops=False)
                for edge_type in edge_types
            },
            aggr="mean",
        )
        self.reg_head = nn.Sequential(
            nn.Linear(hidden_channels, hidden_channels),
            nn.ReLU(),
            nn.Linear(hidden_channels, 1),
        )
        self.cls_head = nn.Sequential(
            nn.Linear(hidden_channels, hidden_channels),
            nn.ReLU(),
            nn.Linear(hidden_channels, 1),
        )

    def forward(self, data) -> dict[str, torch.Tensor]:
        x_dict = {node_type: self.encoders[node_type](data[node_type].x).relu() for node_type in data.node_types}
        conv1_out = self.conv1(x_dict, data.edge_index_dict)
        x_dict = {node_type: conv1_out.get(node_type, x_dict[node_type]).relu() for node_type in data.node_types}
        conv2_out = self.conv2(x_dict, data.edge_index_dict)
        x_dict = {node_type: conv2_out.get(node_type, x_dict[node_type]).relu() for node_type in data.node_types}

        product_x = x_dict["product"]
        reg_pred = self.reg_head(product_x).squeeze(-1)
        cls_logit = self.cls_head(product_x).squeeze(-1)

        return {
            "regression_prediction": reg_pred,
            "classification_logit": cls_logit,
            "embedding_dict": x_dict,
        }
