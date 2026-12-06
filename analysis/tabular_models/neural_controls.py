"""Direct MLP and Deep Sets comparators for matched monthly splits."""
import numpy as np
import torch
from sklearn.preprocessing import StandardScaler
from torch import nn

from analysis.graph_models.graph import PROC, SUMMARY, prepare_graphs
from analysis.tabular_models.paired import TARGET


class DirectRegressor(nn.Module):
    def __init__(self, width, sets):
        super().__init__()
        self.sets = sets
        if sets:
            self.phi = nn.Sequential(nn.Linear(1, 32), nn.ReLU(), nn.Linear(32, 32), nn.ReLU())
        self.rho = nn.Sequential(nn.Linear(width + 32 * sets, 32), nn.ReLU(),
                                 nn.Linear(32, 32), nn.ReLU(), nn.Linear(32, 1))

    def forward(self, data):
        x, rates, batch = data
        if self.sets:
            pooled = x.new_zeros((len(x), 32)).index_add(0, batch, self.phi(rates))
            x = torch.cat([x, pooled], dim=1)
        return self.rho(x).squeeze(-1)


def neural_prediction(train, test, seed, sets=False):
    """Return one prediction per test row. Supply an eligible monthly split."""
    cols = PROC + ([] if sets else SUMMARY) + ["history"]
    scaler = StandardScaler().fit(train[cols])
    graphs = prepare_graphs(train, test, False, True)
    data = [(torch.tensor(scaler.transform(frame[cols]), dtype=torch.float32),
             g["yam"].x, g["yam", "to", "process"].edge_index[1])
            for frame, g in zip((train, test), graphs)]
    torch.manual_seed(seed)
    net = DirectRegressor(len(cols), sets)
    opt = torch.optim.Adam(net.parameters(), lr=.001, weight_decay=.0001)
    y = train[TARGET].to_numpy()
    center, scale = y.mean(), y.std() or 1.
    target = torch.tensor((y - center) / scale, dtype=torch.float32)
    for _ in range(80):
        opt.zero_grad()
        loss = nn.functional.smooth_l1_loss(net(data[0]), target, beta=.25)
        if not torch.isfinite(loss):
            raise ValueError("Nonfinite training loss")
        loss.backward()
        opt.step()
    net.eval()
    with torch.no_grad():
        return net(data[1]).numpy().astype(np.float64) * scale + center
