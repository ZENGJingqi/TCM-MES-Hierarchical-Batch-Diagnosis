"""PC-CGAT regression component and the source-edge controls used in the study."""
import hashlib
import numpy as np
import torch
from sklearn.preprocessing import StandardScaler
from torch_geometric.data import Batch, HeteroData
from analysis.graph_models.model import PCCGATPhase2Model as graph_class
from analysis.tabular_models.paired import PROC

SEEDS = [7, 19, 43, 71, 101]
SUMMARY = ["yam_rate_whole", "source_min", "source_max", "source_n"]
PERMUTATIONS = [103, 211, 307, 401, 503]


def graph_batch(rows, scaled_process, scaled_summary, rate_mean, rate_sd, bypass, connected):
    data = HeteroData()
    n = len(rows)
    counts = rows.source_n.to_numpy()
    rates = np.concatenate(rows.rates.tolist())
    data["yam"].x = torch.tensor((rates[:, None] - rate_mean) / rate_sd, dtype=torch.float32)
    data["process"].x = torch.tensor(scaled_process, dtype=torch.float32)
    product = scaled_summary if bypass else np.ones((n, 1))
    data["product"].x = torch.tensor(product, dtype=torch.float32)
    for name in data.node_types:
        nodes = torch.arange(data[name].x.shape[0])
        data[name, "self", name].edge_index = torch.stack([nodes, nodes])
    index = torch.arange(n)
    data["process", "to", "product"].edge_index = torch.stack([index, index])
    edges = torch.tensor(np.stack([np.arange(len(rates)), np.repeat(np.arange(n), counts)]), dtype=torch.long)
    data["yam", "to", "process"].edge_index = edges if connected else edges[:, :0]
    return data


def prepare_graphs(train, test, bypass, connected):
    proc_scale = StandardScaler().fit(train[PROC])
    sum_scale = StandardScaler().fit(train[SUMMARY])
    rates = np.concatenate(train.rates.tolist())
    return [graph_batch(f, proc_scale.transform(f[PROC]), sum_scale.transform(f[SUMMARY]),
                        rates.mean(), rates.std() or 1., bypass, connected) for f in (train, test)]


def freeze_uniform_attention(model):
    """Fix the attention scores, retaining the learned value transformations."""
    from torch_geometric.nn import GATConv
    for layer in model.modules():
        if isinstance(layer, GATConv):
            if layer.att_edge is not None:
                raise ValueError("Edge attributes require a separate control")
            for score in (layer.att_src, layer.att_dst):
                score.requires_grad_(False).zero_()


def fit_graph(graphs, target, seed, *, uniform=False):
    train, test = graphs
    torch.manual_seed(seed)
    model = graph_class(train.metadata(), hidden_channels=32, dropout=0.1)
    model.eval()
    with torch.no_grad():
        model(train)  # materialize all lazy layers before checking paired initialization
    digest = hashlib.sha256()
    for p in model.parameters():
        digest.update(p.detach().numpy().tobytes())
    if uniform:
        freeze_uniform_attention(model)
    optimizer = torch.optim.Adam(model.parameters(), lr=.001, weight_decay=.0001)
    center, scale = target.mean(), target.std() or 1.
    y = torch.tensor((target - center) / scale, dtype=torch.float32)
    checkpoints = {}
    for epoch in range(1, 81):
        model.train()
        optimizer.zero_grad()
        output = model(train)["regression_prediction"]
        loss = torch.nn.functional.smooth_l1_loss(output, y, beta=.25)
        if not torch.isfinite(loss):
            raise ValueError("Non-finite training loss")
        loss.backward()
        optimizer.step()
        if epoch in (40, 80):
            model.eval()
            with torch.no_grad():
                def predict(graph):
                    return model(graph)["regression_prediction"].numpy().astype(float) * scale + center
                checkpoints[epoch] = (np.stack([predict(g) for g in test])
                                      if isinstance(test, list) else predict(test))
    return checkpoints, digest.hexdigest()


def exchanges(test, graph):
    variants = [graph]
    flags = []
    groups = test.reset_index(drop=True).groupby(["mes_production_date", "source_n"]).indices
    for seed in PERMUTATIONS:
        rng = np.random.default_rng(seed)
        recipient = np.arange(len(test))
        for positions in groups.values():
            if len(positions) > 1:
                order = rng.permutation(positions)
                recipient[order] = np.roll(order, 1)
        donor = np.argsort(recipient)
        assert np.array_equal(test.mes_production_date.to_numpy()[donor], test.mes_production_date)
        assert np.array_equal(test.source_n.to_numpy()[donor], test.source_n)
        changed_id = np.array([set(a.split(";")) != set(b.split(";"))
                               for a, b in zip(test.observed_ids, test.observed_ids.iloc[donor])])
        changed_rate = np.array([not np.array_equal(a, b) for a, b in zip(test.rates, test.rates.iloc[donor])])
        assert np.all(~changed_rate | changed_id)
        swapped = graph.clone()
        edges = swapped["yam", "to", "process"].edge_index
        edges[1] = torch.tensor(recipient)[edges[1]]
        variants.append(swapped)
        flags.append((changed_id, changed_rate))
    return Batch.from_data_list(variants), flags
