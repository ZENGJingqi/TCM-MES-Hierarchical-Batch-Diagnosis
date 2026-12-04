"""Direct lot reassignment and uniform attention controls (Supplementary Table S18)."""
import argparse
from pathlib import Path

import numpy as np
import pandas as pd
import torch
from sklearn.preprocessing import StandardScaler
from threadpoolctl import threadpool_limits

from analysis.monthly import inputs
from analysis.graph_models.graph import SEEDS, PERMUTATIONS, fit_graph, prepare_graphs
from analysis.graph_models.rewiring import variants
from analysis.tabular_models.paired import TARGET


def compare_days(dates, y, recorded, reassigned, changed):
    """Return sufficient statistics per day. Tied outcomes are excluded only from ranking."""
    for date, idx in pd.Series(np.arange(len(y))).groupby(np.asarray(dates)):
        pos = idx.to_numpy()
        a, b = np.triu_indices(len(pos), 1)
        i, j = pos[a], pos[b]
        keep = y[i] != y[j]
        i, j = i[keep], j[keep]

        def score(pred):
            return ((1 + np.sign(pred[i] - pred[j]) * np.sign(y[i] - y[j])) / 2).sum()

        yield dict(day=date, n=len(pos), active=changed[pos].sum(), pairs=len(i),
                   affected=(changed[i] | changed[j]).sum(),
                   error=np.abs(recorded[pos] - y[pos]).sum(),
                   swapped=np.abs(reassigned[pos] - y[pos]).sum(),
                   wins=score(recorded), swapped_wins=score(reassigned))


def evaluate(data, roles):
    torch.set_num_threads(1)
    torch.use_deterministic_algorithms(True)
    for month, group in roles.groupby("month"):
        cutoff = pd.Timestamp(month + "-01")
        train, test = (data.loc[group.loc[group.role.eq(role), "id"]]
                       for role in ("training", "evaluation"))
        if (len(train) < 60 or len(test) < 20 or not train.available.lt(cutoff).all()
                or not train.mes_production_date.lt(cutoff).all()
                or not test.mes_production_date.dt.strftime("%Y-%m").eq(month).all()):
            raise ValueError(f"Invalid temporal split at {month}")
        scale = StandardScaler().fit(train[["history"]])
        y = test[TARGET].to_numpy()
        for visible in (False, True):
            tr, te = prepare_graphs(train, test, visible, True)
            for graph, frame in ((tr, train), (te, test)):
                qc = torch.tensor(scale.transform(frame[["history"]]), dtype=torch.float32)
                graph["product"].x = torch.cat([graph["product"].x, qc], dim=1) if visible else qc
            batch, flags = variants(test, te)
            graphs = batch.to_data_list()
            for seed in SEEDS:
                initial = None
                for uniform in (False, True):
                    label = ("Mean" if uniform else "Graph") + ("_visible" if visible else "")
                    points, digest = fit_graph([tr, graphs], train[TARGET].to_numpy(), seed,
                                               uniform=uniform)
                    if initial is not None and initial != digest:
                        raise ValueError("Mismatched initialization")
                    initial = digest
                    original = points[80][0]
                    for k, perm in enumerate(PERMUTATIONS, 1):
                        changed = flags[k - 1][1]
                        swapped = points[80][k]
                        np.testing.assert_allclose(original[~changed], swapped[~changed], atol=5e-6, rtol=0)
                        for row in compare_days(test.mes_production_date, y, original, swapped, changed):
                            yield dict(month=month, model=label, seed=seed, permutation=perm, **row)


def interval(num, den):
    valid = den > 0
    if not valid.any():
        return np.nan, np.nan
    a = np.column_stack([num[valid], den[valid]])
    rng = np.random.default_rng(20261204)
    totals = a[rng.integers(len(a), size=(10000, len(a)))].sum(axis=1)
    return np.quantile(totals[:, 0] / totals[:, 1], [.025, .975])


def summarize(rows):
    cols = ["n", "active", "pairs", "affected", "error", "swapped", "wins", "swapped_wins"]
    for model, block in rows.groupby("model"):
        scopes = [("all", block), ("Apr-Jul", block[block.month.str[-2:].isin(["04","05","06","07"])])]
        for scope, subset in scopes + list(block.groupby("month")):
            if subset.empty:
                continue
            daily = subset.groupby("day")[cols].mean()
            t = daily.sum()
            lo, hi = interval(daily.wins - daily.swapped_wins, daily.pairs)
            yield dict(model=model, scope=scope, n=int(t.n), active=t.active, pairs=int(t.pairs),
                       affected=t.affected, mae=t.error/t.n, swapped=t.swapped/t.n,
                       rank=t.wins/t.pairs if t.pairs else np.nan,
                       rank_swapped=t.swapped_wins/t.pairs if t.pairs else np.nan,
                       rank_low=lo, rank_high=hi)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    for name in ("batches", "members", "output"):
        parser.add_argument(name, type=Path)
    args = parser.parse_args()
    if args.output.exists():
        parser.error("Choose a new output file")
    data, roles = inputs(args.batches, args.members, "direct")
    with threadpool_limits(limits=1):
        rows = pd.DataFrame(evaluate(data, roles))
    pd.DataFrame(summarize(rows)).to_csv(args.output, index=False, mode="x")


if __name__ == "__main__":
    main()
