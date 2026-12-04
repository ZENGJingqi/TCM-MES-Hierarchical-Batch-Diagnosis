"""Fixed-fit, date- and lot-count-matched edge perturbations for residual PC-CGAT."""
import numpy as np
import pandas as pd

from analysis.graph_models.graph import exchanges, PERMUTATIONS
from analysis.tabular_models.paired import TARGET


def variants(test, graph):
    if "observed_ids" not in test:
        raise ValueError("Provide semicolon-separated pseudonymous observed_ids")
    for ids, n in zip(test.observed_ids, test.source_n):
        parts = ids.split(";") if isinstance(ids, str) else []
        if len(parts) != n or len(set(parts)) != n or not all(x.strip() == x and x for x in parts):
            raise ValueError("Expected one distinct nonempty ID per lot")
    return exchanges(test, graph)


def collect(rows, test, model, seed, residuals, flags):
    pred = residuals.reshape(1 + len(PERMUTATIONS), len(test)) + test.history.to_numpy()
    loss = np.abs(pred - test[TARGET].to_numpy())
    if not np.isfinite(loss).all():
        raise ValueError("Nonfinite rewired predictions")
    for j, permutation in enumerate(PERMUTATIONS, 1):
        changed_id, changed_rate = flags[j - 1]
        np.testing.assert_allclose(pred[j, ~changed_rate], pred[0, ~changed_rate], atol=5e-6, rtol=0)
        rows.append(pd.DataFrame(dict(id=test.id, month=test.mes_production_date.dt.strftime("%Y-%m"),
                                      model=model, seed=seed, permutation=permutation,
                                      changed_id=changed_id, changed_rate=changed_rate,
                                      recorded=loss[0], rewired=loss[j])))
    return pred[0]


def aggregate(rows):
    detail = []
    summary = []
    blocks = [("all", rows), ("Apr-Jul", rows[rows.month.str[-2:].isin(["04", "05", "06", "07"])])]
    for scope, data in blocks + list(rows.groupby("month")):
        if data.empty:
            continue
        a = data.groupby(["model", "seed", "permutation"]).agg(
            n=("id", "size"), changed_ids=("changed_id", "sum"), changed_rates=("changed_rate", "sum"),
            recorded_mae=("recorded", "mean"), rewired_mae=("rewired", "mean")).reset_index()
        a["delta"] = a.rewired_mae - a.recorded_mae
        detail.append(a.assign(scope=scope))
        for model, z in a.groupby("model"):
            summary.append(dict(scope=scope, model=model, n=z.n.iloc[0], repeats=len(z),
                                mean_changed=z.changed_rates.mean(),
                                ever_changed=data.loc[data.changed_rate & data.model.eq(model), "id"].nunique(),
                                recorded_mae=z.recorded_mae.mean(), rewired_mae=z.rewired_mae.mean(),
                                delta=z.delta.mean(), minimum=z.delta.min(), maximum=z.delta.max()))
    return pd.concat(detail, ignore_index=True), pd.DataFrame(summary)


def write_tables(rows, directory):
    detail, summary = aggregate(rows)
    directory.mkdir(parents=True, exist_ok=False)
    detail.to_csv(directory / "replicates.csv", index=False)
    summary.to_csv(directory / "summary.csv", index=False)
