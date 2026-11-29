"""Matched monthly comparisons on audited, user-supplied production-date cohorts."""
import argparse
import json
from pathlib import Path

import numpy as np
import pandas as pd
from threadpoolctl import threadpool_limits

from paired import PROC, TARGET, original_rate_comparison, predictions, stage_comparison


def inputs(batches, members, mode="paired"):
    frame = pd.read_csv(batches, dtype={"id": str}, parse_dates=[
        "mes_production_date", "available", "max_assumed_available"])
    frame = frame.set_index("id", drop=False)
    if frame.index.hasnans or not frame.index.is_unique:
        raise ValueError("Each batch must have a unique, nonmissing id")
    if mode in ("direct", "residual"):
        frame["rates"] = frame["rates"].map(lambda value: sorted(json.loads(value)))
        frame["source_n"] = frame.rates.map(len)
        if not frame.source_n.between(1, 3).all():
            raise ValueError("The study contract requires one to three verified source rates per batch")
        frame["source_min"] = frame.rates.map(min)
        frame["source_max"] = frame.rates.map(max)
        np.testing.assert_allclose(frame.rates.map(np.mean), frame.yam_rate_whole, atol=1e-12, rtol=0)
    if not frame.max_assumed_available.lt(frame.mes_production_date).all():
        raise ValueError("The QC reference includes ineligible information")
    roles = pd.read_csv(members, dtype={"id": str, "month": str})
    if (not roles.role.isin(["training", "evaluation"]).all()
            or roles.duplicated(["id", "month"]).any()
            or roles.loc[roles.role.eq("evaluation"), "id"].duplicated().any()):
        raise ValueError("Invalid or overlapping monthly memberships")
    return frame, roles


def fitted_models(train, test, mode):
    import torch
    from sklearn.ensemble import ExtraTreesRegressor, RandomForestRegressor, HistGradientBoostingRegressor
    from sklearn.linear_model import Ridge
    from sklearn.preprocessing import StandardScaler
    from graph import SEEDS, SUMMARY, fit_graph, prepare_graphs
    from paired import ridge

    torch.set_num_threads(1)
    torch.use_deterministic_algorithms(True)
    direct = mode == "direct"
    cols = PROC + SUMMARY
    y = train[TARGET].to_numpy() if direct else (train[TARGET] - train.history).to_numpy()
    offset = 0 if direct else test.history.to_numpy()
    if direct:
        cols = cols + ["history"]
        scaler = StandardScaler().fit(train[cols])
        x, xt = scaler.transform(train[cols]), scaler.transform(test[cols])
        qc_scale = StandardScaler().fit(train[["history"]])
        yield "ridge_direct", 0, Ridge(alpha=.1*len(train)).fit(x, y).predict(xt)
    else:
        x, xt = train[cols], test[cols]
        yield "ridge_sources", 0, ridge(train, test, cols)[0]
        hist = HistGradientBoostingRegressor(max_iter=80, max_leaf_nodes=7, min_samples_leaf=12,
                                             learning_rate=.05, early_stopping=False, random_state=7)
        yield "hist_gradient_boosting", 0, offset + hist.fit(x, y).predict(xt)
    for seed in SEEDS:
        estimators = [ExtraTreesRegressor] if direct else [ExtraTreesRegressor, RandomForestRegressor]
        for cls in estimators:
            trees = cls(n_estimators=160, min_samples_leaf=6, max_features=1.0, n_jobs=1, random_state=seed)
            yield cls.__name__, seed, offset + trees.fit(x, y).predict(xt)
    for visible in (False, True):
        for seed in SEEDS:
            initial = None
            for connected in (True, False):
                graphs = prepare_graphs(train, test, visible, connected)
                if direct:
                    for g, frame in zip(graphs, (train, test)):
                        qc = torch.tensor(qc_scale.transform(frame[["history"]]), dtype=torch.float32)
                        g["product"].x = torch.cat([g["product"].x, qc], dim=1) if visible else qc
                points, start = fit_graph(graphs, y, seed)
                if initial is not None and initial != start:
                    raise ValueError("Paired graph fits began with different weights")
                initial = start
                label = "pc_cgat" + ("_visible" if visible else "_edge_only") + ("_linked" if connected else "_cut")
                yield label, seed, offset + points[80]


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("batches", type=Path)
    parser.add_argument("members", type=Path)
    parser.add_argument("output", type=Path, help="New CSV of aggregate MAE by month/model/seed")
    comparisons = {"stages": stage_comparison, "original": original_rate_comparison,
                   "paired": predictions}
    parser.add_argument("--mode", choices=[*comparisons, "residual", "direct"], default="paired")
    args = parser.parse_args()
    data, roles = inputs(args.batches, args.members, args.mode)
    results = []
    for month, group in roles.groupby("month", sort=True):
        cutoff = pd.Timestamp(month + "-01")
        train, test = (data.loc[group.loc[group.role.eq(r), "id"]] for r in ("training", "evaluation"))
        if (len(train) < 60 or len(test) < 20 or not train.available.lt(cutoff).all()
                or not train.mes_production_date.lt(cutoff).all()
                or not test.mes_production_date.dt.strftime("%Y-%m").eq(month).all()):
            raise ValueError(f"Invalid temporal split at {month}")
        if args.mode in comparisons:
            compare = comparisons[args.mode]
            models = ((name, 0, v) for name, v in compare(train, test).items())
        else:
            from itertools import chain
            models = chain([("QC", 0, test.history)], fitted_models(train, test, args.mode))
        for label, seed, values in models:
            loss = np.abs(np.asarray(values) - test[TARGET].to_numpy())
            if loss.shape != (len(test),) or not np.isfinite(loss).all():
                raise ValueError("Invalid prediction vector")
            results.append(dict(month=month, model=label, seed=seed, n=len(test), mae_min=loss.mean()))
    pd.DataFrame(results).to_csv(args.output, index=False, mode="x")


if __name__ == "__main__":
    with threadpool_limits(limits=1):
        main()
