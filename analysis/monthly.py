"""Matched monthly comparisons on audited, user-supplied production-date cohorts."""
import argparse
import json
from pathlib import Path

import numpy as np
import pandas as pd
from threadpoolctl import threadpool_limits

from analysis.tabular_models.paired import PROC, TARGET, original_rate_comparison, predictions, stage_comparison


def inputs(batches, members, mode="paired"):
    frame = pd.read_csv(batches, dtype={"id": str, "observed_ids": str}, parse_dates=[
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


def recorded_members(frame, roles, audit):
    """Apply one eligibility rule to all four arms, leaving QC histories intact."""
    if audit.id.isna().any() or not audit.id.is_unique or not audit.had_fill.isin([0, 1]).all():
        raise ValueError("Invalid yam audit keys or flags")
    rates = audit.set_index("id")
    if not roles.id.isin(rates.index).all() or not roles.id.isin(frame.index).all():
        raise ValueError("Missing batch or rate audit for a split member")
    if rates.loc[rates.had_fill.eq(1), "yam_rate"].notna().any():
        raise ValueError("A historical fill survived the source screen")
    affected = roles.id.isin(rates.index[rates.had_fill.eq(1)])
    if (affected & roles.role.eq("evaluation")).any():
        raise ValueError("A filled rate affects evaluation; do not change the evaluation cohort")
    keep = roles.loc[~affected].copy()
    if not np.isfinite(rates.loc[keep.id, "yam_rate"]).all():
        raise ValueError("The four-way comparison requires recorded rates")
    return frame.assign(yam_rate=rates.yam_rate), keep


def original_summary(results):
    """Weight monthly errors by evaluation size, keeping training counts separate."""
    monthly = pd.DataFrame(results)
    pooled = []
    for label, part in monthly.groupby("model", sort=False):
        pooled.append(dict(month="pooled", model=label, seed=0, n=part.n.sum(),
                           mae_min=np.average(part.mae_min, weights=part.n), train_n=None))
    out = pd.concat([monthly, pd.DataFrame(pooled)], ignore_index=True)
    out["train_n"] = out.train_n.astype("Int64")
    return out


def fitted_models(train, test, mode, exchange_rows=None):
    import torch
    from sklearn.preprocessing import StandardScaler
    from analysis.graph_models.graph import SEEDS, SUMMARY, fit_graph, prepare_graphs
    from analysis.tabular_models.comparators import fit_comparators

    torch.set_num_threads(1)
    torch.use_deterministic_algorithms(True)
    direct = mode == "direct"
    cols = PROC + SUMMARY
    y = train[TARGET].to_numpy() if direct else (train[TARGET] - train.history).to_numpy()
    offset = 0 if direct else test.history.to_numpy()
    yield from fit_comparators(train, test, cols, y, offset, direct, SEEDS)
    if direct:
        qc_scale = StandardScaler().fit(train[["history"]])
    for visible in (False, True):
        for seed in SEEDS:
            initial = None
            for connected in (True, False):
                graphs = prepare_graphs(train, test, visible, connected)
                if direct:
                    for g, frame in zip(graphs, (train, test)):
                        qc = torch.tensor(qc_scale.transform(frame[["history"]]), dtype=torch.float32)
                        g["product"].x = torch.cat([g["product"].x, qc], dim=1) if visible else qc
                exchange = exchange_rows is not None and connected
                if exchange:
                    from analysis.graph_models.rewiring import variants, collect
                    expanded, flags = variants(test, graphs[1])
                    graphs = [graphs[0], expanded]
                points, start = fit_graph(graphs, y, seed)
                if initial is not None and initial != start:
                    raise ValueError("Paired graph fits began with different weights")
                initial = start
                label = "pc_cgat" + ("_visible" if visible else "_edge_only") + ("_linked" if connected else "_cut")
                if exchange:
                    original = collect(exchange_rows, test, label, seed, points[80], flags)
                    yield label, seed, original
                else:
                    yield label, seed, offset + points[80]


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("batches", type=Path)
    parser.add_argument("members", type=Path)
    parser.add_argument("output", type=Path, help="New CSV of aggregate MAE by month/model/seed")
    comparisons = {"stages": stage_comparison, "original": original_rate_comparison,
                   "paired": predictions}
    parser.add_argument("--mode", choices=[*comparisons, "residual", "direct"], default="paired")
    parser.add_argument("--yam-audit", type=Path, help="batch_rates.csv from recorded_rates (original mode only)")
    parser.add_argument("--posthoc-dir", type=Path, help="New directory for direct-model day and lot summaries")
    parser.add_argument("--rewiring-dir", type=Path, help="New directory for residual edge controls")
    args = parser.parse_args()
    if (args.mode == "original") != (args.yam_audit is not None):
        parser.error("--mode original requires --yam-audit, which is specific to this comparison")
    if args.rewiring_dir and (args.mode != "residual" or args.rewiring_dir.exists()
                              or args.rewiring_dir.resolve() == args.output.resolve()):
        parser.error("--rewiring-dir requires --mode residual and a new, separate directory")
    exchange_rows = [] if args.rewiring_dir else None
    if args.posthoc_dir and (args.mode != "direct" or args.posthoc_dir.exists()):
        parser.error("--posthoc-dir requires --mode direct and a new directory")
    direct_rows = []
    data, roles = inputs(args.batches, args.members, args.mode)
    if args.mode == "original":
        data, roles = recorded_members(data, roles, pd.read_csv(
            args.yam_audit, dtype={"id": str}, float_precision="round_trip"))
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
            models = chain([("QC", 0, test.history)], fitted_models(train, test, args.mode, exchange_rows))
        for label, seed, values in models:
            loss = np.abs(np.asarray(values) - test[TARGET].to_numpy())
            if loss.shape != (len(test),) or not np.isfinite(loss).all():
                raise ValueError("Invalid prediction vector")
            results.append(dict(month=month, model=label, seed=seed, n=len(test), mae_min=loss.mean()))
            if args.mode == "original":
                results[-1]["train_n"] = len(train)
            if args.posthoc_dir:
                direct_rows.append(test[["id", "mes_production_date", "source_n"]].assign(
                    model=label, seed=seed, outcome=test[TARGET], prediction=np.asarray(values)))
    if args.posthoc_dir:
        from analysis.evaluation.batch_contrasts import write_tables
        write_tables(pd.concat(direct_rows, ignore_index=True), args.posthoc_dir)
    summary = original_summary(results) if args.mode == "original" else pd.DataFrame(results)
    summary.to_csv(args.output, index=False, mode="x")
    if exchange_rows is not None:
        from analysis.graph_models.rewiring import write_tables
        write_tables(pd.concat(exchange_rows, ignore_index=True), args.rewiring_dir)


if __name__ == "__main__":
    with threadpool_limits(limits=1):
        main()
