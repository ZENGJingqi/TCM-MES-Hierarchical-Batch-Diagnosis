"""Table S21: whole-minute predictions and paired weekly MAE comparisons."""
import argparse
from pathlib import Path

import numpy as np
import pandas as pd

from .paired_uncertainty import paired_intervals
from .sensitivity import production_checks
from .time_gaps import _align


DIRECT = ("Ridge regression", "Extra trees", "MLP", "Deep Sets", "Uniform graph", "PC-CGAT")
MEDIAN = "QC median"


def _losses(predictions, outcome):
    """Round each seed first. The observed batch value retains its precision."""
    if np.any(predictions < 0):
        raise ValueError("Whole-minute half-up rounding expects nonnegative times")
    raw = np.abs(predictions - outcome[:, None]).mean(axis=1)
    rounded = np.abs(np.floor(predictions + .5) - outcome[:, None]).mean(axis=1)
    return raw, rounded


def compare(batches, predictions, qc, draws=10000, seed=20261207):
    """Reconstruct three references, keeping the six direct models fixed."""
    meta, wide = _align(batches, predictions)
    days = meta.mes_production_date
    y = meta.outcome.to_numpy()
    history = qc.copy()
    for key in ("obs", "mes_date"):
        history[key] = pd.to_datetime(history[key]).dt.normalize()
    if not history.invalid_observation_before_production.isin([True, False]).all():
        raise ValueError("QC exclusions require a complete Boolean flag")
    history["invalid_observation_before_production"] = history.invalid_observation_before_production.astype(bool)
    daily = production_checks(history, days).set_index("mes_production_date").loc[days]
    models = {name: daily[[key]].to_numpy() for name, key in
              [(MEDIAN, "median"), ("QC mean", "mean14"), ("Exponential mean", "ew")]}
    if set(wide.columns.get_level_values("model")) != set(DIRECT):
        raise ValueError("Expected the six direct models in Table S21")
    for name in DIRECT:
        runs = wide[name]
        expected = {0} if name == "Ridge regression" else {7, 19, 43, 71, 101}
        if set(runs.columns) != expected:
            raise ValueError("Missing or unexpected seeds for " + name)
        models[name] = runs.to_numpy()

    losses, pairs = {}, []
    for name, values in models.items():
        key = name + "_rounded"
        losses[name], losses[key] = _losses(values, y)
        pairs.extend([(name, key), (key, MEDIAN)])
    graph = "PC-CGAT"
    pairs.extend((name, graph) for name in models if name != graph)
    ci = paired_intervals(days, losses, pairs, draws=draws, seed=seed)
    ci = ci.set_index(["reference", "alternative"])

    def contrast(a, b):
        return ci.loc[(a, b), ["gain", "week_low", "week_high"]].tolist()

    pooled, monthly, references, direct = [], [], [], []
    for name in models:
        key = name + "_rounded"
        pooled.append([name, losses[name].mean(), losses[key].mean(),
                       *contrast(name, key), *contrast(key, MEDIAN), len(days), days.nunique()])
        if name != graph:
            direct.append([name, *contrast(name, graph)])
    period = days.dt.strftime("%Y-%m")
    for month in sorted(period.unique()):
        ix = period.eq(month).to_numpy()
        q = daily.iloc[ix]
        med = q["median"].to_numpy()
        changed = np.floor(q.ew.to_numpy() + .5) != med
        dates = pd.DatetimeIndex(q.index[changed])
        references.append([month, len(q), q.index.nunique(), q.mean14.min(), q.mean14.max(),
                           med[0] if len(np.unique(med)) == 1 else np.nan,
                           (np.floor(q.mean14 + .5) == med).sum(), changed.sum(), dates.nunique(),
                           losses["QC mean_rounded"][ix].mean(),
                           losses["Exponential mean_rounded"][ix].mean(),
                           dates.to_period("W-SUN").nunique()])
        for name in models:
            monthly.append([name, month, losses[name][ix].mean(), losses[name + "_rounded"][ix].mean()])

    return {
        "references": pd.DataFrame(references, columns=[
            "month", "batches", "days", "mean_min", "mean_max", "constant_median",
            "mean_matches", "weighted_differences", "different_days", "rounded_mean_mae",
            "rounded_weighted_mae", "different_weeks"]),
        "pooled": pd.DataFrame(pooled, columns=[
            "model", "original", "rounded", "gain", "gain_low", "gain_high",
            "vs_median", "median_low", "median_high", "batches", "days"]),
        "monthly": pd.DataFrame(monthly, columns=["model", "month", "original", "rounded"]),
        "table2": pd.DataFrame(direct, columns=["model", "vs_graph", "week_low", "week_high"]),
    }


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    for key in ("batches", "predictions", "qc", "output"):
        parser.add_argument(key, type=Path)
    args = parser.parse_args()
    tables = [pd.read_csv(f, dtype={"id": str}, float_precision="round_trip")
              for f in (args.batches, args.predictions, args.qc)]
    results = compare(*tables)
    args.output.mkdir(parents=True, exist_ok=False)
    for name, frame in results.items():
        frame.to_csv(args.output / (name + ".csv"), index=False, mode="x")


if __name__ == "__main__":
    main()
