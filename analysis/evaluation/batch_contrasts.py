"""Post hoc direct-prediction comparisons by production day and yam lot count."""
import argparse
from pathlib import Path

import numpy as np
import pandas as pd

MODELS = ("QC", "ridge_direct", "ExtraTreesRegressor", "pc_cgat_edge_only_linked",
          "pc_cgat_edge_only_cut", "pc_cgat_visible_linked", "pc_cgat_visible_cut")
COLUMNS = ("id", "mes_production_date", "source_n", "outcome", "model", "seed", "prediction")


def validate(frame):
    """Require complete, paired predictions before forming any subgroups."""
    data = frame.loc[:, list(COLUMNS)].copy()
    data["mes_production_date"] = pd.to_datetime(data.mes_production_date).dt.normalize()
    if data.isna().any().any() or not np.isfinite(data[["outcome", "prediction"]]).all().all():
        raise ValueError("Missing or non-finite values")
    if not data.source_n.isin([1, 2]).all() or set(data.model) != set(MODELS):
        raise ValueError("Expected one or two lots and all direct model configurations")
    if data.duplicated(["id", "model", "seed"]).any():
        raise ValueError("Duplicate batch prediction for a model and seed")
    meta = data[["id", "mes_production_date", "source_n", "outcome"]].drop_duplicates()
    if not meta.id.is_unique:
        raise ValueError("Batch metadata differ across predictions")
    runs = data.groupby(["model", "seed"]).size()
    if not runs.eq(len(meta)).all():
        raise ValueError("Models and seeds must cover identical batches")
    seeds = set(runs.loc[MODELS[2]].index)
    for model in MODELS:
        if set(runs.loc[model].index) != ({0} if model in MODELS[:2] else seeds):
            raise ValueError("Unpaired seeds")
    qc = data[data.model == "QC"]
    if qc.groupby("mes_production_date").prediction.nunique().gt(1).any():
        raise ValueError("The daily QC reference must be constant within a day")
    return data


def day_scores(observed, predicted):
    """One row per batch, one prediction column per model and seed."""
    i, j = np.triu_indices(len(observed), k=1)
    different = observed[i] != observed[j]
    i, j = i[different], j[different]
    direction = np.sign(observed[i] - observed[j])[:, None]
    return (1 + direction * np.sign(predicted[i] - predicted[j])) / 2


def same_day(data, period):
    wide = data[data.model.isin(MODELS[:4])].pivot(
        index="id", columns=["model", "seed"], values="prediction")
    meta = data[data.model == "QC"].set_index("id")
    scores = []
    for _, day in meta.groupby("mes_production_date"):
        values = day_scores(day.outcome.to_numpy(), wide.loc[day.index].to_numpy())
        if len(values):
            scores.append(values)
    if not scores:
        return []
    rows = []
    for unit, values in [("Pair", np.vstack(scores)), ("Day", np.vstack([x.mean(0) for x in scores]))]:
        # Average scores across seeds, never the raw predictions.
        means = pd.Series(values.mean(0), index=wide.columns).groupby(level="model").mean()
        row = dict(period=period, weight=unit, days=len(scores), pairs=sum(map(len, scores)))
        row.update({m: means[m] for m in MODELS[:4]})
        rows.append(row)
    return rows


def lot_contrasts(data, period):
    rows = []
    for count, group in data.groupby("source_n"):
        error = (group.prediction - group.outcome).abs()
        mae = error.groupby([group.model, group.seed]).mean().groupby(level="model").mean()
        row = dict(lots=count, period=period, batches=group.id.nunique())
        row.update({m: mae[m] for m in MODELS})
        row["edge_gain_min"] = mae["pc_cgat_visible_cut"] - mae["pc_cgat_visible_linked"]
        rows.append(row)
    return rows


def summarize(frame):
    data = validate(frame)
    ranking, lots = [], []
    for period, part in data.groupby(data.mes_production_date.dt.strftime("%Y-%m")):
        ranking.extend(same_day(part, period))
        lots.extend(lot_contrasts(part, period))
    ranking.extend(same_day(data, "Pooled"))
    lots.extend(lot_contrasts(data, "Pooled"))
    if not ranking:
        raise ValueError("No day contains batches with different outcomes")
    return pd.DataFrame(ranking), pd.DataFrame(lots).sort_values(["lots", "period"])


def write_tables(frame, directory):
    ranking, lots = summarize(frame)
    directory.mkdir(parents=True, exist_ok=False)
    ranking.to_csv(directory / "same_day.csv", index=False)
    lots.to_csv(directory / "lot_count.csv", index=False)


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("predictions", type=Path)
    parser.add_argument("directory", type=Path, help="New directory for aggregate results")
    args = parser.parse_args()
    write_tables(pd.read_csv(args.predictions, dtype={"id": str}), args.directory)
