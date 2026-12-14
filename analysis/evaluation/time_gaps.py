"""Same-day ranking by time gap (Table S11) and paired QC comparisons (Table S7)."""
import numpy as np
import pandas as pd

from .paired_uncertainty import paired_intervals
from .sensitivity import production_checks


def _align(batches, predictions):
    meta = batches.set_index("id").copy()
    if not meta.index.is_unique:
        raise ValueError("One row required per batch")
    meta["mes_production_date"] = pd.to_datetime(meta.mes_production_date).dt.normalize()
    if (meta.empty or meta.index.hasnans or meta.mes_production_date.isna().any()
            or not np.isfinite(meta.outcome).all()):
        raise ValueError("Expected dated batches with finite outcomes")
    p = predictions[["id", "model", "seed", "prediction"]]
    if (p.empty or p.isna().any().any() or not np.isfinite(p.prediction).all()
            or set(p.id) != set(meta.index)):
        raise ValueError("Predictions must cover exactly the evaluation cohort")
    wide = p.pivot(index="id", columns=["model", "seed"], values="prediction").loc[meta.index]
    if wide.isna().any().any():
        raise ValueError("Each model and seed must cover every batch")
    return meta, wide


def gap_ranking(batches, predictions, draws=10000, seed=20261207):
    """Pair-weighted concordance. Lot IDs define subsets only; no IDs are returned."""
    meta, wide = _align(batches, predictions)
    lots = meta.observed_ids.str.split(";")
    if lots.isna().any() or not all(x and all(x) and len(x) == len(set(x)) for x in lots):
        raise ValueError("Expected distinct nonempty lot IDs separated by semicolons")
    single = lots.str.len().eq(1).to_numpy()
    keys = lots.str[0].to_numpy()
    days = meta.mes_production_date
    blocks = []
    for ix in meta.groupby("mes_production_date").indices.values():
        i, j = np.triu_indices(len(ix), 1)
        blocks.append((ix[i], ix[j]))
    left, right = np.hstack(blocks)
    y = meta.outcome.to_numpy()
    delta = y[left] - y[right]
    gap = np.abs(delta)
    same = single[left] & single[right] & (keys[left] == keys[right])
    pred = wide.to_numpy()
    signed = np.sign(pred[left] - pred[right]) * np.sign(delta[:, None])
    scores = pd.DataFrame((1 + signed) / 2, columns=wide.columns).T.groupby(
        level="model", sort=False).mean().T
    dates = days.to_numpy()[left]
    rows = []
    for cohort, keep in [("All", gap >= 0), ("Same lot", same)]:
        for label, mask in [("All gaps", gap >= 0), ("0", gap == 0), (">0", gap > 0),
                            ("1", gap == 1), ("≥2", gap >= 2),
                            ("Other nonzero", (gap > 0) & (gap < 2) & (gap != 1))]:
            use = keep & mask
            if not use.any():
                continue
            n = len(np.unique(dates[use]))
            info = [cohort, label, n, int(use.sum())]
            if label in ("All gaps", "0", "Other nonzero"):
                rows.append(info + [None] * 4)
                continue
            x = scores.loc[use]
            bounds = np.full((2, len(x.columns)), np.nan)
            if n > 1:
                # Resample whole days, preserving the number of pairs on each day.
                groups = x.groupby(dates[use], sort=True)
                rng = np.random.default_rng(seed)
                weights = rng.multinomial(n, np.full(n, 1 / n), size=draws)
                samples = (weights @ groups.sum().to_numpy()) / (weights @ groups.size().to_numpy())[:, None]
                bounds = np.quantile(samples, [.025, .975], axis=0)
            for model, value, limits in zip(x.columns, x.mean(), bounds.T):
                rows.append(info + [model, value, *limits])
    return pd.DataFrame(rows, columns=["cohort", "gap", "days", "pairs", "model",
                                       "concordance", "lower", "upper"])


def median_comparison(batches, predictions, qc, graph="pc_cgat_edge_only_linked",
                      draws=10000, seed=20261207):
    """Use the same strength-specific 60-day history for both daily estimators."""
    meta, wide = _align(batches, predictions)
    dates = meta.mes_production_date
    refs = production_checks(qc, dates).set_index("mes_production_date")
    mean = dates.map(refs.mean14)
    if "QC" in wide.columns.levels[0] and not np.allclose(
            wide["QC"].to_numpy(), mean.to_numpy()[:, None], rtol=0, atol=1e-7):
        raise ValueError("Saved QC predictions disagree with the 14-day replay")
    losses = pd.DataFrame({
        "Daily mean": (meta.outcome - mean).abs(),
        "Daily median": (meta.outcome - dates.map(refs["median"])).abs(),
        "PC-CGAT": wide[graph].sub(meta.outcome, axis=0).abs().mean(axis=1),
    })
    pairs = [("Daily mean", "Daily median"), ("PC-CGAT", "Daily median"),
             ("Daily mean", "PC-CGAT")]
    result = paired_intervals(dates, losses, pairs, draws, seed)
    for name in ["reference", "alternative"]:
        result[name + "_mae"] = result[name].map(losses.mean())
    return result
