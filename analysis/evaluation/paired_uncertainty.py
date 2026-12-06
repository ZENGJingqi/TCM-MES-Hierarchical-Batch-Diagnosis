"""Paired changes in MAE conditional on stored predictions (Table S19)."""
import numpy as np
import pandas as pd


def paired_intervals(dates, losses, comparisons, draws=10000, seed=20261207):
    """One row per batch. Average seed-specific absolute errors before use.
    Each comparison is a pair of column names (reference, alternative).
    Positive differences favor the alternative. All replicates weight batches
    equally within the sampled clusters, retaining their original sizes.
    """
    days = pd.DatetimeIndex(dates).normalize()
    x = pd.DataFrame(losses).reset_index(drop=True)
    if len(days) != len(x) or days.hasnans or not np.isfinite(x).all().all() or (x < 0).any().any():
        raise ValueError("Provide aligned dates and complete absolute errors")
    diff = np.column_stack([x[a] - x[b] for a, b in comparisons])
    out = pd.DataFrame(comparisons, columns=["reference", "alternative"])
    out["n"] = len(days)
    out["gain"] = diff.mean(axis=0)
    for unit, key in [("day", days), ("week", days.to_period("W-SUN"))]:
        grouped = pd.DataFrame(diff).groupby(key, sort=True)
        n = grouped.size().to_numpy()
        if len(n) < 2:
            raise ValueError("At least two observed clusters required")
        rng = np.random.default_rng(seed)
        weights = rng.multinomial(len(n), np.full(len(n), 1 / len(n)), size=draws)
        samples = (weights @ grouped.sum().to_numpy()) / (weights @ n)[:, None]
        out[unit + "s"] = len(n)
        out[unit + "_low"], out[unit + "_high"] = np.quantile(samples, [.025, .975], axis=0)
    return out
