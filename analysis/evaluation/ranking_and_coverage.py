"""Summarize within-month batch ranking and past-calibrated 90% intervals."""
import argparse
from pathlib import Path

import numpy as np
import pandas as pd
from scipy.stats import kendalltau

from analysis.evaluation.reliability import NOMINAL_PERCENT, past_intervals


def summarize(intervals):
    rows = []
    for model, data in intervals.groupby("configuration", sort=False):
        monthly = list(data.groupby("MES_month", sort=True))
        ranks = {
            month: kendalltau(group.point_min, group.observed_min, variant="b").statistic
            for month, group in monthly
        }
        # Each production month has equal weight in the overall rank estimate.
        ranks["all"] = np.mean(list(ranks.values()))
        for period, group in [*monthly, ("all", data)]:
            calibrated = group.loc[group.width_min.notna()]
            n = len(calibrated)
            covered = int(calibrated.covered.sum()) if n else np.nan
            miss = ((calibrated.lower_min - calibrated.observed_min).clip(lower=0)
                    + (calibrated.observed_min - calibrated.upper_min).clip(lower=0))
            score = calibrated.width_min + 200 / (100 - NOMINAL_PERCENT) * miss
            rows.append(dict(configuration=model, scope=period, rank_n=len(group),
                             kendall_tau_b=ranks[period], interval_n=n, covered_n=covered,
                             coverage=covered / n if n else np.nan,
                             mean_width_min=calibrated.width_min.mean(), mean_interval_score_min=score.mean()))
    return pd.DataFrame(rows)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("predictions", type=Path)
    parser.add_argument("output", type=Path)
    parser.add_argument("models", nargs="+", help="Model names matching pred_<name> columns")
    args = parser.parse_args()
    data = pd.read_csv(args.predictions, dtype={"id": str, "MES_month": str},
                       parse_dates=["mes_production_date", "available", "score_fit_cutoff"])
    if data.id.isna().any() or not data.id.is_unique:
        raise ValueError("Supply one evaluation row per batch")
    if not np.isfinite(data[["disintegration_time_min", *["pred_" + m for m in args.models]]]).all().all():
        raise ValueError("Outcomes and point predictions must be finite")
    if (not data.score_fit_cutoff.eq(pd.to_datetime(data.MES_month + "-01")).all()
            or not data.mes_production_date.dt.strftime("%Y-%m").eq(data.MES_month).all()
            or not data.available.ge(data.mes_production_date).all()):
        raise ValueError("Inconsistent assessment month, production date or availability")
    intervals, _, _ = past_intervals(data, args.models)
    summarize(intervals).to_csv(args.output, index=False, mode="x")


if __name__ == "__main__":
    main()
