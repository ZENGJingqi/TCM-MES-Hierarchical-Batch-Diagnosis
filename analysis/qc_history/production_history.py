"""Production-day QC offset for the matched 0.8 g model comparisons."""
import numpy as np
import pandas as pd


def daily_reference(production_days, qc, delay_days=14, lookback_days=60, *, statistic="mean"):
    """Use the full audited register. obs and mes_date are datetime columns."""
    if statistic not in ("mean", "median"):
        raise ValueError("Expected mean or median for the daily reference")
    pool = qc.loc[~qc.invalid_observation_before_production & qc.obs.notna()
                  & np.isfinite(qc.target)].copy()
    pool["available"] = pool.obs + pd.Timedelta(days=delay_days)
    rows = []
    for day in sorted(set(production_days)):
        eligible = pool.loc[(pool.available < day) & (pool.mes_date.isna() | (pool.mes_date < day))]
        if len(eligible) < 30:
            raise ValueError("Insufficient eligible history at the production-day cutoff")
        recent = eligible.loc[eligible.available >= day - pd.Timedelta(days=lookback_days)]
        used = eligible if recent.empty else recent
        rows.append(dict(mes_production_date=day, history=used.target.agg(statistic),
                         history_n_used=len(used), max_assumed_available=used.available.max()))
    return pd.DataFrame(rows)

def fixed_and_daily(evaluation, linked_qc, delay_days=14):
    """Use the same linked QC pool at each window opening and each production day."""
    dates = evaluation["mes_production_date"]
    starts = evaluation["window_start"]
    cutoffs = pd.concat([starts, dates]).unique()
    refs = daily_reference(cutoffs, linked_qc, delay_days).set_index("mes_production_date")
    return pd.DataFrame({"fixed_prediction": starts.map(refs.history),
                         "daily_prediction": dates.map(refs.history)}, index=evaluation.index)
