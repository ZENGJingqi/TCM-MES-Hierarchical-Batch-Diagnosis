"""Production-day QC offset for the matched 0.8 g model comparisons."""
import numpy as np
import pandas as pd


def daily_reference(production_days, qc, delay_days=14):
    """Use the full audited register. obs and mes_date are datetime columns."""
    pool = qc.loc[~qc.invalid_observation_before_production & qc.obs.notna()
                  & np.isfinite(qc.target)].copy()
    pool["available"] = pool.obs + pd.Timedelta(days=delay_days)
    rows = []
    for day in sorted(set(production_days)):
        eligible = pool.loc[(pool.available < day) & (pool.mes_date.isna() | (pool.mes_date < day))]
        if len(eligible) < 30:
            raise ValueError("Insufficient eligible history at the production-day cutoff")
        recent = eligible.loc[eligible.available >= day - pd.Timedelta(days=60)]
        used = eligible if recent.empty else recent
        rows.append(dict(mes_production_date=day, history=used.target.mean(),
                         history_n_used=len(used), max_assumed_available=used.available.max()))
    return pd.DataFrame(rows)
