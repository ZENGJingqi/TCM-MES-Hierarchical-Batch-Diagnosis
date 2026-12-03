"""Historical QC replay and paired sensitivity analyses for the matched comparisons."""
import numpy as np
import pandas as pd
from sklearn.linear_model import Ridge
from sklearn.preprocessing import StandardScaler
from analysis.tabular_models.paired import PROC, TARGET, ridge


def receipt_replay(records, start, stop, delay=14):
    """One strength. Columns: batch, receipt, value. Two-month windows start in odd months."""
    x = records[["batch", "receipt", "value"]].copy()
    x["receipt"] = pd.to_datetime(x.receipt)
    if x.isna().any().any() or not np.isfinite(x.value).all():
        raise ValueError("Supply complete, audited QC observations")
    groups = x.groupby("batch").agg(first_day=("receipt", "min"),
                                    last_day=("receipt", "max"), y=("value", "mean"))
    eligible = groups.last_day + pd.Timedelta(days=delay)
    out = groups.loc[groups.first_day.between(start, stop)].copy()
    out["opening"] = out.first_day.map(lambda d: pd.Timestamp(d.year, (d.month-1)//2*2+1, 1))
    for name, dates in [("fixed", out.opening), ("daily", out.first_day)]:
        for day, ids in dates.groupby(dates).groups.items():
            h = groups.loc[(eligible < day) & (eligible >= day-pd.Timedelta(days=60)), "y"]
            if h.empty or not h.index.intersection(ids).empty:
                raise ValueError(f"Invalid history at {day}")
            out.loc[ids, [name, name+"_median", name+"_n"]] = [h.mean(), h.median(), len(h)]
    return out


def production_checks(qc, days):
    """Production reference sensitivity. Dates and eligibility fields follow production_history."""
    pool = qc.loc[~qc.invalid_observation_before_production & qc.obs.notna()
                  & np.isfinite(qc.target)]
    results = []
    for day in sorted(set(days)):
        row = {"mes_production_date": day}
        for lag in (7, 14, 21):
            age = (day-pool.obs).dt.days - lag
            eligible = (age > 0) & (pool.mes_date.isna() | (pool.mes_date < day))
            values = pool.loc[eligible & (age <= 60), "target"]
            if eligible.sum() < 30 or values.empty:
                raise ValueError("The sensitivity cohort requires populated 60-day histories")
            row[f"mean{lag}"] = values.mean()
            if lag == 14:
                row["median"] = values.median()
                row["ew"] = np.average(values, weights=2.0**(-age.loc[values.index]/14))
        results.append(row)
    return pd.DataFrame(results)


def weighted_rate(rates, powder_kg):
    """Both mappings must cover the same distinct lots. Sum repeated charges first."""
    if not rates or set(rates) != set(powder_kg):
        raise ValueError("Incomplete lot mapping")
    r = np.asarray(list(rates.values()), dtype=float)
    w = np.asarray([powder_kg[k] for k in rates], dtype=float)
    if not np.isfinite([r, w]).all() or (w <= 0).any() or (r < 0).any() or (r > 100).any():
        raise ValueError("Invalid rate or mass")
    return np.average(r, weights=w)


def matched_checks(train, test):
    """One eligible monthly split. weighted is the verified mass-weighted rate."""
    out = {}
    for key, cols in [("direct_qc", ["history"]), ("direct_proc", ["history"]+PROC)]:
        scale = StandardScaler().fit(train[cols])
        fit = Ridge(alpha=.10*len(train)).fit(scale.transform(train[cols]), train[TARGET])
        out[key] = fit.predict(scale.transform(test[cols]))
    out["mass"] = ridge(train, test, PROC+["weighted"])[0]
    return pd.DataFrame(out, index=test.index)


def omission_ranges(errors, reference, alternative):
    """One row per batch, absolute errors, month and connected source group. No refitting."""
    d = errors[reference] - errors[alternative]
    if not np.isfinite(d).all():
        raise ValueError("Unpaired errors")
    out = {"reduction": d.mean()}
    for name in ("month", "group"):
        g = errors[name]
        if g.isna().any() or g.nunique() < 2:
            raise ValueError("At least two complete groups required")
        reductions = [d[g != k].mean() for k in g.unique()]
        out[name+"_min"], out[name+"_max"] = min(reductions), max(reductions)
    return out


def centred_association(pairs, measure, outcome):
    """Pearson correlation after centring both variables within each production month."""
    x = pairs[["month", measure, outcome]].dropna()
    cols = [measure, outcome]
    centred = x[cols] - x.groupby("month")[cols].transform("mean")
    return len(x), centred[measure].corr(centred[outcome])


def prediction_range(values):
    """Counts outside the observed range are descriptive, not release decisions."""
    x = np.asarray(values, dtype=float)
    return x.min(), x.max(), int((x < 0).sum()), int((x > 13).sum())
