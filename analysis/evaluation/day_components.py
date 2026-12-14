"""Receipt-date QC comparisons (Table S3) and production-day error components (Table S8)."""
import numpy as np
import pandas as pd

from analysis.qc_history.qc_receipt import evaluate
from .paired_uncertainty import paired_intervals
from .time_gaps import _align
from .sensitivity import production_checks


def receipt_metrics(strength, observations, draws=10000):
    """Replay one audited strength, using the same eligible batches for both estimators."""
    rows, _, _ = evaluate(strength, observations, "first receipt", include_medians=True)
    if not rows:
        raise ValueError("No evaluation batches at first receipt")
    frame = pd.DataFrame(rows)
    cols = ["fixed_prediction", "daily_prediction", "fixed_median", "daily_median"]
    periods = [("Jan–Jul", frame), ("Mar–Jul", frame[frame.month >= "2026-03"])]
    output = []
    for period, group in periods + list(frame.groupby("month")):
        if group.empty:
            continue
        errors = group[cols].sub(group.observed_min, axis=0)
        errors.columns = ["Fixed mean", "Daily mean", "Fixed median", "Daily median"]
        if not np.isfinite(errors).all().all():
            raise ValueError("Expected finite QC values")
        for name, error in errors.items():
            output.append(dict(strength=strength, period=period, n=len(group), reference=name,
                               mae=error.abs().mean(), rmse=np.sqrt(error.pow(2).mean()),
                               bias=error.mean()))
        if period in ("Jan–Jul", "Mar–Jul"):
            dates = pd.to_datetime(group.evaluation_date)
            gain = errors["Daily mean"].abs() - errors["Daily median"].abs()
            output[-1]["gain"] = gain.mean()
            if dates.dt.to_period("W-SUN").nunique() >= 2:
                interval = paired_intervals(dates, errors.abs(), [("Daily mean", "Daily median")],
                                            draws=draws).iloc[0]
                output[-1].update(week_low=interval.week_low, week_high=interval.week_high)
    return pd.DataFrame(output)


def production_components(batches, predictions, qc, graph, ridge, draws=10000):
    """Return pooled and monthly losses plus pooled paired component contrasts.

    Use saved direct predictions. Each column of the error matrix is one seed.
    Daily means are repeated for each batch so days retain their observed sizes.
    """
    meta, wide = _align(batches, predictions)
    days = meta.mes_production_date
    refs = production_checks(qc, days).set_index("mes_production_date")
    if "QC" in wide and not np.allclose(wide["QC"], days.map(refs.mean14).to_numpy()[:, None],
                                        rtol=0, atol=1e-7):
        raise ValueError("Saved QC mean differs from replay")
    models = {"QC median": days.map(refs["median"]).to_frame(),
              "QC mean": days.map(refs.mean14).to_frame()}
    for name in wide.columns.get_level_values("model").unique():
        if name in models or name == "Observed":
            raise ValueError("Reserved model label")
        if name != "QC":
            models[name] = wide[name]
    if graph == ridge or not {graph, ridge} <= models.keys():
        raise ValueError("Specify distinct graph and ridge model labels")
    output = []
    losses = {}
    periods = [("Mar–Jul", meta.index), *days.groupby(days.dt.month).groups.items()]
    for period, index in periods:
        date = days.loc[index]
        y = meta.outcome.loc[index]
        errors = {"Observed": (y - y.mean()).to_frame()}
        for model, values in models.items():
            errors[model] = values.loc[index].sub(y, axis=0)
        for model, error in errors.items():
            level = error.groupby(date).transform("mean")
            daily = level.pow(2).mean(axis=1)
            within = (error - level).pow(2).mean(axis=1)
            total = error.pow(2).to_numpy().mean()
            row = dict(period=period, n=len(index), days=date.nunique(), series=model,
                       total=total, day=daily.mean(), within=within.mean())
            if model != "Observed":
                row.update(mae=error.abs().to_numpy().mean(), rmse=np.sqrt(total))
            output.append(row)
            if period == "Mar–Jul":
                losses[model + " day"] = daily
                losses[model + " within"] = within
    contrasts = [(model + suffix, graph + suffix) for model in (ridge, "QC median")
                 for suffix in (" day", " within")]
    paired = paired_intervals(days, pd.DataFrame(losses), contrasts, draws=draws)
    return pd.DataFrame(output), paired
