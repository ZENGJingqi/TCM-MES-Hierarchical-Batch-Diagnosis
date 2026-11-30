"""Past-only calibration of previously saved monthly evaluation predictions."""
import hashlib
import numpy as np
import pandas as pd

TARGET = "disintegration_time_min"
MIN_CALIBRATION = 30
NOMINAL_PERCENT = 90
RECENT_DAYS = 60


def member_digest(ids):
    return hashlib.sha256("\n".join(sorted(ids)).encode("utf-8")).hexdigest()


def past_intervals(pred, configurations):
    interval_frames, audit, calibration_rows = [], [], []
    for month, test in pred.groupby("MES_month", sort=True):
        cutoff = test.score_fit_cutoff.iloc[0]
        prior = pred.loc[pred.mes_production_date.lt(cutoff) & pred.available.lt(cutoff)]
        recent = prior.loc[prior.available.ge(cutoff - pd.Timedelta(days=RECENT_DAYS))]
        selected = recent if len(recent) >= MIN_CALIBRATION else prior
        n = len(selected)
        order = (NOMINAL_PERCENT * (n + 1) + 99) // 100
        estimable = n >= MIN_CALIBRATION and order <= n
        method = ("recent60" if len(recent) >= MIN_CALIBRATION else "all_past") if estimable else "unavailable"
        assert set(selected.id).isdisjoint(test.id)
        assert selected.score_fit_cutoff.lt(cutoff).all() and selected.available.lt(cutoff).all()
        calib = selected[["id", "score_fit_cutoff", "mes_production_date", "available"]].copy()
        calib.insert(0, "interval_month", month)
        for config in configurations:
            score = (selected[f"pred_{config}"] - selected[TARGET]).abs()
            calib[f"absolute_error_{config}"] = score
            half_width = float(np.sort(score)[order - 1]) if estimable else np.nan
            audit.append(dict(MES_month=month, cutoff=cutoff, configuration=config, rule=method,
                              evaluation_n=len(test), past_n=len(prior), recent60_n=len(recent),
                              calibration_n=n, order_index=order if estimable else np.nan,
                              half_width_min=half_width, member_sha256=member_digest(selected.id),
                              earliest_production=selected.mes_production_date.min(),
                              latest_production=selected.mes_production_date.max(),
                              latest_assumed_available=selected.available.max(),
                              latest_historical_fit_cutoff=selected.score_fit_cutoff.max()))
            center = test[f"pred_{config}"]
            y = test[TARGET]
            lower, upper = center - half_width, center + half_width
            below = y.lt(lower) if estimable else np.nan
            above = y.gt(upper) if estimable else np.nan
            covered = (y.ge(lower) & y.le(upper)) if estimable else np.nan
            interval_frames.append(pd.DataFrame(dict(
                id=test.id, MES_month=month, configuration=config, observed_min=y, point_min=center,
                lower_min=lower, upper_min=upper, width_min=2 * half_width,
                covered=covered, observed_below_interval=below, observed_above_interval=above)))
        calibration_rows.append(calib)
    return (pd.concat(interval_frames, ignore_index=True), pd.DataFrame(audit),
            pd.concat(calibration_rows, ignore_index=True))
