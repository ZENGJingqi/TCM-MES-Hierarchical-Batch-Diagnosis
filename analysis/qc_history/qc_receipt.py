"""Replay each strength from audited receipt-level QC observations."""
import argparse
import csv
from collections import defaultdict
from datetime import date, timedelta
from functools import lru_cache
from pathlib import Path
from statistics import mean, median

START = date(2026, 1, 1)
STOP = date(2026, 7, 31)


def evaluate(spec, observations, scenario, last_cut=False, *, include_medians=False):
    grouped = defaultdict(list)
    for key, day, value in observations:
        grouped[key].append((date.fromisoformat(day), float(value)))
    batches = [(key, min(x[0] for x in obs), max(x[0] for x in obs),
                mean(x[1] for x in obs), len(obs)) for key, obs in sorted(grouped.items())]
    members = []

    @lru_cache(None)
    def predict(cut):
        history = [b for b in batches if cut-timedelta(days=74) <= b[2] < cut-timedelta(days=14)]
        if not history:
            raise ValueError(f"No eligible {spec} QC history at {cut}")
        value = mean(b[3] for b in history)
        members.append(dict(strength=spec, cutoff=cut, history_n=len(history), history_mean=value,
                            history_batches="|".join(b[0] for b in history)))
        return value, len(history), median(b[3] for b in history) if include_medians else None

    rows = []
    for key, first, last, value, n in batches:
        cut = last if last_cut else first
        if not START <= cut <= STOP:
            continue
        fixed = date(2026, (cut.month-1)//2*2+1, 1)
        f, nf, fixed_median = predict(fixed)
        d, nd, daily_median = predict(cut)
        rows.append(dict(strength=spec, batch=key, first_receipt=first, last_receipt=last, evaluation_date=cut,
                         month=cut.strftime("%Y-%m"), window_start=fixed, qc_entries=n, observed_min=value,
                         fixed_history_n=nf, daily_history_n=nd, fixed_prediction=f, daily_prediction=d,
                         fixed_absolute_error=abs(f-value), daily_absolute_error=abs(d-value)))
        if include_medians:
            rows[-1].update(fixed_median=fixed_median, daily_median=daily_median)
    scopes = {m:[r for r in rows if r["month"] == m] for m in sorted({r["month"] for r in rows})}
    for m in (1,3,5,7):
        scopes[f"window_{(m+1)//2}"] = [r for r in rows if r["window_start"].month == m]
    scopes["all"] = rows
    scopes["after_first_window"] = [r for r in rows if r["evaluation_date"].month >= 3]
    metrics = []
    for scope, group in scopes.items():
        if not group:
            continue
        f = mean(r["fixed_absolute_error"] for r in group)
        d = mean(r["daily_absolute_error"] for r in group)
        metrics.append(dict(scenario=scenario, strength=spec, scope=scope, n_batches=len(group),
                            fixed_mae_min=f, daily_mae_min=d, mae_reduction_min=f-d))
    return rows, members, metrics


def calibration(rows):
    """Table S2: refit a one-predictor ridge model at each opening, within one strength."""
    if not rows:
        return []
    strength, = {r["strength"] for r in rows}
    scores = []
    errors = []
    for month in range(3, 8):
        cut = date(2026, month, 1)
        period = cut.strftime("%Y-%m")
        train = [r for r in rows if r["last_receipt"] + timedelta(days=14) < cut]
        test = [r for r in rows if r["month"] == period]
        if not test:
            continue
        if len(train) < 3:
            raise ValueError(f"Insufficient earlier receipt batches for {strength} at {cut}")
        xm = mean(r["daily_prediction"] for r in train)
        ym = mean(r["observed_min"] for r in train)
        var = sum((r["daily_prediction"] - xm)**2 for r in train)
        cross = sum((r["daily_prediction"] - xm)*(r["observed_min"] - ym) for r in train)
        slope = cross / (1.1 * var) if var else 0
        pairs = [(r["daily_absolute_error"],
                  abs(ym + slope * (r["daily_prediction"] - xm) - r["observed_min"])) for r in test]
        errors.extend(pairs)
        scores.append((period, len(train), pairs))
    if errors:
        scores.append(("Mar–Jul", None, errors))
    result = []
    for period, n_train, pairs in scores:
        daily, fitted = map(mean, zip(*pairs))
        result.append(dict(strength=strength, period=period, n=len(pairs), n_train=n_train,
                           daily=daily, calibrated=fitted, gain=daily-fitted))
    return result


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("observations", type=Path)
    parser.add_argument("aggregate_output", type=Path)
    parser.add_argument("--calibrate", action="store_true", help="Return the within-strength monthly calibration comparison (Table S2)")
    args = parser.parse_args()
    by_strength = defaultdict(list)
    with args.observations.open(encoding="utf-8-sig", newline="") as src:
        for row in csv.DictReader(src):
            by_strength[row["strength"]].append(
                (row["batch"], row["receipt_date"], float(row["disintegration_min"])))
    metrics = []
    for strength, observations in by_strength.items():
        rows, _, summary = evaluate(strength, observations, "first_receipt")
        metrics.extend(calibration(rows) if args.calibrate else summary)
    if not metrics:
        parser.error("No eligible QC observations")
    with args.aggregate_output.open("x", encoding="utf-8", newline="") as dst:
        writer = csv.DictWriter(dst, fieldnames=list(metrics[0]))
        writer.writeheader()
        writer.writerows(metrics)
