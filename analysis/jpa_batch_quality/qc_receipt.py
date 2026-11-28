"""Replay each strength from audited receipt-level QC observations."""
import argparse
import csv
import sqlite3
from collections import defaultdict
from datetime import date, timedelta
from functools import lru_cache
from pathlib import Path
from statistics import mean

START = date(2026, 1, 1)
STOP = date(2026, 7, 31)


def evaluate(spec, observations, scenario, last_cut=False):
    grouped = defaultdict(list)
    for key, day, value in observations:
        grouped[key].append((date.fromisoformat(day), float(value)))
    batches = [(key, min(x[0] for x in obs), max(x[0] for x in obs),
                mean(x[1] for x in obs), len(obs)) for key, obs in sorted(grouped.items())]
    members = []

    @lru_cache(None)
    def predict(cut):
        history = [b for b in batches if cut-timedelta(days=74) <= b[2] < cut-timedelta(days=14)]
        assert history
        value = mean(b[3] for b in history)
        members.append(dict(规格=spec, 截点=cut, 历史批数=len(history), 历史均值=value,
                            历史批号="|".join(b[0] for b in history)))
        return value, len(history)

    rows = []
    for key, first, last, value, n in batches:
        cut = last if last_cut else first
        if not START <= cut <= STOP:
            continue
        fixed = date(2026, (cut.month-1)//2*2+1, 1)
        f, nf = predict(fixed)
        d, nd = predict(cut)
        rows.append(dict(规格=spec, 批号=key, 首次接样=first, 末次接样=last, 评价日=cut,
                         月=cut.strftime("%Y-%m"), 固定截点=fixed, QC条数=n, 批均崩解=value,
                         固定历史批数=nf, 逐日历史批数=nd, 固定预测=f, 逐日预测=d,
                         固定绝对误差=abs(f-value), 逐日绝对误差=abs(d-value)))
    scopes = {m:[r for r in rows if r["月"] == m] for m in sorted({r["月"] for r in rows})}
    for m in (1,3,5,7):
        scopes[f"原窗{(m+1)//2}"] = [r for r in rows if r["固定截点"].month == m]
    scopes["全期"] = rows
    scopes["去首窗"] = [r for r in rows if r["评价日"].month >= 3]
    metrics = []
    for scope, group in scopes.items():
        f = mean(r["固定绝对误差"] for r in group)
        d = mean(r["逐日绝对误差"] for r in group)
        metrics.append(dict(情景=scenario, 规格=spec, 范围=scope, 批数=len(group),
                            固定MAE_min=f, 逐日MAE_min=d, 改善_min=f-d))
    return rows, members, metrics


def verify_sql(observations, rows):
    # 独立从原始行按规格内批号分组，日期按SQLite历法处理。
    db = sqlite3.connect(":memory:")
    db.execute("create table qc(batch text,day text,y real)")
    db.executemany("insert into qc values(?,?,?)", observations)
    db.execute("create table b as select batch,min(day) first,max(day) last,avg(y) y from qc group by batch")
    eligible = db.execute("select batch,first,last,y from b where first between ? and ?", (START.isoformat(), STOP.isoformat())).fetchall()
    assert {r["批号"]:(str(r["首次接样"]),str(r["末次接样"]),r["批均崩解"]) for r in rows} == {k:(a,b,y) for k,a,b,y in eligible}
    @lru_cache(None)
    def check(cut):
        return db.execute("select count(*),avg(y) from b where date(last,'+14 days')>=date(?,'-60 days') and date(last,'+14 days')<?", (cut,cut)).fetchone()
    for r in rows:
        for tag, field in (("固定","固定截点"),("逐日","评价日")):
            n, y = check(str(r[field]))
            assert n == r[tag+"历史批数"] and abs(y-r[tag+"预测"]) < 1e-12
    db.close()


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("observations", type=Path)
    parser.add_argument("aggregate_output", type=Path)
    args = parser.parse_args()
    by_strength = defaultdict(list)
    with args.observations.open(encoding="utf-8-sig", newline="") as src:
        for row in csv.DictReader(src):
            by_strength[row["strength"]].append(
                (row["batch"], row["receipt_date"], float(row["disintegration_min"])))
    metrics = []
    for strength, observations in by_strength.items():
        rows, _, summary = evaluate(strength, observations, "first_receipt")
        verify_sql(observations, rows)
        metrics.extend(summary)
    if not metrics:
        parser.error("No eligible QC observations")
    with args.aggregate_output.open("x", encoding="utf-8", newline="") as dst:
        writer = csv.DictWriter(dst, fieldnames=list(metrics[0]))
        writer.writeheader()
        writer.writerows(metrics)
