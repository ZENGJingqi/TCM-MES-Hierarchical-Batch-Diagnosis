"""Separate recorded yam rates from historical mean fills before linking lots."""
import argparse
from pathlib import Path

import numpy as np
import pandas as pd


def historical_fills(register):
    """Check paired blanks in the pre-fill register against the later export.

    Each row represents one yam lot in the historical register. Equality to
    the mean alone is never grounds for removing a measurement.
    """
    if register.lot.isna().any() or register.lot.duplicated().any() or register.empty:
        raise ValueError("Expected one record per historical yam lot")
    before = register[["discard_kg", "rate_pct"]].to_numpy(dtype=float)
    after = register[["export_kg", "export_rate_pct"]].to_numpy(dtype=float)
    blank = np.isnan(before)
    if (blank[:, 0] != blank[:, 1]).any() or blank.all() or np.isinf(before).any():
        raise ValueError("Check incomplete mass/rate pairs or absent reference values")
    missing = blank[:, 0]
    expected = before.copy()
    expected[missing] = before[~missing].mean(axis=0)
    if not np.allclose(expected, after, rtol=0, atol=1e-10):
        raise ValueError("Observed entries changed or missing pairs do not match both column means")
    return set(register.loc[missing, "lot"])


def summarize(batches, links, lots, register):
    """Inputs are for one strength. Use typed keys, then count each link once."""
    if batches.id.isna().any() or not batches.id.is_unique or batches.mes_production_date.isna().any():
        raise ValueError("Require unique finished batches with production dates")
    key = ["material", "lot"]
    for frame in (links, lots):
        if frame[key].isna().any().any() or not frame.material.isin(["yam", "extract", "chenpi"]).all():
            raise ValueError("Missing lot key or unknown material")
    if lots.duplicated(key).any() or not links.id.isin(batches.id).all():
        raise ValueError("Duplicate material measurement or unknown finished batch")
    filled = historical_fills(register)
    exported = lots.loc[lots.material.eq("yam")].set_index("lot").value
    if not np.allclose(exported.reindex(register.lot), register.export_rate_pct, atol=1e-10, rtol=0):
        raise ValueError("Yam measurements disagree with the historical export")
    edges = links[["id", *key]].drop_duplicates().merge(
        lots[key + ["value"]], on=key, how="left", validate="many_to_one")
    imputed = edges.material.eq("yam") & edges.lot.isin(filled)
    affected = edges.loc[imputed, "id"]
    observed = edges.loc[~imputed & edges.value.notna()].copy()
    if not np.isfinite(observed.value).all():
        raise ValueError("Nonfinite measurement")
    yam = observed.loc[observed.material.eq("yam"), ["id", "lot", "value"]]
    rates = batches[["id"]].set_index("id")
    rates["yam_rate"] = yam.groupby("id").value.mean()
    rates["had_fill"] = rates.index.isin(affected).astype(int)
    if rates.loc[rates.had_fill.eq(1), "yam_rate"].notna().any():
        raise ValueError("Mixed recorded and filled lots require a separate analysis rule")

    population = batches.set_index("id").mes_production_date.dt.strftime("%Y-%m")
    monthly = population.value_counts().sort_index().rename("n").to_frame()
    monthly.index.name = "month"
    coverage = []
    matched = {}
    for name in ("extract", "chenpi", "yam"):
        part = observed.loc[observed.material.eq(name)]
        matched[name] = set(part.id)
        shared = part.loc[part.id.duplicated(keep=False), "lot"].nunique()
        monthly[name] = population[population.index.isin(matched[name])].value_counts().reindex(
            monthly.index, fill_value=0)
        coverage.append(dict(material=name, batches=len(matched[name]), lots=part.lot.nunique(),
                             shared_lots=shared, links=len(part)))
    summary = dict(batches=len(batches), filled_lots=len(filled),
                   linked_filled_lots=edges.loc[imputed, "lot"].nunique(),
                   filled_links=int(imputed.sum()), affected_batches=affected.nunique(),
                   yam_and_extract=len(matched["yam"] & matched["extract"]))
    return {"batch_rates": rates.reset_index(), "yam_links": yam,
            "coverage": pd.DataFrame(coverage), "monthly": monthly.reset_index(),
            "screen": pd.DataFrame([summary])}


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    for name in ("batches", "links", "lots", "register", "output"):
        parser.add_argument(name, type=Path)
    args = parser.parse_args()
    tables = [pd.read_csv(f, dtype={"id": str, "lot": str}, float_precision="round_trip")
              for f in (args.batches, args.links, args.lots, args.register)]
    tables[0]["mes_production_date"] = pd.to_datetime(tables[0].mes_production_date)
    result = summarize(*tables)
    args.output.mkdir(parents=True, exist_ok=False)
    for name, frame in result.items():
        frame.to_csv(args.output / (name + ".csv"), index=False, mode="x")


if __name__ == "__main__":
    main()
