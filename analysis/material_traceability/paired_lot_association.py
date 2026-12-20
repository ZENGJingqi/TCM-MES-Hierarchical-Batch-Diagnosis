"""Table S20: paired, month-adjusted associations on the same verified yam lots."""
import argparse
from pathlib import Path

import numpy as np
import pandas as pd
from scipy.stats import rankdata


def _statistics(rates, observed, expected):
    """Residualize midranks on the monthly background, including an intercept."""
    ranks = rankdata(np.vstack([rates, observed, expected]), axis=1)
    ranks -= ranks.mean(axis=1, keepdims=True)
    z = ranks[-1]
    if not z.any():
        raise ValueError("Constant monthly background in a draw")
    res = ranks[:-1] - np.outer((ranks[:-1] @ z) / (z @ z), z)
    norms = np.linalg.norm(res, axis=1)
    if np.any(norms < 1e-12):
        raise ValueError("Undefined partial correlation in a draw")
    res /= norms[:, None]
    original, verified, rounded = res[:-1] @ res[-1]
    return [original, verified, verified - original, rounded, rounded - original]


def _estimate(rates, flag, month, lot, batch, draws, seed):
    """Sample whole batches within months, keeping each batch's links together."""
    n = rates.shape[1]
    groups = [np.flatnonzero(month == m) for m in np.unique(month[batch])]
    sizes = np.bincount(month)
    if min(map(len, groups)) < 2:
        raise ValueError("Need other batches in each contributing month")

    def aggregate(weights):
        # Exclude one focal copy from the monthly background of each sampled copy.
        events = np.bincount(month, weights * flag)
        other = (events[month[batch]] - flag[batch]) / (sizes[month[batch]] - 1)
        w = weights[batch]
        totals = np.bincount(lot, w, minlength=n)
        divisor = np.maximum(totals, 1)
        observed = np.bincount(lot, w * flag[batch], minlength=n) / divisor
        expected = np.bincount(lot, w * other, minlength=n) / divisor
        # Remove floating-point summation noise before assigning tied ranks.
        return totals > 0, observed, expected.round(13)

    base = aggregate(np.ones(len(month)))
    if not base[0].all():
        raise ValueError("Both analyses must cover the same set of verified lots")
    result = pd.DataFrame({
        "measure": ["original", "verified", "verified_minus_original",
                    "verified_4dp", "verified_4dp_minus_original"],
        "estimate": _statistics(rates, *base[1:]),
    })
    rng = np.random.default_rng(seed)
    for scheme in ("lot", "joint"):
        samples = np.empty((draws, len(result)))
        for i in range(draws):
            if scheme == "joint":
                w = np.ones(len(month))
                for ids in groups:
                    k = len(ids)
                    w[ids] = np.bincount(rng.integers(0, k, k), minlength=k)
                present, obs, exp = aggregate(w)
            else:
                present, obs, exp = base
            selected = rng.integers(0, n, n)
            # A lot without sampled links contributes to neither rate definition.
            keep = selected[present[selected]]
            samples[i] = _statistics(rates[:, keep], obs[keep], exp[keep])
        result[scheme + "_low"], result[scheme + "_high"] = np.quantile(
            samples, [.025, .975], axis=0)
    return result


def compare(batches, links, verified, complete, draws=10000, seed=20261220):
    """Use all finished batches for background, even in the complete-input subset."""
    meta = batches.set_index("id").sort_index()
    dates = pd.to_datetime(meta.mes_production_date)
    if (meta.empty or meta.index.hasnans or not meta.index.is_unique or dates.isna().any()
            or not meta.disintegration_issue.isin([0, 1]).all()):
        raise ValueError("Provide unique dated batches with binary QC flags")
    if (links[["id", "lot"]].isna().any().any() or links.duplicated(["id", "lot"]).any()
            or not links.id.isin(meta.index).all() or verified.lot.isna().any()
            or not verified.lot.is_unique or links.groupby("lot").value.nunique().gt(1).any()):
        raise ValueError("Check lot keys, repeated rates and batch-to-lot links")
    for values in (links.value, verified.verified_rate_pct):
        if values.isna().any() or not values.between(0, 100).all():
            raise ValueError("Use recorded and verified percentages without fills")
    edges = links.merge(verified[["lot", "verified_rate_pct"]], on="lot", validate="m:1")
    if (edges.empty or complete.empty or not complete.id.is_unique
            or not complete.id.isin(edges.id).all()
            or not links.loc[links.id.isin(complete.id), "lot"].isin(verified.lot).all()):
        raise ValueError("Complete inputs require verified links for every contributing lot")
    pairs = edges.drop_duplicates("lot").set_index("lot").sort_index()
    original = pairs.value.to_numpy(float)
    checked = pairs.verified_rate_pct.to_numpy(float)
    rates = np.vstack([original, checked, checked.round(4)])
    month = pd.factorize(dates.dt.to_period("M"), sort=True)[0]
    flag = meta.disintegration_issue.to_numpy(float)
    counts, estimates = [], []
    for scope, subset in [("linked", edges), ("complete", edges[edges.id.isin(complete.id)])]:
        subset = subset.sort_values(["id", "lot"])
        lot = pairs.index.get_indexer(subset.lot)
        batch = meta.index.get_indexer(subset.id)
        counts.append(dict(scope=scope, lots=len(pairs),
                           changed=int((np.abs(checked - original) > .00005).sum()),
                           batches=subset.id.nunique(), links=len(batch),
                           months=len(np.unique(month[batch])), threshold_min=10))
        frame = _estimate(rates, flag, month, lot, batch, draws, seed)
        estimates.append(frame.assign(scope=scope))
    return {"coverage": pd.DataFrame(counts), "associations": pd.concat(estimates, ignore_index=True)}


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    for key in ("batches", "links", "verified", "complete", "output"):
        parser.add_argument(key, type=Path)
    args = parser.parse_args()
    tables = [pd.read_csv(f, dtype={"id": str, "lot": str}, float_precision="round_trip")
              for f in (args.batches, args.links, args.verified, args.complete)]
    results = compare(*tables)
    args.output.mkdir(parents=True, exist_ok=False)
    for name, frame in results.items():
        frame.to_csv(args.output / (name + ".csv"), index=False, mode="x")


if __name__ == "__main__":
    main()
