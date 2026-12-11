"""Monthly matched residual ridge comparisons against the daily QC median (Table S25)."""
import numpy as np
import pandas as pd

from analysis.evaluation.paired_uncertainty import paired_intervals
from analysis.qc_history.production_history import daily_reference
from analysis.tabular_models.paired import MEANS, TARGET, ridge

SD = ["weight_delta_sd_mg"]
YAM = ["yam_rate_whole"]
FEATURES = {
    "means": MEANS, "sd": SD, "yam": YAM, "means_sd": MEANS + SD,
    "means_yam": MEANS + YAM, "sd_yam": SD + YAM, "all_inputs": MEANS + SD + YAM,
}
CONTRASTS = [("qc", "means"), ("qc", "sd"), ("qc", "yam"), ("means_sd", "all_inputs")]


def median_input_comparison(batches, members, qc):
    """Return aggregate MAEs, cohort sizes and paired intervals for the anchored fits.

    Pass the full QC register for one strength and the original monthly memberships.
    Dates are day-resolution pandas datetimes. Batch availability includes the 14-day lag.
    """
    frame = batches.set_index("id", verify_integrity=True).loc[members.id.unique()].copy()
    if members.empty or members[["month", "role", "id"]].isna().any().any():
        raise ValueError("Expected nonempty, complete monthly membership records")
    if (not members.role.isin(["training", "evaluation"]).all()
            or members.duplicated(["month", "id"]).any()
            or members.loc[members.role.eq("evaluation"), "id"].duplicated().any()):
        raise ValueError("Duplicated or invalid training/evaluation memberships")
    if frame.mes_production_date.isna().any() or not np.isfinite(frame[[TARGET, *FEATURES["all_inputs"]]]).all().all():
        raise ValueError("The matched cohort requires dated batches and complete inputs")
    refs = daily_reference(frame.mes_production_date, qc, statistic="median")
    frame["history"] = frame.mes_production_date.map(refs.set_index("mes_production_date").history)
    errors = {"zero": [], "fitted": []}
    sizes = []
    for month, split in members.groupby("month", sort=True):
        train = frame.loc[split.loc[split.role.eq("training"), "id"]]
        test = frame.loc[split.loc[split.role.eq("evaluation"), "id"]]
        cutoff = pd.Timestamp(month + "-01")
        if (len(train) < 60 or len(test) < 20 or not train.available.lt(cutoff).all()
                or not train.mes_production_date.lt(cutoff).all()
                or not test.mes_production_date.dt.strftime("%Y-%m").eq(month).all()):
            raise ValueError(f"Invalid monthly split at {month}")
        sizes.append((month, len(train), len(test)))
        offset = (train[TARGET] - train.history).mean()
        fits = {name: ridge(train, test, columns)[0] for name, columns in FEATURES.items()}
        for setting, blocks in errors.items():
            # Training-centered predictors make the slopes identical in the two fits.
            shift = offset if setting == "zero" else 0.0
            pred = pd.DataFrame({"qc": test.history, "intercept": test.history + offset - shift})
            for name, values in fits.items():
                pred[name] = values - shift
            blocks.append(pred.sub(test[TARGET], axis=0).abs())
    reports = []
    for setting, blocks in errors.items():
        loss = pd.concat(blocks, verify_integrity=True)
        dates = frame.loc[loss.index, "mes_production_date"]
        mae = loss.groupby(dates.dt.strftime("%Y-%m")).mean()
        mae.loc["pooled"] = loss.mean()
        mae["yam_gain_given_means_sd"] = mae.means_sd - mae.all_inputs
        reports.append(mae.rename_axis("period").reset_index().assign(intercept_setting=setting))
        if setting == "zero":
            intervals = paired_intervals(dates, loss, CONTRASTS)
    return (pd.concat(reports, ignore_index=True),
            pd.DataFrame(sizes, columns=["month", "training", "evaluation"]), intervals)
