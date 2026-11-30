"""Residual ridge and fixed-parameter correction on identical batches."""
import numpy as np

TARGET = "disintegration_time_min"
PENALTY = 0.10
MEANS = ["candidate_mean__" + k for k in (
    "compression_weight", "core_weight", "coated_weight",
    "compression_hardness", "coated_hardness")]
PROC = MEANS + ["weight_delta_sd_mg"]


def ridge(a, b, columns):
    x, xt = a[columns].to_numpy(), b[columns].to_numpy()
    center, scale = x.mean(axis=0), x.std(axis=0, ddof=0)
    use = np.ptp(x, axis=0) > 0
    z, zt = (x[:, use] - center[use]) / scale[use], (xt[:, use] - center[use]) / scale[use]
    y = (a[TARGET] - a.history).to_numpy()
    ybar = y.mean()
    normal = z.T @ z / len(z) + PENALTY * np.eye(z.shape[1])
    beta = np.linalg.solve(normal, z.T @ (y - ybar) / len(z))
    all_beta = np.zeros(len(columns))
    all_beta[use] = beta
    return b.history + ybar + zt @ beta, ybar, center, scale, use, all_beta


def original_rate_comparison(train, test):
    """Four matched process and material models for the original-rate cohort."""
    return {
        "stage_means": ridge(train, test, MEANS)[0],
        "no_yam": ridge(train, test, PROC)[0],
        "original_no_dispersion": ridge(train, test, MEANS + ["yam_rate"])[0],
        "original": ridge(train, test, MEANS + ["yam_rate", "weight_delta_sd_mg"])[0],
    }


def predictions(train, test):
    old_cols = MEANS + ["yam_rate", "weight_delta_sd_mg"]
    new_cols = MEANS + ["yam_rate_whole", "weight_delta_sd_mg"]
    old, _, _, scales, active, beta = ridge(train, test, old_cols)
    pos = old_cols.index("yam_rate")
    slope = beta[pos] / scales[pos] if active[pos] else 0.0
    clipped = test.yam_rate.clip(train.yam_rate.min(), train.yam_rate.max())
    intercept = (train[TARGET] - train.history).mean()
    stage = ridge(train, test, MEANS)[0]
    verified = ridge(train, test, new_cols)[0]
    return {
        "intercept_only": test.history + intercept,
        "half_intercept": test.history + 0.5 * intercept,
        "stage_zero_intercept": stage - intercept,
        "verified_zero_intercept": verified - intercept,
        "QC": test.history,
        "stage_means": stage,
        "original_no_dispersion": ridge(train, test, MEANS + ["yam_rate"])[0],
        "no_yam": ridge(train, test, PROC)[0], "original": old,
        "fixed_verified": old + slope * (test.yam_rate_whole - test.yam_rate),
        "fixed_clipped": old + slope * (clipped - test.yam_rate),
        "verified_refit": verified,
        "verified_no_dispersion": ridge(train, test, MEANS + ["yam_rate_whole"])[0],
    }

def stage_comparison(train, test):
    """Compare the two sets of five stage means on the wider process cohort."""
    recorded = ["compression_tablet_weight_mean_g", "core_tablet_weight_mean_g",
                "coated_tablet_weight_mean_g", "compression_hardness_mean_n",
                "coated_tablet_hardness_mean_n"]
    offset = (train[TARGET] - train.history).mean()
    return {"intercept_only": test.history + offset,
            "recorded_means": ridge(train, test, recorded)[0],
            "rebuilt_means": ridge(train, test, MEANS)[0]}
