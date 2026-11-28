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
    # Check the solution by solving the equivalent augmented least-squares problem.
    aug = np.vstack((z, np.sqrt(len(z) * PENALTY) * np.eye(z.shape[1])))
    check = np.linalg.lstsq(aug, np.r_[y - ybar, np.zeros(z.shape[1])], rcond=None)[0]
    np.testing.assert_allclose(beta, check, rtol=0, atol=1e-10)
    all_beta = np.zeros(len(columns))
    all_beta[use] = beta
    return b.history + ybar + zt @ beta, ybar, center, scale, use, all_beta


def predictions(train, test):
    old_cols = MEANS + ["yam_rate", "weight_delta_sd_mg"]
    new_cols = MEANS + ["yam_rate_whole", "weight_delta_sd_mg"]
    old, _, _, scales, active, beta = ridge(train, test, old_cols)
    pos = old_cols.index("yam_rate")
    slope = beta[pos] / scales[pos] if active[pos] else 0.0
    clipped = test.yam_rate.clip(train.yam_rate.min(), train.yam_rate.max())
    return {
        "QC": test.history, "stage_means": ridge(train, test, MEANS)[0],
        "no_yam": ridge(train, test, PROC)[0], "original": old,
        "fixed_verified": old + slope * (test.yam_rate_whole - test.yam_rate),
        "fixed_clipped": old + slope * (clipped - test.yam_rate),
        "verified_refit": ridge(train, test, new_cols)[0],
        "verified_no_dispersion": ridge(train, test, MEANS + ["yam_rate_whole"])[0],
    }
