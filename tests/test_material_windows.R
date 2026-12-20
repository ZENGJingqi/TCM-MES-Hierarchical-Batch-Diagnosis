# Standalone checks, run from the repository root. No study data are required.
source("analysis/tabular_models/fixed_window_elastic_net.R")
source("analysis/material_traceability/lot_association.R")

b <- data.frame(id = letters[1:4], yam_rejected_material_rate_pct = c(1, 3, 99, 0))
audit <- data.frame(id = rev(b$id), had_fill = c(0, 1, 0, 0), yam_rate = c(0, NA, 3, 1))
x <- apply_yam_audit(b, audit)
stopifnot(identical(x$yam_rejected_material_rate_pct, c(1, 3, NA, 0)), nrow(x) == 4L)
stopifnot(inherits(try(apply_yam_audit(b, audit[-1, ]), silent = TRUE), "try-error"))
audit$yam_rate[2] <- 99
stopifnot(inherits(try(apply_yam_audit(b, audit), silent = TRUE), "try-error"))
a <- data.frame(rate = c(1, 3, NA_real_))
f <- design(a, data.frame(rate = c(NA, 100)), "rate")
stopifnot(f$train[3, 1] == 0, f$test[1, 1] == 0, f$train[3, 2] == 1, f$test[1, 2] == 1)
stopifnot(identical(f$train, design(a, data.frame(rate = c(NA, -100)), "rate")$train))

# Weighted sums allow absent lots and a single batch contributing to two lots.
stopifnot(identical(weighted_group_sum(c(2, 2, 1), c(1, 3, 3), 3), c(2, 0, 3)))
stopifnot(is.na(partial_rank(1:12, rep(0, 12), 1:12)))
cat("Material screen, training-only preprocessing and lot grouping checks passed.\n")
