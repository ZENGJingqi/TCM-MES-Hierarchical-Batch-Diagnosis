# Fixed-window comparisons for continuous disintegration time (worksheet D12).
process_fields <- c(
  "coating_yield_pct", "final_blend_moisture_pct", "coating_mass_balance_pct",
  "compression_yield_pct", "compression_hardness_mean_n", "coated_tablet_weight_mean_g",
  "final_blend_lt_100_mesh_pct", "granulation_discharge_moisture_pct_mean",
  "core_tablet_weight_mean_g"
)
material_fields <- c(
  "extract_total_ash_pct", "extract_extract_pct", "chenpi_hesperidin_pct_mean",
  "chenpi_moisture_pct_mean", "yam_rejected_material_rate_pct", "yam_through_120_mesh_mean_pct"
)

design <- function(train, test, fields) {
  a <- as.matrix(train[fields])
  b <- as.matrix(test[fields])
  missing_a <- is.na(a) * 1
  missing_b <- is.na(b) * 1
  for (j in seq_along(fields)) {
    fill <- median(a[, j], na.rm = TRUE)
    if (!is.finite(fill)) fill <- 0
    a[is.na(a[, j]), j] <- fill
    b[is.na(b[, j]), j] <- fill
    center <- mean(a[, j])
    scale <- sd(a[, j])
    if (!is.finite(scale) || scale == 0) scale <- 1
    a[, j] <- (a[, j] - center) / scale
    b[, j] <- (b[, j] - center) / scale
  }
  list(train = cbind(a, missing_a), test = cbind(b, missing_b))
}

fit_window <- function(train, test, fields) {
  grid <- 10 ^ seq(1, -4, length.out = 35)
  dates <- sort(unique(as.numeric(train$mes_production_date)))
  cuts <- unique(quantile(dates, c(.50, .65, .80)))
  loss <- matrix(NA_real_, length(cuts), length(grid))
  fit <- function(x, y) glmnet::glmnet(x, y, alpha = .5, lambda = grid, standardize = FALSE)
  for (i in seq_along(cuts)) {
    cut <- as.Date(cuts[i], origin = "1970-01-01")
    a <- subset(train, mes_production_date < cut & available < cut)
    b <- subset(train, mes_production_date >= cut)
    if (nrow(a) < 30 || nrow(b) < 10 || sd(a$disintegration_time_min) == 0) next
    x <- design(a, b, fields)
    path <- fit(x$train, a$disintegration_time_min)
    loss[i, ] <- colMeans((predict(path, newx = x$test, s = grid) - b$disintegration_time_min)^2)
  }
  if (!any(is.finite(loss))) return(rep(mean(train$disintegration_time_min), nrow(test)))
  selected <- grid[which.min(colMeans(loss, na.rm = TRUE))]
  x <- design(train, test, fields)
  as.numeric(predict(fit(x$train, train$disintegration_time_min), newx = x$test, s = selected))
}

compare_windows <- function(batches, delay_days = 14L) {
  stopifnot(all(is.finite(batches$disintegration_time_min)), length(delay_days) == 1L,
            is.finite(delay_days), delay_days >= 0)
  batches$mes_production_date <- as.Date(batches$mes_production_date)
  observed <- as.Date(batches$d2_observation_date)
  batches$available <- observed + delay_days
  batches$available[which(observed < batches$mes_production_date)] <- as.Date(NA)
  flags <- paste0(material_fields, "_missing")
  batches[flags] <- lapply(batches[material_fields], function(v) as.integer(is.na(v)))
  sets <- list(MES = process_fields, material = material_fields, MES_missingness = c(process_fields, flags),
               MES_material = c(process_fields, material_fields))
  starts <- as.Date(c("2026-01-01", "2026-03-01", "2026-05-01", "2026-07-01", "2026-08-01"))
  rows <- list()
  for (i in seq_len(length(starts) - 1L)) {
    cut <- starts[i]
    train <- subset(batches, mes_production_date < cut & available < cut)
    test <- subset(batches, mes_production_date >= cut & mes_production_date < starts[i + 1L])
    if (!nrow(train) || !nrow(test)) stop("Missing training or evaluation batches at ", cut)
    recent <- subset(train, available >= cut - 60)
    if (!nrow(recent)) recent <- train
    predictions <- c(list(historical_mean = rep(mean(train$disintegration_time_min), nrow(test)),
                          recent60_mean = rep(mean(recent$disintegration_time_min), nrow(test))),
                     lapply(sets, function(fields) fit_window(train, test, fields)))
    for (model in names(predictions)) {
      error <- predictions[[model]] - test$disintegration_time_min
      rows[[length(rows) + 1L]] <- data.frame(delay_days = delay_days, window = i, model = model,
        n = nrow(test), mae_min = mean(abs(error)), rmse_min = sqrt(mean(error^2)))
    }
  }
  do.call(rbind, rows)
}

if (sys.nframe() == 0L) {
  args <- commandArgs(trailingOnly = TRUE)
  if (length(args) != 2L) stop("Usage: Rscript fixed_window_elastic_net.R batches.csv output.csv")
  if (file.exists(args[2])) stop("Output already exists")
  batches <- read.csv(args[1], na.strings = c("", "NA"))
  result <- rbind(compare_windows(batches, 0L), compare_windows(batches, 14L))
  write.csv(result, args[2], row.names = FALSE)
}
