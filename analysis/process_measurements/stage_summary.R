# Input: one already-adjudicated measurement per row; weights in g, hardness in N.
# Run with Rscript stage_summary.R measurements.csv monthly_summary.csv
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) %in% 2:4, !any(file.exists(args[-1])))
raw <- read.csv(args[1], colClasses=c(batch="character"), stringsAsFactors=FALSE)
fields <- c("compression_weight", "core_weight", "coated_weight",
            "compression_hardness", "coated_hardness")
stopifnot(all(c("batch","month","field","value") %in% names(raw)),
          nrow(raw) > 0, !anyNA(raw[c("batch","month","field","value")]), all(raw$field %in% fields),
          all(is.finite(raw$value)), all(grepl("^[0-9]{4}-[0-9]{2}$",raw$month)),
          all(vapply(split(raw$month,raw$batch), function(x) length(unique(x)) == 1L, TRUE)))
groups <- split(raw, interaction(raw$batch,raw$field,drop=TRUE))
batch_summary <- do.call(rbind, lapply(groups, function(g) {
  x <- g$value
  scale <- if (endsWith(g$field[1], "_weight")) 1000 else 1
  data.frame(batch=g$batch[1],month=g$month[1],field=g$field[1],mean_value=mean(x)*scale,
             within_sd=sqrt(mean((x-mean(x))^2))*scale)
}))
by_stage <- split(batch_summary,interaction(batch_summary$month,batch_summary$field,drop=TRUE))
out <- do.call(rbind,lapply(by_stage,function(g) data.frame(
  month=g$month[1], field=g$field[1], eligible_batches=nrow(g),
  unit=if(endsWith(g$field[1],"_weight")) "mg" else "N",
  median_batch_mean=median(g$mean_value),median_within_sd=median(g$within_sd))))
write.csv(out[order(out$month,out$field),],args[2],row.names=FALSE)

# Figure 4D: within-month spread of batch SDs at comparable mean weights.
if (length(args) >= 3) {
  weights <- subset(batch_summary, endsWith(field, "_weight"))
  weights$band_lower_mg <- 5 * floor(round(weights$mean_value / 5, 9))
  bins <- split(weights, interaction(weights$month, weights$field, weights$band_lower_mg, drop=TRUE))
  spread <- lapply(Filter(function(g) nrow(g) >= 8, bins), function(g) {
    data.frame(g[1,c("month","field","band_lower_mg")], n_batches=nrow(g),
               iqr_of_sd_mg=IQR(g$within_sd, type=7))
  })
  template <- data.frame(month=character(), field=character(), band_lower_mg=numeric(),
                         n_batches=integer(), iqr_of_sd_mg=numeric())
  write.csv(do.call(rbind,c(list(template),spread)),args[3],row.names=FALSE)
}

# Figure 4E: one recorded disintegration time per batch; average ranks for ties.
if (length(args) == 4) {
  outcomes <- unique(raw[c("batch","disintegration_min")])
  stopifnot(!anyDuplicated(outcomes$batch))
  paired <- merge(batch_summary, outcomes, by="batch")
  paired <- subset(paired, endsWith(field,"_weight") & is.finite(disintegration_min))
  groups <- split(paired, interaction(paired$month,paired$field,drop=TRUE))
  correlations <- lapply(groups,function(g) {
    ok <- nrow(g) >= 20 && length(unique(g$within_sd)) > 1 && length(unique(g$disintegration_min)) > 1
    data.frame(g[1,c("month","field")], n_batches=nrow(g),
               spearman=if(ok) cor(g$within_sd,g$disintegration_min,method="spearman") else NA_real_)
  })
  write.csv(do.call(rbind,correlations),args[4],row.names=FALSE)
}
