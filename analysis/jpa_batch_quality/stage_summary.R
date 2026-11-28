# Input: one already-adjudicated measurement per row; weights in g, hardness in N.
# Run with Rscript stage_summary.R measurements.csv monthly_summary.csv
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 2, !file.exists(args[2]))
raw <- read.csv(args[1], colClasses=c(batch="character"), stringsAsFactors=FALSE)
fields <- c("compression_weight", "core_weight", "coated_weight",
            "compression_hardness", "coated_hardness")
stopifnot(all(c("batch","month","field","value") %in% names(raw)),
          nrow(raw) > 0, !anyNA(raw), all(raw$field %in% fields),
          all(is.finite(raw$value)), all(grepl("^[0-9]{4}-[0-9]{2}$",raw$month)),
          all(vapply(split(raw$month,raw$batch), function(x) length(unique(x)) == 1L, TRUE)))
groups <- split(raw, interaction(raw$batch,raw$field,drop=TRUE))
batch_summary <- do.call(rbind, lapply(groups, function(g) {
  x <- g$value * if (endsWith(g$field[1], "_weight")) 1000 else 1
  data.frame(month=g$month[1],field=g$field[1],mean_value=mean(x),
             within_sd=sqrt(mean((x-mean(x))^2)))
}))
by_stage <- split(batch_summary,interaction(batch_summary$month,batch_summary$field,drop=TRUE))
out <- do.call(rbind,lapply(by_stage,function(g) data.frame(
  month=g$month[1], field=g$field[1], eligible_batches=nrow(g),
  unit=if(endsWith(g$field[1],"_weight")) "mg" else "N",
  median_batch_mean=median(g$mean_value),median_within_sd=median(g$within_sd))))
write.csv(out[order(out$month,out$field),],args[2],row.names=FALSE)
