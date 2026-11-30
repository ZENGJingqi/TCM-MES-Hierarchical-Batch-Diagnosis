# Inputs and usage

Use Python 3.11 with the packages in [requirements.txt](../../requirements.txt). Stage summaries use base R. The fixed-window elastic-net analysis uses the R package `glmnet`. Run the examples from this directory with local input files. All times reported as outcomes or errors are in minutes.

| Input | Fields and units |
| --- | --- |
| QC receipts | One observation per row: `strength,batch,receipt_date,disintegration_min`. Use ISO dates and retain repeat observations. Include eligible history before evaluation. |
| Production-day reference | One row per QC batch: `obs,mes_date,target,invalid_observation_before_production`. Dates are pandas datetime values. For `fixed_and_daily`, pass the MES-linked historical pool plus evaluation rows with `window_start,mes_production_date`. For the matched 503-batch analysis, pass the full eligible QC register to `daily_reference`. |
| Process readings | One eligible measurement per row: `batch,month,field,value`. Pass weights in grams and hardness in newtons. For monthly associations, add the batch outcome `disintegration_min`. |
| Material evidence | Pass `verified_rate_percent` the identity-checked PDF and spreadsheet transcriptions for one lot. Each has a `kind` (.pdf or .xlsx) and an `evidence` mapping with `yam_document,identity_pages`. Charge summaries and picking receipts contain [page, lot, kg]; charge details contain [page, field, lot, kg]. Use the keys `input_summary,picking_receipts,input_detail`. The `balance_A,balance_E,reject_E` fields contain [page, kg], `reported_pair` contains [page, kg, percent], and `return_flag` contains [page, yes/no]. Use decimal strings for quantities. `link_verified_rates` averages distinct linked lots only when each has a verified rate. |
| Matched batches | One row per unique `id`, with `mes_production_date,available,max_assumed_available,disintegration_time_min,history`. The two availability fields denote assumed label availability and the latest date used in that batch's history. Membership rows contain `id,month,role` (YYYY-MM; training or evaluation). Preserve study membership and row order. |
| Model inputs | Supply the five columns listed in `paired.MEANS` (g or N). The stages comparison additionally takes the five original mean fields listed in `stage_comparison`. Paired fits take `weight_delta_sd_mg` (coated minus core weight SD), `yam_rate` (original %) and `yam_rate_whole` (verified %). Graph and matched tabular fits additionally take `rates`, a JSON list of verified source percentages. |
| Interval calibration | `past_intervals` takes columns `id,MES_month,score_fit_cutoff,mes_production_date,available,disintegration_time_min` and one `pred_<name>` per model. Pass dates as pandas datetimes and the corresponding model names as a list. |

```sh
python qc_receipt.py qc.csv receipt_mae.csv
Rscript fixed_window_elastic_net.R production_batches.csv fixed_mae.csv
Rscript stage_summary.R measurements.csv stage_summary.csv weight_bands.csv monthly_ranks.csv
python monthly.py process_batches.csv process_members.csv stage_mae.csv --mode stages
python monthly.py original_batches.csv original_members.csv original_mae.csv --mode original
python monthly.py matched_batches.csv matched_members.csv ridge_mae.csv --mode paired
python monthly.py matched_batches.csv matched_members.csv graph_direct_mae.csv --mode direct
python monthly.py matched_batches.csv matched_members.csv graph_residual_mae.csv --mode residual
```

Use the original monthly memberships for the 729-batch four-way comparison (`original`). It requires the original yam rate and the weight SD difference. For the six-way comparison of no yam, original rates and verified rates, each with or without the SD difference, use the 503-batch memberships (`paired`). Each included cutoff has at least 60 training and 20 evaluation batches.

The fixed-window elastic net takes one row per finished batch, including the training period. Supply ISO dates `mes_production_date,d2_observation_date`, the batch outcome `disintegration_time_min`, and the nine process and six material columns named at the top of the R script. Retain missing measurements. The output gives counts, MAEs and RMSEs for six approaches per window under 0- and 14-day delays. Within each delay, pool MAEs by evaluation count. For pooled RMSE, weight the squared window RMSEs by evaluation count and take the square root (D12).

The receipt comparison evaluates batches at first receipt and admits prior batch outcomes using last receipt plus the assumed 14-day delay. Fixed references use the opening of each two-month window; daily references use the same look-back rule at each assessment. July forms the final window.

Monthly fits estimate scaling and model parameters on the training batches. For the visible-source edge control, the two graphs have identical node values and initial weights; only the yam-to-process edges differ. For seeded models, pool monthly MAEs by evaluation count within each seed, then average across seeds.
