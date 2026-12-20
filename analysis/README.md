# Inputs and usage

| Directory | Analysis |
| --- | --- |
| [QC history](qc_history/) | Strength-specific receipt-date and production-date references |
| [Process measurements](process_measurements/) | Stage means, dispersion and within-month associations |
| [Material traceability](material_traceability/README.md) | Historical fills, observed coverage, shared lots, month-adjusted association and whole-lot verification |
| [Tabular models](tabular_models/) | Fixed-window elastic nets and matched residual ridge comparisons |
| [Graph models](graph_models/) | PC-CGAT, graph training, edge removal and same-day reassignment |
| [Evaluation](evaluation/) | Monthly ranking, interval calibration, coverage and width |

[Monthly model comparisons](monthly.py) runs the matched ridge, tree and graph fits for a common training and evaluation membership.

Use Python 3.11 with the packages in [requirements.txt](../requirements.txt). Stage summaries use base R. The fixed-window elastic-net analysis uses the R package `glmnet`. Run the examples from the repository root with local input files. All times reported as outcomes or errors are in minutes.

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
python -m analysis.qc_history.qc_receipt qc.csv receipt_mae.csv
python -m analysis.qc_history.qc_receipt qc.csv receipt_calibration.csv --calibrate
python -m analysis.material_traceability.recorded_rates production_batches.csv links.csv lots.csv register.csv screen
Rscript analysis/material_traceability/lot_association.R production_batches.csv screen association.csv
Rscript analysis/tabular_models/fixed_window_elastic_net.R production_batches.csv screen/batch_rates.csv fixed_mae.csv
Rscript analysis/process_measurements/stage_summary.R measurements.csv stage_summary.csv weight_bands.csv monthly_ranks.csv
python -m analysis.monthly process_batches.csv process_members.csv stage_mae.csv --mode stages
python -m analysis.monthly original_batches.csv original_members.csv original_mae.csv --mode original --yam-audit screen/batch_rates.csv
python -m analysis.monthly matched_batches.csv matched_members.csv ridge_mae.csv --mode paired
python -m analysis.monthly matched_batches.csv matched_members.csv graph_direct_mae.csv --mode direct
python -m analysis.monthly matched_batches.csv matched_members.csv graph_residual_mae.csv --mode residual
python -m analysis.monthly matched_batches.csv matched_members.csv residual_with_controls.csv --mode residual --rewiring-dir edge_controls
python -m analysis.evaluation.ranking_and_coverage predictions.csv monthly_reliability.csv B B_new_both
```

For Table S4A, supply the original monthly memberships and the [recorded-rate audit](material_traceability/README.md). The runner replaces any legacy yam column with the screened rates and excludes the same five historical training batches from all four models. The evaluation rows and daily QC histories stay fixed. The output includes monthly training counts and batch-weighted pooled MAEs. For Table S4B, use the separate 503-batch memberships (`paired`), with the original and verified rates. Each eligible month has at least 60 training and 20 evaluation batches.

The fixed-window elastic net (Table S12B) takes one row per finished batch, including the training period. Supply matching anonymous `id` values, ISO dates `mes_production_date,d2_observation_date`, the outcome `disintegration_time_min` and the nine process and six material fields listed in the R script. Apply the screen before creating missingness indicators. The output gives each window and pooled errors under 0- and 14-day delays. Pool MAEs by evaluation count. For pooled RMSE, weight squared window RMSEs by evaluation count and take the square root. See [material inputs and checks](material_traceability/README.md).

The receipt comparison evaluates batches at first receipt and admits prior batch outcomes using last receipt plus the assumed 14-day delay. Fixed references use the opening of each two-month window; daily references use the same look-back rule at each assessment. July forms the final window.

The optional receipt calibration (Table S3) fits a separate ridge slope within each strength at the March–July month openings. Only earlier January–July cohort batches whose last receipt plus 14 days precedes the cutoff enter the fit.

The reliability command reads saved point predictions with the interval-calibration fields listed above. Supply the model names after the output filename. Monthly rank uses Kendall's tau-b including batches without an estimable interval. Overall rank weights months equally. Coverage, full width and the 90% interval score use the same batches with estimable intervals. The score adds 20 times the distance outside either bound to the full width. Table S17 includes daily QC, the residual ridge with stage means, and the full verified-rate ridge.

### Paired comparisons and same-day ranking

Fig. 7D reports direct same-day concordance (Table S18). Fig. 7E–F use refitted cuts. Fig. 7G uses fixed residual fits and Fig. 7H uses fixed direct fits.

For the paired comparisons in Table S7, parts A and B, call `analysis.evaluation.paired_uncertainty.paired_intervals(dates, losses, comparisons)` with one aligned row per batch. Supply a mapping of model names to absolute errors and a list of (reference, alternative) names. For stochastic models average absolute errors over seeds first. Use first receipt for QC comparisons and production dates for matched manufacturing models. Recompute after filtering to the required months. Day and week resampling retain all batches in a selected cluster and hold predictions fixed.

For the neural comparators in Table S10, part A, use the direct monthly splits from `inputs(batches, members, "direct")` and the seeds in graph.py. Call `analysis.tabular_models.neural_controls.neural_prediction(train, test, seed, sets=False)` for the MLP or set `sets=True` for Deep Sets. Use deterministic CPU execution with one thread. For each seed compare every unordered pair with unequal outcomes within production date. Award one point for a concordant order and half for a predicted tie. For the same-lot subset retain pairs with one identical lot ID in both batches. Average scores across pairs, then seeds. Identifiers serve only to define strata.

### Time gaps and the daily QC median

Use the same 503 evaluation batches and saved direct predictions as in Table S10, part A. Supply one row per batch in `batches` (id, mes_production_date, outcome in minutes, observed_ids as semicolon-separated distinct lot keys). Supply one row per id, model and seed in `predictions`, with a numeric prediction. Use one seed for deterministic models and all five runs for stochastic models. Keep identifiers private.

```python
from analysis.evaluation.time_gaps import gap_ranking, median_comparison

ranking = gap_ranking(batches, predictions)  # Table S11
errors = median_comparison(batches, predictions, qc, graph="pc_cgat_edge_only_linked")  # Table S7, parts B and C
```

For Table S11, include QC, ridge, extremely randomized trees, MLP, Deep Sets, uniform aggregation and linked PC-CGAT. The same-lot subset requires exactly one identical lot per batch. Equal outcomes count toward totals only. Fractional gaps below two minutes enter the pooled unequal comparison. Each stratum resamples whole eligible production days and weights pairs equally. Concordance is returned as a fraction.

For Table S7, parts B and C, use the full audited single-strength QC pool (obs and mes_date as dates, target, invalid_observation_before_production). The daily mean and median share the preceding 60 eligible days under the 14-day delay. Supply the linked direct model name as graph. The optional QC model checks the replayed daily mean. Positive gains favor the alternative. Both functions use 10,000 draws with seed 20261207 and keep predictions fixed.

## QC estimators and production-day errors

```python
from analysis.evaluation.day_components import receipt_metrics, production_components

receipt = receipt_metrics(strength, observations)
components, paired = production_components(batches, predictions, qc, graph="PC-CGAT", ridge="Ridge")
```

For Table S3, pass each strength separately as (batch key, ISO receipt date, disintegration time in minutes) tuples, including historical records. The first receipt sets the assessment date. The last receipt plus 14 days determines eligibility. Daily and fixed means and medians use identical histories at each cutoff. Bias is predicted minus observed. Positive pooled MAE gains favor the daily median.

For Table S8, use the March–July 2026 batches, direct predictions and QC pool described for Table S7, parts B and C. Pass the graph and ridge labels present in predictions. The architecture is in Fig. S2. Each model and seed must cover every batch. The optional QC column checks the replayed daily mean. Observed values are centered on the period mean. Prediction errors are centered on their respective daily means to obtain within-day losses. The squared daily means and squared deviations from those means are averaged over batches and seeds. Their sum equals total mean squared error. RMSE takes the square root after averaging. Positive paired differences favor the graph. All intervals condition on saved predictions.

Monthly fits estimate scaling and model parameters on the training batches. For the visible-source edge control, the two graphs have identical node values and initial weights; only the yam-to-process edges differ. For seeded models, pool monthly MAEs by evaluation count within each seed, then average across seeds.

### Sensitivity analyses and historical replication

Use the functions in `analysis.evaluation.sensitivity` with audited inputs as described below.

- For the QC mean comparisons in Tables S2 and S3, pass a single strength to `receipt_replay(records, start, stop)`. Each observation has a batch key, receipt date and numeric value in minutes. Include prior history. Use inclusive March 1 to June 30 cutoffs separately in each year for the historical comparison. Compare absolute errors of the returned fixed and daily predictions against y. Average errors over batches, including for pooled estimates.
- Table S15 uses `production_checks` on the same register as production_history. For each monthly training and evaluation pair pass the matched inputs to `matched_checks`. Supply weighted from `weighted_rate` with verified lot rates and total powder kilograms by lot. The existing monthly runner supplies the full direct and graph models.
- For Table S16, part B, pass per-batch absolute errors to `omission_ranges` with month and connected source group. For stochastic models average errors over seeds first. To check source overlap, count distinct lot keys in each split and their intersection.
- The within-month analysis uses `centred_association` on stage changes and recorded times. The focal-lot comparison applies `prediction_range` separately to the recorded times and each model's predictions for the focal batches.

### Post hoc comparisons

Run either command from the repository root. Choose a new output directory. The first command uses saved direct predictions. The second computes the same summaries in memory during a direct model run.

```sh
python -m analysis.evaluation.batch_contrasts direct_predictions.csv results
python -m analysis.monthly batches.csv members.csv direct_mae.csv --mode direct --posthoc-dir results
```

The saved input needs one row per batch, model and seed with columns
`id,mes_production_date,source_n,outcome,model,seed,prediction`. Use an anonymous batch key, ISO production date, count of distinct yam lots (1 or 2), and observed and predicted disintegration times in minutes. Keep predictions unrounded. The original cohort covers March through July 2026. No lot identifiers are required.

Use `QC` and `ridge_direct` with seed 0. The study used seeds 7, 19, 43, 71 and 101 for `ExtraTreesRegressor`, `pc_cgat_edge_only_linked`, `pc_cgat_edge_only_cut`, `pc_cgat_visible_linked` and `pc_cgat_visible_cut`. All models and seeds must cover the same batches.

- **Table S18** (`same_day.csv`). For each day, compare each pair of unequal outcomes once. Correct, tied and reversed predictions score 1, 0.5 and 0. Pair weighting pools eligible pairs. Day weighting averages daily scores over days with eligible pairs. Multiply the output fractions by 100 for percentages. The graph column uses the linked edge-only model. Pairs can share batches.
- **Table S9, part B** (`lot_count.csv`). Stratify the existing predictions by lot count. Report mean absolute error in minutes for each model. With summaries retained, edge gain equals the cut error minus the linked error before rounding. Positive gains favor retaining the edge. The edge-only contrast also changes which inputs are available.

Both tables average scores over seeds after scoring each seed separately. Pooled rows use the underlying observations across months. No batch predictions are published. Run the synthetic checks with `python -m unittest discover -s tests`.

### QC median and added inputs (Table S6)

From the repository root, supply the audited single-strength QC register and matched cohorts described above. The batch table needs `id`, `mes_production_date`, `available`, `disintegration_time_min`, the five stage means listed in `tabular_models/paired.py`, `weight_delta_sd_mg` and `yam_rate_whole` (percent). Use the original monthly training and evaluation IDs. The batch availability date is the last QC receipt date plus 14 days.

```python
import pandas as pd
from analysis.tabular_models.median_inputs import median_input_comparison

batches = pd.read_csv("batches.csv", dtype={"id": str}, parse_dates=["mes_production_date", "available"])
members = pd.read_csv("members.csv", dtype={"id": str, "month": str})
qc = pd.read_csv("qc.csv", parse_dates=["obs", "mes_date"])
mae, counts, intervals = median_input_comparison(batches, members, qc)
```

For each training and evaluation batch the function recomputes the median using the production-date history rule. The two intercept settings give panels A and B. The yam gain subtracts the full-model MAE from the MAE with stage means and SD difference. Panel C uses the four paired gains, `week_low` and `week_high`, with predictions fixed. The pooled MAE weights batches equally.

## Rate verification on the same lots (Table S20)

Run the [recorded-rate screen](material_traceability/README.md) first. Pass its observed yam links, the full production cohort, the verified lot percentages and the complete-input batch IDs. See the [lot analysis notes](material_traceability/README.md#paired-lot-comparison-table-s20) for definitions, sort order and resampling.

```sh
python -m analysis.material_traceability.paired_lot_association production_batches.csv screen/yam_links.csv verified_lots.csv complete_ids.csv lot_results
```

## Whole-minute predictions (Table S21 and Table 2)

```sh
python -m analysis.evaluation.rounding evaluation.csv direct_predictions.csv qc_pool.csv rounding_results
```

Use the 503 matched batches. The command reads three local CSVs and writes only summaries to a new directory. It uses the QC history and direct prediction conventions of Tables S7 and S8.

| File | Columns |
| --- | --- |
| evaluation.csv | `id,mes_production_date,outcome`. One row per finished batch. Preserve fractional observed minutes. |
| direct_predictions.csv | `id,model,seed,prediction`. One unrounded prediction in minutes for every batch, model and seed. Use `Ridge regression` (seed 0), then `Extra trees`, `MLP`, `Deep Sets`, `Uniform graph` and `PC-CGAT` (each with seeds 7, 19, 43, 71 and 101). |
| qc_pool.csv | Full 0.8 g historical register with `obs` (last sample receipt), `mes_date` (production date if known), `target` (batch time in minutes) and `invalid_observation_before_production` (True or False). Use ISO dates. |

[Daily replay](evaluation/sensitivity.py) computes the mean, median and exponentially weighted mean on the same 60-day history. An observation enters when its last receipt plus 14 days precedes production by 1 to 60 days. The weighted mean has a 14-day half-life. Exclude invalid sequences and any known production date on or after the assessment date. Supply the entire register because the shared replay also checks the 7- and 21-day delay scenarios.

[Scoring](evaluation/rounding.py) rounds predictions half up, computes the absolute error for each seed against the unchanged observation, then averages errors within batch. All methods use the same batches and fixed predictions. The [paired intervals](evaluation/paired_uncertainty.py) use 10,000 draws of calendar weeks (Monday to Sunday, seed 20261207), retaining partial weeks and weighting batches equally.

- `references.csv` gives Table S21A. The median column is blank if the daily median varies within a month. Counts refer to predictions after rounding the means.
- `pooled.csv` gives S21B. Gain equals original minus rounded MAE. The second contrast is rounded MAE minus the original daily median MAE.
- `monthly.csv` gives S21C in long format. `table2.csv` gives the unrounded MAE of each comparator minus that of direct PC-CGAT and the paired weekly bounds.

Run `python -m unittest discover -s tests` for synthetic checks without access to production records.
