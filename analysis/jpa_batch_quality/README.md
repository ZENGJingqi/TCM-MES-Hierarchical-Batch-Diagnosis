# Interpreting MES-linked batch quality predictions

This directory contains the analysis code for the Jianwei Xiaoshi tablet disintegration study. The receipt-date comparison uses each strength’s own QC register. Production-date process and yam comparisons use the MES-linked 0.8 g cohort. The earlier R reconstruction and history comparisons remain under `analysis/current_project` and `analysis/information_value_20261012`.

## Analysis map

| Manuscript analysis | Source | Required local input |
| --- | --- | --- |
| QC mean fixed at window opening and updated at each first receipt (Fig. 3) | `qc_receipt.py` | Audited QC entries, including eligible prior history |
| Production-day QC reference (Figs. 2, 4 and 6) | `production_history.py` | Batch-level QC pool with observation dates and production-date checks |
| Monthly process summaries (Fig. 4A–C) | `stage_summary.R` | Eligible individual readings, grouped by batch, stage and production month |
| Whole-lot denominator verification (Fig. 5) | `yam_evidence.py` | Structured evidence from paired source documents |
| Correction at fixed coefficients, refitting, clipping and omitting yam (Fig. 6) | `paired.py`, `monthly.py --mode paired` | Identical train/evaluation members for all fits |
| Residual and direct tabular/graph predictions (Tables S5–S6) | `monthly.py`, `graph.py`, `model.py` | Same monthly members, per-source verified rates and process measurements |
| Earlier-error calibration (Fig. S4C–E) | `reliability.py` | Prior forward predictions with their fit and availability dates |

## Running the comparisons

From this directory, with authorized input files stored locally:

```sh
python qc_receipt.py /private/qc.csv /private/receipt_mae.csv
Rscript stage_summary.R /private/measurements.csv /private/stages.csv
python monthly.py /private/batches.csv /private/members.csv /private/paired_mae.csv --mode paired
python monthly.py /private/batches.csv /private/members.csv /private/direct_mae.csv --mode direct
python monthly.py /private/batches.csv /private/members.csv /private/residual_mae.csv --mode residual
```

The QC script uses the Python standard library. The R script uses base R. For the paired models install NumPy, pandas and threadpoolctl. The tabular/graph comparisons also require scikit-learn, PyTorch and PyTorch Geometric. The original graph fits used Python 3.11, NumPy 2.4.6, pandas 3.0.3, scikit-learn 1.7.0, PyTorch 2.11.0 and PyG 2.6.1, with single-threaded CPU execution. The command-line runners write only aggregate local outputs.

## Input contracts

- **Receipt replay.** One QC entry per row: `strength,batch,receipt_date,disintegration_min`. Preserve repeated observations for one batch and use ISO dates. Supply the complete January–July 2026 evaluation period for each strength and its preceding history. Batch mean time averages recorded QC entries. The first receipt determines evaluation membership. The last receipt plus the assumed 14-day lag determines eligibility. The eligible 60-day interval includes its lower bound and excludes the cutoff. The fixed cutoff is the opening of each two-month window, with July as the final window. Outputs retain the original Chinese column names.
- **Production reference.** `daily_reference(days,qc)` expects the batch-level columns `obs,mes_date,target,invalid_observation_before_production`. Supply the recorded QC observation date, optional MES production date, batch mean outcome and adjudicated Boolean exclusion flag. The reference can fall back to all eligible history when the recent window is empty.
- **Process summaries.** Supply `batch,month,field,value`, with month formatted YYYY-MM. Allowed fields are compression, core and coated tablet weight, and compression and coated tablet hardness (field names are defined in the R script). The within-batch SD uses the population divisor. Weights enter in grams and are reported in milligrams. Eligibility adjudication is upstream of this interface.
- **Yam evidence.** `verified_rate_percent(documents)` operates on the documents matched to one source lot. Each document supplies `kind` (.pdf or .xlsx) and an `evidence` dictionary. Source identity is represented by `yam_document` and `identity_pages`. Entries in `input_summary` and `picking_receipts` use [page, lot, kg]; `input_detail` uses [page, field, lot, kg]. Use decimal strings for masses. `balance_A`, `balance_E` and `reject_E` contain [page, kg]; `reported_pair` contains [page, kg, percent]; `return_flag` contains [page, flag], with the source-form labels 是 and 否. Document transcription and identity checks precede reconciliation. A verified rate is 100 × total sorting loss / whole-lot input. A missing or discordant mass yields no verified rate.
- **Matched batches.** One row per eligible batch with a unique string `id`, ISO dates `mes_production_date,available,max_assumed_available`, `disintegration_time_min`, and the production-day QC mean `history`. Here `available` is the assumed label availability and `max_assumed_available` is the latest availability date used in the actual QC reference. Include the five mean columns in `paired.MEANS` (weights in g, hardness in N), `weight_delta_sd_mg` (coated minus core weight SD), `yam_rate` (original %), `yam_rate_whole` (equal-source mean of verified percentages) and `rates` (a JSON array of the lot percentages). Preserve the input order within each monthly membership; each source occurrence is represented separately in a batch graph. The membership file has `id,month,role` with month YYYY-MM and role training or evaluation. Supply the study's pre-established splits, including all eligible training history. Each cutoff fits scaling on training members only.
- **Calibration.** `past_intervals(pred, configurations)` accepts one forward prediction per evaluation batch and model column (`pred_<name>`). Provide `id,MES_month,score_fit_cutoff,mes_production_date,available,disintegration_time_min`; pass date columns as pandas datetimes. Use previously available errors and at least 30 calibration batches. The function returns batch intervals, a cutoff audit and calibration membership **locally**.

The direct and residual targets have separate comparisons. In the visible-source graph control both fits retain source summaries at the product node while the yam-to-process edge is toggled. Report the mean of seed-specific MAEs for seeded models. To pool months for each seed, weight monthly MAEs by evaluation count before averaging across seeds. Field names and study-specific assumptions are retained so authorized users can compare against their frozen inputs.

The public material contains computational methods. Factory forms, identities, measurements, evaluation memberships, individual predictions and fitted weights are held privately. Aggregate supporting results accompany the manuscript in the Supplementary Source Data workbook.
