# Interpreting MES-linked batch quality predictions

The [PC-CGAT architecture and controls](analysis/graph_models/README.md) describe how we represent each batch, route individual lot measurements and compare models that retain the same numerical information. [Synthetic graph tests](tests/test_graph_routes.py) check these paths without manufacturing records.

Analysis code for the Jianwei Xiaoshi tablet disintegration study. Historical QC sets the reference for each tablet strength. For the 0.8 g tablets, MES records link process measurements and yam lots to finished batches. Matched predictions separate the effect of correcting a material measurement from the contribution of the verified measurement itself. The table numbers below refer to the worksheets in `SupplementarySource_Data.xlsx`.

| Question | Implementation |
| --- | --- |
| How does the QC reference change with the assessment date? | [Production-day reference and fixed windows](analysis/qc_history/production_history.py) · [Receipt-date comparison within each strength](analysis/qc_history/qc_receipt.py) |
| Do process measurements distinguish batches made in the same month? | [Stage means, within-batch dispersion and monthly rank correlations](analysis/process_measurements/stage_summary.R) · [Comparison of recorded and reconstructed stage means](analysis/tabular_models/paired.py) |
| Which material records contain observed values? | [Source register, lot sharing and monthly coverage](analysis/material_traceability/recorded_rates.py) (Figs. 1E–F and 5A) · [Month-adjusted lot association and resampling](analysis/material_traceability/lot_association.R) (Section 3.5) |
| Which yam sorting rates can be traced to a whole-lot charge? | [Mass reconciliation and aggregation across linked source lots](analysis/material_traceability/yam_evidence.py) |
| How much changes when the denominator is corrected or the verified rate is added? | [Fixed-coefficient correction, range clipping and matched ridge refits](analysis/tabular_models/paired.py) |
| Do MES material-to-process edges improve prediction when the input values are held constant? | [PC-CGAT network](analysis/graph_models/model.py) · [Graph construction and edge controls](analysis/graph_models/graph.py) · [Monthly graph and tabular comparisons](analysis/monthly.py) |
| How does rate verification affect the association on the same yam lots? | [Paired partial rank correlations and two bootstrap schemes](analysis/material_traceability/paired_lot_association.py) (Table S20) |
| How do whole-minute predictions compare with the daily QC median? | [Daily QC replay, whole-minute predictions and paired weekly MAE differences](analysis/evaluation/rounding.py) (Table S21 and Table 2) |
| How wide are intervals based on errors available at assessment? | [Past-only interval calibration](analysis/evaluation/reliability.py) |

Table S1 reports stage measurements and their rank correlations with disintegration time. Section 3.4 also examines differences within production months. The [sensitivity analyses](analysis/evaluation/sensitivity.py) compare QC histories and alternative models (Table S15) and assess the effect of omitting months or groups of batches that share yam lots (Table S16, part B). The [receipt-date analysis](analysis/qc_history/qc_receipt.py) provides the QC reference for each strength. Table S2 compares March–June across years using [historical replay](analysis/evaluation/sensitivity.py).

### Prediction models in the paper

| Evaluation batches | Models and comparisons | Code | Results in the supplement |
| --- | --- | --- | --- |
| 755 across four production windows | Two QC means and four elastic nets. Retain the five historical batches, treating their filled rates as missing before fitting each training split. | [Time splits, preprocessing and elastic-net fits in R](analysis/tabular_models/fixed_window_elastic_net.R) | Table S12, part B |
| 744 with process measurements | Residual intercept, recorded stage means and reconstructed stage means | [Stage comparisons](analysis/tabular_models/paired.py) | Table S14 |
| 729 with the original yam rate | Exclude the same five training batches from all four models. Compare yam rate and the weight SD difference on identical evaluation batches. | [Monthly eligibility and pooling](analysis/monthly.py) · [Four ridge models](analysis/tabular_models/paired.py) | Table S4, part A |
| 503 with verified yam rates | Six matched ridge models, fixed-coefficient input substitution, range clipping and refitting | [Matched ridge and correction](analysis/tabular_models/paired.py) | Table S4, part B, and Table S5 |
| Same 503, predicting QC residuals | QC reference, ridge, extremely randomized trees, random forest, histogram gradient boosting and PC-CGAT | [Model fits](analysis/monthly.py) | Table S10, part B |
| Same 503, directly predicting disintegration time | QC reference, ridge, extremely randomized trees, MLP, Deep Sets, uniform aggregation and PC-CGAT | [Direct fits](analysis/monthly.py) · [Neural comparators](analysis/tabular_models/neural_controls.py) · [Graph controls](analysis/graph_models/direct_controls.py) | Table S10, part A |
| Same 503, testing the yam-to-process link | Connected and cut graphs, with the source summaries either absent or retained at the finished-batch node | [Graph network](analysis/graph_models/model.py) · [Edge controls and training](analysis/graph_models/graph.py) | Table S9, part A |
| Same 503, direct prediction | Learned versus uniform attention and fixed-fit reassignment within production day and lot count | [Direct controls](analysis/graph_models/direct_controls.py) | Table S19 |
| Same 503, ranking batches produced on the same day | Concordance with equal weight per pair or per eligible production day | [Same-day ranking](analysis/evaluation/batch_contrasts.py) | Table S18 |
| Same 503, stratifying by one or two yam lots | Direct prediction errors and the paired edge contrast within each stratum | [Lot-count comparisons](analysis/evaluation/batch_contrasts.py) | Table S9, part B |
| Same 503, ranking by time gap and comparing QC references | Within-day concordance by observed gap and shared single lot, then paired absolute errors for the daily mean, median and PC-CGAT | [Time gaps and QC median](analysis/evaluation/time_gaps.py) | Table S11 (ranking) and Table S7, parts B and C (errors) |
| Both strengths at first receipt | Fixed and daily QC means and medians, MAE, RMSE, bias and week-bootstrap intervals | [QC estimators](analysis/evaluation/day_components.py) | Table S3 |
| 503 batches on 93 production days | Observed variation, daily mean and within-day prediction errors for the direct models in Fig. 7 and Table 2 | [Production-day decomposition](analysis/evaluation/day_components.py) | Table S8 |
| Same 503, using the daily QC median | Monthly and pooled errors for all combinations of stage means, weight dispersion and verified yam rate, with zero and fitted residual intercepts | [Median-reference ridge comparison](analysis/tabular_models/median_inputs.py) | Table S6 |

For each graph target, the five monthly splits, five seeds and four graph configurations give 100 fits. In the edge-only graph, cutting the link removes the only route for yam values. Keeping the source summaries at the finished-batch node tests the additional link with those values available in both graphs.

The [usage guide](analysis/README.md#post-hoc-comparisons) explains how to calculate same-day ranking (Table S18) and errors by yam lot count (Table S9, part B) from the same saved direct predictions. Both analyses export aggregate results.

The [recorded-rate screen](analysis/material_traceability/README.md) distinguishes historical mean fills from rates computed with an incorrect denominator. The first affects which records count as observations. The second motivates the paired comparisons in 503 batches. None of the historical fills entered training or evaluation for those comparisons.

Table S13 shows the monthly residual intercept. The verified-rate ridge in Table S4, part B, averages the linked lot rates. The residual ridge in Table S10, part B, also uses the lot count, minimum and maximum to match the graph's source information. [Linear and tree comparators](analysis/tabular_models/comparators.py) share monthly cohorts with PC-CGAT. The receipt-date replay includes the [within-strength calibration](analysis/qc_history/qc_receipt.py) in Table S3. [Ranking and coverage](analysis/evaluation/ranking_and_coverage.py) computes monthly rank, coverage, full width and interval score (Table S17, Fig. S6).

The [analysis directory](analysis/README.md) lists input fields and commands. The supplementary files also report analyses specific to the archived manufacturing records, including process-review dates (Table S16, part A), restricted exchanges of process measurements (Fig. S4) and training-month omissions (Fig. S5F). Industrial records, material-lot identifiers and individual predictions are confidential.
