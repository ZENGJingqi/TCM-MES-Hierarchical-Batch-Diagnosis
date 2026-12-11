# Interpreting MES-linked batch quality predictions

The [PC-CGAT architecture and controls](analysis/graph_models/README.md) describe how we represent each batch, route individual lot measurements and compare models that retain the same numerical information. [Synthetic graph tests](tests/test_graph_routes.py) check these paths without manufacturing records.

Analysis code for the Jianwei Xiaoshi tablet disintegration study. Historical QC sets the reference for each tablet strength. For the 0.8 g tablets, MES records link process measurements and yam lots to finished batches. Matched predictions separate the effect of correcting a material measurement from the contribution of the verified measurement itself.

| Question | Implementation |
| --- | --- |
| How does the QC reference change with the assessment date? | [Production-day reference and fixed windows](analysis/qc_history/production_history.py) · [Receipt-date comparison within each strength](analysis/qc_history/qc_receipt.py) |
| Do process measurements distinguish batches made in the same month? | [Stage means, within-batch dispersion and monthly rank correlations](analysis/process_measurements/stage_summary.R) · [Comparison of recorded and reconstructed stage means](analysis/tabular_models/paired.py) |
| Which yam sorting rates can be traced to a whole-lot charge? | [Mass reconciliation and aggregation across linked source lots](analysis/material_traceability/yam_evidence.py) |
| How much changes when the denominator is corrected or the verified rate is added? | [Fixed-coefficient correction, range clipping and matched ridge refits](analysis/tabular_models/paired.py) |
| Do MES material-to-process edges improve prediction when the input values are held constant? | [PC-CGAT network](analysis/graph_models/model.py) · [Graph construction and edge controls](analysis/graph_models/graph.py) · [Monthly graph and tabular comparisons](analysis/monthly.py) |
| How wide are intervals based on errors available at assessment? | [Past-only interval calibration](analysis/evaluation/reliability.py) |

The [sensitivity analyses](analysis/evaluation/sensitivity.py) cover alternative QC histories, direct and mass-weighted ridge fits, paired omissions and within-month centring (Tables S10 and S14). The same receipt replay supports the cross-year comparison (Table S7).

### Prediction models in the paper

| Evaluation batches | Models and comparisons | Code | Results in the supplement |
| --- | --- | --- | --- |
| 755 at four production-window openings | Two QC means and four direct elastic nets using process data, material data or their combinations, including a material-missingness control | [Time splits, preprocessing and elastic-net fits in R](analysis/tabular_models/fixed_window_elastic_net.R) | Table S12 |
| 744 with process measurements | Residual intercept, recorded stage means and reconstructed stage means | [Stage comparisons](analysis/tabular_models/paired.py) | Table S9 |
| 729 with the original yam rate | Four matched ridge models crossing yam and the coating-stage weight SD difference | [Four-way comparison](analysis/tabular_models/paired.py) | Table S3 |
| 503 with verified yam rates | Six matched ridge models, fixed-coefficient input substitution, range clipping and refitting | [Matched ridge and correction](analysis/tabular_models/paired.py) | Tables S3 and S4 |
| Same 503, predicting QC residuals | QC reference, ridge, extremely randomized trees, random forest, histogram gradient boosting and PC-CGAT | [Model fits](analysis/monthly.py) | Table S5 |
| Same 503, directly predicting disintegration time | QC reference, ridge, extremely randomized trees and PC-CGAT with QC as an input | [Direct fits](analysis/monthly.py) | Table S5 |
| Same 503, testing the yam-to-process link | Connected and cut graphs, with the source summaries either absent or retained at the finished-batch node | [Graph network](analysis/graph_models/model.py) · [Edge controls and training](analysis/graph_models/graph.py) | Table S6 |
| Same 503, direct prediction | Learned versus uniform attention and fixed-fit reassignment within production day and lot count | [Direct controls](analysis/graph_models/direct_controls.py) | Table S18 |
| Same 503, ranking batches produced on the same day | Concordance with equal weight per pair or per eligible production day | [Same-day ranking](analysis/evaluation/batch_contrasts.py) | Table S16 |
| Same 503, stratifying by one or two yam lots | Direct prediction errors and the paired edge contrast within each stratum | [Lot-count comparisons](analysis/evaluation/batch_contrasts.py) | Table S17 |
| Same 503, ranking by time gap and comparing QC references | Within-day concordance by observed gap and shared single lot, then paired absolute errors for the daily mean, median and PC-CGAT | [Time gaps and QC median](analysis/evaluation/time_gaps.py) | Tables S21 and S22 |
| Both strengths at first receipt | Fixed and daily QC means and medians, MAE, RMSE, bias and weekly intervals | [QC estimators](analysis/evaluation/day_components.py) | Table S23 |
| 503 batches on 93 production days | Observed variation, daily mean and within-day prediction errors for the direct models in Fig. 7 and Table 2 | [Production-day decomposition](analysis/evaluation/day_components.py) | Table S24 |
| Same 503, using the daily QC median | Monthly and pooled errors for all combinations of stage means, weight dispersion and verified yam rate, with zero and fitted residual intercepts | [Median-reference ridge comparison](analysis/tabular_models/median_inputs.py) | Table S25 |

For each graph target, the five monthly splits, five seeds and four graph configurations give 100 fits. In the edge-only graph, cutting the link removes the only route for yam values. Keeping the source summaries at the finished-batch node tests the additional link with those values available in both graphs.

Tables S16 and S17 are post hoc analyses of the same direct predictions. The [usage guide](analysis/README.md#post-hoc-comparisons) describes how to compute both from saved predictions without refitting. Only aggregate results are exported.

The verified-rate ridge in Table S3 averages the linked lot rates. The residual ridge in Table S5 also uses the lot count, minimum and maximum to match the graph's source information. [Linear and tree comparators](analysis/tabular_models/comparators.py) share monthly cohorts with PC-CGAT. The receipt-date replay includes the [within-strength calibration](analysis/qc_history/qc_receipt.py) in Table S2. [Ranking and coverage](analysis/evaluation/ranking_and_coverage.py) computes monthly rank, coverage, full width and interval score (Table S15, Fig. S6).

The [analysis directory](analysis/README.md) lists input fields and commands. The supplementary files also report analyses specific to the archived manufacturing records, including process-review dates (Table S13), restricted exchanges of process measurements (Fig. S4) and training-month omissions (Fig. S5F). Industrial records, material-lot identifiers and individual predictions are confidential.
