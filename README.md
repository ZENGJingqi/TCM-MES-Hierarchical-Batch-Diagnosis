# Interpreting MES-linked batch quality predictions

Analysis code for the Jianwei Xiaoshi tablet disintegration study. Historical QC sets the reference for each tablet strength. For the 0.8 g tablets, MES records link process measurements and yam lots to finished batches. Matched predictions separate the effect of correcting a material measurement from the contribution of the verified measurement itself.

| Question | Implementation |
| --- | --- |
| How does the QC reference change with the assessment date? | [Production-day reference and fixed windows](analysis/qc_history/production_history.py) · [Receipt-date comparison within each strength](analysis/qc_history/qc_receipt.py) |
| Do process measurements distinguish batches made in the same month? | [Stage means, within-batch dispersion and monthly rank correlations](analysis/process_measurements/stage_summary.R) · [Comparison of recorded and reconstructed stage means](analysis/tabular_models/paired.py) |
| Which yam sorting rates can be traced to a whole-lot charge? | [Mass reconciliation and aggregation across linked source lots](analysis/material_traceability/yam_evidence.py) |
| How much changes when the denominator is corrected or the verified rate is added? | [Fixed-coefficient correction, range clipping and matched ridge refits](analysis/tabular_models/paired.py) |
| Do MES material-to-process edges improve prediction when the input values are held constant? | [PC-CGAT network](analysis/graph_models/model.py) · [Graph construction and edge controls](analysis/graph_models/graph.py) · [Monthly graph and tabular comparisons](analysis/monthly.py) |
| How wide are intervals based on errors available at assessment? | [Past-only interval calibration](analysis/evaluation/reliability.py) |

### Prediction models in the paper

| Evaluation batches | Models and comparisons | Code | Results in the supplement |
| --- | --- | --- | --- |
| 755 at four production-window openings | Two QC means and four direct elastic nets using process data, material data or their combinations, including a material-missingness control | [Time splits, preprocessing and elastic-net fits in R](analysis/tabular_models/fixed_window_elastic_net.R) | D12 |
| 744 with process measurements | Residual intercept, recorded stage means and reconstructed stage means | [Stage comparisons](analysis/tabular_models/paired.py) | D01 |
| 729 with the original yam rate | Four matched ridge models crossing yam and the coating-stage weight SD difference | [Four-way comparison](analysis/tabular_models/paired.py) | D04 |
| 503 with verified yam rates | Six matched ridge models, fixed-coefficient input substitution, range clipping and refitting | [Matched ridge and correction](analysis/tabular_models/paired.py) | Table S3, Table S4, D04, D08 |
| Same 503, predicting QC residuals | QC reference, ridge, extremely randomized trees, random forest, histogram gradient boosting and PC-CGAT | [Model fits](analysis/monthly.py) | Table S5 |
| Same 503, directly predicting disintegration time | QC reference, ridge, extremely randomized trees and PC-CGAT with QC as an input | [Direct fits](analysis/monthly.py) | Table S5 |
| Same 503, testing the yam-to-process link | Connected and cut graphs, with the source summaries either absent or retained at the finished-batch node | [Graph network](analysis/graph_models/model.py) · [Edge controls and training](analysis/graph_models/graph.py) | Table S6, D20 |

For each graph target, the five monthly splits, five seeds and four graph configurations give 100 fits. In the edge-only graph, cutting the link removes the only route for yam values. Keeping the source summaries at the finished-batch node tests the additional link with those values available in both graphs.

The [linear and tree comparators](analysis/tabular_models/comparators.py) share their monthly cohorts with PC-CGAT. [Ranking and coverage](analysis/evaluation/ranking_and_coverage.py) evaluates saved predictions by production month. The [analysis directory](analysis/README.md) lists the input fields and commands for each comparison. Aggregate results accompany the paper in the Supplementary Source Data workbook. Industrial records, material-lot identifiers and individual predictions are confidential.
