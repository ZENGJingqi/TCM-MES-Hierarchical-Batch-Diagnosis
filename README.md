# Interpreting MES-linked batch quality predictions

Analysis code for the Jianwei Xiaoshi tablet disintegration study. Historical QC sets the reference for each tablet strength. For the 0.8 g tablets, MES records link process measurements and yam lots to finished batches. Matched predictions separate the effect of correcting a material measurement from the contribution of the verified measurement itself.

| Question | Implementation |
| --- | --- |
| How does the QC reference change with the assessment date? | [Production-day reference and fixed windows](analysis/jpa_batch_quality/production_history.py) · [Receipt-date comparison within each strength](analysis/jpa_batch_quality/qc_receipt.py) |
| Do process measurements distinguish batches made in the same month? | [Stage means, within-batch dispersion and monthly rank correlations](analysis/jpa_batch_quality/stage_summary.R) · [Comparison of recorded and reconstructed stage means](analysis/jpa_batch_quality/paired.py) |
| Which yam sorting rates can be traced to a whole-lot charge? | [Mass reconciliation and aggregation across linked source lots](analysis/jpa_batch_quality/yam_evidence.py) |
| How much changes when the denominator is corrected or the verified rate is added? | [Fixed-coefficient correction, range clipping and matched ridge refits](analysis/jpa_batch_quality/paired.py) |
| Do MES material-to-process edges improve prediction when the input values are held constant? | [PC-CGAT network](analysis/jpa_batch_quality/model.py) · [Graph construction and edge controls](analysis/jpa_batch_quality/graph.py) · [Monthly graph and tabular comparisons](analysis/jpa_batch_quality/monthly.py) |
| How wide are intervals based on errors available at assessment? | [Past-only interval calibration](analysis/jpa_batch_quality/reliability.py) |

See the [input fields and usage](analysis/jpa_batch_quality/README.md). Aggregate results accompany the paper in the Supplementary Source Data workbook. Industrial records, material-lot identifiers and individual predictions are confidential.
