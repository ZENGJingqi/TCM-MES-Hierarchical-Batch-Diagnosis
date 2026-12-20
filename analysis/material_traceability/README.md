# Recorded and verified yam rejection rates

Use one production series and pseudonymous keys. Keep the input tables and row-level outputs in a private working directory. Run the [commands](../README.md) from the repository root.

## Recorded values and coverage

[recorded_rates.py](recorded_rates.py) accepts four CSVs. Use a blank for an absent measurement and numeric zero for a recorded zero.

| Input | Columns and interpretation |
| --- | --- |
| Production batches | `id,mes_production_date` for all 1,477 finished batches. Include `disintegration_issue` for Section 3.5 and the [fixed-window fields](../tabular_models/fixed_window_elastic_net.R) for Table S12B. |
| Links | `id,material,lot` from the batch record. Normalize the material code to `yam`, `extract` or `chenpi`. Keep the internal lot identifier separate from the finished-batch ID. For Chenpi, trace the ingredient through the extract lot. Repeated charges count as one link. |
| Lot measurements | `material,lot,value` with one row per typed lot. Use the exported sorting rejection rate (%) for yam and the hesperidin result for extract (mg/g) or Chenpi (%). Keep the historical export intact for reconciliation. |
| Historical register | `lot,discard_kg,rate_pct,export_kg,export_rate_pct`. Pair each earlier yam record with the corresponding later values by lot. Supply all records from the affected register, including lots without a finished-batch link. |

The earlier register had 342 lots. Both fields were missing for 95. The later export contained the column means of the other 247 records in their place. The screen requires paired blanks and checks both means and the unchanged observations. An observed value equal to the mean remains eligible. Other register periods retain their recorded values.

Four filled lots contributed seven links to five April–May 2025 batches. Removing the fills from coverage leaves 1,395 batches, 231 yam lots and 1,638 links. Of the 231 lots, 230 shared a finished batch with another eligible yam lot. The joint count for extract hesperidin and yam rate is 736. A mixture of a formerly filled lot and a recorded lot in one batch triggers review.

- `coverage.csv` gives the numerators in Fig. 1E and both counts in Fig. 1F. Divide the batch counts by the full production cohort. `monthly.csv` supplies Fig. 5A, including the monthly MES totals. `screen.csv` summarizes the reconciliation.
- `batch_rates.csv` contains each batch's equal-lot mean of recorded rates and a historical-fill flag. `yam_links.csv` contains the distinct recorded links. Both files contain identifiers and must remain private.

## Lot association

[lot_association.R](lot_association.R) uses a binary flag equal to one if **any** recorded QC time for that batch exceeded 10 minutes. The flag is descriptive and cannot be recovered by thresholding a batch mean. The monthly background includes all finished batches. For each lot, average both the binary flags and the corresponding proportions among the other batches in the same production months. Correlate the residuals of the two rank regressions on that expected proportion.

The lot-only bootstrap uses 2,000 draws. The joint bootstrap samples finished batches within production month and then source lots 1,200 times. Every link from a sampled batch receives its common multiplicity. To reproduce the seeded intervals, preserve the original sort order of the batch and lot keys when assigning anonymous identifiers. The joint draw order is extract, Chenpi, then yam. The partial correlation is 0.171. The respective 95% intervals are 0.052 to 0.287 and −0.009 to 0.274.

## Paired lot comparison (Table S20)

[Paired analysis](paired_lot_association.py) compares the original and verified rates on one set of lots. The earlier 231-lot estimate uses a different population. See the [command](../README.md#rate-verification-on-the-same-lots-table-s20).

- Use all 1,477 production batches with the binary flag defined above, and the screened `yam_links.csv` with one observed `value` in percent per distinct `id,lot` pair.
- Supply `verified_lots.csv` with unique `lot,verified_rate_pct` from whole-lot evidence. Keep full precision. Only the 124 verified lots with links enter the analysis. The coverage count of changed rates uses an absolute difference greater than 0.00005 percentage points.
- `complete_ids.csv` contains one `id` per batch in the intersection of 729 measurement-eligible and 668 fully verified batches. This includes 155 training-only and 503 evaluation batches. Check eligibility against the full lot register before preparing the list. The screened links omit unrecorded lots.

`coverage.csv` describes both populations. The linked analysis includes 800 links from 686 batches with at least one verified lot. The complete-input analysis uses 770 links from 658 batches. Both keep all finished batches in the monthly background. `associations.csv` reports each correlation and the paired changes, including a sensitivity analysis that rounds verified percentages to four decimals before ranking. Monthly background proportions are rounded to 13 decimals at the lot level to keep numerical ties.

For each population, initialize the generator with seed 20261220. Draw 10,000 lot samples followed by 10,000 joint samples. For each joint draw, sample batches with replacement within each contributing month, keeping all links of every sampled batch together. Recompute the background with one focal copy removed. Sample lots with replacement from the same full list, dropping any sampled lot with no retained links on both sides of the comparison. Calculate differences within each draw before taking percentile bounds. To reproduce seeded draws, preserve the original lexicographic order when assigning anonymous batch and lot keys.

## Prediction cohorts

| Comparison | Handling of the same five historical batches |
| --- | --- |
| [Table S4A](../monthly.py), 729 evaluation batches | Exclude them from each monthly training set before fitting any of the four models. Preserve QC eligibility and all evaluation rows. The 14-day training counts from January through July are 618, 692, 831, 935, 1,035, 1,087 and 1,231. |
| [Table S12B](../tabular_models/fixed_window_elastic_net.R), 755 evaluation batches | Retain the rows, reset the filled rate to missing, create indicators, then estimate medians and scaling separately in each inner and outer training split. Only the rate is masked. Use both delay assumptions. |
| [Table S4B](../tabular_models/paired.py), 503 evaluation batches | Use the independent [whole-lot evidence rule](yam_evidence.py). All contributing lots must qualify. None of the five batches belonged to these evaluation or training sets. |

For Table S4A, the output names in column order are `stage_means`, `original_no_dispersion`, `no_yam` and `original`. The pooled MAEs are 1.1784, 1.4243, 1.1817 and 1.4285 minutes. For Table S12B, the 14-day MAEs for material only, process plus material, and process plus missingness indicators are 1.3795, 1.3355 and 1.2855 minutes. Round the unrounded estimates directly to the precision used in each table or paragraph.
