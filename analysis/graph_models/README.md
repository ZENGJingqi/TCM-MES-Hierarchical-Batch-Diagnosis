# Prior-constrained cross-stage graph attention network (PC-CGAT)

We designed PC-CGAT for batch-level manufacturing data. The model name in this study refers to the permitted direction of information flow across stages. The prior is the recorded material use and the order of manufacturing stages. The arrows do not identify causal effects. The network uses standard [graph attention](https://arxiv.org/abs/1710.10903) operators implemented with [PyTorch Geometric](https://pytorch-geometric.readthedocs.io/en/latest/generated/torch_geometric.nn.conv.HeteroConv.html).

## From MES records to a prediction

1. [Graph construction](graph.py) creates one disconnected component per finished batch. Each contributing yam lot has its own node in that component. A lot reused in another batch is represented again. No lot identifiers, shared embeddings or messages cross batches.
2. Each lot supplies its verified rejection rate. One process node receives three mean weights (compression, core and coated), two mean hardness values (compression and coated) and the coated minus core weight SD. The direct model uses the daily QC mean alone or with four lot summaries. The residual model uses a constant of one or the four summaries alone. The summaries replace the constant.
3. [Type-specific linear encoders](model.py) map inputs to 32 channels with ReLU. Each of two layers applies a separate GATConv to each relation. Self-relations are explicit. The other paths are yam to process and process to product. Incoming relation outputs are averaged, followed by ReLU. Layer one averages two heads and layer two uses one. With a single incoming lot the normalized attention weight is one before dropout.
4. A 32-unit ReLU hidden layer and a linear output predict a standardized target. Only the regression output enters the loss. The retained classification head is unused. [Monthly evaluation](../monthly.py) fits scalers on training batches, restores the target scale and adds back the daily QC mean only for residual predictions. We fit each month from scratch and average errors over five seeds.

## What the edge comparisons measure

| Saved model suffix | Yam to process | Product receives lot summaries | Interpretation |
| --- | --- | --- | --- |
| edge_only_linked | Yes | No | Individual rates reach the product through the process |
| edge_only_cut | No | No | No yam rate reaches the product |
| visible_linked | Yes | Yes | Both routes are present |
| visible_cut | No | Yes | Only summaries remain |

Summaries are count, mean, minimum and maximum. In the evaluation cohort each batch had one or two lots, so the count and extremes recover the individual rates as an unordered collection. The second pair tests the contribution of the route with those values retained. Cutting a relation empties its edge index while retaining the module and all self-relations. Linked and cut fits within each pair start with identical parameters and are trained separately. The same-day reassignment is a separate fixed-fit analysis.

Run `python -m unittest discover -s tests -p "test_graph_routes.py"` from the repository root. These synthetic checks do not estimate performance.

## Fixed-fit residual controls (Fig. 7G and Table S9, part A)

Run from the repository root with the [monthly input tables](../README.md). Add a text field `observed_ids` containing distinct, stable pseudonymous lot IDs separated by semicolons, one per rate. Preserve evaluation membership row order within each month for seeded permutations. IDs are used only to audit changes. Keep the input files private.

```sh
python -m analysis.monthly matched_batches.csv matched_members.csv residual_with_controls.csv --mode residual --rewiring-dir edge_controls
```

[Rewiring](rewiring.py) evaluates the recorded graph and five cyclic reassignments with each of five fitted residual models per month and route. Each reassignment redirects only lot-to-process edges within production date and lot count. Product summaries stay fixed where present. A reassigned edge may carry the same rate. Singleton strata stay unchanged. Unlike the refitted cuts in Fig. 7E–F, this measures sensitivity to changing one path at inference.

`replicates.csv` reports aggregate errors per seed and permutation. In `summary.csv`, delta is rewired minus recorded MAE in minutes, averaged over the 25 combinations. Minimum and maximum give their range. The denominator includes unchanged batches. Mean changed counts batches with different rate vectors per reassignment. Ever changed counts distinct batches affected at least once. The pooled calculation weights batches equally across months. No batch records are exported.

## Direct prediction and uniform attention (Fig. 7H and Table S19)

Run from the repository root using the same direct-mode batches and monthly memberships, including the semicolon-separated observed_ids used in the residual control.

```sh
python -m analysis.graph_models.direct_controls batches.csv members.csv direct_summary.csv
```

Graph uses learned attention. Mean fixes the attention logits at zero in each layer before training. Models with the _visible suffix retain the four original lot summaries at the batch node. The direct target is disintegration time in minutes. The history enters as a feature, so no residual offset is added.

Within each fitted model, five cyclic reassignments preserve production day and lot count. The output compares recorded and reassigned MAE across all batches and concordance across same-day pairs with unequal observed times. Predicted ties score one half. The conditional 95% limits (rank_low and rank_high) refer to recorded minus reassigned concordance on the proportion scale. Multiply by 100 for percentage points. Each of 10,000 draws resamples eligible days with replacement and retains every eligible pair on those days. Model fits and reassignments stay fixed. Apr-Jul pools April through July. Only aggregate statistics are written.
