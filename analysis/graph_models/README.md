# Prior-constrained cross-stage graph attention network (PC-CGAT)

We designed PC-CGAT for batch-level manufacturing data. The model name in this study refers to the permitted direction of information flow across stages. The prior is the recorded material use and the order of manufacturing stages. The arrows do not identify causal effects. The network uses standard [graph attention](https://arxiv.org/abs/1710.10903) operators implemented with [PyTorch Geometric](https://pytorch-geometric.readthedocs.io/en/latest/generated/torch_geometric.nn.conv.HeteroConv.html).

## From MES records to a prediction

1. [Graph construction](graph.py) creates one disconnected component per finished batch. Each contributing yam lot has its own node in that component. A lot reused in another batch is represented again. No lot identifiers, shared embeddings or messages cross batches.
2. The lot feature is its verified rejection rate. The process node receives three mean weights (compression, core and coated), two mean hardness values (compression and coated) and the coated minus core weight SD. The product node receives the daily QC mean for direct prediction or a constant for residual prediction. The optional summaries below enter the product node in addition to these inputs.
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
