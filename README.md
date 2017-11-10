# Company Cost Clustering

Groups 29 companies by eight cost and sales measures, then tests whether the groups are real.
Base R plus the `cluster` package that ships with it.

```bash
Rscript Clustering.R
```

## Features

1. **Cluster**: scales the data, then runs hierarchical clustering and k-means.
2. **Compare linkages**: cophenetic correlation, i.e. how faithfully each dendrogram keeps the original distances.
3. **Choose k**: mean silhouette for five methods (including Ward and PAM), and the gap statistic.
4. **Test stability**: re-clusters 500 random 80% subsamples and measures how well each cluster reappears (Jaccard overlap).
5. **Plot**: clusters on the first two principal components, which hold 71% of the variance.
6. **Find the drivers**: the share of each variable's variance that lies between clusters.
7. **Test against no clusters**: compares the best silhouette with data simulated from a single normal group. It allows for having searched over k, and corrects a small-sample bias with a double bootstrap.
8. **Consensus map**: how often each pair of companies lands in the same cluster across 500 subsamples.

![Gap statistic by k, and the k-means clusters on two principal components](figures/summary.png)

| k-means cluster (k = 3) | Size | Stability |
|---|---|---|
| BP, Oil&Gas, Yashida: high sales and surcharges | 3 | 0.89 |
| CA Gas, KAKA sales: negative cost with load, low rate of return | 2 | 0.97 |
| Everyone else | 24 | 0.97 |

- Silhouette picks k = 3 for k-means, Ward and complete linkage (0.51), but k = 2 for average linkage and PAM.
- The gap statistic picks k = 1 (first-SE-max rule), so it finds no evidence for separate clusters. It passes its k = 1 value again from k = 6, so it is not decisive.
- High stability here mostly means the five outliers sit far from the rest.
- Average linkage keeps distances best (cophenetic correlation 0.95, against 0.85 to 0.87 for the others).
- Cost with load (0.86), surcharges (0.83) and sales (0.77) separate the clusters most; wear and tear (0.19) barely matters.

| Null test | Best k | Silhouette | p |
|---|---|---|---|
| All 29 companies | 3 | 0.51 | 0.001 |
| Main group only (24) | 5 | 0.24 | 0.03 |

- The main group is borderline. Its p moves between about 0.03 and 0.05 with the random seed, and its silhouette is low.

![Share of subsamples in which each pair of companies clusters together](figures/consensus.png)

