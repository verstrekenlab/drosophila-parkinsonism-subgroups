# Why the NMF result depends on the order of the flies (investigation, 2026-12-19)

## Mechanism

`NMFVectorizer.fit` calls `non_negative_factorization(X, init="random", random_state=0, solver="mu",
beta_loss="kullback-leibler")`. X has one column per fly (1440 min x 4040 flies). With
`init="random"`, scikit-learn draws the initial per-fly loadings H (5 x n_flies) column by column
from the seeded generator. A different fly order therefore gives each fly a different starting
point. The KL multiplicative-update solver then converges to a different local optimum.
Nothing else in the pipeline depends on order:
- the smoothing is along time only (`sigma=[5, 0]`);
- `transform` is solved per fly;
- the cluster is the per-fly `argmax`.

Minimal test (400 flies): with the same random init permuted together with the flies
(`init="custom"`), the solution is identical (max |dW| = 1.6e-13). With `init="random"` on the
permuted order, the solution is different.

## Size of the effect (18 full refits, 4040 flies, settings as in the pipeline)

The refits were 10 random fly orders, 5 more seeds in the current order, a sorted order and the
order of the previous `meta.csv`. They fall into two groups:

| | runs | KL loss | vs current run: per-fly cluster | genotype means (5 comps) | A/B split (Fig. 2e, k=2) |
|---|---|---|---|---|---|
| best basin | 10/18 (incl. current `meta.csv` order = sorted order) | 1.3722-1.3743e7 | 90-100% same, ARI 0.75-1.0 | r >= 0.96 | identical in 9/10 |
| other local optima | 8/18 (incl. the previous `meta.csv` order) | 1.380-1.403e7 | 50-74% same, ARI 0.18-0.49 | r down to -0.01 | different (ARI vs paper <= 0.14 in 6/8) |

In the best basin the components match after reordering (r >= 0.988). All pairs of runs together:
median per-fly ARI 0.47.

## Compared with the paper

The published per-fly components (`_revision_pdfKO/ToSleepVector_aggregated_5c_all_pdf.csv`, 3788
flies in common) come from the best basin. For the best-basin runs:
- matched components r >= 0.97;
- 82-92% of flies in the same cluster (ARI 0.57-0.79);
- the genotype table correlates with `clustering/scale_sleep5.csv` at r >= 0.95 per component.

The runs in other local optima give 45-72% of flies in the same cluster.

The A/B split (Fig. 2e, NMF + sleep features, correlation/mcquitty) recomputed from best-basin runs
matches the paper except that VAC14 and VhaM8.9 move from A to B (ARI 0.69). One best-basin run
(perm7) gives exactly the paper split. `make figures` draws Fig. 2e from the shipped
`scale_sleep5.csv`, so Fig. 2e itself does not depend on the refit; Fig. 2d and the NMF
per-genotype plots do.

`init="nndsvda"` is order-independent: three orders gave the same loss to about 1e-15 relative.
It is also 3x faster, but it converges to a worse optimum (KL 1.3760e7): 67% of flies in the same
cluster, and 6 genotypes switch between A and B. So it is not a fix by itself.

## Recommendation (not applied)

1. Best of n random restarts: fit with seeds 0..9 on the sorted fly order and keep the lowest KL loss.
   About half of the starts reach the best basin, so 10 starts miss it with probability ~0.1%.
2. Ship the fitted components (W, 1440 x 5, a few kB) so that `make figures` only runs
   `transform`, which does not depend on order. The restarts (about 30 min in parallel) move to tier 2.

For the figures, the current output (sorted order, seed 0) is already in the best basin (KL within
0.006% of the best run). The recommended fix would leave Fig. 2d unchanged (component r >= 0.9998)
and change at most ~2% of the per-fly clusters. The output of the previous `meta.csv` order was in
a worse local optimum; that was the cause of the difference seen earlier.

## Decision (2026-12-20): train on the flies and order of the paper

The owner chose to reproduce the published result rather than add restarts. The training set
of the paper was recovered from the published per-fly table
(`_revision_pdfKO/ToSleepVector_aggregated_5c_all_pdf.csv`): its first 3923 rows, in the order of
the original metadata; the 71 pdf KO rows appended after them were not part of the training.
Candidates, scored against the published per-fly clusters:

| training set and order | flies | same cluster as published | A/B split |
|---|---|---|---|
| paper's 3923 flies, published order (now `data/meta_train.csv`) | 3923 | 99.5% (ARI 0.987) | identical (genotype means over the publication flies) |
| published table incl. the 71 pdf KO flies | 3994 | 93.0% | 6 genotypes moved |
| published order restricted to the 4040 sleep-feature flies | 3788 | 96.8% | VAC14, VhaM8.9 moved |
| 4040 flies: published order, then the others | 4040 | 89.8% | VAC14, VhaM8.9 moved |
| 4040 flies sorted (previous `meta.csv`) | 4040 | 91.1% | VAC14, VhaM8.9 moved |
| 4040 flies in the original metadata order | 4040 | 71.5% | 8 genotypes moved |

The remaining 0.5% is not an order effect: our per-fly vectors differ slightly from the paper's
(even the components implied by the published table give 99.0% on our vectors). The 206 training
flies outside the sleep-feature set were restored in `ethoscope_results_pub` (see
`cleanup/runs/2026-12-19_restore_nmf_training_flies/`) and their vectors are shipped.
