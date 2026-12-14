# Repeated-simulation validation

200 independent synthetic cohorts and networks; 200 permutations per null-model test.

| Check | Share of runs |
|---|---|
| density within 10% of 0.008 | 84.5% |
| density, mean of estimates (target 0.008) | 0.00804 |
| density equals hand count to 1e-12 | 100.0% |
| within-group share of all ties within 0.05 of 0.15 | 97.0% |
| within-group share, mean (target 0.15) | 0.1519 |
| assortativity |r| < 0.10 without homophily | 87.0% |
| assortativity > 0.05 with planted homophily | 100.0% |
| null model: p < 0.05 when group structure exists (power) | 100.0% |
| null model: p < 0.05 when NO group structure (false-positive rate; nominal 5%) | 2.5% |

Exact-value checks from the single-run script (two-clique assortativity = 1, empty network undefined) are deterministic and are not repeated here.
