# Network statistics and a random-assignment null model in R

Noor-E-Lubna Asha

## What I reproduced
An independent reimplementation, in base R, of methods described in published Social Networks Lab research, mainly the permutation test in Boda et al. (2020): https://doi.org/10.1038/s41598-020-59594-z

- Network statistics: density, degree distribution and isolates, global transitivity, giant component, within-group ties and share, two-step same-group friendships, binary-attribute assortativity
- A null model that compares the observed number of same-group ties with 1,000 alternative random assignments of students to groups, keeping group sizes fixed (labels are permuted among the students who were in groups)

## How I validated it
I used synthetic networks with known properties, not the study data.

- Networks generated: a synthetic cohort of 222 students (4 programmes, 99 in groups of 3-8) with one network drawn at seed 12; a second cohort with planted gender homophily (seed 14); a two-clique network (60 nodes) and an empty network. The single-run script uses fixed seeds; the repeated version is below.
- Expected result, set in advance: density near 0.008 (within 10%); within-group share of all ties near 0.15 (within 0.05); assortativity clearly positive with planted homophily, near 0 without, exactly 1 for two disconnected cliques and undefined for an empty network; density equal to a hand count; null-model p < 0.05 for a network with group structure.
- Result obtained (single run): 11 of 11 checks passed. Density 0.00840, within-group share 0.1359, assortativity 0.2460 (planted) and -0.0131 (none), null-model p = 0.0010. See `replication_results.md`.

The synthetic network is built with extra ties inside groups, so the null-model check confirms the test can detect structure that was put there. It does not show how the test behaves on real data.

`validation_many_seeds.R` repeats the checks on 200 independent synthetic cohorts (results in `validation_many_seeds.md`):

- Estimator bias is negligible: mean density 0.00804 (target 0.008), mean within-group share 0.152 (target 0.15).
- The null model detected planted group structure in 100% of runs, and falsely flagged a network with no group structure in 2.5% of runs (nominal 5%).
- Some tolerance checks do not pass every time, because networks with about 200 ties have sampling noise: density fell within 10% of target in 84.5% of runs, and gender assortativity stayed within ±0.10 without homophily in 87%. These are properties of the simulation, not estimator errors.

## What I have not done
- I have not analysed the Swiss StudentLife data or reproduced the paper's published estimates. The published values in the output are reference targets, not results.
- I have not independently specified and defended a stochastic actor-oriented model.
- Synthetic cohort size (222) and female share (32.9%) differ slightly from the published cohort (226; 36%).

## How to run
R 4.3.3; packages: none (base R only). The script runs in under a second.

    Rscript studentlife_replication.R      # single run, under a second
    Rscript validation_many_seeds.R        # 200 repetitions, about 30 seconds

Random seeds are set in the script (global 20261205; cohorts 11 and 13; networks 12 and 14; null model 7). Expected output: `replication_results.md` and `replication_results.csv`. To use real roster data, add `edges.csv` and `roster.csv` and set `USE_REAL_DATA <- TRUE`.
