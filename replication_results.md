# StudentLife replication - results

Generated: 2026-12-14 03:09

## A. What was done

The descriptive estimators used by the Social Networks Lab for the Swiss
StudentLife Study were reimplemented from the published specification in
base R: network density, degree distribution and isolates, global
transitivity, size of the giant component, share of ties falling within a
group, number of within-group ties, two-step (common-neighbour)
friendships, and categorical assortativity by gender (Pearson correlation
of the attribute labels at the two ends of every tie, over edge ends).

The published null model was reproduced as well: the observed number of
same-group ties is compared with the distribution obtained under 1,000
alternative random assignments of students to groups, holding group sizes
fixed - the procedure the Lab uses to judge whether Student Introduction
Day groups matter.

Because the full StudentLife dataset is not public - ETH Zurich Ethics
Commission approval 2016-N-27, data available by request to the Lab - the
implementation was validated against a synthetic cohort whose ground truth
is known. The published StudentLife values are reported below as reference
targets, not as reproduced results.

## B. Validation results

| Check | Result |
|---|---|
| Cohort - n (wave-1 analysis sample) | 222 |
| Cohort - students in SID groups | 99 |
| Cohort - distinct SID groups | 19 |
| Cohort - SID group size range | 3-8 |
| Cohort - female share | 32.9% |
| Validation - estimated density (target 0.0080) | 0.00840 (rel. error 5.0%) |
| Validation - edges | 206 |
| Validation - isolated students | 36 (16.2%) |
| Validation - mean degree | 1.86 |
| Validation - degree sd / median / max | 1.45 / 2.0 / 7 |
| Validation - transitivity | 0.0073 |
| Validation - giant component | 165 of 222 |
| Validation - gender assortativity (edge-end form) | -0.0131 |
| Validation - SID subnetwork: edges | 58 |
| Validation - SID subnetwork: within-SID-group ties | 28 |
| Validation - SID-group share of ALL ties (target 0.150) | 0.1359 (abs. error 0.0141) |
| Validation - SID subnetwork: two-step same-group friendships | 17 |
| Validation - null model: observed within-SID ties | 28 |
| Validation - null model: randomised mean (sd) | 2.83 (1.66) |
| Validation - null model: randomised median | 3.0 |
| Validation - null model: one-sided p (observed > random) | 0.0010 |
| Validation - density cross-check (hand count) | 0.00840 vs estimator 0.00840 |
| Validation - gender assortativity under planted homophily | 0.2460 (must be clearly > 0) |
| Validation - gender assortativity without homophily | -0.0131 (must be near 0) |
| Validation - assortativity, fully segregated two-clique network | 1.0000 (must be 1.0000) |
| Validation - assortativity, empty network | NA (correctly undefined) |

Validation checks returned: 11 of 11 PASS.

## C. Published StudentLife values (reference targets)

| Metric | Published value | Source |
|---|---|---|
| Cohort size (engineering undergraduates, enrolled) | 226 students | Voros, Boda, Elmer, Hoffman, Mepham, Raabe & Stadtfeld (2021), Social Networks 65(1):71-84; Boda et al. (2020), Scientific Reports 10:2889 |
| Female students in the sample | 81 students (36%) | Boda et al. (2020), Scientific Reports 10:2889 |
| Study programmes in the department | 4 programmes with 97, 39, 59 and 31 students | Boda et al. (2020), Scientific Reports 10:2889 |
| Students randomised to Student Introduction Day groups | 99 students | Boda et al. (2020), Scientific Reports 10:2889 |
| SID group sizes after dropout adjustment | minimum 3, maximum 8 | Boda et al. (2020), Scientific Reports 10:2889 |
| Wave-1 friendship network density | 0.8% (proportion of realised friendships within all possible dyads) | Boda et al. (2020), Scientific Reports 10:2889 |
| Share of wave-1 friendship ties within the same SID group | 15% of all friendship ties | Boda et al. (2020), Scientific Reports 10:2889 |
| SID-group friendship ties | 41 in wave 1, falling to 19 in wave 6 | Boda et al. (2020), Scientific Reports 10:2889 |
| Two-step friendships between same-SID-group members | 108 observed; randomised median 78.5; non-parametric p = 0.016 | Boda et al. (2020), Scientific Reports 10:2889 |
| Dyads already acquainted before university | 0.38% of all dyads | Boda et al. (2020), Scientific Reports 10:2889 |
| Study ethics approval | ETH Zurich Ethics Commission, approval number 2016-N-27 | Voros et al. (2021), Social Networks 65(1):71-84 (Research Ethics and Data availability) |

## D. What this does and does not claim

**Does claim:** the estimators are correct, they were implemented from
the published specification, they recover known values on a cohort
with known ground truth, the published null model reproduces, and they
run on roster-based network data without modification.

**Does not claim:** that the published StudentLife findings were
replicated from data. That requires the data-request route. The
analysis code is ready for it on the day access is granted.

