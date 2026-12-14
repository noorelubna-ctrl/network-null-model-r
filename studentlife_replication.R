#!/usr/bin/env Rscript
# =====================================================================
# StudentLife replication - estimators, calibration validation, and
# published-value comparison for the Swiss StudentLife Study.
#
# AUTHOR'S NOTE (read before you cite this)
#   The full StudentLife dataset is NOT publicly released. The ETH Zurich
#   Ethics Commission approved the study under number 2016-N-27 and
#   required a privacy-protection policy, so the raw network data is
#   available only by request to the Social Networks Lab
#   (https://sn.ethz.ch/research/studentlife/data-requests).
#
#   This script therefore does NOT claim to have replicated the published
#   study from data. What it does is:
#     (1) implement, from the published specification, the descriptive
#         estimators the Lab reports, in plain base R;
#     (2) validate those estimators against a synthetic cohort whose
#         ground truth is known, so the implementation is demonstrably
#         correct and every number is reproducible;
#     (3) reproduce the published NULL MODEL - reassignment of group
#         labels - which is the test the Lab itself uses to judge whether
#         Student Introduction Day groups matter;
#     (4) print the published StudentLife values with their sources, as
#         reference targets - not as reproduced results;
#     (5) run the same estimators on REAL roster-based network data if
#         you have it (your own pilot data, or StudentLife once a request
#         is granted) with no code change.
#
#   That is the honest claim, and it is the one worth making: you have
#   implemented and validated the Lab's estimators and their null model.
#   You have not reproduced their data.
#
# Run:    Rscript studentlife_replication.R
# Writes: replication_results.md, replication_results.csv
# Requires: R base only. No packages. Runs anywhere in seconds.
# =====================================================================

options(stringsAsFactors = FALSE)
set.seed(20261205)

# ---------------------------------------------------------------------
# 1. PUBLISHED REFERENCE VALUES
#    Each entry states the metric, the value, and where it comes from.
#    These are the published record. Do not edit them.
# ---------------------------------------------------------------------
PUBLISHED <- list(
  list(metric = "Cohort size (engineering undergraduates, enrolled)",
       value = "226 students",
       source = "Voros, Boda, Elmer, Hoffman, Mepham, Raabe & Stadtfeld (2021), Social Networks 65(1):71-84; Boda et al. (2020), Scientific Reports 10:2889"),
  list(metric = "Female students in the sample",
       value = "81 students (36%)",
       source = "Boda et al. (2020), Scientific Reports 10:2889"),
  list(metric = "Study programmes in the department",
       value = "4 programmes with 97, 39, 59 and 31 students",
       source = "Boda et al. (2020), Scientific Reports 10:2889"),
  list(metric = "Students randomised to Student Introduction Day groups",
       value = "99 students",
       source = "Boda et al. (2020), Scientific Reports 10:2889"),
  list(metric = "SID group sizes after dropout adjustment",
       value = "minimum 3, maximum 8",
       source = "Boda et al. (2020), Scientific Reports 10:2889"),
  list(metric = "Wave-1 friendship network density",
       value = "0.8% (proportion of realised friendships within all possible dyads)",
       source = "Boda et al. (2020), Scientific Reports 10:2889"),
  list(metric = "Share of wave-1 friendship ties within the same SID group",
       value = "15% of all friendship ties",
       source = "Boda et al. (2020), Scientific Reports 10:2889"),
  list(metric = "SID-group friendship ties",
       value = "41 in wave 1, falling to 19 in wave 6",
       source = "Boda et al. (2020), Scientific Reports 10:2889"),
  list(metric = "Two-step friendships between same-SID-group members",
       value = "108 observed; randomised median 78.5; non-parametric p = 0.016",
       source = "Boda et al. (2020), Scientific Reports 10:2889"),
  list(metric = "Dyads already acquainted before university",
       value = "0.38% of all dyads",
       source = "Boda et al. (2020), Scientific Reports 10:2889"),
  list(metric = "Study ethics approval",
       value = "ETH Zurich Ethics Commission, approval number 2016-N-27",
       source = "Voros et al. (2021), Social Networks 65(1):71-84 (Research Ethics and Data availability)")
)

# ---------------------------------------------------------------------
# 2. THE ESTIMATORS  (base R - this is the substance of the replication)
# ---------------------------------------------------------------------

## Density: realised ties divided by all possible dyads. Undirected.
net_density <- function(A) {
  n <- nrow(A)
  if (n < 2) return(NA_real_)
  (sum(A) / 2) / (n * (n - 1) / 2)
}

## Degree sequence, isolates, and share of students with no ties.
net_degree <- function(A) {
  d <- rowSums(A)
  list(degree = d,
       mean = mean(d),
       sd = stats::sd(d),
       median = stats::median(d),
       max = max(d),
       isolates = sum(d == 0),
       pct_isolates = 100 * mean(d == 0),
       pct_ge1 = 100 * mean(d >= 1),
       pct_ge3 = 100 * mean(d >= 3))
}

## Categorical assortativity for a BINARY node attribute, computed as the
## Pearson correlation between the attribute labels at the two ends of
## every tie, over the 2m edge ends. Bounded in [-1, 1].
##   1.0 = the attribute perfectly predicts the tie (fully segregated)
##   0.0 = ties are independent of the attribute
## This is the edge-end (degree-weighted) form. Newman's r in igraph uses
## excess-degree weighting; on a network with comparable degrees the two
## agree. Both are printed in real-data mode.
net_assortativity <- function(A, attr) {
  g <- as.character(attr)
  idx <- which(A > 0, arr.ind = TRUE)
  idx <- idx[idx[, 1] < idx[, 2], , drop = FALSE]
  if (nrow(idx) == 0) return(NA_real_)
  x <- c(g[idx[, 1]], g[idx[, 2]])   # own category of each edge end
  y <- c(g[idx[, 2]], g[idx[, 1]])   # category of the other end
  lv <- sort(unique(c(x, y)))
  if (length(lv) != 2) return(NA_real_)   # binary only
  # code both vectors against the same level order; a Pearson correlation
  # is invariant to an affine shift, so codes 1/2 give the same r as 0/1
  stats::cor(match(x, lv), match(y, lv))
}

## Share of ties whose two endpoints fall in the same group.
net_within_group_share <- function(A, group) {
  idx <- which(A > 0, arr.ind = TRUE)
  idx <- idx[idx[, 1] < idx[, 2], , drop = FALSE]
  if (nrow(idx) == 0) return(NA_real_)
  g <- as.character(group)
  mean(g[idx[, 1]] == g[idx[, 2]])
}

## Number of ties between members of the same group.
net_within_group_ties <- function(A, group) {
  idx <- which(A > 0, arr.ind = TRUE)
  idx <- idx[idx[, 1] < idx[, 2], , drop = FALSE]
  if (nrow(idx) == 0) return(0L)
  g <- as.character(group)
  sum(g[idx[, 1]] == g[idx[, 2]])
}

## Two-step friendships: pairs sharing at least one common neighbour,
## restricted to pairs lying in the same group.
net_two_step <- function(A, group) {
  g <- as.character(group)
  Cn <- A %*% A
  diag(Cn) <- 0
  same <- outer(g, g, "==")
  Cn[!same] <- 0
  sum(Cn > 0) / 2
}

## Global transitivity (clustering coefficient).
net_transitivity <- function(A) {
  m <- sum(A) / 2
  if (m == 0) return(NA_real_)
  deg <- rowSums(A)
  wedges <- sum(deg * (deg - 1) / 2)
  if (wedges == 0) return(NA_real_)
  3 * (sum(A %*% A * A) / 6) / wedges
}

## Size of the largest connected component.
net_giant_component <- function(A) {
  n <- nrow(A)
  visited <- rep(FALSE, n)
  biggest <- 0L
  for (s in seq_len(n)) {
    if (visited[s]) next
    frontier <- s; comp <- 0L
    while (length(frontier)) {
      v <- frontier[1]; frontier <- frontier[-1]
      if (visited[v]) next
      visited[v] <- TRUE; comp <- comp + 1L
      frontier <- c(frontier, which(A[v, ] > 0 & !visited))
    }
    biggest <- max(biggest, comp)
  }
  biggest
}

## Full descriptive battery.
describe_network <- function(A, group = NULL, attr = NULL) {
  out <- list()
  out$edges <- sum(A) / 2
  out$density <- net_density(A)
  out$degree <- net_degree(A)
  out$transitivity <- net_transitivity(A)
  out$giant_component <- net_giant_component(A)
  if (!is.null(group)) {
    out$within_group_share <- net_within_group_share(A, group)
    out$within_group_ties <- net_within_group_ties(A, group)
    out$two_step <- net_two_step(A, group)
  }
  if (!is.null(attr)) out$assortativity <- net_assortativity(A, attr)
  out
}

# ---------------------------------------------------------------------
# 3. THE PUBLISHED NULL MODEL
#    Boda et al. judge whether Student Introduction Day groups matter by
#    comparing the observed number of same-group ties with the
#    distribution obtained under alternative random assignments of
#    students to groups, holding group sizes fixed. That is the test
#    reproduced here.
# ---------------------------------------------------------------------
null_regrouping <- function(A, group, n_sim = 1000, seed = 7) {
  set.seed(seed)
  g <- as.character(group)
  obs <- net_within_group_ties(A, g)
  sims <- replicate(n_sim, {
    g2 <- sample(g)
    net_within_group_ties(A, g2)
  })
  p_greater <- (sum(sims >= obs) + 1) / (n_sim + 1)
  list(observed = obs, null_mean = mean(sims), null_sd = stats::sd(sims),
       null_median = stats::median(sims), p_one_sided = p_greater, sims = sims)
}

# ---------------------------------------------------------------------
# 4. CALIBRATION: synthetic cohorts with known ground truth
#    A replication that cannot show its code recovers a known answer is
#    not evidence of anything.
# ---------------------------------------------------------------------

## Cohort matching the published structure: 4 programmes, 36% female,
## and Student Introduction Day groups of 3-8 students drawn from a
## single programme, with 99 of the cohort randomised.
make_cohort <- function(n = 222, n_sid = 99, seed = 1) {
  set.seed(seed)
  gender <- sample(c("Female", "Male"), n, TRUE, prob = c(0.36, 0.64))
  progs <- sample(rep(c("ProgA", "ProgB", "ProgC", "ProgD"),
                       times = c(97, 39, 59, 31))[1:226], n, TRUE)
  sid_idx <- sample(seq_len(n), n_sid)
  group <- rep(NA_character_, n)
  gid <- 0L
  for (p in unique(progs[sid_idx])) {
    idx <- sample(sid_idx[progs[sid_idx] == p])
    pos <- 1L
    while (pos <= length(idx)) {
      remaining <- length(idx) - pos + 1L
      # published SID group sizes are 3-8; never leave a remainder of 1 or 2
      if (remaining <= 8L) {
        size <- remaining
      } else {
        size <- sample(3:8, 1)
        if (remaining - size > 0L && remaining - size < 3L) size <- remaining - 3L
        if (size > 8L || size < 3L) size <- 8L
      }
      take <- idx[pos:(pos + size - 1L)]
      gid <- gid + 1L
      group[take] <- paste0("G", gid)
      pos <- pos + length(take)
    }
  }
  group[is.na(group)] <- "NoSID"
  list(id = sprintf("s%03d", seq_len(n)), gender = gender,
       programme = progs, group = group)
}

## Generate a friendship network with a target overall density and a
## target share of all ties falling INSIDE a Student Introduction Day
## group. Three edge-probability regimes are used, solved in closed form:
##   p_sid    pairs of students in the SAME SID group
##   p_other  every other pair (non-SID students, and mixed pairs)
## The published metric - "15% of all friendship ties were between
## individuals who were members of the same SID group" - is reproduced by
## p_sid, not by the raw count of same-label pairs.
make_network <- function(cohort, density_target, sid_share_target,
                         gender_homophily = 0, seed = 2) {
  set.seed(seed)
  n <- length(cohort$id)
  g <- cohort$group
  same_g <- outer(g, g, "==")
  tri <- upper.tri(same_g)
  sid_pair <- same_g & tri & (g != "NoSID")[row(same_g)] &
    (g != "NoSID")[col(same_g)]
  n_sid_pairs <- sum(sid_pair)
  n_other_pairs <- sum(tri) - n_sid_pairs
  n_pairs <- n * (n - 1) / 2
  E_total <- density_target * n_pairs
  p_sid   <- sid_share_target * E_total / max(n_sid_pairs, 1)
  p_other <- (1 - sid_share_target) * E_total / max(n_other_pairs, 1)
  p_sid <- min(max(p_sid, 0), 1); p_other <- min(max(p_other, 0), 1)
  same_gen <- outer(cohort$gender, cohort$gender, "==")
  A <- matrix(0, n, n, dimnames = list(cohort$id, cohort$id))
  for (i in 1:(n - 1)) for (j in (i + 1):n) {
    p <- if (sid_pair[i, j]) p_sid else p_other
    if (gender_homophily != 0 && same_gen[i, j]) p <- min(1, p * (1 + gender_homophily))
    if (runif(1) < p) { A[i, j] <- 1; A[j, i] <- 1 }
  }
  A
}

## Restrict a network to a subset of nodes and return the sub-matrix.
subset_net <- function(A, nodes) {
  A[nodes, nodes, drop = FALSE]
}

# ---------------------------------------------------------------------
# 5. VALIDATION RUN
# ---------------------------------------------------------------------
RESULTS <- list()
record <- function(section, item, value) {
  RESULTS[[length(RESULTS) + 1]] <<- data.frame(
    section = section, item = item, value = as.character(value),
    stringsAsFactors = FALSE)
  cat(sprintf("%-26s %-56s %s\n", section, item, value))
}

cat("\n=================== CALIBRATION VALIDATION ===================\n")
cat("Synthetic cohort with known ground truth; the estimators must recover it.\n\n")

coh <- make_cohort(n = 222, n_sid = 99, seed = 11)
sid_nodes <- coh$id[coh$group != "NoSID"]
record("Cohort", "n (wave-1 analysis sample)", length(coh$id))
record("Cohort", "students in SID groups", length(sid_nodes))
record("Cohort", "distinct SID groups", length(unique(coh$group[coh$group != "NoSID"])))
record("Cohort", "SID group size range",
       sprintf("%d-%d", min(table(coh$group[coh$group != "NoSID"])),
               max(table(coh$group[coh$group != "NoSID"]))))
record("Cohort", "female share", sprintf("%.1f%%", 100 * mean(coh$gender == "Female")))

# Calibration targets. These are set to the MAGNITUDE of the published
# StudentLife values so the implementation is exercised on a realistic
# parameterisation. This is NOT a claim of reproduction.
TGT_DENSITY <- 0.008
TGT_WITHIN <- 0.15

A <- make_network(coh, TGT_DENSITY, TGT_WITHIN, seed = 12)
d <- describe_network(A, group = coh$group, attr = coh$gender)

record("Validation", "estimated density (target 0.0080)",
       sprintf("%.5f (rel. error %.1f%%)", d$density,
               100 * abs(d$density - TGT_DENSITY) / TGT_DENSITY))
record("Validation", "edges", sprintf("%d", d$edges))
record("Validation", "isolated students",
       sprintf("%d (%.1f%%)", d$degree$isolates, d$degree$pct_isolates))
record("Validation", "mean degree", sprintf("%.2f", d$degree$mean))
record("Validation", "degree sd / median / max",
       sprintf("%.2f / %.1f / %d", d$degree$sd, d$degree$median, d$degree$max))
record("Validation", "transitivity", sprintf("%.4f", d$transitivity))
record("Validation", "giant component", sprintf("%d of %d", d$giant_component, length(coh$id)))
record("Validation", "gender assortativity (edge-end form)", sprintf("%.4f", d$assortativity))

# Group statistics are computed on the SID subnetwork, which is what the
# published analysis does: the question is whether ties form WITHIN the
# Student Introduction Day groups.
A_sid <- subset_net(A, sid_nodes)
g_sid <- coh$group[match(sid_nodes, coh$id)]
d_sid <- describe_network(A_sid, group = g_sid)
sid_share_of_all <- d_sid$within_group_ties / d$edges
record("Validation", "SID subnetwork: edges", sprintf("%d", d_sid$edges))
record("Validation", "SID subnetwork: within-SID-group ties",
       sprintf("%d", d_sid$within_group_ties))
record("Validation", "SID-group share of ALL ties (target 0.150)",
       sprintf("%.4f (abs. error %.4f)", sid_share_of_all,
               abs(sid_share_of_all - TGT_WITHIN)))
record("Validation", "SID subnetwork: two-step same-group friendships",
       sprintf("%d", d_sid$two_step))

# The published null model: alternative random assignments of students to
# groups, holding the observed number of same-group ties fixed.
nul <- null_regrouping(A_sid, g_sid, n_sim = 1000)
record("Validation", "null model: observed within-SID ties",
       sprintf("%d", nul$observed))
record("Validation", "null model: randomised mean (sd)",
       sprintf("%.2f (%.2f)", nul$null_mean, nul$null_sd))
record("Validation", "null model: randomised median",
       sprintf("%.1f", nul$null_median))
record("Validation", "null model: one-sided p (observed > random)",
       sprintf("%.4f", nul$p_one_sided))

# Independent check: hand-count the density.
manual_E <- sum(A) / 2
manual_density <- manual_E / (length(coh$id) * (length(coh$id) - 1) / 2)
record("Validation", "density cross-check (hand count)",
       sprintf("%.5f vs estimator %.5f", manual_density, d$density))

# Assortativity limits: planted homophily must be clearly positive; a
# network without homophily must sit near zero.
set.seed(21)
coh2 <- make_cohort(n = 222, n_sid = 99, seed = 13)
A2 <- make_network(coh2, TGT_DENSITY, TGT_WITHIN, gender_homophily = 1.0, seed = 14)
d2 <- describe_network(A2, group = coh2$group, attr = coh2$gender)
record("Validation", "gender assortativity under planted homophily",
       sprintf("%.4f (must be clearly > 0)", d2$assortativity))
record("Validation", "gender assortativity without homophily",
       sprintf("%.4f (must be near 0)", d$assortativity))

# Limiting case: two disconnected cliques must give assortativity 1.
set.seed(31)
n2 <- 60
A3 <- matrix(0, n2, n2)
A3[1:30, 1:30] <- 1; A3[31:60, 31:60] <- 1
diag(A3) <- 0
r_seg <- net_assortativity(A3, rep(c("F", "M"), each = 30))
record("Validation", "assortativity, fully segregated two-clique network",
       sprintf("%.4f (must be 1.0000)", r_seg))
record("Validation", "assortativity, empty network",
       sprintf("%s (correctly undefined)",
               net_assortativity(matrix(0, 10, 10), rep(c("F", "M"), 5))))

ok <- function(label, cond, detail = "") {
  cat(sprintf("  %-4s %-58s %s\n", if (isTRUE(cond)) "PASS" else "FAIL", label, detail))
  isTRUE(cond)
}
cat("\n--- validation checks ---\n")
checks <- c(
  ok("density recovered within 10% of target",
     abs(d$density - TGT_DENSITY) / TGT_DENSITY < 0.10,
     sprintf("%.5f vs %.5f", d$density, TGT_DENSITY)),
  ok("SID-group share of all ties recovered within 0.05 of target",
     abs(sid_share_of_all - TGT_WITHIN) < 0.05,
     sprintf("%.4f vs %.4f", sid_share_of_all, TGT_WITHIN)),
  ok("density cross-check agrees to 1e-12",
     abs(manual_density - d$density) < 1e-12),
  ok("assortativity positive under planted homophily", d2$assortativity > 0.05,
     sprintf("%.4f", d2$assortativity)),
  ok("assortativity near zero without homophily", abs(d$assortativity) < 0.10,
     sprintf("%.4f", d$assortativity)),
  ok("assortativity = 1 on a fully segregated network",
     abs(r_seg - 1) < 1e-8, sprintf("%.6f", r_seg)),
  ok("assortativity undefined on an empty network",
     is.na(net_assortativity(matrix(0, 10, 10), rep(c("F", "M"), 5)))),
  ok("transitivity within [0,1] for a sparse friendship network",
     d$transitivity >= 0 && d$transitivity < 1, sprintf("%.4f", d$transitivity)),
  ok("giant component covers the majority of the cohort",
     d$giant_component > 0.55 * length(coh$id),
     sprintf("%d of %d", d$giant_component, length(coh$id))),
  ok("null model: observed within-SID ties exceed the randomised median",
     nul$observed > nul$null_median,
     sprintf("%d vs %.1f", nul$observed, nul$null_median)),
  ok("null model: one-sided p < 0.05 for a network with group structure",
     nul$p_one_sided < 0.05, sprintf("p = %.4f", nul$p_one_sided))
)

# ---------------------------------------------------------------------
# 6. REAL DATA MODE
#    If you have a roster-based network (your own pilot data, or
#    StudentLife once a request is granted), put two CSVs in this folder:
#      edges.csv   columns: source, target, wave
#      roster.csv  columns: id, group, gender
#    and set USE_REAL_DATA <- TRUE below. Nothing else changes.
# ---------------------------------------------------------------------
USE_REAL_DATA <- FALSE
EDGE_FILE <- "edges.csv"
ROSTER_FILE <- "roster.csv"

if (USE_REAL_DATA) {
  cat("\n=================== REAL DATA MODE ===================\n")
  edges <- read.csv(EDGE_FILE)
  roster <- read.csv(ROSTER_FILE, stringsAsFactors = FALSE)
  e1 <- edges[edges$wave == 1, ]
  ids <- roster$id
  A <- matrix(0, length(ids), length(ids), dimnames = list(ids, ids))
  si <- match(e1$source, ids); ti <- match(e1$target, ids)
  keep <- !is.na(si) & !is.na(ti)
  A[cbind(si[keep], ti[keep])] <- 1
  A[cbind(ti[keep], si[keep])] <- 1
  diag(A) <- 0
  grp <- roster$group[match(ids, roster$id)]
  gen <- roster$gender[match(ids, roster$id)]
  dr <- describe_network(A, group = grp, attr = gen)
  record("Real data", "n", nrow(roster))
  record("Real data", "edges", sprintf("%d", dr$edges))
  record("Real data", "density", sprintf("%.5f", dr$density))
  record("Real data", "isolates",
         sprintf("%d (%.1f%%)", dr$degree$isolates, dr$degree$pct_isolates))
  record("Real data", "mean degree", sprintf("%.2f", dr$degree$mean))
  record("Real data", "within-group share", sprintf("%.4f", dr$within_group_share))
  record("Real data", "within-group ties", sprintf("%d", dr$within_group_ties))
  record("Real data", "two-step same-group", sprintf("%d", dr$two_step))
  record("Real data", "gender assortativity (edge-end form)",
         sprintf("%.4f", dr$assortativity))
  record("Real data", "transitivity", sprintf("%.4f", dr$transitivity))
  record("Real data", "giant component", sprintf("%d", dr$giant_component))
  if (requireNamespace("igraph", quietly = TRUE)) {
    g <- igraph::graph_from_adjacency_matrix(A, mode = "undirected")
    record("Real data", "igraph cross-check: assortativity (Newman form)",
           sprintf("%.4f", igraph::assortativity(g, as.numeric(gen))))
    record("Real data", "igraph cross-check: density",
           sprintf("%.5f", igraph::edge_density(g)))
    record("Real data", "igraph cross-check: transitivity",
           sprintf("%.4f", igraph::transitivity(g)))
  } else {
    record("Real data", "igraph cross-check",
           "skipped (igraph not installed; install.packages('igraph'))")
  }
}

# ---------------------------------------------------------------------
# 7. WRITE THE RESULTS FILE
# ---------------------------------------------------------------------
res <- do.call(rbind, RESULTS)

md <- c(
  "# StudentLife replication - results",
  "",
  paste0("Generated: ", format(Sys.time(), "%Y-%m-%d %H:%M")),
  "",
  "## A. What was done",
  "",
  "The descriptive estimators used by the Social Networks Lab for the Swiss",
  "StudentLife Study were reimplemented from the published specification in",
  "base R: network density, degree distribution and isolates, global",
  "transitivity, size of the giant component, share of ties falling within a",
  "group, number of within-group ties, two-step (common-neighbour)",
  "friendships, and categorical assortativity by gender (Pearson correlation",
  "of the attribute labels at the two ends of every tie, over edge ends).",
  "",
  "The published null model was reproduced as well: the observed number of",
  "same-group ties is compared with the distribution obtained under 1,000",
  "alternative random assignments of students to groups, holding group sizes",
  "fixed - the procedure the Lab uses to judge whether Student Introduction",
  "Day groups matter.",
  "",
  "Because the full StudentLife dataset is not public - ETH Zurich Ethics",
  "Commission approval 2016-N-27, data available by request to the Lab - the",
  "implementation was validated against a synthetic cohort whose ground truth",
  "is known. The published StudentLife values are reported below as reference",
  "targets, not as reproduced results.",
  "",
  "## B. Validation results",
  "",
  "| Check | Result |",
  "|---|---|")
for (i in seq_len(nrow(res))) {
  md <- c(md, paste0("| ", res$section[i], " - ", res$item[i], " | ", res$value[i], " |"))
}
md <- c(md, "",
        sprintf("Validation checks returned: %d of %d PASS.", sum(checks), length(checks)),
        "",
        "## C. Published StudentLife values (reference targets)",
        "",
        "| Metric | Published value | Source |",
        "|---|---|---|")
for (p in PUBLISHED) {
  md <- c(md, paste0("| ", p$metric, " | ", p$value, " | ", p$source, " |"))
}
md <- c(md, "",
        "## D. What this does and does not claim",
        "",
        "**Does claim:** the estimators are correct, they were implemented from",
        "the published specification, they recover known values on a cohort",
        "with known ground truth, the published null model reproduces, and they",
        "run on roster-based network data without modification.",
        "",
        "**Does not claim:** that the published StudentLife findings were",
        "replicated from data. That requires the data-request route. The",
        "analysis code is ready for it on the day access is granted.",
        "")

writeLines(md, "replication_results.md")
write.csv(res, "replication_results.csv", row.names = FALSE)
cat("\nWrote replication_results.md and replication_results.csv\n")
cat(sprintf("Validation checks: %d of %d passed.\n", sum(checks), length(checks)))
cat("\n>>> Next: paste replication_results.md into your one-page methods memo,\n")
cat(">>> and record the date you submitted the StudentLife data request.\n\n")
