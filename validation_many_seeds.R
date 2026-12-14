#!/usr/bin/env Rscript
# Repeated-simulation validation of the estimators in studentlife_replication.R.
# The functions are loaded from that file without running its validation run.
# Run: Rscript validation_many_seeds.R      Writes: validation_many_seeds.md
# Tolerances are the same ones the single-run script uses. They were fixed
# before this script was run.

options(stringsAsFactors = FALSE)
exprs <- parse("studentlife_replication.R")
for (e in exprs) {
  if (is.call(e) && identical(e[[1]], as.name("<-")) &&
      is.call(e[[3]]) && identical(e[[3]][[1]], as.name("function"))) eval(e, globalenv())
}

N_REP <- 200
N_SIM <- 200            # permutations per null-model test
TGT_DENSITY <- 0.008; TGT_WITHIN <- 0.15

one_rep <- function(s) {
  coh <- make_cohort(n = 222, n_sid = 99, seed = 1000 + s)
  sid_nodes <- coh$id[coh$group != "NoSID"]
  g_sid <- coh$group[match(sid_nodes, coh$id)]
  # (a) network WITH group structure and no gender homophily
  A <- make_network(coh, TGT_DENSITY, TGT_WITHIN, seed = 2000 + s)
  d <- describe_network(A, group = coh$group, attr = coh$gender)
  A_sid <- A[sid_nodes, sid_nodes]
  within <- net_within_group_ties(A_sid, g_sid)
  nul <- null_regrouping(A_sid, g_sid, n_sim = N_SIM, seed = 3000 + s)
  # (b) planted gender homophily
  A2 <- make_network(coh, TGT_DENSITY, TGT_WITHIN, gender_homophily = 1.0, seed = 4000 + s)
  r2 <- net_assortativity(A2, coh$gender)
  # (c) NO group structure: same tie probability for every pair
  n <- 222; n_pairs <- n * (n - 1) / 2
  g <- coh$group; tri <- upper.tri(matrix(0, n, n))
  sg <- outer(g, g, "==") & tri & (g != "NoSID")[row(tri)] & (g != "NoSID")[col(tri)]
  A0 <- make_network(coh, TGT_DENSITY, sum(sg) / n_pairs, seed = 5000 + s)
  A0s <- A0[sid_nodes, sid_nodes]
  nul0 <- null_regrouping(A0s, g_sid, n_sim = N_SIM, seed = 6000 + s)
  c(density = d$density,
    share = within / d$edges,
    assort0 = d$assortativity, assort1 = r2,
    p_struct = nul$p_one_sided, p_none = nul0$p_one_sided,
    dens_hand = (sum(A) / 2) / n_pairs)
}

R <- t(sapply(seq_len(N_REP), one_rep))
pr <- function(x) sprintf("%.1f%%", 100 * mean(x))
rows <- list(
  c("density within 10% of 0.008", pr(abs(R[, "density"] - TGT_DENSITY) / TGT_DENSITY < 0.10)),
  c("density, mean of estimates (target 0.008)", sprintf("%.5f", mean(R[, "density"]))),
  c("density equals hand count to 1e-12", pr(abs(R[, "density"] - R[, "dens_hand"]) < 1e-12)),
  c("within-group share of all ties within 0.05 of 0.15", pr(abs(R[, "share"] - TGT_WITHIN) < 0.05)),
  c("within-group share, mean (target 0.15)", sprintf("%.4f", mean(R[, "share"]))),
  c("assortativity |r| < 0.10 without homophily", pr(abs(R[, "assort0"]) < 0.10)),
  c("assortativity > 0.05 with planted homophily", pr(R[, "assort1"] > 0.05)),
  c("null model: p < 0.05 when group structure exists (power)", pr(R[, "p_struct"] < 0.05)),
  c("null model: p < 0.05 when NO group structure (false-positive rate; nominal 5%)", pr(R[, "p_none"] < 0.05)))
out <- c("# Repeated-simulation validation", "",
  sprintf("%d independent synthetic cohorts and networks; %d permutations per null-model test.", N_REP, N_SIM), "",
  "| Check | Share of runs |", "|---|---|",
  vapply(rows, function(r) paste0("| ", r[1], " | ", r[2], " |"), ""), "",
  "Exact-value checks from the single-run script (two-clique assortativity = 1, empty network undefined) are deterministic and are not repeated here.")
writeLines(out, "validation_many_seeds.md")
cat(paste(out, collapse = "\n"), "\n")
