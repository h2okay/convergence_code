# =====================================================================
# 09_sensitivity.R -- how much of the illustrative example depends on the
# one draw it reports? Table S11.
#
# The four trials are regenerated under 300 seeds and analysed with the
# settings of 02_core.R, the radius held at the value set on pseudo-dyads.
# For every draw a pseudo-dyad is formed as well: the observer of draw s
# with the target of draw s + 1 (the last observer with the first target).
# The two share the course over time but not the interaction, so what a measure returns for them is what it returns
# without any coupling between the two people.
#
#   Rscript 09_sensitivity.R             300 draws, about two minutes
#   N_SEEDS=50 Rscript 09_sensitivity.R  quicker
#
# Not part of run_all.R. Writes output/supp_csv/S11_sensitivity.csv,
# output/supp_csv/S11_patterns.csv and output/sensitivity_output.txt.
# =====================================================================
source("02_core.R")
n_seeds <- as.integer(Sys.getenv("N_SEEDS", "300"))
sink(file.path(out_dir, "sensitivity_output.txt"), split = TRUE)

## ---- one pair of trajectories -> the indicators ------------------------
indicators <- function(A, B, is_D = FALSE) {
  eA <- embed_md(A); eB <- embed_md(B); Dm <- cdist(eA, eB)
  E <- episodes(Dm < radius); Z <- decompose(eA, eB); P <- approach_profile(Dm)
  out <- c(n_episodes = nrow(E),
           cov_target = coverage(by_dir(E, "target")),
           cov_simult = coverage(by_dir(E, "simultaneous")),
           cov_observer = coverage(by_dir(E, "observer")),
           closed_observer = tail(closed_by(Z, "observer"), 1),
           closed_target   = tail(closed_by(Z, "target"), 1),
           crossing = profile_crossing(P),
           n_crossings = sign_changes(P),
           blocks_right = NA)
  if (is_D) out["blocks_right"] <- sum(by_block_D(Z)$right)
  out
}

## ---- run ---------------------------------------------------------------
sims <- lapply(seq_len(n_seeds), simulate_trials)
real <- pseudo <- array(NA, c(n_seeds, 4, 9))
for (s in seq_len(n_seeds)) for (i in 1:4) {
  real[s, i, ]   <- indicators(sims[[s]][[i]]$A,     sims[[s]][[i]]$B, i == 4)
  pseudo[s, i, ] <- indicators(sims[[partner(s, n_seeds)]][[i]]$A, sims[[s]][[i]]$B, i == 4)
}
nm <- names(indicators(cases[[1]]$A, cases[[1]]$B))
dimnames(real) <- dimnames(pseudo) <- list(NULL, LETTERS[1:4], nm)

## ---- summary -----------------------------------------------------------
summ <- function(X, kind) do.call(rbind, lapply(1:4, function(i) do.call(rbind, lapply(nm[1:7], function(v) {
  x <- X[, i, v]
  data.frame(trial = labs[i], pairing = kind, indicator = v,
             median = round(median(x, na.rm = TRUE), 2),
             q05 = round(quantile(x, .05, na.rm = TRUE), 2),
             q95 = round(quantile(x, .95, na.rm = TRUE), 2), row.names = NULL) }))))
S11 <- rbind(summ(real, "real"), summ(pseudo, "pseudo"))
write.csv(S11, file.path(csv_dir, "S11_sensitivity.csv"), row.names = FALSE)

near <- function(x, at, w = 5) !is.na(x) & abs(x - at) <= w
patterns <- function(X) list(
  c("A", "No episode at any delay",                       mean(X[, "A", "n_episodes"] == 0)),
  c("A", "Observer closes more than 5 units",             mean(X[, "A", "closed_observer"] > 5)),
  c("A", "Observer's part does not change sign across delays", mean(is.na(X[, "A", "crossing"]))),
  c("B", "At least one episode",                          mean(X[, "B", "n_episodes"] > 0)),
  c("B", "Target-led coverage exceeds the other two",     mean(X[, "B", "cov_target"] > pmax(X[, "B", "cov_simult"], X[, "B", "cov_observer"]))),
  c("B", "Observer closes more than 5 units",             mean(X[, "B", "closed_observer"] > 5)),
  c("B", "Observer's part changes sign at a delay of 25 to 35", mean(near(X[, "B", "crossing"], 30))),
  c("C", "Simultaneous coverage above 90%",               mean(X[, "C", "cov_simult"] > 90)),
  c("C", "Observer closes less than 1 unit (absolute)",   mean(abs(X[, "C", "closed_observer"]) < 1)),
  c("C", "Observer's part changes sign at a delay of -5 to 5", mean(near(X[, "C", "crossing"], 0))),
  c("D", "Both led directions cover more than 20%",       mean(X[, "D", "cov_target"] > 20 & X[, "D", "cov_observer"] > 20)),
  c("D", "Decomposition: at least 3 of 4 lead blocks with the constructed sign", mean(X[, "D", "blocks_right"] >= 3)),
  c("D", "Decomposition: all 4 lead blocks with the constructed sign", mean(X[, "D", "blocks_right"] == 4)))
show <- function(X, kind) {
  cat(sprintf("\n=== %s dyads, %d draws: share of draws in which ... ===\n", kind, n_seeds))
  for (p in patterns(X)) cat(sprintf("%s  %-62s %3.0f%%\n", p[1], p[2], 100 * as.numeric(p[3])))
}
show(real, "real"); show(pseudo, "pseudo")

cat("\n=== medians, real | pseudo ===\n")
for (v in nm[1:7]) cat(sprintf("%-16s %s\n", v, paste(sprintf("%s %7.2f |%7.2f", LETTERS[1:4],
  apply(real[, , v], 2, median, na.rm = TRUE), apply(pseudo[, , v], 2, median, na.rm = TRUE)), collapse = "   ")))

cat("\n=== delay of the sign change (main crossing), median and 5-95% over draws that have one ===\n")
for (i in LETTERS[1:4]) for (kind in c("real", "pseudo")) {
  x <- (if (kind == "real") real else pseudo)[, i, "crossing"]
  cat(sprintf("%s %-6s  with a crossing %3.0f%%   median %6.1f   5-95%% %6.1f to %6.1f\n", i, kind,
              100 * mean(!is.na(x)), median(x, na.rm = TRUE),
              quantile(x, .05, na.rm = TRUE), quantile(x, .95, na.rm = TRUE)))
}

# the same shares as a table, real beside pseudo
pr <- patterns(real); pp <- patterns(pseudo)
write.csv(data.frame(trial = sapply(pr, `[`, 1), pattern = sapply(pr, `[`, 2),
                     real = round(100 * as.numeric(sapply(pr, `[`, 3))),
                     pseudo = round(100 * as.numeric(sapply(pp, `[`, 3)))),
          file.path(csv_dir, "S11_patterns.csv"), row.names = FALSE, fileEncoding = "UTF-8")
cat(sprintf("\n%s/S11_sensitivity.csv and S11_patterns.csv written\n", csv_dir))
sink()
