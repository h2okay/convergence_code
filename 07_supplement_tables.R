# =====================================================================
# 07_supplement_tables.R -- the supplementary tables, written as CSV files
# to output/supp_csv/. Settings are those of 02_core.R unless a table varies
# one on purpose. File names match the table numbers in the Supplementary Material:
#
#   S1_S10_parameters.csv  parameters of the simulation and of the analysis
#   S3_ami.csv             average mutual information, for the embedding delay
#   S4_fnn.csv             false nearest neighbours, for the embedding dimension
#   S5_embedding.csv       sensitivity to D and tau (radius set on pseudo-dyads per row)
#   S6_radius.csv          sensitivity to the recurrence rate of the pseudo-dyads
#   S7_episodes.csv        episodes in all three directions
#   S8_approaches.csv      who closes the distance, at the same moment
#   S8_approaches_D.csv    the same for trial D, by designed block
#   S9_profile.csv         approach across delays
#
# Table S2 is a prose summary of 01_simulate.R; Table S11 comes from
# 09_sensitivity.R.
# =====================================================================
source("02_core.R")

write_table <- function(df, name) {
  write.csv(df, file.path(csv_dir, name), row.names = FALSE)
  cat(sprintf("  %s (%d rows)\n", name, nrow(df)))
}

cat(sprintf("radius %.4f  N %d\n\nwriting to %s/\n", radius, N, csv_dir))

## ---- Table S3  average mutual information -----------------------------------
#
# AMI between a series and itself delayed by tau, over a 16-bin
# equiprobable partition. The first local minimum is the conventional
# choice of embedding delay.
ami <- function(x, tau, nbins = 16) {
  n <- length(x)
  a <- x[1:(n - tau)]; b <- x[(1 + tau):n]
  edges <- function(v) unique(quantile(v, seq(0, 1, length.out = nbins + 1),
                                       na.rm = TRUE))
  p <- table(cut(a, edges(a), include.lowest = TRUE),
             cut(b, edges(b), include.lowest = TRUE)) / length(a)
  independent <- outer(rowSums(p), colSums(p))
  k <- p > 0
  sum(p[k] * log2(p[k] / independent[k]))
}

taus <- c(1, 2, 3, 5, 8, 10, 13, 15, 20, 30, 40, 60, 80)
series <- cases[[1]]$A
ami_of <- function(f) sapply(taus, function(t)
  mean(sapply(1:2, function(j) ami(f(series[, j]), t))))

write_table(data.frame(tau = taus,
                       AMI_raw        = round(ami_of(identity), 3),
                       AMI_detrended  = round(ami_of(detrend), 3)),
            "S3_ami.csv")

## ---- Table S4  false nearest neighbours -------------------------------------
#
# Kennel's criterion, with a Theiler window of tau samples so that
# temporally adjacent points do not count as neighbours.
fnn <- function(M, tau = tau_emb, Dmax = 8, Rtol = 15, Atol = 2) {
  sigma <- mean(apply(M, 2, sd))
  sapply(1:Dmax, function(D) {
    Y1 <- embed_md(M, D, tau); Y2 <- embed_md(M, D + 1, tau)
    n  <- nrow(Y2); Y1 <- Y1[1:n, , drop = FALSE]
    dd <- as.matrix(dist(Y1)); diag(dd) <- Inf
    for (w in 1:tau) {                       # Theiler window
      ii <- 1:(n - w)
      dd[cbind(ii, ii + w)] <- Inf
      dd[cbind(ii + w, ii)] <- Inf
    }
    nb <- apply(dd, 1, which.min)
    r1 <- dd[cbind(1:n, nb)]
    r2 <- sqrt(rowSums((Y2 - Y2[nb, , drop = FALSE])^2))
    100 * mean((r2 / pmax(r1, 1e-12) > Rtol) | (r2 / sigma > Atol))
  })
}

fnn_table <- rbind(`Target (trials A-C)` = fnn(cases[[1]]$A),
                   `Target (trial D)`    = fnn(cases[[4]]$A),
                   t(sapply(cases, function(cs) fnn(cs$B))))
rownames(fnn_table)[-(1:2)] <- paste("Observer,", labs)
write_table(data.frame(series = rownames(fnn_table),
                       round(as.data.frame(fnn_table), 1), check.names = FALSE),
            "S4_fnn.csv")

## ---- Table S5  sensitivity to the embedding ----------------------------------
# the radius of each row is set on pseudo-dyads from 100 draws (fewer than
# the 300 of 03_radius.R, so the value for D = 3, tau = 10 can
# differ in the third decimal)
sims_S5 <- lapply(1:100, simulate_trials)
grid <- list(c(2,5), c(2,9), c(2,13), c(3,5), c(3,9), c(3,10), c(3,11),
             c(3,13), c(3,15), c(4,5), c(4,9), c(4,13), c(5,10))
rows <- list()
for (p in grid) {
  D <- p[1]; tu <- p[2]
  e  <- lapply(cases, function(cs) list(A = embed_md(cs$A, D, tu),
                                        B = embed_md(cs$B, D, tu)))
  n  <- nrow(e[[1]]$A)
  dm <- lapply(e, function(x) cdist(x$A, x$B))
  r  <- unname(pseudo_radius(sims_S5, 5, D, tu))
  ep <- lapply(dm, function(M) episodes(M < r))

  cov_of <- function(i, k) round(coverage(by_dir(ep[[i]], k), n), 1)
  lag_of <- function(i, k) {
    E <- by_dir(ep[[i]], k)
    if (!nrow(E)) NA else round(sum(E$lag * E$len) / sum(E$len), 0)
  }
  rows[[length(rows) + 1]] <- data.frame(
    D = D, tau = tu, span = (D - 1) * tu, radius = round(r, 2),
    A_nepi    = nrow(ep[[1]]),
    B_cov_tgt = cov_of(2, "target"),       B_lag     = lag_of(2, "target"),
    C_cov_sim = cov_of(3, "simultaneous"),
    D_cov_tgt = cov_of(4, "target"),       D_cov_obs = cov_of(4, "observer"))
}
write_table(do.call(rbind, rows), "S5_embedding.csv")

## ---- Table S6  sensitivity to the recurrence rate of the pseudo-dyads --------
# the radius for each rate comes from 03_radius.R; the columns give
# what that radius produces in the four trials
eps_tab <- read.csv(file.path(csv_dir, "S6_radius_pseudo.csv"))
rows <- list()
for (k in seq_len(nrow(eps_tab))) {
  r <- eps_tab$epsilon[k]
  rows[[length(rows) + 1]] <- data.frame(
    target = eps_tab$target_rec[k], radius = round(r, 3),
    t(round(rec_rate(r), 2)),
    t(sapply(Dmat, function(M) nrow(episodes(M < r)))))
}
S6 <- do.call(rbind, rows)
names(S6) <- c("pseudo_REC", "radius", paste0("REC_", 1:4), paste0("nepi_", 1:4))
write_table(S6, "S6_radius.csv")

## ---- Table S7  episodes in all three directions ------------------------------
rows <- list()
for (i in seq_along(cases)) for (k in c("target", "simultaneous", "observer")) {
  E <- by_dir(epi[[i]], k)
  d <- episode_distance(E, emb[[i]]$A, emb[[i]]$B)
  rows[[length(rows) + 1]] <- data.frame(
    trial = labs[i], direction = k, n = nrow(E),
    coverage = round(coverage(E), 1),
    M_len   = if (nrow(E)) round(mean(E$len), 1) else NA,
    SD_len  = if (nrow(E)) round(sd(E$len), 1)   else NA,
    Max_len = if (nrow(E)) max(E$len)            else NA,
    M_lag   = if (nrow(E)) round(mean(E$lag), 1) else NA,
    M_dist  = round(d["M"], 2), M_nadir = round(d["nadir"], 2),
    REC     = round(100 * mean(rec[[i]]), 2))
}
write_table(do.call(rbind, rows), "S7_episodes.csv")

## ---- Table S8  who closes the distance ------------------------------------
k10 <- floor(N / 10)
write_table(do.call(rbind, lapply(seq_along(cases), function(i) {
  Z <- dec[[i]]
  data.frame(trial = labs[i],
             d_first = round(mean(head(Z$d, k10)), 2), d_last = round(mean(tail(Z$d, k10)), 2),
             closed_observer = round(tail(closed_by(Z, "observer"), 1), 2),
             closed_target   = round(tail(closed_by(Z, "target"), 1), 2),
             pct_outside     = round(100 * mean(Z$outside), 1)) })),
  "S8_approaches.csv")

# trial D by designed block: who is ahead by construction, and who closes
B <- by_block_D(dec[[4]])
write_table(data.frame(block = B$block, ahead = ifelse(sign_D > 0, "first partner", "second partner"),
                       closed_observer = round(B$observer, 2), closed_target = round(B$target, 2),
                       difference = round(B$difference, 2), pct_outside = round(B$pct_outside, 1)),
            "S8_approaches_D.csv")

## ---- Table S9  approach across delays ------------------------------------
at <- c(-60, -30, 0, 30, 60)
write_table(do.call(rbind, lapply(seq_along(cases), function(i) {
  P <- prof[[i]]; r <- match(at, P[, "tau"])
  data.frame(trial = labs[i],
             t(setNames(round(P[r, "observer"], 2), paste0("obs_", at))),
             t(setNames(round(P[r, "target"], 2),   paste0("tgt_", at))),
             crossing = profile_crossing(P), n_changes = sign_changes(P),
             check.names = FALSE) })),
  "S9_profile.csv")

## ---- Tables S1 and S10  parameters of the simulation and of the analysis ---
write_table(data.frame(
  quantity = c("Tn", "phi", "span", "amp", "lag_true", "coupling_r",
               "obs_noise", "t_move", "t_settle", "seed", "D", "tau",
               "emb_span", "N_embedded", "minl", "wsim", "lag_window",
               "pseudo_REC", "radius", "dep_D", "lead_blocks_D"),
  value = c(Tn, phi, span, amp, lag_true, coupling_r, obs_noise, t_move,
            t_settle, seed, D_emb, tau_emb, emb_span, N, minl, wsim,
            lag_window, target_rec, round(radius, 3), depth, length(blocks_D))),
  "S1_S10_parameters.csv")

cat("done\n")
