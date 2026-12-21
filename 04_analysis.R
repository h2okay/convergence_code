# =====================================================================
# 04_analysis.R -- every number reported in the main text.
#
#   1. coupling: lagged cross-correlation, raw and detrended
#   2. congruence: episodes by direction, and where in the interaction
#   3. approach at the same moment: distance closed by observer and target
#   4. approach across delays: where the observer's part changes sign
#   5. trial D: contributions by designed block
# =====================================================================
source("02_core.R")

rule <- function(title) cat(sprintf("\n=== %s ===\n", title))
stretches <- function(tt) {             # 45 46 47 60 61 -> "45-47, 60-61"
  if (!length(tt)) return("none")
  br <- c(0, which(diff(tt) > 1), length(tt))
  paste(sapply(seq_len(length(br) - 1), function(i) paste0(tt[br[i] + 1], "-", tt[br[i + 1]])), collapse = ", ")
}

cat(sprintf("radius epsilon = %.4f (pseudo-dyads) | D = %d | tau = %d | N = %d | min episode = %d | band = +-%d | window = +-%d\n",
            radius, D_emb, tau_emb, N, minl, wsim, lag_window))

## ---- 1. coupling -------------------------------------------------------
rule("1. coupling: maximum lagged cross-correlation (positive lag = observer later)")
cat(sprintf("%-30s %-10s %16s %16s %16s\n", "trial", "", "mean of both", "valence", "arousal"))
for (i in seq_along(cases)) for (kind in c("raw", "detrended")) {
  prep <- if (kind == "raw") identity else detrend
  cc <- sapply(1:2, function(j) xcorr(prep(cases[[i]]$A[, j]), prep(cases[[i]]$B[, j]), lag_seq))
  mx <- function(v) sprintf("%.2f at %3d", max(v), lag_seq[which.max(v)])
  cat(sprintf("%-30s %-10s %16s %16s %16s\n", if (kind == "raw") labs[i] else "", kind,
              mx(rowMeans(cc)), mx(cc[, 1]), mx(cc[, 2])))
}

## ---- 2. congruence -------------------------------------------------------
rule("2. congruence: episodes by direction (time points on the target's clock)")
for (i in seq_along(cases)) {
  E <- epi[[i]]
  cat(sprintf("\n-- %s : REC = %.2f%% , N episodes = %d\n", labs[i], 100 * mean(rec[[i]]), nrow(E)))
  for (k in c("target", "simultaneous", "observer")) {
    Ek <- by_dir(E, k)
    if (!nrow(Ek)) { cat(sprintf("   %-13s none\n", k)); next }
    cat(sprintf("   %-13s n=%3d  coverage=%5.1f%%  M lag=%4.0f  at t %s\n",
                k, nrow(Ek), coverage(Ek), mean(Ek$lag), stretches(occupied(Ek))))
  }
}

## ---- 3. approach at the same moment -----------------------------------
rule("3. approach at the same moment: distance closed, counted outside the radius")
cat(sprintf("%-30s %9s %9s %10s\n", "trial", "observer", "target", "% outside"))
for (i in seq_along(cases)) {
  Z <- dec[[i]]
  cat(sprintf("%-30s %9.2f %9.2f %9.1f%%\n", labs[i], tail(closed_by(Z, "observer"), 1),
              tail(closed_by(Z, "target"), 1), 100 * mean(Z$outside)))
}
cat("positive = moved toward the other, negative = moved away; units of the embedded space\n")

## ---- 4. approach across delays ------------------------------------------
rule("4. approach across delays: distance closed at selected delays, and the sign change")
sel <- c(-60, -30, -15, 0, 15, 30, 45, 60)
cat(sprintf("%-30s %-9s %s\n", "trial", "delay", paste(sprintf("%7d", sel), collapse = "")))
for (i in seq_along(cases)) {
  P <- prof[[i]]; r <- match(sel, P[, "tau"])
  cat(sprintf("%-30s %-9s %s\n", labs[i], "observer", paste(sprintf("%7.2f", P[r, "observer"]), collapse = "")))
  cat(sprintf("%-30s %-9s %s\n", "", "target",   paste(sprintf("%7.2f", P[r, "target"]),   collapse = "")))
}
cat("\ndelay at which the observer's part changes from closing to opening (NA: it does not)\n")
for (i in seq_along(cases))
  cat(sprintf("%-30s %6s   sign changes: %d\n", labs[i], format(profile_crossing(prof[[i]])),
              sign_changes(prof[[i]])))

## ---- 5. trial D by designed block ---------------------------------------
rule("5. trial D: contribution by designed block (observer minus target; + means the first partner is ahead)")
B <- by_block_D(dec[[4]])
for (b in seq_len(nrow(B)))
  cat(sprintf("%-8s observer %6.2f  target %6.2f  difference %6.2f  sign as built: %s\n",
              B$block[b], B$observer[b], B$target[b], B$difference[b], if (B$right[b]) "yes" else "no"))
