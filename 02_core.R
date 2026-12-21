# =====================================================================
# 02_core.R -- analysis settings and the functions shared by every
# downstream script.
#
# Sourcing this file gives you, for all four trials:
#   emb       embedded state vectors, emb[[i]]$A and emb[[i]]$B
#   N         number of embedded time points (380)
#   Dmat      the distance matrices (rows: target time, columns: observer time)
#   radius    the recurrence radius, set on pseudo-dyads (03_radius.R)
#   fig_dir, csv_dir   where figures (fig/) and tables (output/supp_csv/) go
#   rec       the thresholded recurrence matrices
#   epi       the episodes of congruence
#   dec       the decomposition of the distance change at the same moment
#   prof      the same decomposition along every delay
#
# Nothing here prints or plots.
# =====================================================================
source("01_simulate.R")

## ---- folders -----------------------------------------------------------
fig_dir     <- "fig"                              # all figures and the animation
out_dir     <- "output"                           # printed results, radius, supplement
csv_dir     <- file.path(out_dir, "supp_csv")     # the supplementary tables
radius_file <- file.path(out_dir, "radius_pseudo.txt")
for (d in c(fig_dir, csv_dir)) dir.create(d, showWarnings = FALSE, recursive = TRUE)

## ---- analysis settings ------------------------------------------------
D_emb      <- 3           # embedding dimension
tau_emb    <- 10          # embedding delay
emb_span   <- (D_emb - 1) * tau_emb   # 20, below the delay to be resolved

# Minimum episode length, as a DURATION: a correspondence has to be held
# for at least 20 time points to count as sustained. Deliberately not tied
# to emb_span -- an episode criterion is a claim about the interaction,
# not about how the state vectors were built.
minl <- 20

# Half-width of the simultaneity band, tied to the autocorrelation width of
# the signals (half the smoothing span), not to emb_span. A band as wide as
# the coupling delay (30) would reclassify most target-led episodes as
# simultaneous.
wsim <- span %/% 2        # 15

target_rec <- 5           # recurrence rate of the pseudo-dyads that sets the radius, in %

# trial D: the designed blocks in which one partner is ahead, and the sign
# that observer minus target should have in each (+: the first partner is
# ahead, so the second closes)
blocks_D <- list("1-90" = 1:90, "110-200" = 110:200, "220-310" = 220:310, "330-379" = 330:379)
sign_D   <- c(1, -1, 1, -1)

## ---- embedding and distances ------------------------------------------

# Time-delay embedding of a multivariate series: each column of M is
# embedded separately with D coordinates spaced tau apart, and the
# results are concatenated into one state vector per time point.
embed_md <- function(M, D = D_emb, tau = tau_emb) {
  n <- nrow(M) - (D - 1) * tau
  do.call(cbind, lapply(seq_len(ncol(M)), function(j)
    sapply(0:(D - 1), function(k) M[(1 + k*tau):(n + k*tau), j])))
}

# All pairwise Euclidean distances between the rows of X and of Y.
cdist <- function(X, Y) {
  sqrt(pmax(outer(rowSums(X^2), rowSums(Y^2), "+") - 2 * X %*% t(Y), 0))
}

emb  <- lapply(cases, function(cs) list(A = embed_md(cs$A), B = embed_md(cs$B)))
N    <- nrow(emb[[1]]$A)
Dmat <- lapply(emb, function(e) cdist(e$A, e$B))

# recurrence rate of each trial at radius r, in %
rec_rate <- function(r, D = Dmat) sapply(D, function(M) 100 * mean(M < r))

## ---- recurrence radius, set on pseudo-dyads ---------------------------
#
# A pseudo-dyad pairs the observer of one simulated draw with the target of
# the next, within the same constellation; the last observer is paired with
# the first target, so n draws give n pseudo-dyads. The two go through the
# same course but do not respond to each other. epsilon is the distance below
# which `rates` % of all their pairs of time points fall, over the whole
# distance matrix, pooled over the four constellations and all draws.
# `sims` is a list of simulate_trials() draws; distances are pooled in a
# histogram of bin `width`, so that epsilon is exact to that resolution.
partner <- function(s, n) s %% n + 1      # the draw whose target is paired with observer s

pseudo_radius <- function(sims, rates = target_rec, D = D_emb, tau = tau_emb, width = 1e-4) {
  counts <- numeric(0); total <- 0; n <- length(sims)
  for (s in seq_len(n)) for (i in 1:4) {
    d <- as.vector(cdist(embed_md(sims[[partner(s, n)]][[i]]$A, D, tau), embed_md(sims[[s]][[i]]$B, D, tau)))
    k <- floor(d / width) + 1
    if (max(k) > length(counts)) counts <- c(counts, numeric(max(k) - length(counts)))
    counts <- counts + tabulate(k, nbins = length(counts)); total <- total + length(d)
  }
  cum <- cumsum(counts) / total
  setNames(sapply(rates, function(rt) width * which(cum >= rt / 100)[1]), rates)
}

# written by 03_radius.R; everything below needs it
radius <- if (file.exists(radius_file)) as.numeric(readLines(radius_file, n = 1)) else NA

## ---- recurrence episodes ----------------------------------------------
#
# An episode is a diagonal line of at least `minl` consecutive recurrence
# points: a correspondence that was reached and then held. Episodes are
# classified by the delay of the diagonal they lie on -- target-led,
# simultaneous, or observer-led. `t0` is always the first TARGET-side time
# index of the episode, so that all episodes are on a common clock.
episodes <- function(R, min_len = minl, band = wsim, window = lag_window) {
  out <- list()
  n <- nrow(R)
  for (k in -window:window) {
    ii <- max(1, 1 - k):min(n, n - k)
    d  <- R[cbind(ii, ii + k)]
    if (length(d) < min_len) next
    r  <- rle(as.logical(d))
    e  <- cumsum(r$lengths)
    s0 <- e - r$lengths + 1
    keep <- which(r$values & r$lengths >= min_len)
    if (!length(keep)) next
    out[[length(out) + 1]] <- data.frame(
      lag = k, len = r$lengths[keep],
      t0  = if (k >= 0) s0[keep] else s0[keep] - k)
  }
  if (!length(out))
    return(data.frame(lag = numeric(0), len = numeric(0),
                      t0 = numeric(0), cat = character(0)))
  E <- do.call(rbind, out)
  E$cat <- ifelse(E$lag >  band, "target",
            ifelse(E$lag < -band, "observer", "simultaneous"))
  E
}

# the episodes of one direction: "target", "simultaneous" or "observer"
by_dir <- function(E, direction) {
  if (!nrow(E)) return(E)
  E[E$cat == direction, , drop = FALSE]
}

# the target-side time points a set of episodes occupies
occupied <- function(E) {
  if (!nrow(E)) return(integer(0))
  sort(unique(unlist(mapply(function(a, b) a:(a + b - 1), E$t0, E$len, SIMPLIFY = FALSE))))
}

# proportion of the interaction covered by a set of episodes, in %.
# Episodes at different delays can overlap in time, so coverage is
# computed over the union of the time points they occupy.
coverage <- function(E, n = N) {
  tt <- occupied(E)
  100 * length(tt[tt >= 1 & tt <= n]) / n
}

# mean and mean-minimum lag-corrected distance within a set of episodes
episode_distance <- function(E, eA, eB, n = N) {
  if (!nrow(E)) return(c(M = NA, nadir = NA))
  seg <- function(r) {
    tt <- E$t0[r]:(E$t0[r] + E$len[r] - 1)
    jj <- tt + E$lag[r]
    ok <- tt >= 1 & tt <= n & jj >= 1 & jj <= n
    if (!any(ok)) return(NULL)
    sqrt(rowSums((eA[tt[ok], , drop = FALSE] - eB[jj[ok], , drop = FALSE])^2))
  }
  all_d <- unlist(lapply(seq_len(nrow(E)), seg))
  nadir <- sapply(seq_len(nrow(E)), function(r) {
    s <- seg(r); if (is.null(s)) NA else min(s) })
  c(M = mean(all_d), nadir = mean(nadir, na.rm = TRUE))
}

## ---- approach: who closes the distance? -------------------------------
#
# Every change in the distance d(t) = |A(t) - B(t)| is split into the part
# produced by the observer's movement and the part produced by the
# target's. Moving from t to t+1 can be thought of in two orders (observer
# first, or target first); each person's part is the average of what their
# move changes under the two orders, so that
#
#     obs(t) + tgt(t) = d(t) - d(t+1)      for every t, without remainder.
#
# Positive = moved toward the other, negative = moved away; units of the
# embedded state space, the same as the radius. Steps that start within
# the radius (d < r, i.e. at a recurrence point) are not counted: there the two already correspond, and the
# direction "toward the other" is set by fluctuation.
decompose <- function(eA, eB, r = radius) {
  n <- nrow(eA); i <- 1:(n - 1); j <- 2:n
  dist_rows <- function(X, Y) sqrt(rowSums((X - Y)^2))
  d00 <- dist_rows(eA[i, , drop = FALSE], eB[i, , drop = FALSE])
  d01 <- dist_rows(eA[i, , drop = FALSE], eB[j, , drop = FALSE])   # observer moved
  d10 <- dist_rows(eA[j, , drop = FALSE], eB[i, , drop = FALSE])   # target moved
  d11 <- dist_rows(eA[j, , drop = FALSE], eB[j, , drop = FALSE])
  data.frame(t        = i,
             d        = d00,
             observer = .5 * ((d00 - d01) + (d10 - d11)),
             target   = .5 * ((d00 - d10) + (d01 - d11)),
             outside  = d00 >= r)
}

# cumulative contribution of one person, counted only outside the radius
closed_by <- function(Z, who) cumsum(ifelse(Z$outside, Z[[who]], 0))

# the same decomposition along every delay: for a delay tau the target at t
# is compared with the observer at t + tau (positive tau: observer later).
# Summed over the steps outside the radius. At tau = 0 this is `decompose`.
approach_profile <- function(D, taus = -lag_window:lag_window, r = radius) {
  n <- nrow(D)
  t(sapply(taus, function(tau) {
    s <- max(1, 1 - tau):(min(n, n - tau) - 1)
    d00 <- D[cbind(s, s + tau)];     d01 <- D[cbind(s, s + tau + 1)]
    d10 <- D[cbind(s + 1, s + tau)]; d11 <- D[cbind(s + 1, s + tau + 1)]
    o <- d00 >= r
    c(tau = tau, observer = sum((.5 * ((d00 - d01) + (d10 - d11)))[o]),
      target = sum((.5 * ((d00 - d10) + (d01 - d11)))[o])) }))
}

# where the observer's part of the profile changes from closing to opening:
# the delay at which the observer reaches the states of the target.
# Stretches at zero (within the radius) are skipped; if there are several
# such changes, the steepest is returned, NA if none.
profile_crossing <- function(P, who = "observer", reach = 5) {
  y <- P[, who]; tau <- P[, "tau"]; nz <- which(y != 0)
  s <- sign(y[nz]); k <- which(diff(s) < 0)
  if (!length(k)) return(NA_real_)
  a <- nz[k]; b <- nz[k + 1]
  size <- sapply(seq_along(a), function(m)
    max(y[max(1, a[m] - reach):a[m]]) - min(y[b[m]:min(length(y), b[m] + reach)]))
  m <- which.max(size); (tau[a[m]] + tau[b[m]]) / 2
}

# number of sign changes of the observer's part, in either direction
sign_changes <- function(P) { y <- P[, "observer"]; sum(diff(sign(y[y != 0])) != 0) }

# trial D: observer's and target's contribution in each designed block
by_block_D <- function(Z) do.call(rbind, lapply(seq_along(blocks_D), function(b) {
  s <- Z$t %in% blocks_D[[b]] & Z$outside
  data.frame(block = names(blocks_D)[b], observer = sum(Z$observer[s]), target = sum(Z$target[s]),
             difference = sum(Z$observer[s]) - sum(Z$target[s]),
             right = sign(sum(Z$observer[s]) - sum(Z$target[s])) == sign_D[b],
             pct_outside = 100 * mean(Z$outside[Z$t %in% blocks_D[[b]]])) }))

## ---- objects the downstream scripts expect -----------------------------
if (is.na(radius)) {
  message(radius_file, " not found: run 03_radius.R first")
} else {
  rec  <- lapply(Dmat, function(M) M < radius)
  epi  <- lapply(rec,  episodes)
  dec  <- lapply(emb,  function(e) decompose(e$A, e$B))
  prof <- lapply(Dmat, approach_profile)
}

## ---- colours and figure device ----------------------------------------
col_person <- c(target = "#2c6fbb", observer = "#c8502a")
col_simult <- "#c9a227"

# Figures are written at 300 dpi; FIG_FORMAT=pdf gives vector versions of
# the same figures. Sizes are in inches, so both formats share the layout.
fig_format <- Sys.getenv("FIG_FORMAT", "png")
open_fig <- function(name, width, height) {
  f <- file.path(fig_dir, paste0(name, ".", fig_format))
  if (identical(fig_format, "pdf")) pdf(f, width = width, height = height)
  else png(f, round(width * 300), round(height * 300), res = 300)
}
close_fig <- function(name) { dev.off(); cat(sprintf("%s/%s.%s written\n", fig_dir, name, fig_format)) }
