# =====================================================================
# 05_figure_trajectories.R -- Figure 1. One column per trial, three rows:
#   Trajectories              the two paths through the valence-arousal space
#   Lagged cross-correlation  coupling, raw and detrended
#   Distance                  the distance between the two at the same moment,
#                             and how much of it each has closed
#
# No significance threshold is drawn in the correlation panels, because none
# would be valid for both the raw and the detrended curves.
# =====================================================================
source("02_core.R")

col_V <- c(target = "#3d6b96", observer = "#9dc0dc")   # valence
col_A <- c(target = "#b8901a", observer = "#e8cd7a")   # arousal

# common axis limits, so panels are comparable
xr <- range(sapply(cases, function(cs) c(cs$A[,1], cs$B[,1])))
yr <- range(sapply(cases, function(cs) c(cs$A[,2], cs$B[,2])))

# each row is followed by its own legend strip
open_fig("fig_trajectories", 12.67, 11.2)
layout(matrix(c(1:4, rep(5, 4), 6:9, rep(10, 4), 11:14, rep(15, 4)), nrow = 6, byrow = TRUE),
       heights = c(1.08, .09, .86, .09, .86, .09))
strip <- function(legend, ...) { op <- par(mar = c(0, 0, 0, 0)); plot.new()
  legend("center", legend = legend, ncol = length(legend), bty = "n", cex = 1.0, seg.len = 2.2,
         text.width = 1.25 * max(strwidth(legend, cex = 1.0)), ...); par(op) }
par(cex.axis = .95, cex.lab = 1.05)
ink <- "#333333"
row_title <- function(txt) mtext(txt, 3, adj = 0, line = .6, font = 2, cex = .82, col = ink)

# each path runs from a light to a dark shade of its colour, so that time
# can be read along it (explained in the figure note, not in the legend)
ramp_target   <- colorRampPalette(c("#c9def4", col_person["target"],   "#0f2f55"))(Tn)
ramp_observer <- colorRampPalette(c("#f6d3c5", col_person["observer"], "#5e1f0b"))(Tn)
path_in_time <- function(X, ramp, lwd = 2)
  segments(X[-Tn, 1], X[-Tn, 2], X[-1, 1], X[-1, 2], col = ramp[-Tn], lwd = lwd, lend = 1)

## ---- row 1: trajectories ----------------------------------------------
par(mar = c(4.2, 4.4, 4.4, 1))
for (i in seq_along(cases)) {
  A <- cases[[i]]$A; B <- cases[[i]]$B
  plot(NA, xlim = xr, ylim = yr, xlab = "Valence", ylab = "Arousal", main = "")
  mtext(sprintf("%s   %s", LETTERS[i], labs[i]), 3, adj = 0, line = 2.4, font = 2, cex = .95)
  if (i == 1) row_title("Trajectories")
  abline(v = c(0, -3), h = c(0, -3), col = "grey90", lty = 3)
  # the distance between the two at the same moment
  for (k in c(1, Tn %/% 2, Tn)) segments(A[k,1], A[k,2], B[k,1], B[k,2], lty = 3, col = "grey55")
  path_in_time(A, ramp_target); path_in_time(B, ramp_observer)
  points(A[1,1],  A[1,2],  pch = 21, bg = ramp_target[1],    cex = 1.5)
  points(B[1,1],  B[1,2],  pch = 21, bg = ramp_observer[1],  cex = 1.5)
  points(A[Tn,1], A[Tn,2], pch = 22, bg = ramp_target[Tn],   cex = 1.5)
  points(B[Tn,1], B[Tn,2], pch = 22, bg = ramp_observer[Tn], cex = 1.5)
}

strip(c("target", "observer"), lwd = 2, col = col_person)

## ---- row 2: lagged cross-correlation ----------------------------------
par(mar = c(4.2, 4.4, 2.4, 1))
for (i in seq_along(cases)) {
  A <- cases[[i]]$A; B <- cases[[i]]$B
  plot(NA, xlim = range(lag_seq), ylim = c(-1, 1), xlab = "Delay (time points)", ylab = "r", main = "")
  if (i == 1) row_title("Lagged cross-correlation")
  abline(h = 0, col = "grey80"); abline(v = 0, col = "grey85", lty = 3)
  for (j in 1:2) {
    cl <- c(col_V["target"], col_A["target"])[j]
    lines(lag_seq, xcorr(A[,j], B[,j], lag_seq), col = cl, lwd = 2)
    lines(lag_seq, xcorr(detrend(A[,j]), detrend(B[,j]), lag_seq), col = cl, lwd = 2, lty = 2)
  }
}

strip(c("valence", "arousal", "raw", "detrended"),
      lwd = 2, lty = c(1, 1, 1, 2), col = c(col_V["target"], col_A["target"], "grey35", "grey35"))

## ---- row 3: distance, and who closes it --------------------------------
col_band <- "#f3ead0"
acct_range <- range(unlist(lapply(dec, function(Z) c(Z$d, closed_by(Z, "observer"), closed_by(Z, "target")))))
for (i in seq_along(cases)) {
  Z <- dec[[i]]
  plot(NA, xlim = c(1, Tn), ylim = acct_range, xlab = "Time", ylab = "Distance", main = "")
  if (i == 1) row_title("Distance")
  rect(1, 0, Tn, radius, col = col_band, border = NA); abline(h = 0, col = "grey75")
  lines(Z$t, Z$d, col = ink, lwd = 2)
  lines(Z$t, closed_by(Z, "observer"), col = col_person["observer"], lwd = 2)
  lines(Z$t, closed_by(Z, "target"),   col = col_person["target"],   lwd = 2)
  box()
}

strip(c("distance between the two", "closed by the observer", "closed by the target", "within the radius"),
      lwd = c(2, 2, 2, NA), lty = c(1, 1, 1, NA), pch = c(NA, NA, NA, 15), pt.cex = 2,
      col = c(ink, col_person["observer"], col_person["target"], col_band))
close_fig("fig_trajectories")
