# =====================================================================
# 08_supplement_figures.R -- the three figures of the Supplementary Material.
#
#   fig_S_timecourses   Figure S1: valence and arousal of both over time
#   fig_S_schema        Figure S2: how the distance matrix is read -- main
#                       diagonal, the two sides, an episode, one step of
#                       the decomposition
#   fig_S_profile       Figure S3: approach across delays (Table S9)
# =====================================================================
source("02_core.R")

# a schematic of the distance matrix, with labels beside the plot
draw_schema <- function(title) {
  plot(NA, xlim = c(1, N), ylim = c(1, N), xlab = "", ylab = "", main = "", xaxt = "n", yaxt = "n")
  mtext(title, 3, adj = 0, line = .7, font = 2, cex = .85)
  # time axes; the dashed lines (largest delay searched) start at lag_window
  at <- c(lag_window, 200, 300)
  for (side in 1:2) {
    axis(side, at = at, labels = FALSE, tcl = -.25, col = NA, col.ticks = "grey55")
    axis(side, at = at, tick = FALSE, line = -.8, cex.axis = .7, las = 1, col.axis = "#333333")
  }
  mtext("Observer (time point)", 1, line = 1.3, cex = .75); mtext("Target (time point)", 2, line = 1.7, cex = .75, at = 150)
  # the simultaneity band, and the largest delay at which episodes are sought
  polygon(c(1, N, N, 1), c(1 - wsim, N - wsim, N + wsim, 1 + wsim), col = "#f4ecd2", border = NA)
  abline( lag_window, 1, col = "grey70", lty = 2); abline(-lag_window, 1, col = "grey70", lty = 2)
  abline(0, 1, col = "grey40", lty = 3)
  k <- 45; abline(-k, 1, col = "grey82"); abline(k, 1, col = "grey82")
  # episodes coloured by who follows, as in Figure 2: below the diagonal
  # the observer follows (red), above it the target (blue)
  segments(146 + k, 146, 216 + k, 216, lwd = 5, col = col_person["observer"], lend = 1)
  segments(70, 70 + k, 125, 125 + k, lwd = 5, col = col_person["target"], lend = 1)
  segments(318, 318, 364, 364, lwd = 5, col = col_simult, lend = 1)
  # one step of the decomposition: to the right only the observer's time
  # advances, upward only the target's
  arrows(150, 112, 192, 112, length = .07, angle = 22, lwd = 1.8, col = col_person["observer"])
  arrows(150, 112, 150, 154, length = .07, angle = 22, lwd = 1.8, col = col_person["target"])
  points(150, 112, pch = 16, cex = .5, col = "grey30")
  # labels sit beside the plot, with a line to what they name
  lab  <- function(x, y, txt, ...) text(x, y, txt, cex = .82, col = "#333333", xpd = NA, ...)
  lead <- function(x0, y0, x1, y1) { segments(x0, y0, x1, y1, col = "grey55", lwd = .6, xpd = NA)
                                     points(x1, y1, pch = 16, cex = .45, col = "grey40", xpd = NA) }
  R <- N + 24; L <- -125
  lab(R, 352, sprintf("shaded band: within %d time points\nof the same moment (simultaneous)", wsim), adj = 0); lead(R - 4, 352, 372, 366)
  lab(R, 286, "dotted main diagonal:\nthe same moment", adj = 0);                                              lead(R - 4, 286, 292, 292)
  lab(R, 214, sprintf("episode: within the radius\nfor at least %d time points", minl), adj = 0);                            lead(R - 4, 214, 262, 216)
  lab(R, 138, "a step to the right moves only\nthe observer, a step up only the target", adj = 0);           lead(R - 4, 138, 192, 112)
  lab(R, 56,  "below the diagonal: observer later\nthan target (observer follows)", adj = 0);                 lead(R - 4, 56, 318, 262)
  lab(L, 366, sprintf("beyond the dashed lines\n(delays over %d): not searched\nfor episodes", lag_window), adj = 1); lead(L + 4, 366, 70, 330)
  lab(L, 268, "above the diagonal:\nobserver earlier than target\n(target follows)", adj = 1);              lead(L + 4, 268, 150, 214)
  lab(L, 86,  sprintf("every line parallel to the\nmain diagonal is one delay\n(here %d time points)", k), adj = 1);                              lead(L + 4, 86, 60, 15)
  box(col = "grey55")
}

col_V <- c(target = "#3d6b96", observer = "#9dc0dc")
col_A <- c(target = "#b8901a", observer = "#e8cd7a")
vr <- range(sapply(cases, function(cs) c(cs$A, cs$B)))

open_fig("fig_S_timecourses", 12.67, 4.2)
layout(matrix(c(1:4, rep(5, 4)), nrow = 2, byrow = TRUE), heights = c(1, .16))
par(mar = c(4.2, 4.4, 2.8, 1), cex.axis = .95, cex.lab = 1.05)
for (i in seq_along(cases)) {
  A <- cases[[i]]$A; B <- cases[[i]]$B
  plot(NA, xlim = c(1, Tn), ylim = vr, xlab = "Time", ylab = "Value", main = "")
  mtext(sprintf("%s   %s", LETTERS[i], labs[i]), 3, adj = 0, line = .7, font = 2, cex = .85)
  abline(v = c(t_move, t_settle), col = "grey90", lty = 3)
  lines(B[,1], col = col_V["observer"], lwd = 2.2); lines(B[,2], col = col_A["observer"], lwd = 2.2)
  lines(A[,1], col = col_V["target"],   lwd = 1.6); lines(A[,2], col = col_A["target"],   lwd = 1.6)
}
par(mar = c(0, 0, 0, 0)); plot.new()
legend("center", ncol = 4, bty = "n", cex = .95, seg.len = 2.4, lwd = c(1.6, 2.2, 1.6, 2.2),
       col = c(col_V["target"], col_V["observer"], col_A["target"], col_A["observer"]),
       legend = c("Valence, target", "Valence, observer", "Arousal, target", "Arousal, observer"))
close_fig("fig_S_timecourses")

open_fig("fig_S_schema", 8.6, 4.6)
par(pty = "s", mar = c(3, 15, 2.6, 17))
draw_schema("How to read a cross-recurrence plot")
close_fig("fig_S_schema")

open_fig("fig_S_profile", 12.67, 3.9)
layout(matrix(c(1:4, rep(5, 4)), nrow = 2, byrow = TRUE), heights = c(1, .16))
par(mar = c(4.2, 4.4, 2.8, 1), cex.axis = .95, cex.lab = 1.05)
yl <- range(unlist(lapply(prof, function(P) P[, c("observer", "target")])))
for (i in seq_along(cases)) {
  P <- prof[[i]]
  plot(NA, xlim = range(P[, "tau"]), ylim = yl, xlab = "Delay (time points; positive = observer later)",
       ylab = "Distance closed", main = "")
  mtext(sprintf("%s   %s", LETTERS[i], labs[i]), 3, adj = 0, line = .7, font = 2, cex = .85)
  abline(h = 0, col = "grey80"); abline(v = 0, col = "grey85", lty = 3)
  lines(P[, "tau"], P[, "observer"], col = col_person["observer"], lwd = 2)
  lines(P[, "tau"], P[, "target"],   col = col_person["target"],   lwd = 2)
  x <- profile_crossing(P); if (!is.na(x)) abline(v = x, col = "grey45", lty = 2)
}
par(mar = c(0, 0, 0, 0)); plot.new()
legend("center", ncol = 3, bty = "n", cex = .95, seg.len = 2.4, lwd = 2, lty = c(1, 1, 2),
       col = c(col_person["observer"], col_person["target"], "grey45"),
       legend = c("closed by the observer", "closed by the target", "observer's part changes sign"))
close_fig("fig_S_profile")
