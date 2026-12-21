# =====================================================================
# 06_figure_approaches.R -- Figure 2: approach and congruence in the
# distance matrix.
#
# One panel per trial: the distance matrix (rows: target time, columns:
# observer time), shown within 90 time points of the main diagonal.
#
#   background  the distance itself, darker = farther apart
#   cells       within the radius (grey-blue); those belonging to an episode
#               of congruence are coloured by who follows: the observer
#               (target-led episode, red), neither (simultaneous, gold), or
#               the target (observer-led episode, blue)
#   arrows      the direction in the matrix in which the distance falls,
#               averaged over blocks of 15 x 15 cells. Its rightward part
#               is the change produced by the observer's step, its upward
#               part the change produced by the target's step -- the
#               decomposition of 02_core.R, read in every cell instead of
#               only on the main diagonal. The colour follows from the
#               direction: only the observer's step closes the distance
#               (red), only the target's (blue), both (purple), neither
#               (grey). Short, pale arrows are weak.
#
# Red therefore always means the observer moving towards the target, and
# blue the target moving towards the observer, in arrows and episodes
# alike. Arrows run into every valley of the matrix from both sides; those
# on the main diagonal are the real-time decomposition of Figure 1.
# =====================================================================
source("02_core.R")

W <- lag_window          # band around the main diagonal that is shown
g <- 15                  # block size for the arrows, in time points

col_obs  <- col_person[["observer"]]
col_tgt  <- col_person[["target"]]
col_both <- "#7d4e9c"
col_none <- "#8c8c8c"
col_rec  <- "#c3cdd6"
col_arrow  <- c(col_obs, col_tgt, col_both, col_none)
col_follow <- c(target = col_obs, simultaneous = col_simult, observer = col_tgt)

## ---- the decomposition in every cell ----------------------------------
# For the cell (i, j): how much the distance changes when the observer
# steps from j to j + 1 (with the target at i or at i + 1, averaged), and
# when the target steps from i to i + 1. Positive = the step closes it.
fields <- function(D, r = radius) {
  n <- nrow(D); i <- 1:(n - 1); j <- 2:n
  list(obs    = .5 * ((D[i, i] - D[i, j]) + (D[j, i] - D[j, j])),
       tgt    = .5 * ((D[i, i] - D[j, i]) + (D[i, j] - D[j, j])),
       inside = D[i, i] < r)
}

# averaged over blocks of g x g cells; blocks mostly within the radius get no arrow
arrow_blocks <- function(f) {
  n1 <- nrow(f$obs); ctr <- seq(g / 2, n1 - g / 2, by = g); out <- NULL
  for (a in ctr) for (b in ctr) {
    if (abs(b - a) > W) next
    ii <- max(1, a - g / 2 + 1):min(n1, a + g / 2)
    jj <- max(1, b - g / 2 + 1):min(n1, b + g / 2)
    if (mean(f$inside[ii, jj]) > .5) next
    out <- rbind(out, c(x = b, y = a, dx = mean(f$obs[ii, jj]), dy = mean(f$tgt[ii, jj])))
  }
  out <- as.data.frame(out)
  out$L   <- sqrt(out$dx^2 + out$dy^2)
  out$cls <- ifelse(out$dx > 0 & out$dy > 0, 3, ifelse(out$dx > 0, 1, ifelse(out$dy > 0, 2, 4)))
  out
}

F  <- lapply(Dmat, fields)
AB <- lapply(F, arrow_blocks)
q  <- quantile(unlist(lapply(AB, `[[`, "L")), .75)     # arrows at full length above this
pal_d <- colorRampPalette(c("#ffffff", "#eef1f4", "#d5dce2", "#aab5bf"))(64)
zmax  <- quantile(unlist(lapply(Dmat, as.vector)), .98)

## ---- figure ------------------------------------------------------------
open_fig("fig_approaches", 7.67, 8.6)
layout(matrix(c(1, 2, 3, 4, 5, 5), 3, byrow = TRUE), heights = c(1, 1, .2))
par(mar = c(4.2, 4.4, 2.8, 1), cex.axis = .9, cex.lab = 1.05)
for (k in 1:4) {
  D <- Dmat[[k]]
  plot(NA, xlim = c(1, N), ylim = c(1, N), xlab = "Observer (time)", ylab = "Target (time)",
       xaxs = "i", yaxs = "i")
  mtext(sprintf("%s   %s", LETTERS[k], labs[k]), 3, adj = 0, line = .7, font = 2, cex = .82)
  image(1:N, 1:N, t(pmin(D, zmax)), col = pal_d, zlim = c(0, zmax), add = TRUE, useRaster = TRUE)

  # recurrence, and the episodes coloured by who follows
  lab <- matrix(0L, N, N); E <- epi[[k]]
  for (e in seq_len(nrow(E))) {
    s0 <- 0:(E$len[e] - 1)
    lab[cbind(E$t0[e] + s0, E$t0[e] + s0 + E$lag[e])] <- match(E$cat[e], names(col_follow))
  }
  R <- rec[[k]]; Lb <- matrix(NA, N, N); Lb[R] <- 0; Lb[R & lab > 0] <- lab[R & lab > 0]
  image(1:N, 1:N, t(Lb), col = c(col_rec, col_follow), breaks = c(-.5, .5, 1.5, 2.5, 3.5),
        add = TRUE, useRaster = TRUE)
  abline(0, 1, col = "grey35", lty = 3)

  # arrows, each over a thin white halo so that it stays visible on colour
  for (m in seq_len(nrow(AB[[k]]))) with(AB[[k]][m, ], {
    w <- min(L / q, 1); h <- 7 * w / max(L, 1e-9)
    arrows(x - dx * h, y - dy * h, x + dx * h, y + dy * h, length = .032 + .012 * w, angle = 25,
           lwd = 2.6 + .9 * w, col = adjustcolor("white", .55 + .45 * w))
    arrows(x - dx * h, y - dy * h, x + dx * h, y + dy * h, length = .032 + .012 * w, angle = 25,
           lwd = .8 + .9 * w, col = adjustcolor(col_arrow[cls], .35 + .65 * w))
  })
  box(col = "grey55")
}

## ---- legend -------------------------------------------------------------
par(mar = c(0, 0, 0, 0)); plot.new(); plot.window(c(0, 1), c(0, 1))
# one arrow per quadrant, each on its diagonal (45 degrees) and of the same
# length on paper: the legend strip is much wider than tall, so the user
# coordinates are converted to inches before drawing
items <- list(list(c( 1, -1), col_obs,  "only the observer's step closes"),
              list(c(-1,  1), col_tgt,  "only the target's step closes"),
              list(c( 1,  1), col_both, "both steps close"),
              list(c(-1, -1), col_none, "neither step closes"))
per_inch <- diff(par("usr"))[c(1, 3)] / par("pin")   # user units per inch, x and y
half_len <- .085                                     # half the arrow length, in inches
xs <- c(.03, .30, .55, .73)
for (m in 1:4) {
  v <- items[[m]][[1]] / sqrt(2) * half_len * per_inch; x0 <- xs[m] + .02; y0 <- .62
  arrows(x0 - v[1], y0 - v[2], x0 + v[1], y0 + v[2],
         length = .06, lwd = 1.8, col = items[[m]][[2]])
  text(x0 + .025, y0, items[[m]][[3]], adj = 0, cex = .9)
}
text(.01, .22, "arrow: where the distance falls", adj = 0, cex = .84, col = "grey25")
cells <- list(list(.20,  col_rec, "within the radius"),
              list(.335, col_follow[["target"]], "episode: observer follows (target-led)"),
              list(.585, col_follow[["simultaneous"]], "episode: simultaneous"),
              list(.75,  col_follow[["observer"]], "episode: target follows (observer-led)"))
for (m in cells) {
  rect(m[[1]], .12, m[[1]] + .015, .32, col = m[[2]], border = NA)
  text(m[[1]] + .02, .22, m[[3]], adj = 0, cex = .82)
}
close_fig("fig_approaches")
