# =====================================================================
# 10_animation.R -- optional: the four trials unfolding through the
# valence-arousal state space, as an animated GIF.
#
# This is a supplementary illustration, not a figure in the paper, and
# nothing else depends on it.
#
# Base R frames assembled into a GIF, rather than gganimate, so that the
# animation reads from exactly the same objects as the static figures.
# The frames are written first and then handed to whichever assembler is
# available: the gifski package (preferred -- self-contained, and it
# builds a palette per frame instead of one for the whole animation), the
# magick package, or an ImageMagick binary on the PATH. Only one of these
# is needed; the analysis itself uses base R only. If none is present the
# frames are kept and their folder is reported, so nothing is lost.
#
#   install.packages("gifski")      # no system installation required
# =====================================================================
source("02_core.R")

step     <- 4       # draw every 4th sample -> 100 frames
tail_len <- 40      # samples drawn emphasised at the leading edge
hold     <- 14      # frames held on the final state
delay_cs <- 8       # frame delay in centiseconds
out_gif  <- file.path(fig_dir, "fig_trajectories_animated.gif")
frame_w  <- 1000
frame_h  <- 1040
frame_dir <- "frames"

xr <- range(sapply(cases, function(cs) c(cs$A[,1], cs$B[,1])))
yr <- range(sapply(cases, function(cs) c(cs$A[,2], cs$B[,2])))

unlink(frame_dir, recursive = TRUE); dir.create(frame_dir)
ks <- c(seq(2, Tn, by = step), rep(Tn, hold))

for (f in seq_along(ks)) {
  k <- ks[f]
  png(sprintf("%s/f%04d.png", frame_dir, f), frame_w, frame_h, res = 110)
  par(mfrow = c(2, 2), mar = c(4, 4.2, 2.6, 1), oma = c(0, 0, 2.2, 0),
      cex.axis = .9, cex.lab = 1.0)
  for (i in seq_along(cases)) {
    A <- cases[[i]]$A; B <- cases[[i]]$B
    plot(NA, xlim = xr, ylim = yr, xlab = "Valence", ylab = "Arousal", main = "")
    mtext(sprintf("%s   %s", LETTERS[i], labs[i]), 3, adj = 0, line = .6,
          font = 2, cex = .78)
    abline(v = c(0, -3), h = c(0, -3), col = "grey90", lty = 3)
    j <- max(1, k - tail_len)
    # the path so far, then the most recent stretch emphasised
    lines(A[1:k,1], A[1:k,2], col = adjustcolor(col_person["target"],   .35), lwd = 1.4)
    lines(B[1:k,1], B[1:k,2], col = adjustcolor(col_person["observer"], .35), lwd = 1.4)
    lines(A[j:k,1], A[j:k,2], col = col_person["target"],   lwd = 2.4)
    lines(B[j:k,1], B[j:k,2], col = col_person["observer"], lwd = 2.4)
    # start positions stay visible as open circles
    points(A[1,1], A[1,2], pch = 21, bg = "white", col = col_person["target"],   cex = 1.1)
    points(B[1,1], B[1,2], pch = 21, bg = "white", col = col_person["observer"], cex = 1.1)
    # the distance being tracked, as it stands at this moment
    segments(A[k,1], A[k,2], B[k,1], B[k,2], lty = 3, col = "grey45")
    points(A[k,1], A[k,2], pch = 21, bg = col_person["target"],   col = "white", cex = 1.7, lwd = 1.4)
    points(B[k,1], B[k,2], pch = 21, bg = col_person["observer"], col = "white", cex = 1.7, lwd = 1.4)
    # top left: the trajectories run bottom-left to top-right, so this
    # corner stays clear of them throughout
    text(xr[1], yr[2], sprintf("d = %.2f", sqrt(sum((A[k,] - B[k,])^2))),
         adj = c(-0.15, 1.6), cex = .92, col = "grey25")
    box(col = "grey55")
  }
  mtext(sprintf("t = %d", k), outer = TRUE, line = .2, cex = 1.0, font = 2)
  mtext("Target",   outer = TRUE, line = .2, adj = .80, cex = .9, col = col_person["target"])
  mtext("Observer", outer = TRUE, line = .2, adj = .97, cex = .9, col = col_person["observer"])
  dev.off()
}

## ---- assemble ----------------------------------------------------------
write_gif <- function(files, out) {
  if (requireNamespace("gifski", quietly = TRUE)) {
    gifski::gifski(files, out, width = frame_w, height = frame_h,
                   delay = delay_cs / 100, loop = TRUE, progress = FALSE)
    return("gifski package")
  }
  if (requireNamespace("magick", quietly = TRUE)) {
    im <- magick::image_join(lapply(files, magick::image_read))
    magick::image_write(magick::image_animate(im, delay = delay_cs,
                                              loop = 0, optimize = TRUE), out)
    return("magick package")
  }
  bin <- Sys.which(c("magick", "convert"))
  bin <- bin[nzchar(bin)]
  if (length(bin) &&
      system2(bin[1], c("-delay", delay_cs, "-loop", "0", shQuote(files),
                        "-layers", "Optimize", shQuote(out))) == 0)
    return(sprintf("system %s", basename(bin[1])))
  NULL
}

files <- sort(list.files(frame_dir, pattern = "\\.png$", full.names = TRUE))
used  <- write_gif(files, out_gif)

if (is.null(used)) {
  cat(sprintf("No GIF assembler found. %d frames kept in %s/\n",
              length(files), normalizePath(frame_dir)))
  cat("  install.packages(\"gifski\") and re-run, or assemble them yourself.\n")
} else {
  unlink(frame_dir, recursive = TRUE)
  cat(sprintf("%s written via %s (%d frames, %.1f MB)\n", out_gif, used,
              length(files), file.size(out_gif) / 1e6))
}
