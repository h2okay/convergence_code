# =====================================================================
# 99_verify_crqa.R -- independent check against the `crqa` package.
#
# The analysis in this repository computes the cross-recurrence matrix
# directly, so that the distance matrix is available alongside the
# thresholded one. This script checks that the matrix it produces is the
# same one the `crqa` package produces from the same series with the same
# settings (crqa: Coco & Dale, 2014; multidimensional CRQA: Wallot, 2019).
#
# It is a check on the implementation, not part of the analysis: nothing
# else in the repository depends on it, and `crqa` is not needed to
# reproduce any result.
#
# It uses the radius set on pseudo-dyads, so output/radius_pseudo.txt has to exist
# (run run_all.R or 03_radius.R first).
#
#   install.packages("crqa")
#   Rscript 99_verify_crqa.R
#
# What it compares:
#   1. the recurrence matrix, element by element
#   2. the recurrence rate
#   3. the episodes, recomputed from the package's matrix
# =====================================================================
source("02_core.R")

if (is.na(radius))
  stop(radius_file, " not found: run run_all.R or 03_radius.R first")
if (!requireNamespace("crqa", quietly = TRUE))
  stop("install.packages(\"crqa\") first")
cat(sprintf("crqa version %s, R %s\n\n",
            as.character(packageVersion("crqa")), getRversion()))

ok <- function(x) if (isTRUE(x)) "OK" else "MISMATCH"

## ---- run crqa on each trial -------------------------------------------
# rescale = 0 and normalize = 0: the radius must mean the same distance
# here as it does in 02_core.R, so neither the series nor the distances
# may be transformed first.
run_crqa <- function(i) {
  crqa::crqa(ts1 = cases[[i]]$A, ts2 = cases[[i]]$B,
             delay = tau_emb, embed = D_emb,
             rescale = 0, radius = radius, normalize = 0,
             mindiagline = minl, minvertline = 2, tw = 0,
             whiteline = FALSE, recpt = FALSE, side = "both",
             method = "mdcrqa", metric = "euclidean",
             datatype = "continuous")
}

results <- vector("list", length(cases))
for (i in seq_along(cases)) {
  results[[i]] <- tryCatch(run_crqa(i), error = function(e) {
    cat(sprintf("trial %s: crqa() failed -- %s\n", LETTERS[i], conditionMessage(e)))
    NULL })
}
if (all(vapply(results, is.null, logical(1))))
  stop("crqa() failed for every trial; check the argument names against ",
       "?crqa for the installed version")

## ---- 1 & 2. the recurrence matrix and the recurrence rate --------------
cat("--- recurrence matrix and recurrence rate ---\n")
cat(sprintf("%-30s %12s %12s %10s %12s\n",
            "trial", "RR (crqa)", "RR (ours)", "orient.", "differing"))

pkg_rec <- vector("list", length(cases))
for (i in seq_along(cases)) {
  res <- results[[i]]
  if (is.null(res)) next

  RP <- as.matrix(res$RP) > 0
  mine <- rec[[i]]

  # The package's plot may be stored with the two series on the opposite
  # axes from ours; try both and report which one matched.
  same_direct <- identical(dim(RP), dim(mine)) && all(RP == mine)
  same_transp <- identical(dim(t(RP)), dim(mine)) && all(t(RP) == mine)
  orient <- if (same_direct) "as-is" else if (same_transp) "transposed" else "neither"
  RPm <- if (same_transp) t(RP) else RP

  differing <- if (identical(dim(RPm), dim(mine))) sum(RPm != mine) else NA
  pkg_rec[[i]] <- RPm

  cat(sprintf("%-30s %12.4f %12.4f %10s %12s\n",
              labs[i], res$RR, 100 * mean(mine), orient,
              if (is.na(differing)) "dim mismatch" else format(differing)))
}

cat("\nNote. RR is reported by crqa as a percentage of the plot. A handful of\n",
    "differing cells would mean the two implementations place the threshold on\n",
    "opposite sides of a tie (< versus <=); a large number means a real\n",
    "difference in the embedding or the distance metric.\n", sep = "")

## ---- 3. the episodes, recomputed from the package's matrix -------------
cat("\n--- episodes, recomputed from the crqa recurrence matrix ---\n")
cat(sprintf("%-30s %7s %6s %7s %7s %7s %8s %6s\n",
            "trial", "REC", "N epi", "cov T", "cov S", "cov O", "M len", "Max"))

episode_row <- function(R, i, source) {
  E <- episodes(R)
  tgt <- by_dir(E, "target")
  cat(sprintf("%-30s %7.2f %6d %7s %7s %7s %8s %6s   [%s]\n",
              labs[i], 100 * mean(R), nrow(E),
              if (nrow(E)) sprintf("%.1f", coverage(tgt)) else "-",
              if (nrow(E)) sprintf("%.1f", coverage(by_dir(E, "simultaneous"))) else "-",
              if (nrow(E)) sprintf("%.1f", coverage(by_dir(E, "observer"))) else "-",
              if (nrow(tgt)) sprintf("%.1f", mean(tgt$len)) else "-",
              if (nrow(tgt)) sprintf("%d", max(tgt$len)) else "-",
              source))
  E
}

for (i in seq_along(cases)) {
  mine <- episode_row(rec[[i]], i, "ours")
  if (!is.null(pkg_rec[[i]]) && identical(dim(pkg_rec[[i]]), dim(rec[[i]]))) {
    theirs <- episode_row(pkg_rec[[i]], i, "crqa")
    cat(sprintf("%-30s episode tables identical: %s\n\n", "",
                ok(isTRUE(all.equal(mine, theirs)))))
  } else cat("\n")
}
