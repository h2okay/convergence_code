# =====================================================================
# 03_radius.R -- the recurrence radius, set on pseudo-dyads.
#
# A pseudo-dyad pairs the observer of draw s with the target of draw s + 1
# of the same constellation (the last observer with the first target). The
# two go through the same scripted course but do not respond to each other.
# epsilon is the distance below which 5% of all their pairs of time points
# fall, over the whole distance matrix, pooled over the four constellations
# and 300 draws (see `pseudo_radius` in 02_core.R).
#
# Writes output/radius_pseudo.txt, which every later script reads, and
# output/supp_csv/S6_radius_pseudo.csv (the radius at rates of 2-6%,
# Table S6). For comparison it also prints the radius that the same 5% rule
# gives when applied to the four reported trials themselves.
#
#   Rscript 03_radius.R
#   N_SEEDS=50 Rscript 03_radius.R    quicker, less precise
# =====================================================================
source("02_core.R")

n_seeds <- as.integer(Sys.getenv("N_SEEDS", "300"))
rates   <- c(2, 3, 4, 5, 6)            # target recurrence rates, in %

sims <- lapply(seq_len(n_seeds), simulate_trials)
tab  <- data.frame(target_rec = rates, epsilon = unname(pseudo_radius(sims, rates)))

write.csv(tab, file.path(csv_dir, "S6_radius_pseudo.csv"), row.names = FALSE)
eps5 <- tab$epsilon[tab$target_rec == target_rec]
writeLines(sprintf("%.4f", eps5), radius_file)

# the same rule on the four trials: mean recurrence rate of 5%. The rate is
# a step function of r, so the bracket of uniroot is fixed.
radius_trials <- uniroot(function(r) mean(rec_rate(r)) - target_rec, c(.05, 20))$root

cat(sprintf("pseudo-dyads: %d draws x 4 constellations, all pairs of time points\n", n_seeds))
print(tab, row.names = FALSE)
cat(sprintf("\n%s: epsilon = %.4f\n", radius_file, eps5))
cat(sprintf("for comparison, the same rule on the four trials themselves: %.4f\n", radius_trials))
