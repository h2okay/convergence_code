# =====================================================================
# 01_simulate.R -- the four simulated trials.
#
# Generates two bivariate trajectories (valence, arousal) per trial and
# collects them in `cases`. `simulate_trials(seed)` is the only place
# where data are generated: `cases` is the draw with seed 11, and the
# pseudo-dyads (03_radius.R) and the sensitivity analysis
# (09_sensitivity.R) use further draws of the same function.
#
# The target starts at (0, 0), drifts to (-3, -3) between t = 100 and
# t = 300, and fluctuates around that position thereafter. It is the SAME
# series in trials A, B and C -- only the observer differs, so that any
# difference between those three trials is a difference in the observer's
# relation to the target and not in the target itself.
#
# Trial D is the exception. Emotion co-sharing has no partner whose course
# the other follows, so neither trajectory is the target trajectory: the
# dyad has one joint course, and which of the two is ahead of it
# alternates over the interaction.
#
# The observer's coupling is delayed by `lag_true`. The delay applies to
# the whole affective movement -- the drift as well as the fluctuation --
# because the observer reacts to what the target shows. Trial C is the
# exception by design: there both react to the same occasion, with no delay.
#
# Smoothing is applied once, during generation, so the trajectories that
# are plotted are the trajectories that are analysed.
#
# NOTE ON REPRODUCIBILITY. Within a draw the observers are generated in
# the order A, C, B, which is not the order in which they are reported.
# One random stream feeds all of them, so reordering the assignments hands
# each observer a different block of it: every trial would be a different,
# equally valid draw from the same process, but the reported decimals
# would change. The reporting order is set once, in the list returned.
# =====================================================================

## ---- parameters of the data-generating process ------------------------
Tn         <- 400    # series length in time points, before embedding
phi        <- .85    # AR(1) coefficient of the underlying fluctuation
span       <- 30     # moving-average smoothing window
amp        <- .45    # amplitude of the fluctuation after standardisation
lag_true   <- 30     # delay of the observer behind the target
coupling_r <- .85    # weight of the shared fluctuation in each individual
obs_noise  <- .03    # SD of independent observation noise
t_move     <- 100    # onset of the target's drift
t_settle   <- 300    # end of the target's drift
depth      <- 3.6    # trial D: how far the joint course descends
seed       <- 11     # the draw that is reported

## ---- building blocks --------------------------------------------------

# A standardised, smoothed AR(1) fluctuation starting at zero.
make_fluctuation <- function(n = Tn) {
  x <- as.numeric(arima.sim(list(ar = phi), n, n.start = 300))
  s <- as.numeric(stats::filter(x, rep(1/span, span), sides = 2))
  ok <- !is.na(s)
  s[!ok] <- approx(which(ok), s[ok], xout = which(!ok), rule = 2)$y
  s <- as.numeric(scale(s))
  s - s[1]
}

# Delay a series by k time points, holding its first value during the gap.
shift <- function(x, k) if (k == 0) x else c(rep(x[1], k), head(x, -k))

# Independent observation noise.
noise <- function() rnorm(Tn, 0, obs_noise)

# One individual's fluctuation: a weighted mixture of the partner's
# delayed fluctuation and an independent process of the same form.
couple <- function(fluctuation, r, lag) {
  r * shift(fluctuation, lag) + sqrt(1 - r^2) * amp * make_fluctuation()
}

# Each partner's own independent process in trial D, at the same weight as
# in the coupled trials, so that coupling strength is comparable.
independent <- function() sqrt(1 - coupling_r^2) * amp * make_fluctuation()

## ---- deterministic courses ----------------------------------------------
# the target's course (trials A-C), and the same course as the observer
# sees it, i.e. delayed by lag_true
ramp      <- pmin(1, pmax(0, (seq_len(Tn) - t_move) / (t_settle - t_move)))
ramp_obs  <- shift(ramp, lag_true)
drift     <- -3.0 * ramp
drift_obs <- -3.0 * ramp_obs

# trial D: one joint course that deepens further than the target's own
# course and belongs to neither partner. `w` says which of the two is
# ahead of it; the other is behind by lag_true. `w` switches in four
# blocks, so the lead changes hands three times. Because it is the SAME
# series that is delayed, the reciprocity lies in who leads and not in two
# separate courses that happen to resemble one another.
joint_level <- -depth * pmin(1, pmax(0, (seq_len(Tn) - 60) / (360 - 60)))
w <- approx(c(1, 90, 110, 200, 220, 310, 330, 400), c(1, 1, 0, 0, 1, 1, 0, 0),
            xout = seq_len(Tn), rule = 2)$y
ahead  <- function(x) w * x                  + (1 - w) * shift(x, lag_true)
behind <- function(x) w * shift(x, lag_true) + (1 - w) * x

## ---- one draw of the four trials --------------------------------------
# A is the first element of each pair, B the second. In trials A-C these
# are the target and the observer; in trial D the assignment is arbitrary,
# since neither partner leads throughout.
simulate_trials <- function(seed) {
  set.seed(seed)
  fluct_V <- amp * make_fluctuation(); fluct_A <- amp * make_fluctuation()
  target  <- cbind(fluct_V + drift, fluct_A + drift)
  # A, coupling without convergence: the observer tracks the target's
  # movement but starts at (+4.5, +4.5) and descends only as far as neutral
  obs_A <- cbind(couple(fluct_V, coupling_r, lag_true) + 4.5 - 4.5 * ramp_obs + noise(),
                 couple(fluct_A, coupling_r, lag_true) + 4.5 - 4.5 * ramp_obs + noise())
  # C, shared affect: the target's own trajectory with a small independent
  # component, no delay
  obs_C <- cbind(target[, 1] + .20 * amp * make_fluctuation() + noise(),
                 target[, 2] + .20 * amp * make_fluctuation() + noise())
  # B, coupling and convergence: the observer starts where the target
  # starts and follows its whole movement, lag_true time points behind
  obs_B <- cbind(couple(fluct_V, coupling_r, lag_true) + drift_obs + noise(),
                 couple(fluct_A, coupling_r, lag_true) + drift_obs + noise())
  # D, emotion co-sharing: one joint course, the lead changing hands
  joint_V <- amp * make_fluctuation(); joint_A <- amp * make_fluctuation()
  partner_1 <- cbind(coupling_r * ahead(joint_V) + independent() + ahead(joint_level) + noise(),
                     coupling_r * ahead(joint_A) + independent() + ahead(joint_level) + noise())
  partner_2 <- cbind(coupling_r * behind(joint_V) + independent() + behind(joint_level) + noise(),
                     coupling_r * behind(joint_A) + independent() + behind(joint_level) + noise())
  list(list(A = target, B = obs_A), list(A = target, B = obs_B),
       list(A = target, B = obs_C), list(A = partner_1, B = partner_2))
}

labs  <- c("Coupling without convergence", "Coupling and convergence",
           "Shared affect", "Emotion co-sharing")
cases <- Map(function(x, l) c(list(l = l), x), simulate_trials(seed), labs)

## ---- helpers used by the figures and the analysis ---------------------
detrend <- function(x) as.numeric(residuals(lm(x ~ seq_along(x))))

# Cross-correlation at a set of lags. tau > 0 means the second series
# lags the first, i.e. the target leads.
xcorr <- function(x, y, lags) {
  n <- length(x)
  sapply(lags, function(L)
    if (L >= 0) cor(head(x, n - L), tail(y, n - L))
    else        cor(tail(x, n + L), head(y, n + L)))
}
lag_seq <- -60:60

# Delay window shared by the episodes and the approach profile. 90 time
# points is the longest delay at which one person's state is still treated
# as a response to the other's; beyond it, two people occupying the same
# state is coincidence of position rather than a response.
lag_window <- 90
