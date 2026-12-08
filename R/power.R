# Required Notice: Copyright Abhik Roy
# PolyForm Noncommercial License 1.0.0. See LICENSE.md.

# power.R
# Planning a study before the data exist: how small an effect a design of a
# given size can find, how many units it would need to find a given effect,
# and a check of both by simulation with the app's own estimators. Effects are
# in standard deviations of the outcome, so a plan reads the same whatever the
# outcome is measured in. Every formula gives the standard error of the
# estimate for an effect of one standard deviation's worth of outcome spread;
# power and the smallest detectable effect both follow from it.

PLAN_ALPHA <- 0.05

# The inputs each design asks for, with a label, a starting value, limits,
# and a line saying what the input means. The first is the size being planned.
PLAN_INPUTS <- list(
  prepost = list(
    n = list("People measured before and after", 60, 4, 1e5, "Each person contributes one before and one after measure."),
    r = list("Correlation of before and after", 0.5, 0, 0.99, "How closely a person's after score follows their before score.")),
  posttest_only = list(
    n = list("People in total", 120, 6, 1e6, "Both groups together."),
    share = list("Share in the program", 0.5, 0.05, 0.95, "The fraction of people who receive the program.")),
  matching = list(
    n = list("People served by the program", 150, 10, 1e6, "Each is matched to one comparison person."),
    match_rate = list("Share who find a match", 0.9, 0.3, 1, "Served people with a close enough comparison person."),
    r2 = list("Outcome variance the traits explain", 0.3, 0, 0.9, "The adjustment for the matching traits removes this much noise.")),
  did = list(
    n = list("Units in total", 30, 4, 1e5, "Sites, schools, or clinics, adopting and comparison together."),
    share = list("Share of units adopting", 0.5, 0.05, 0.95, "The fraction of units that adopt."),
    pre = list("Periods before adoption", 6, 1, 500, "Readings per unit before adoption."),
    post = list("Periods after adoption", 6, 1, 500, "Readings per unit after adoption."),
    rho = list("Correlation between a unit's periods", 0.5, 0, 0.99, "How much a unit's readings resemble one another over time.")),
  its = list(
    n = list("Periods in total", 48, 12, 5000, "The interruption is placed at the midpoint."),
    rho = list("Carryover from one period to the next", 0.3, 0, 0.9, "How much of each period's error carries into the next.")),
  cits = list(
    n = list("Periods in each series", 48, 12, 5000, "The interruption is placed at the midpoint."),
    rho = list("Carryover from one period to the next", 0.3, 0, 0.9, "How much of each period's error carries into the next.")),
  staggered = list(
    n = list("Units in total", 40, 6, 1e5, "Units that adopt in waves plus those that never do."),
    share = list("Share of units that ever adopt", 0.7, 0.1, 0.95, "The rest serve as the comparison throughout."),
    post = list("Periods after a typical wave adopts", 5, 1, 500, "Readings per unit after its adoption."),
    rho = list("Correlation between a unit's periods", 0.5, 0, 0.99, "How much a unit's readings resemble one another over time.")),
  synth = list(
    n = list("Untreated units to build the blend from", 20, 2, 1000, "Candidate units for the synthetic comparison."),
    pre = list("Periods before adoption", 24, 3, 500, "Readings before adoption, to fit the blend."),
    post = list("Periods after adoption", 8, 1, 500, "Readings after adoption.")),
  rdd = list(
    n = list("People in total", 1500, 50, 1e7, "Everyone with a score, on both sides of the cutoff."),
    window = list("Share of people near the cutoff", 0.3, 0.05, 1, "The fraction inside the window the estimate uses, often a quarter to a third."),
    r2 = list("Outcome variance the score explains near the cutoff", 0.2, 0, 0.9, "The fitted lines remove this much noise.")),
  iv = list(
    n = list("People in total", 800, 20, 1e7, "Everyone, whatever the instrument says."),
    share = list("Share the instrument encourages", 0.5, 0.05, 0.95, "For a yes or no instrument, such as a lottery or an offer."),
    complier = list("Rise in take up the instrument causes", 0.4, 0.02, 1, "Take up among the encouraged less take up among the rest."))
)

# Standard error, in outcome standard deviations, and degrees of freedom.
plan_se <- function(design, p) {
  n <- p$n
  switch(design,
    prepost = list(se = sqrt(2 * (1 - p$r) / n), df = n - 1),
    posttest_only = list(se = sqrt(1 / (p$share * (1 - p$share) * n)), df = n - 2),
    matching = {
      pairs <- max(2, n * p$match_rate)
      list(se = sqrt(2 * (1 - p$r2) / pairs), df = pairs - 1)
    },
    # McKenzie (2012): a unit's average change, with periods equally
    # correlated, has variance (1 - rho)(1/m + 1/r) per unit.
    did = list(se = sqrt((1 - p$rho) * (1 / p$pre + 1 / p$post) /
                           (p$share * (1 - p$share) * n)), df = n - 2),
    # Each wave is measured against its last period before adoption alone
    # (Callaway and Sant'Anna), so the baseline is one period, not several.
    staggered = list(se = sqrt((1 - p$rho) * (1 + 1 / p$post) /
                                 (p$share * (1 - p$share) * n)), df = n - 2),
    its = its_plan_se(n, p$rho, series = 1),
    cits = its_plan_se(n, p$rho, series = 2),
    rdd = rdd_plan_se(n, p$window, p$r2),
    iv = list(se = sqrt(1 / (p$share * (1 - p$share) * n)) / p$complier, df = n - 2),
    # The placebo spread of a blend is close to the noise of the post period
    # average gap, which carries noise from the treated unit and the blend.
    synth = list(se = sqrt(2 * (1 / p$post + 1 / p$pre)), df = p$n - 1))
}

# The exact generalized least squares variance of the level change for a
# series with first order carryover and unit spread, interrupted at the middle.
its_plan_se <- function(n, rho, series = 1) {
  n <- round(n)
  t <- seq_len(n); a <- floor(n / 2) + 1
  post <- as.integer(t >= a); since <- ifelse(post == 1, t - a, 0)
  R <- rho^abs(outer(t, t, "-"))
  Ri <- solve(R)
  X1 <- cbind(1, t, post, since)
  if (series == 1) {
    V <- solve(t(X1) %*% Ri %*% X1)
    return(list(se = sqrt(V[3, 3]), df = n - 5))
  }
  Z <- rbind(cbind(X1, 0 * X1), cbind(X1, X1))
  Rb <- kronecker(diag(2), Ri)
  V <- solve(t(Z) %*% Rb %*% Z)
  list(se = sqrt(V[7, 7]), df = 2 * n - 9)
}

# The variance of the bias corrected jump, worked out on an even spread of
# scores inside the window the app would use for its interval.
rdd_plan_se <- function(n, window, r2) {
  nw <- max(20, round(n * window * n^(-1 / 20)))
  x <- seq(-1, 1, length.out = nw)
  d <- as.integer(x >= 0)
  w <- 1 - abs(x)
  X <- cbind(1, x, d, x * d, x^2, x^2 * d)
  B <- solve(crossprod(X * sqrt(w)))
  V <- B %*% crossprod(X * w) %*% B
  list(se = sqrt(V[3, 3] * (1 - r2)), df = nw - 6)
}

plan_power <- function(se, df, effect) {
  tc <- stats::qt(1 - PLAN_ALPHA / 2, df)
  ncp <- abs(effect) / se
  stats::pt(ncp - tc, df) + stats::pt(-ncp - tc, df)
}

plan_mde <- function(se, df, power) se * (stats::qt(1 - PLAN_ALPHA / 2, df) + stats::qt(power, df))

# The size needed for a target power, found by searching the planned size.
plan_needed <- function(design, p, effect, power) {
  lo <- PLAN_INPUTS[[design]]$n[[3]]; hi <- PLAN_INPUTS[[design]]$n[[4]]
  hi <- min(hi, if (design %in% c("its", "cits")) 600 else hi)
  f <- function(n) {
    q <- p; q$n <- n
    s <- plan_se(design, q)
    plan_power(s$se, s$df, effect) - power
  }
  if (f(hi) < 0) return(NA_real_)
  if (f(lo) >= 0) return(lo)
  ceiling(stats::uniroot(f, c(lo, hi), tol = 0.5)$root)
}

plan_summary <- function(design, p, effect, power = 0.8) {
  s <- plan_se(design, p)
  grid_hi <- max(p$n * 3, p$n + 10)
  if (design %in% c("its", "cits")) grid_hi <- min(grid_hi, 400)
  ns <- unique(round(seq(PLAN_INPUTS[[design]]$n[[3]], grid_hi, length.out = 40)))
  curve <- do.call(rbind, lapply(ns, function(n) {
    q <- p; q$n <- n
    sq <- plan_se(design, q)
    data.frame(n = n, power = plan_power(sq$se, sq$df, effect))
  }))
  list(design = design, inputs = p, effect = effect, target = power,
       se = s$se, df = s$df,
       power = plan_power(s$se, s$df, effect),
       mde = plan_mde(s$se, s$df, power),
       needed = plan_needed(design, p, effect, power),
       curve = curve,
       note = plan_note(design, p))
}

plan_note <- function(design, p) {
  switch(design,
    synth = sprintf("A ranking against %d placebo runs can single the treated unit out at one in %d at best. Nineteen or more untreated units are needed for one in twenty. The size above is a rough guide; the simulation check is the better one for this design.",
                    p$n, p$n + 1),
    staggered = "Each wave is measured against its last period before adoption, so more periods before adoption do not add precision here. Waves spread over time give a little less than this.",
    iv = sprintf("With these values the first stage F is about %s. Below ten the instrument is weak, and the range the app reports may have no end.",
                 format(round(p$n * p$share * (1 - p$share) * p$complier^2 / 0.25, 1), nsmall = 1)),
    prepost = "This is the size needed to detect a change, not to attribute it to the program. One group before and after cannot separate the program from anything else that changed.",
    posttest_only = "Two groups measured only after cannot show they were alike beforehand, so a detected difference may be selection, not effect.",
    NULL)
}

# A check by simulation: data are generated from the design's own model with the
# planned sizes and a known effect, the app's estimator is run on each, and
# the share of runs whose range leaves out zero is the power.
plan_simulate <- function(design, p, effect, reps = 200, seed = 20261208) {
  local_seed(seed)
  hits <- vapply(seq_len(reps), function(i) {
    r <- tryCatch(simulate_once(design, p, effect), error = function(e) NULL)
    if (is.null(r) || any(!is.finite(r))) return(NA_real_)
    as.numeric(r[1] > 0 || r[2] < 0)
  }, numeric(1))
  list(power = mean(hits, na.rm = TRUE), runs = sum(!is.na(hits)))
}

simulate_once <- function(design, p, effect) {
  n <- round(p$n)
  switch(design,
    prepost = {
      pre <- stats::rnorm(n)
      post <- p$r * pre + sqrt(1 - p$r^2) * stats::rnorm(n) + effect
      run_prepost(data.frame(pre, post), "pre", "post")$ci
    },
    posttest_only = {
      g <- as.integer(seq_len(n) <= round(n * p$share))
      run_posttest_only(data.frame(y = stats::rnorm(n) + effect * g, g), "y", "g")$ci
    },
    matching = {
      m <- round(n / p$match_rate * 2.5)
      x <- stats::rnorm(n + m)
      tr <- c(rep(1, n), rep(0, m))
      x[tr == 1] <- x[tr == 1] + 0.3
      y <- sqrt(p$r2) * x + sqrt(1 - p$r2) * stats::rnorm(n + m) + effect * tr
      run_matching(data.frame(y, tr, x), "y", "tr", "x")$ci
    },
    did = , staggered = {
      m <- if (design == "did") round(p$pre) else 4; r <- round(p$post); Tt <- m + r
      u <- rep(seq_len(n), each = Tt); t <- rep(seq_len(Tt), n)
      g <- as.integer(seq_len(n) <= round(n * p$share))
      a <- stats::rnorm(n, sd = sqrt(p$rho))
      y <- a[u] + stats::rnorm(n * Tt, sd = sqrt(1 - p$rho)) + effect * g[u] * (t > m)
      if (design == "did") {
        run_did(data.frame(y, u, t, g = g[u]), "y", "u", "t", "g", adopt_time = m + 1, reps = 199)$ci
      } else {
        first <- ifelse(g[u] == 1, m + 1, 0)
        run_staggered(data.frame(y, u, t, first), "y", "u", "t", "first", reps = 99)$ci
      }
    },
    its = {
      t <- seq_len(n); a <- floor(n / 2) + 1
      e <- as.numeric(stats::arima.sim(list(ar = p$rho), n)) * sqrt(1 - p$rho^2)
      run_its(data.frame(y = e + effect * (t >= a), t), "y", "t", a)$ci
    },
    cits = {
      t <- rep(seq_len(n), 2); g <- rep(1:0, each = n); a <- floor(n / 2) + 1
      e <- c(stats::arima.sim(list(ar = p$rho), n), stats::arima.sim(list(ar = p$rho), n)) * sqrt(1 - p$rho^2)
      run_cits(data.frame(y = e + effect * g * (t >= a), t, g), "y", "t", "g", a)$ci
    },
    rdd = {
      x <- stats::rnorm(n)
      y <- sqrt(p$r2) * x + sqrt(1 - p$r2) * stats::rnorm(n) + effect * (x >= 0)
      run_rdd(data.frame(y, x), "y", "x", 0)$ci
    },
    iv = {
      z <- as.integer(seq_len(n) <= round(n * p$share))
      v <- stats::rnorm(n)
      D <- as.integer(stats::runif(n) < 0.3 + p$complier * z - 0.3 * p$complier)
      y <- effect * D + 0.5 * v + sqrt(0.75) * stats::rnorm(n)
      r <- run_iv(data.frame(y, D, z), "y", "D", "z")
      if (isTRUE(r$ar_bounded)) r$ci else c(-Inf, Inf)
    },
    synth = {
      J <- round(n); Tt <- round(p$pre + p$post); a <- round(p$pre) + 1
      f <- cumsum(stats::rnorm(Tt, 0, 0.5)); lam <- c(0.5, stats::runif(J))
      Y <- outer(lam, f) + matrix(stats::rnorm((J + 1) * Tt, 0, 1), J + 1)
      Y[1, a:Tt] <- Y[1, a:Tt] + effect
      d <- data.frame(y = as.numeric(t(Y)), u = rep(seq_len(J + 1), each = Tt),
                      t = rep(seq_len(Tt), J + 1), tr = rep(c(1, rep(0, J)), each = Tt))
      run_synth(d, "y", "u", "t", "tr", adopt_time = a)$ci
    })
}

wire_plan <- function(pl, sim = NULL) {
  list(kind = "plan", curve = df_rows(pl$curve), n = pl$inputs$n, target = pl$target,
       needed = pl$needed, sim = sim)
}
