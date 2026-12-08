# validation_study.R
# How often does each interval contain the truth? Every design is run many
# times on data generated with a known effect, and the share of 95 percent
# intervals that contain that effect is counted. A share near 0.95 means the
# interval says what it claims. The data are built to be hard in the way real
# evaluation data are hard: few units, short series, uneven spread, curved
# outcomes near a cutoff, weak instruments, and effects that differ by wave.
#
# Run from the project folder. It takes several minutes and uses every core.
#   Rscript tests/validation_study.R
# Set CAUSALITY_REPS to change the number of runs per setting (default 500).
# With 500 runs, a share is good to about plus or minus 0.02.

suppressMessages({
  library(dplyr); library(tidyr); library(tibble); library(purrr)
  source("R/causal_math.R"); source("R/panel_designs.R"); source("R/evidence.R"); source("R/cits.R")
})

reps <- as.integer(Sys.getenv("CAUSALITY_REPS", "500"))
cores <- if (.Platform$OS.type == "windows") 1L else max(1L, parallel::detectCores() - 1L)
inside <- function(ci, truth) isTRUE(ci[1] <= truth && truth <= ci[2])

run_setting <- function(label, f) {
  out <- parallel::mclapply(seq_len(reps), function(i) {
    set.seed(100000 + i)
    tryCatch(f(), error = function(e) NA)
  }, mc.cores = cores)
  v <- as.numeric(unlist(out))
  share <- mean(v, na.rm = TRUE)
  cat(sprintf("%-62s %.3f  (%d runs)\n", label, share, sum(!is.na(v))))
  invisible(share)
}

cat(sprintf("Coverage of 95 percent intervals, %d runs per setting\n\n", reps))

# Matching: enrollment and the outcome both lean on a trait, the outcome with
# a curve the pairing cannot fully remove.
run_setting("Matching, adjusted, pair clustered", function() {
  n <- 500; x1 <- rnorm(n); x2 <- rbinom(n, 1, 0.4)
  tr <- rbinom(n, 1, plogis(-0.8 + 0.9 * x1 + 0.5 * x2))
  y <- 2 * tr + 1.5 * x1 + 0.3 * x1^2 + x2 + rnorm(n)
  inside(run_matching(data.frame(y, tr, x1, x2), "y", "tr", c("x1", "x2"))$ci, 2)
})

# Untreated control group over time: half the units adopt, errors carry over
# within a unit, treated units are noisier.
for (G in c(6, 10, 30)) {
  run_setting(sprintf("Control group over time, wild bootstrap, %d units", G), function() {
    Tt <- 8; u <- rep(seq_len(G), each = Tt); t <- rep(seq_len(Tt), G)
    g <- as.integer(u <= G / 2)
    e <- as.numeric(sapply(seq_len(G), function(k) arima.sim(list(ar = 0.5), Tt))) *
      ifelse(g == 1, 1.5, 1)
    y <- rnorm(G)[u] + 0.2 * t + g * (t >= 5) + e
    inside(run_did(data.frame(y, u, t, g), "y", "u", "t", "g", adopt_time = 5, reps = 399)$ci, 1)
  })
}

# Interrupted time series: a level drop of 2 halfway through a series whose
# errors carry half of each period into the next.
for (n in c(24, 48, 96)) {
  run_setting(sprintf("Interrupted time series, %d periods, carryover 0.5", n), function() {
    t <- seq_len(n)
    y <- 10 + 0.1 * t + 2 * (t > n / 2) + as.numeric(arima.sim(list(ar = 0.5), n))
    inside(run_its(data.frame(y, t), "y", "t", n / 2 + 1)$ci, 2)
  })
}

# Control group over time with paths that differ by a unit trait: the plain
# estimate is biased here, and the doubly robust one is not.
run_setting("Control group over time, adjusted for a trait, 80 units", function() {
  G <- 80; Tt <- 6
  x <- rnorm(G); D <- rbinom(G, 1, plogis(1.2 * x))
  u <- rep(seq_len(G), each = Tt); t <- rep(seq_len(Tt), G)
  y <- rnorm(G)[u] + 0.8 * x[u] * t + D[u] * (t >= 4) + rnorm(G * Tt, sd = 0.5)
  inside(run_did(data.frame(y, u, t, D = D[u], x = x[u]), "y", "u", "t", "D",
                 adopt_time = 4, reps = 299, covariates = "x")$ci, 1)
})

# Interrupted time series with a comparison series: a shock both series
# share at the interruption, and a further drop of 2 in the treated series.
for (n in c(24, 48)) {
  run_setting(sprintf("Comparison series, %d periods each, carryover 0.5", n), function() {
    t <- rep(seq_len(n), 2); g <- rep(1:0, each = n); a <- n / 2 + 1
    e <- c(arima.sim(list(ar = 0.5), n), arima.sim(list(ar = 0.5), n))
    y <- 5 + 0.1 * t + g + 0.02 * g * t - 1.5 * (t >= a) - 2 * g * (t >= a) + e
    inside(run_cits(data.frame(y, t, g), "y", "t", "g", a)$ci, -2)
  })
}

# Regression discontinuity with the curved outcome of Calonico, Cattaneo, and
# Titiunik's simulations, calibrated to Lee's election data.
lee <- function(x) ifelse(x < 0,
  1.27 * x + 7.18 * x^2 + 20.21 * x^3 + 21.54 * x^4 + 7.33 * x^5,
  0.84 * x - 3.00 * x^2 + 7.99 * x^3 - 9.01 * x^4 + 3.56 * x^5)
for (n in c(500, 2000)) {
  run_setting(sprintf("Regression discontinuity, curved outcome, %d people", n), function() {
    x <- 2 * rbeta(n, 2, 4) - 1
    y <- 0.5 * (x >= 0) + lee(x) + rnorm(n, sd = 0.13)
    inside(run_rdd(data.frame(y, x), "y", "x", 0)$ci, 0.5)
  })
}
run_setting("Fuzzy cutoff, take up rises by 0.6, 1000 people", function() {
  n <- 1000; x <- 2 * rbeta(n, 2, 4) - 1
  D <- as.integer(runif(n) < pmin(pmax(0.2 + 0.6 * (x >= 0) + 0.1 * x, 0), 1))
  y <- 0.8 * D + 1.2 * x + 2 * x^2 + rnorm(n, sd = 0.3)
  inside(run_rdd(data.frame(y, x, D), "y", "x", 0, received_col = "D")$ci, 0.8)
})
run_setting("Density test, no sorting, 2000 people", function() {
  x <- 2 * rbeta(2000, 2, 4) - 1
  inside(density_test(x)$ci, 0)
})

# Instrumental variables with spread that grows with the instrument, at a
# strong and a weak first stage. The weak case reports the Anderson and Rubin
# set, unbounded when the data cannot pin the effect down.
for (pi in c(0.5, 0.1)) {
  run_setting(sprintf("Instrumental variables, first stage slope %.1f", pi), function() {
    n <- 500; z <- rnorm(n); v <- rnorm(n)
    D <- pi * z + v; y <- D + 0.6 * v + rnorm(n) * (1 + abs(z))
    r <- run_iv(data.frame(y, D, z), "y", "D", "z")
    inside(r$ar_ci, 1)
  })
}

# Switching replications: three waves and a never treated group, with an
# effect that grows with time since adoption.
run_setting("Switching replications, 40 units in three waves", function() {
  N <- 40; Tt <- 12; waves <- c(5, 8, 10)
  g <- c(rep(waves, length.out = 30), rep(0, 10))
  u <- rep(seq_len(N), each = Tt); t <- rep(seq_len(Tt), N); gg <- g[u]
  tau <- ifelse(gg > 0 & t >= gg, 1 + 0.5 * (t - gg), 0)
  y <- rnorm(N)[u] + rnorm(Tt)[t] + tau + rnorm(N * Tt)
  cells <- expand.grid(g = waves, t = seq_len(Tt)); cells <- cells[cells$t >= cells$g, ]
  ng <- as.numeric(table(factor(g[g > 0], levels = waves))[as.character(cells$g)])
  truth <- sum((1 + 0.5 * (cells$t - cells$g)) * ng) / sum(ng)
  inside(run_staggered(data.frame(y, u, t, first = gg), "y", "u", "t", "first", reps = 299)$ci, truth)
})

# Synthetic control: one treated unit inside the range of 30 donors, all
# driven by a shared trend they load on to different degrees.
run_setting("Synthetic control, 30 donors, placebo spread interval", function() {
  J <- 30; Tt <- 30; a <- 21; N <- J + 1
  f <- cumsum(rnorm(Tt, 0, 0.5)); lam <- c(0.5, runif(J))
  mu <- rnorm(N, 10, 1); mu[1] <- mean(mu[-1])
  Y <- outer(lam, f) + mu + matrix(rnorm(N * Tt, 0, 0.5), N)
  Y[1, a:Tt] <- Y[1, a:Tt] - 2
  d <- data.frame(y = as.numeric(t(Y)), u = rep(seq_len(N), each = Tt),
                  t = rep(seq_len(Tt), N), tr = rep(c(1, rep(0, J)), each = Tt))
  inside(run_synth(d, "y", "u", "t", "tr", adopt_time = a)$ci, -2)
})

# The two designs with no comparison over time.
run_setting("Posttest only, Welch interval, uneven groups", function() {
  y1 <- rnorm(30, 1, 2); y0 <- rnorm(80, 0, 1)
  d <- data.frame(y = c(y1, y0), g = rep(1:0, c(30, 80)))
  inside(run_posttest_only(d, "y", "g")$ci, 1)
})
run_setting("Pretest posttest, paired interval", function() {
  pre <- rnorm(40); post <- pre + 0.5 + rnorm(40, 0, 0.8)
  inside(run_prepost(data.frame(pre, post), "pre", "post")$ci, 0.5)
})
