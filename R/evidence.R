# Required Notice: Copyright Abhik Roy
# PolyForm Noncommercial License 1.0.0. See LICENSE.md.

# evidence.R
# How strong the evidence is, said without a p value: the size of the effect
# in units of the outcome's spread, a Bayes factor for an effect against
# none, and a credible interval. The 2016 statement of the American
# Statistical Association warns against letting a p value carry a verdict; a
# Bayes factor answers what a reader asks, how much likelier these data are
# if the program did something than if it did nothing.
#
# The prior is a Cauchy centered on zero with a scale of 0.707 outcome
# standard deviations, the default of Rouder and colleagues (2009). Its heavy
# tails keep a large effect from being pulled toward zero. The estimate has a
# t likelihood on the design's own degrees of freedom, which keeps the result
# within a few percent of the JZS t test even for ten observations, where a
# normal likelihood overstates the evidence many times over. The result is
# repeated at half and double the prior scale.

PRIOR_WIDTH <- sqrt(2) / 2

# The Bayes factor for an effect against none, and its posterior, computed
# relative to the peak of the likelihood so nothing overflows.
cauchy_evidence <- function(estimate, se, scale, df = Inf) {
  lik <- function(z) if (is.finite(df)) (1 + z^2 / df)^(-(df + 1) / 2) else exp(-z^2 / 2)
  reach <- if (is.finite(df) && df < 30) 40 else 12
  # Grids dense where the likelihood lives and where the prior peaks.
  grid <- sort(unique(c(
    seq(estimate - reach * se, estimate + reach * se, length.out = 12001),
    seq(-25 * scale, 25 * scale, length.out = 2001))))
  rel_lik <- lik((grid - estimate) / se)
  mass <- rel_lik * stats::dcauchy(grid, 0, scale)
  # Trapezoid weights for an uneven grid.
  width <- diff(grid)
  wts <- c(width, 0) / 2 + c(0, width) / 2
  area <- sum(mass * wts)
  # The shared constant of the likelihood cancels in the ratio.
  log_bf <- log(area) - log(lik(estimate / se))
  post <- mass * wts / area
  cdf <- cumsum(post)
  q <- function(p) grid[min(which(cdf >= p))]
  list(bf = exp(log_bf), post_mean = sum(grid * post),
       cri = c(q(0.025), q(0.975)))
}

# The same Bayes factor alone, for the prior sensitivity check.
normal_bf <- function(estimate, se, scale, df = Inf) cauchy_evidence(estimate, se, scale, df)$bf

# Words for a Bayes factor, after Lee and Wagenmakers (2013). The bands are a
# reading aid, not cut points, so the number is always shown too.
bf_words <- function(bf) {
  if (!is.finite(bf)) return("not available")
  if (bf >= 100) "extreme evidence for an effect"
  else if (bf >= 30) "very strong evidence for an effect"
  else if (bf >= 10) "strong evidence for an effect"
  else if (bf >= 3) "moderate evidence for an effect"
  else if (bf > 1 / 3) "evidence too weak to call either way"
  else if (bf > 1 / 10) "moderate evidence of no effect"
  else if (bf > 1 / 30) "strong evidence of no effect"
  else "very strong evidence of no effect"
}

# A short band name for headlines and the shape of a card.
bf_band <- function(bf) {
  if (!is.finite(bf)) return("unknown")
  if (bf >= 10) "strong" else if (bf >= 3) "moderate"
  else if (bf > 1 / 3) "inconclusive" else "null"
}

# A Bayes factor for reading: below one it is written as one in so many.
fmt_bf <- function(bf) {
  if (!is.finite(bf)) return("not available")
  if (bf >= 1e6) return("over a million")
  if (bf >= 10) return(fmt_num(bf, 0))
  if (bf >= 1) return(fmt_num(bf, 1))
  inv <- 1 / bf
  if (inv >= 1e6) return("under one in a million")
  paste0("1 in ", if (inv >= 10) fmt_num(inv, 0) else fmt_num(inv, 1))
}

# Estimate, standard error, and outcome spread, read alike for every design.
effect_parts <- function(res) {
  est <- switch(res$design,
    oneshot = NA_real_, prepost = res$est, posttest_only = res$est,
    matching = res$att, did = res$did, its = res$level, cits = res$level, rdd = res$jump,
    iv = res$late, synth = res$att, staggered = res$att, NA_real_)
  # A bias corrected or bootstrap interval names its own pair, so the Bayes
  # factor and the interval agree.
  if (!is.null(res$evidence_est)) est <- res$evidence_est
  se <- if (!is.null(res$evidence_se)) res$evidence_se else res$se
  if (is.null(se) && !is.null(res$ci) && all(is.finite(res$ci)))
    se <- (res$ci[2] - res$ci[1]) / (2 * stats::qnorm(0.975))
  df <- if (!is.null(res$evidence_df) && is.finite(res$evidence_df)) max(1, res$evidence_df) else Inf
  list(est = est, se = if (is.null(se)) NA_real_ else se, df = df,
       scale = if (is.null(res$outcome_sd)) NA_real_ else res$outcome_sd)
}

evidence_for <- function(res) {
  p <- effect_parts(res)
  if (!is.finite(p$est) || !is.finite(p$se) || p$se <= 0 ||
      !is.finite(p$scale) || p$scale <= 0) {
    return(list(available = FALSE))
  }
  tau <- PRIOR_WIDTH * p$scale
  main <- cauchy_evidence(p$est, p$se, tau, p$df)
  bf <- main$bf; cri <- main$cri; post_mean <- main$post_mean
  sens <- vapply(c(0.5, 2) * tau, function(t) normal_bf(p$est, p$se, t, p$df), numeric(1))
  d <- p$est / p$scale
  # Hedges' small sample correction, for the one two group design.
  if (identical(res$design, "posttest_only")) {
    n <- res$n_treated + res$n_control
    d <- d * (1 - 3 / (4 * n - 9))
  }
  list(available = TRUE, d = d, bf = bf, words = bf_words(bf), band = bf_band(bf),
       cri = cri, post_mean = post_mean, bf_low = sens[1], bf_high = sens[2],
       prior_sd = tau, scale = p$scale,
       steady = identical(bf_band(sens[1]), bf_band(bf)) &&
                identical(bf_band(sens[2]), bf_band(bf)))
}

# Cohen's labels for a standardized size, a familiar anchor and, by his own
# warning, a last resort where a field has no benchmarks.
size_words <- function(d) {
  a <- abs(d)
  if (!is.finite(a)) return("of unknown size")
  if (a < 0.2) "very small" else if (a < 0.5) "small"
  else if (a < 0.8) "medium" else "large"
}

# The sentence the evidence strip and the write up both use.
evidence_line <- function(ev) {
  if (!isTRUE(ev$available)) return(NULL)
  sprintf(
    "A %s effect, %s standard deviations of the outcome. The Bayes factor is %s, %s. Under the same prior the effect most plausibly lies between %s and %s.%s",
    size_words(ev$d), fmt_signed(ev$d, 2), fmt_bf(ev$bf), ev$words,
    fmt_num(ev$cri[1]), fmt_num(ev$cri[2]),
    if (ev$steady) "" else sprintf(
      " The verdict moves with the prior: at half the prior width the factor is %s, at double it is %s.",
      fmt_bf(ev$bf_low), fmt_bf(ev$bf_high)))
}
