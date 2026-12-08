# Required Notice: Copyright Abhik Roy
# PolyForm Noncommercial License 1.0.0. See LICENSE.md.

# causal_math.R
# The analysis layer for Causality: one estimator per design, plus detection.
# Everything is ordinary regression and arithmetic so every number can be traced,
# and the reference suite holds each estimator to an independent implementation.
# No model, local or remote, ever produces a statistic in this app.

library(dplyr)
library(tidyr)
library(purrr)

# Shared helpers

# Formatting lives in one place so the reading panel, the report, and the
# table never disagree about how a number looks.
# Rounding first keeps a tiny negative from printing as -0.00.
fmt_num <- function(x, digits = 2) {
  x <- round(as.numeric(unname(x)), digits); x[!is.na(x) & x == 0] <- 0
  formatC(x, format = "f", digits = digits, big.mark = ",")
}

fmt_signed <- function(x, digits = 2) {
  r <- round(as.numeric(unname(x)), digits)
  paste0(ifelse(!is.na(r) & r >= 0, "+", ""), fmt_num(x, digits))
}

fmt_p <- function(p) {
  if (is.na(p)) return("not available")
  if (p < 0.001) return("below 0.001")
  fmt_num(p, 3)
}

# The logit of the propensity score is the standard scale for the caliper
# because distances there behave the same at the middle and the edges of
# the probability range.
logit <- function(p) log(p / (1 - p))

# The first value when it is present, the second when it is not.
`%||%` <- function(a, b) if (is.null(a)) b else a

# A fixed seed for one estimator's own random draws, with the caller's
# random state put back when the estimator returns. A bootstrap that simply
# called set.seed would reset the stream for everything after it, so a
# simulation that ran the estimator in a loop would draw the same data
# every time.
local_seed <- function(seed, frame = parent.frame()) {
  had <- exists(".Random.seed", envir = globalenv(), inherits = FALSE)
  old <- if (had) get(".Random.seed", envir = globalenv(), inherits = FALSE)
  restore <- function() {
    if (had) assign(".Random.seed", old, envir = globalenv())
    else if (exists(".Random.seed", envir = globalenv(), inherits = FALSE))
      rm(".Random.seed", envir = globalenv())
  }
  do.call(on.exit, list(substitute(f(), list(f = restore)), add = TRUE), envir = frame)
  set.seed(seed)
}

# Column names arrive from the person's own file, so a model formula is
# assembled from symbols rather than parsed from text. reformulate() parses
# its terms as R code, which means a column named like a function call would
# be run as one when the model frame is built. A symbol can only ever be
# looked up, so a hostile name stays a name. The formula carries the base
# environment, which leaves nothing of this app for a lookup to reach.
safe_formula <- function(response, terms, op = "+") {
  rhs <- Reduce(function(a, b) call(op, a, b), lapply(terms, as.name))
  stats::as.formula(call("~", as.name(response), rhs), env = baseenv())
}

# The spread of the outcome that an effect is read against. Pooling the
# variance within groups keeps a large effect from inflating its own yardstick.
pooled_sd <- function(y, g) {
  y1 <- y[g == 1]; y0 <- y[g == 0]
  n1 <- sum(!is.na(y1)); n0 <- sum(!is.na(y0))
  if (n1 < 2 || n0 < 2) return(stats::sd(y, na.rm = TRUE))
  sqrt(((n1 - 1) * stats::var(y1, na.rm = TRUE) +
        (n0 - 1) * stats::var(y0, na.rm = TRUE)) / (n1 + n0 - 2))
}

# Clustered variance, CR1. Readings from one site or person move
# together, so the scores are summed within each cluster before they are
# squared. The two factors are the small sample corrections Stata and
# sandwich::vcovCL apply by default, which the reference suite checks.
cluster_vcov <- function(X, u, cluster) {
  n <- nrow(X); k <- ncol(X)
  bread <- solve(crossprod(X))
  scores <- rowsum(X * u, as.character(cluster))
  G <- nrow(scores)
  adj <- (G / (G - 1)) * ((n - 1) / (n - k))
  list(vcov = adj * bread %*% crossprod(scores) %*% bread, clusters = G)
}

# Regression with first order autocorrelated errors, fit by REML, with
# Satterthwaite degrees of freedom. In short series it keeps intervals near
# their stated coverage where Newey and West errors fall short (Turner and
# colleagues 2021). It equals nlme::gls with corAR1 and method REML. The Prais
# and Winsten transform makes each candidate carryover an ordinary fit.
reml_ar1 <- function(X, y, group = NULL) {
  n <- length(y); k <- ncol(X)
  # Several series, stacked one after another, each carry over within
  # themselves only: the transform restarts at the first row of each series.
  first <- if (is.null(group)) 1 else which(!duplicated(group))
  nser <- length(first)
  lag_ok <- setdiff(seq_len(n), first)
  pw <- function(M, rho) {
    M <- as.matrix(M); out <- M
    out[first, ] <- M[first, , drop = FALSE] * sqrt(1 - rho^2)
    out[lag_ok, ] <- M[lag_ok, , drop = FALSE] - rho * M[lag_ok - 1, , drop = FALSE]
    out
  }
  parts <- function(rho) {
    q <- qr(pw(X, rho)); ys <- pw(y, rho)
    list(q = q, ys = ys, rss = sum(qr.resid(q, ys)^2),
         ld = 2 * sum(log(abs(diag(qr.R(q))))))
  }
  # Restricted log likelihood with the variance profiled out.
  prof <- function(rho) {
    p <- parts(rho)
    -0.5 * ((n - k) * log(p$rss / (n - k)) - nser * log(1 - rho^2) + p$ld)
  }
  rho <- stats::optimize(prof, c(-0.98, 0.98), maximum = TRUE, tol = 1e-9)$maximum
  p <- parts(rho)
  s2 <- p$rss / (n - k)
  coef <- qr.coef(p$q, p$ys)
  vcov <- s2 * chol2inv(qr.R(p$q))

  # Satterthwaite: each variance rests on two estimated numbers, whose
  # uncertainty comes from the curvature of the likelihood at its peak.
  ll <- function(th) {
    pp <- parts(th[2])
    -0.5 * ((n - k) * log(th[1]) - nser * log(1 - th[2]^2) + pp$ld + pp$rss / th[1])
  }
  vj <- function(th, j) th[1] * chol2inv(qr.R(qr(pw(X, th[2]))))[j, j]
  th <- c(s2, rho); h <- c(1e-4 * s2, 1e-4)
  H <- matrix(0, 2, 2)
  for (a in 1:2) for (b in 1:2) {
    ea <- replace(c(0, 0), a, h[a]); eb <- replace(c(0, 0), b, h[b])
    H[a, b] <- (ll(th + ea + eb) - ll(th + ea - eb) - ll(th - ea + eb) +
                ll(th - ea - eb)) / (4 * h[a] * h[b])
  }
  C <- tryCatch(solve(-H), error = function(e) NULL)
  df <- vapply(seq_len(k), function(j) {
    if (is.null(C) || abs(rho) > 0.97) return(n - k - 1)
    g <- vapply(1:2, function(a) {
      ea <- replace(c(0, 0), a, h[a])
      (vj(th + ea, j) - vj(th - ea, j)) / (2 * h[a])
    }, numeric(1))
    v <- vcov[j, j]
    out <- 2 * v^2 / as.numeric(t(g) %*% C %*% g)
    if (!is.finite(out)) n - k - 1 else max(1, min(out, n - k))
  }, numeric(1))
  list(coef = coef, vcov = vcov, rho = rho, df = df)
}

# Heteroskedasticity consistent variance, HC1, for weighted least squares. The
# spread of the outcome near a cutoff is rarely the same on both sides, so the
# discontinuity is not given a single shared error variance.
hc1_vcov <- function(X, u, w = rep(1, nrow(X))) {
  n <- nrow(X); k <- ncol(X)
  bread <- solve(crossprod(X * sqrt(w)))
  meat <- crossprod(X * (w * u))
  (n / (n - k)) * bread %*% meat %*% bread
}

# Standardized mean differences

# One number per trait describing how far apart the two groups sit, in
# units of spread. The denominator always comes from the full sample before
# matching so the before and after values share a scale and can be compared
# on the same axis.
smd_table <- function(data, covariates, treat_col, pooled_from = NULL) {
  base <- if (is.null(pooled_from)) data else pooled_from
  map_dfr(covariates, function(cv) {
    x <- data[[cv]]
    t <- data[[treat_col]] == 1
    xb <- base[[cv]]
    tb <- base[[treat_col]] == 1
    # A pooled spread from both groups keeps one group from dominating the
    # scale when their variances differ.
    sd_pool <- sqrt((var(xb[tb]) + var(xb[!tb])) / 2)
    d <- if (sd_pool > 0) (mean(x[t]) - mean(x[!t])) / sd_pool else 0
    tibble(covariate = cv, smd = d)
  })
}

# Matched comparison (propensity scores)

# Greedy one to one matching without replacement. Treated rows are visited
# from the hardest to match (highest score) downward, because those rows
# run out of close comparisons first if left for last. A caliper of 0.2
# standard deviations of the logit score is the widely used default from
# Austin (2011) and keeps poor matches out rather than papering over them.
run_matching <- function(data, outcome_col, treat_col, covariates,
                         caliper_mult = 0.2) {
  d <- data %>%
    filter(if_all(all_of(c(outcome_col, treat_col, covariates)), ~ !is.na(.x))) %>%
    mutate(.row = row_number())
  dropped_missing <- nrow(data) - nrow(d)

  form <- safe_formula(treat_col, covariates)
  ps_model <- glm(form, data = d, family = binomial())
  d$ps <- as.numeric(fitted(ps_model))
  d$ps_logit <- logit(pmin(pmax(d$ps, 1e-6), 1 - 1e-6))

  # The caliper is the multiplier times the spread of the logit score. The
  # multiplier is exposed so a user can see how a stricter or looser rule
  # changes coverage and balance; 0.2 is the Austin (2011) default.
  caliper <- caliper_mult * sd(d$ps_logit)

  treated <- d %>% filter(.data[[treat_col]] == 1) %>% arrange(desc(ps))
  controls <- d %>% filter(.data[[treat_col]] == 0)
  available <- rep(TRUE, nrow(controls))

  pairs <- map_dfr(seq_len(nrow(treated)), function(i) {
    gaps <- abs(controls$ps_logit - treated$ps_logit[i])
    gaps[!available] <- Inf
    j <- which.min(gaps)
    if (is.finite(gaps[j]) && gaps[j] <= caliper) {
      available[j] <<- FALSE
      tibble(treated_row = treated$.row[i], control_row = controls$.row[j],
             gap = gaps[j])
    } else {
      tibble(treated_row = treated$.row[i], control_row = NA_integer_,
             gap = NA_real_)
    }
  })

  matched <- pairs %>% filter(!is.na(control_row))
  unmatched_n <- sum(is.na(pairs$control_row))

  # The effect for the people the program actually served. Each treated person
  # is set against a statistical twin, and the matched sample is then fit with
  # the program and the same traits, which removes what imbalance the matching
  # left behind (Ho, Imai, King, and Stuart 2007; Abadie and Imbens 2011). The
  # variance is clustered on the matched pair, which Abadie and Spiess (2022)
  # show is valid for matching without replacement. The plain average of the
  # pair gaps is kept for the sensitivity analysis and shown beside the result.
  yt <- d[[outcome_col]][match(matched$treated_row, d$.row)]
  yc <- d[[outcome_col]][match(matched$control_row, d$.row)]
  diffs <- yt - yc
  raw_diff <- mean(diffs)
  adj <- matched_adjustment(d, matched, outcome_col, treat_col, covariates)
  att <- adj$att; se <- adj$se
  tcrit <- qt(0.975, df = adj$df)

  matched_rows <- c(matched$treated_row, matched$control_row)
  d_matched <- d %>% filter(.row %in% matched_rows)

  balance_before <- smd_table(d, covariates, treat_col)
  balance_after <- smd_table(d_matched, covariates, treat_col, pooled_from = d)
  balance <- balance_before %>%
    rename(before = smd) %>%
    left_join(rename(balance_after, after = smd), by = "covariate")

  # Common support: the score range where both groups actually appear.
  # Estimates outside that range would rest on extrapolation, not evidence.
  support <- c(max(min(d$ps[d[[treat_col]] == 1]), min(d$ps[d[[treat_col]] == 0])),
               min(max(d$ps[d[[treat_col]] == 1]), max(d$ps[d[[treat_col]] == 0])))

  breaks <- seq(0, 1, by = 0.05)
  hist_t <- hist(d$ps[d[[treat_col]] == 1], breaks = breaks, plot = FALSE)$counts
  hist_c <- hist(d$ps[d[[treat_col]] == 0], breaks = breaks, plot = FALSE)$counts

  # The signed rank bound asks how much hidden bias would erase an effect in
  # the direction that was found, so a harmful effect is tested as one.
  sens <- rosenbaum_bounds(if (isTRUE(att < 0)) -diffs else diffs)

  list(
    design = "matching",
    n_total = nrow(data), n_used = nrow(d), dropped_missing = dropped_missing,
    n_treated = nrow(treated), n_control = nrow(controls),
    n_pairs = nrow(matched), unmatched = unmatched_n,
    caliper = caliper, caliper_mult = caliper_mult, att = att, se = se,
    ci = c(att - tcrit * se, att + tcrit * se), raw_diff = raw_diff,
    evidence_df = adj$df,
    p = 2 * pt(-abs(att / se), df = adj$df),
    balance = balance, support = support, sensitivity = sens,
    hist = list(breaks = breaks, treated = hist_t, control = hist_c),
    pairs = matched, data = d, outcome_col = outcome_col,
    treat_col = treat_col, covariates = covariates,
    outcome_sd = pooled_sd(d[[outcome_col]], d[[treat_col]])
  )
}

# Rosenbaum sensitivity bounds

# Matching removes bias from the traits you measured, never from the ones you
# did not. This asks the natural follow up: how strong would an unmeasured
# confounder have to be to overturn the result. Gamma is the factor by which
# such a confounder would raise one pair member odds of receiving the program.
# The bound is built on the Wilcoxon signed rank statistic of the pair
# differences, following Rosenbaum. A higher breaking gamma means a sturdier
# finding, because only a stronger hidden bias could explain it away.
# The regression on the matched sample: outcome on the program and the traits,
# with each pair as a cluster. A trait that no longer varies once the sample is
# matched carries no information and is set aside rather than stopping the fit.
matched_adjustment <- function(d, matched, outcome_col, treat_col, covariates) {
  if (nrow(matched) < 2) return(list(att = NA_real_, se = NA_real_, df = 1))
  rows <- c(matched$treated_row, matched$control_row)
  md <- d[match(rows, d$.row), , drop = FALSE]
  pair <- rep(seq_len(nrow(matched)), 2)
  X <- cbind(1, md[[treat_col]], as.matrix(md[, covariates, drop = FALSE]))
  q <- qr(X)
  X <- X[, sort(q$pivot[seq_len(q$rank)]), drop = FALSE]
  fit <- lm.fit(X, md[[outcome_col]])
  cr <- cluster_vcov(X, fit$residuals, pair)
  list(att = unname(fit$coefficients[2]), se = sqrt(cr$vcov[2, 2]),
       df = max(1, cr$clusters - 1))
}

rosenbaum_bounds <- function(diffs, gammas = seq(1, 3, by = 0.1)) {
  d <- diffs[diffs != 0]                 # signed rank drops exact ties
  if (length(d) < 3) {
    return(list(breaking_gamma = NA_real_, table = NULL))
  }
  r <- rank(abs(d))
  sr <- sum(r); sr2 <- sum(r^2)
  w_obs <- sum(r[d > 0])                 # sum of ranks where the pair gained

  rows <- lapply(gammas, function(g) {
    # The conservative bound uses the assignment probability that most inflates
    # the null expectation, making the observed statistic least surprising.
    mu_plus <- (g / (1 + g)) * sr
    v <- (g / ((1 + g) ^ 2)) * sr2
    z_cons <- (w_obs - mu_plus) / sqrt(v)
    data.frame(gamma = g, p_upper = 1 - pnorm(z_cons))
  })
  tab <- do.call(rbind, rows)
  # The breaking point is the first gamma whose conservative p passes 0.05.
  # A result that survives every gamma in the table is reported as Inf, which
  # reads as beyond the largest value tried; NA is kept for too few pairs.
  broke <- tab$gamma[which(tab$p_upper > 0.05)]
  list(breaking_gamma = if (length(broke)) broke[1] else Inf,
       table = tab)
}

# Before and after with a comparison group (difference in differences)

# Wild cluster bootstrap t interval for coefficient j. Each replicate keeps the
# fitted values and multiplies every residual in a cluster by one shared draw
# from the Webb weights, refits, and records the t ratio against the estimate.
# The algebra below never forms a replicate data set: the coefficient and its
# clustered standard error are linear and quadratic in the cluster draws, so
# all replicates come from a few matrix products.
wild_cluster_t <- function(X, y, cluster, j, reps = 999, seed = 20260720) {
  webb <- c(-sqrt(1.5), -1, -sqrt(0.5), sqrt(0.5), 1, sqrt(1.5))
  n <- nrow(X); k <- ncol(X)
  cl <- as.character(cluster); ids <- unique(cl); G <- length(ids)
  fit <- lm.fit(X, y); b <- fit$coefficients; u <- fit$residuals
  bread <- solve(crossprod(X))
  S <- t(rowsum(X * u, cl)[ids, , drop = FALSE])          # k by G scores
  C <- bread %*% S                                         # coefficient shift per cluster
  bj <- bread[j, ]
  h <- as.numeric(bj %*% S)
  # Row g of R is bread[j, ] times X_g'X_g times C.
  XX <- lapply(seq_len(k), function(a) rowsum(X * X[, a], cl)[ids, , drop = FALSE])
  R <- t(vapply(seq_len(G), function(g) {
    Mg <- vapply(seq_len(k), function(a) XX[[a]][g, ], numeric(k))
    as.numeric(bj %*% Mg %*% C)
  }, numeric(G)))
  adj <- (G / (G - 1)) * ((n - 1) / (n - k))
  se <- sqrt(adj * sum(h^2))
  local_seed(seed)
  V <- matrix(sample(webb, G * reps, TRUE), G, reps)
  shift <- as.numeric(C[j, ] %*% V)
  A <- V * h - R %*% V
  se_star <- sqrt(adj * colSums(A^2))
  tstar <- shift / se_star
  q <- stats::quantile(tstar, c(0.975, 0.025), names = FALSE, na.rm = TRUE)
  list(ci = c(b[j] - q[1] * se, b[j] - q[2] * se), se = se, reps = reps)
}


# The estimate is the classic four means calculation. Its uncertainty treats
# each unit as a cluster, because repeated readings from one site move
# together and treating them as independent would shrink the interval below
# what the data supports. The interval is the wild cluster bootstrap, with
# the usual clustered formula kept beside it.
run_did <- function(data, outcome_col, unit_col, time_col, treat_col,
                    adopt_time, reps = 999, seed = 20260720,
                    covariates = character(0)) {
  d <- data %>%
    filter(if_all(all_of(c(outcome_col, unit_col, time_col, treat_col)), ~ !is.na(.x))) %>%
    mutate(post = as.integer(.data[[time_col]] >= adopt_time))
  dropped_missing <- nrow(data) - nrow(d)

  cell_means <- d %>%
    group_by(g = .data[[treat_col]], post) %>%
    summarize(m = mean(.data[[outcome_col]]), .groups = "drop")
  pick <- function(g, p) cell_means$m[cell_means$g == g & cell_means$post == p]
  did <- (pick(1, 1) - pick(1, 0)) - (pick(0, 1) - pick(0, 0))

  units <- d %>% distinct(.data[[unit_col]], .data[[treat_col]])
  names(units) <- c("unit", "g")

  # The same four means as a saturated regression, which gives the estimate
  # a standard error. The interaction coefficient equals the four means
  # difference exactly, so the two never disagree about the number itself.
  yv <- d[[outcome_col]]; gv <- d[[treat_col]]
  X <- cbind(1, gv, d$post, gv * d$post)
  fit <- lm.fit(X, yv)
  cr <- cluster_vcov(X, fit$residuals, d[[unit_col]])
  se <- sqrt(cr$vcov[4, 4])
  tcrit <- qt(0.975, cr$clusters - 1)
  ci_cr1 <- c(did - tcrit * se, did + tcrit * se)
  p <- 2 * pt(-abs(did / se), cr$clusters - 1)

  # The interval is the wild cluster bootstrap (Cameron, Gelbach, and Miller
  # 2008) with Webb (2023) weights, which holds with few units where the
  # clustered formula and a bootstrap over units run too narrow.
  wb <- wild_cluster_t(X, yv, d[[unit_col]], j = 4, reps = reps, seed = seed)
  ci <- wb$ci
  # Parallel paths check. Within the periods before adoption, a gap between
  # the two groups' slopes is a drift the design would mistake for an effect.
  # How much it would add is exact for a straight line drift: the slope gap
  # times the distance between the average after period and the average
  # before period. That amount, rather than a test of the slope alone, is
  # what is judged, since a tiny drift can be detectable and harmless and a
  # large one can be undetectable in a short series.
  pre <- d %>% filter(post == 0)
  trend_gap <- NA_real_; trend_se <- NA_real_; drift <- NA_real_
  if (n_distinct(pre[[time_col]]) >= 2) {
    tp <- pre[[time_col]]; gp <- pre[[treat_col]]
    Xp <- cbind(1, tp, gp, tp * gp)
    fp <- lm.fit(Xp, pre[[outcome_col]])
    if (!anyNA(fp$coefficients)) {
      trend_gap <- unname(fp$coefficients[4])
      trend_se <- sqrt(cluster_vcov(Xp, fp$residuals, pre[[unit_col]])$vcov[4, 4])
      tt <- d[[time_col]]
      drift <- trend_gap * (mean(tt[d$post == 1]) - mean(tt[d$post == 0]))
    }
  }
  outcome_sd <- pooled_sd(pre[[outcome_col]], pre[[treat_col]])

  # Placebo: run the same calculation entirely inside the pre period with a
  # made up adoption point. A real looking effect where none can exist is a
  # warning about the comparison group.
  pre_times <- sort(unique(pre[[time_col]]))
  placebo <- NULL
  if (length(pre_times) >= 4) {
    fake <- pre_times[ceiling(length(pre_times) / 2) + 1]
    pp <- pre %>% mutate(post = as.integer(.data[[time_col]] >= fake))
    pm <- pp %>% group_by(g = .data[[treat_col]], post) %>%
      summarize(m = mean(.data[[outcome_col]]), .groups = "drop")
    pkk <- function(gg, ppp) pm$m[pm$g == gg & pm$post == ppp]
    placebo <- list(time = fake,
                    est = (pkk(1, 1) - pkk(1, 0)) - (pkk(0, 1) - pkk(0, 0)))
  }

  series <- d %>%
    group_by(t = .data[[time_col]], g = .data[[treat_col]]) %>%
    summarize(m = mean(.data[[outcome_col]]), .groups = "drop") %>%
    arrange(t, g)

  # Event study view: the gap between the two groups at each period, measured
  # against the last period before adoption. A flat line before adoption is
  # the parallel paths assumption made visible; a drop after is the effect.
  gaps <- series %>%
    tidyr::pivot_wider(names_from = g, values_from = m, names_prefix = "g") %>%
    mutate(gap = g1 - g0)
  ref_time <- max(gaps$t[gaps$t < adopt_time])
  ref_gap <- gaps$gap[gaps$t == ref_time]
  event <- gaps %>%
    mutate(rel = gap - ref_gap,
           period = t - adopt_time) %>%
    select(t, period, rel)

  # With traits named, the headline becomes the doubly robust estimate, with
  # an interval from a bootstrap over units within each group that draws one
  # fewer unit than the group holds (Rao and Wu 1988), which keeps its
  # coverage with twenty units. The plain estimate is kept for contrast.
  adj <- NULL
  if (length(covariates)) {
    uc <- did_unit_changes(d, outcome_col, unit_col, treat_col, covariates)
    n1 <- sum(uc$D == 1); n0 <- sum(uc$D == 0)
    if (n1 < 5 || n0 < length(covariates) + 5)
      stop("Adjusting for traits needs at least five adopting units and five more comparison units than traits.")
    est <- dr_did(uc$dy, uc$D, uc$X)
    i1 <- which(uc$D == 1); i0 <- which(uc$D == 0)
    local_seed(seed + 1)
    boots <- vapply(seq_len(reps), function(b) {
      i <- c(i1[sample.int(n1, n1 - 1, TRUE)], i0[sample.int(n0, n0 - 1, TRUE)])
      dr_did(uc$dy[i], uc$D[i], uc$X[i, , drop = FALSE])$att
    }, numeric(1))
    adj <- list(att = est$att, ci = unname(stats::quantile(boots, c(0.025, 0.975), na.rm = TRUE)),
                se = stats::sd(boots, na.rm = TRUE), n_units = length(uc$units),
                ps_range = range(est$ps[uc$D == 0]))
  }
  did_plain <- did
  if (!is.null(adj)) { did <- adj$att; ci <- adj$ci }

  list(
    design = "did", adjusted = !is.null(adj), covariates = covariates,
    did_unadjusted = did_plain, adjustment = adj,
    n_total = nrow(data), n_used = nrow(d), dropped_missing = dropped_missing,
    n_units_treated = sum(units$g == 1), n_units_control = sum(units$g == 0),
    n_pre = sum(unique(d[[time_col]]) < adopt_time),
    n_post = sum(unique(d[[time_col]]) >= adopt_time),
    adopt_time = adopt_time, did = did, se = if (is.null(adj)) se else adj$se, ci = ci, p = p,
    clusters = cr$clusters, ci_cr1 = ci_cr1, evidence_df = cr$clusters - 1,
    evidence_se = (ci[2] - ci[1]) / (2 * stats::qnorm(0.975)),
    se_plain = se,
    trend_gap = trend_gap, trend_se = trend_se, drift = drift,
    outcome_sd = outcome_sd, placebo = placebo,
    series = series, event = event, data = d, outcome_col = outcome_col,
    unit_col = unit_col, time_col = time_col, treat_col = treat_col
  )
}

# Wire format

# Shiny serializes data frames column wise on the websocket, which is not
# the shape the renderer reads. Converting to row records here keeps the
# browser code free of unpacking logic.
df_rows <- function(df) {
  lapply(seq_len(nrow(df)), function(i) as.list(df[i, , drop = FALSE]))
}

wire_matching <- function(res) {
  list(
    kind = "matching",
    balance = df_rows(res$balance),
    hist = res$hist,
    support = res$support,
    sensitivity = if (!is.null(res$sensitivity$table))
      df_rows(res$sensitivity$table) else NULL,
    breaking_gamma = res$sensitivity$breaking_gamma,
    n_pairs = res$n_pairs, unmatched = res$unmatched
  )
}

wire_did <- function(res) {
  list(
    kind = "did",
    series = df_rows(res$series),
    event = df_rows(res$event),
    adopt = res$adopt_time,
    placebo = res$placebo
  )
}

# Interrupted time series

# A single series observed over many periods, with a program starting at a
# known time. Segmented regression fits one line before and one after, and
# reports two effects: the immediate change in level at the interruption, and
# the change in the slope thereafter. The counterfactual is the pre period
# trend carried forward, and the effect is the distance between the series and
# that carried forward line. A series leans on its own recent past, so the
# errors are modeled as first order autocorrelated and fit by REML, and the
# estimated carryover is reported so a reader can see how much that mattered.
run_its <- function(data, outcome_col, time_col, intervention_time) {
  d <- data %>%
    filter(!is.na(.data[[outcome_col]]), !is.na(.data[[time_col]])) %>%
    arrange(.data[[time_col]])
  # One reading per period. When several rows share a period, as in a panel of
  # sites, the series is the average of those rows, so the model of how each
  # period leans on the one before it is read along time and not across sites.
  rows_per_period <- max(table(d[[time_col]]))
  if (rows_per_period > 1) {
    d <- d %>%
      group_by(.t = .data[[time_col]]) %>%
      summarize(.y = mean(.data[[outcome_col]]), .groups = "drop") %>%
      arrange(.t)
    names(d) <- c(time_col, outcome_col)
  }
  t <- d[[time_col]]
  y <- d[[outcome_col]]

  post <- as.integer(t >= intervention_time)
  # Time since the interruption, zero at the interruption point, so the level
  # coefficient reads as the jump exactly at the interruption.
  since <- ifelse(post == 1, t - intervention_time, 0)

  X <- cbind(1, t, post, since)
  fit <- reml_ar1(X, y)
  b <- fit$coef
  level <- unname(b[3]); level_se <- sqrt(fit$vcov[3, 3])
  slope_change <- unname(b[4]); slope_se <- sqrt(fit$vcov[4, 4])
  pre_slope <- unname(b[2])
  tl <- qt(0.975, fit$df[3]); ts <- qt(0.975, fit$df[4])

  # The counterfactual line: baseline intercept plus pre trend, evaluated at
  # every time, ignoring the two post terms.
  counterfactual <- b[1] + pre_slope * t
  fitted_vals <- as.numeric(X %*% b)

  series <- data.frame(t = t, y = y, fit = fitted_vals, cf = unname(counterfactual),
                       post = post)

  list(
    design = "its",
    n_total = nrow(data), n_used = nrow(d), rows_per_period = rows_per_period,
    n_pre = sum(post == 0), n_post = sum(post == 1),
    intervention_time = intervention_time,
    level = level, se = level_se,
    ci = c(level - tl * level_se, level + tl * level_se),
    p = 2 * pt(-abs(level / level_se), df = fit$df[3]),
    slope_change = slope_change, slope_se = slope_se,
    slope_ci = c(slope_change - ts * slope_se, slope_change + ts * slope_se),
    pre_slope = pre_slope, series = series, ar1 = fit$rho, df = fit$df[3],
    evidence_df = fit$df[3],
    outcome_sd = stats::sd(y[post == 0]),
    naive = mean(y[post == 1]) - mean(y[post == 0]),
    outcome_col = outcome_col, time_col = time_col
  )
}

# Regression discontinuity

# The Imbens and Kalyanaraman (2012) bandwidth for a local linear fit with a
# triangular kernel. It balances the bias that curvature adds as the window
# widens against the noise a narrow window leaves, using pilot estimates of
# the density at the cutoff, the outcome variance, and the curvature on each
# side. The three steps follow the paper; the constant 3.4375 belongs to the
# triangular kernel. NA comes back when the data are too thin for a pilot
# fit, and the caller then falls back to a plain rule.
ik_bandwidth <- function(x, y) {
  n <- length(x)
  if (n < 20 || sum(x < 0) < 5 || sum(x >= 0) < 5) return(NA_real_)
  h1 <- 1.84 * stats::sd(x) * n^(-1 / 5)
  left <- x >= -h1 & x < 0
  right <- x >= 0 & x <= h1
  nl <- sum(left); nr <- sum(right)
  if (nl < 2 || nr < 2) return(NA_real_)
  fbar <- (nl + nr) / (2 * n * h1)
  var_y <- (sum((y[left] - mean(y[left]))^2) +
            sum((y[right] - mean(y[right]))^2)) / (nl + nr)

  # A single cubic across the middle half of the data, with a step at the
  # cutoff, gives the third derivative that sets the pilot windows.
  med_l <- stats::median(x[x < 0]); med_r <- stats::median(x[x >= 0])
  mid <- x >= med_l & x <= med_r
  if (sum(mid) < 6) return(NA_real_)
  xm <- x[mid]
  cubic <- lm.fit(cbind(1, xm >= 0, xm, xm^2, xm^3), y[mid])$coefficients
  m3 <- 6 * cubic[5]
  if (!is.finite(m3)) return(NA_real_)
  nl_all <- sum(x < 0); nr_all <- sum(x >= 0)
  h2l <- 3.56 * nl_all^(-1 / 7) * (var_y / (fbar * max(m3^2, 0.01)))^(1 / 7)
  h2r <- 3.56 * nr_all^(-1 / 7) * (var_y / (fbar * max(m3^2, 0.01)))^(1 / 7)
  left <- x >= -h2l & x < 0
  right <- x >= 0 & x <= h2r
  nl <- sum(left); nr <- sum(right)
  if (nl < 3 || nr < 3) return(NA_real_)
  second <- function(sel) {
    xs <- x[sel]
    2 * lm.fit(cbind(1, xs, xs^2), y[sel])$coefficients[3]
  }
  m2l <- second(left); m2r <- second(right)
  if (!is.finite(m2l) || !is.finite(m2r)) return(NA_real_)
  # The regularization terms keep a near zero curvature gap from sending the
  # bandwidth to infinity.
  rl <- 720 * var_y / (nl * h2l^4)
  rr <- 720 * var_y / (nr * h2r^4)
  h <- 3.4375 * (2 * var_y / (fbar * ((m2r - m2l)^2 + rr + rl)))^(1 / 5) * n^(-1 / 5)
  if (is.finite(h) && h > 0) unname(h) else NA_real_
}

# One local linear fit at a given bandwidth, so the main estimate and the
# sensitivity sweep share exactly the same arithmetic.
rdd_fit <- function(x, y, bandwidth) {
  keep <- abs(x) <= bandwidth
  xk <- x[keep]; yk <- y[keep]; dk <- as.integer(xk >= 0)
  if (sum(dk == 1) < 3 || sum(dk == 0) < 3) return(NULL)
  w <- pmax(0, 1 - abs(xk) / bandwidth)   # triangular kernel
  X <- cbind(1, xk, dk, xk * dk)
  fit <- stats::lm.wfit(X, yk, w)
  if (anyNA(fit$coefficients)) return(NULL)
  vc <- hc1_vcov(X, fit$residuals, w)
  # Bias correction (Calonico, Cattaneo, and Titiunik 2014). A line fit at
  # the most accurate bandwidth leaves bias as large as its noise, so its own
  # interval undercovers when the outcome curves. With equal pilot and main
  # bandwidths the corrected interval is that of a local quadratic fit
  # (Calonico, Cattaneo, and Farrell 2018). The estimate stays local linear.
  rbc <- NULL
  if (sum(dk == 1) >= 5 && sum(dk == 0) >= 5) {
    Xq <- cbind(X, xk^2, xk^2 * dk)
    fq <- stats::lm.wfit(Xq, yk, w)
    if (!anyNA(fq$coefficients)) {
      vq <- hc1_vcov(Xq, fq$residuals, w)
      rbc <- list(est = unname(fq$coefficients[3]), se = sqrt(vq[3, 3]),
                  df = length(yk) - 6)
    }
  }
  if (is.null(rbc)) rbc <- list(est = unname(fit$coefficients[3]),
                                se = sqrt(vc[3, 3]), df = length(yk) - 4)
  ci <- rbc$est + c(-1, 1) * qt(0.975, rbc$df) * rbc$se
  list(coef = fit$coefficients, jump = unname(fit$coefficients[3]),
       se = sqrt(vc[3, 3]), n = sum(keep), df = length(yk) - 4,
       rbc = rbc, ci = ci, sd_y = pooled_sd(yk, dk))
}

# The McCrary (2008) density test. If people can nudge themselves across the
# cutoff, the count of people just on the favorable side swells. The running
# variable is binned finely, a local linear fit to the bin heights is made on
# each side, and the log of the ratio of the two densities at the cutoff is
# the test quantity. Zero means no pile up.
density_test <- function(x) {
  n <- length(x)
  if (n < 30 || sum(x < 0) < 10 || sum(x >= 0) < 10) return(NULL)
  bin <- 2 * stats::sd(x) * n^(-1 / 2)
  lo <- floor(min(x) / bin) * bin + bin / 2
  hi <- floor(max(x) / bin) * bin + bin / 2
  mids <- seq(lo, hi, by = bin)
  idx <- round((floor(x / bin) * bin + bin / 2 - lo) / bin) + 1
  heights <- tabulate(idx, nbins = length(mids)) / (n * bin)

  # Bandwidth from a quartic fit to the bin heights on each side, as in the
  # paper, averaged across the two sides.
  side_h <- function(sel, span) {
    if (sum(sel) < 6) return(NA_real_)
    m <- mids[sel]
    fit <- lm.fit(cbind(1, m, m^2, m^3, m^4), heights[sel])
    cf <- fit$coefficients
    if (anyNA(cf)) return(NA_real_)
    mse <- sum(fit$residuals^2) / (sum(sel) - 5)
    fpp <- 2 * cf[3] + 6 * cf[4] * m + 12 * cf[5] * m^2
    3.348 * (mse * span / sum(fpp^2))^(1 / 5)
  }
  bw <- mean(c(side_h(mids < 0, -lo), side_h(mids >= 0, hi)), na.rm = TRUE)
  if (!is.finite(bw) || bw <= 0) return(NULL)
  if (sum(x > -bw & x < 0) == 0 || sum(x >= 0 & x < bw) == 0) return(NULL)

  # Only bins inside the observed range take part, as in McCrary's own code.
  # Bins of zero beyond the data would read as a fall in density at the edge
  # of the support and pull the estimate when that edge is near the cutoff.
  at_zero <- function(side) {
    w <- pmax(0, 1 - abs(mids / bw)) * side
    if (sum(w > 0) < 2) return(NA_real_)
    unname(stats::lm.wfit(cbind(1, mids), heights, w)$coefficients[1])
  }
  fl <- at_zero(mids < 0); fr <- at_zero(mids >= 0)
  if (!is.finite(fl) || !is.finite(fr) || fl <= 0 || fr <= 0) return(NULL)
  theta <- log(fr) - log(fl)
  se <- sqrt((1 / (n * bw)) * (24 / 5) * (1 / fr + 1 / fl))
  list(theta = theta, se = se, ci = theta + c(-1, 1) * qnorm(0.975) * se,
       bandwidth = bw, bin = bin)
}

# Assignment by a cutoff on a running variable: everyone at or above a
# threshold receives the program, everyone below does not. Near the cutoff the
# two sides are alike except for the program, so the vertical gap between the
# fitted lines at the cutoff estimates the effect for people right at the
# threshold. A triangular kernel gives points nearer the cutoff more weight,
# and only points inside the bandwidth take part. The bandwidth is chosen from
# the data by the Imbens and Kalyanaraman rule unless one is given, and the
# estimate is then repeated across a range of bandwidths so a reader can see
# whether the answer rests on that one choice.
run_rdd <- function(data, outcome_col, running_col, cutoff, bandwidth = NULL,
                    received_col = NULL) {
  d <- data %>%
    filter(!is.na(.data[[outcome_col]]), !is.na(.data[[running_col]]))
  if (!is.null(received_col)) d <- d[!is.na(d[[received_col]]), , drop = FALSE]
  x <- d[[running_col]] - cutoff
  y <- d[[outcome_col]]
  above <- as.integer(x >= 0)

  # A plain fallback rule: wide enough to fit a line on each side, short of
  # where curvature distorts the gap.
  rule <- max(stats::sd(x), diff(range(x)) / 6)
  method <- "given"
  if (is.null(bandwidth)) {
    ik <- ik_bandwidth(x, y)
    # IK can land on a window too narrow to fit a line on both sides in a
    # small sample; the plain rule then stands in and the result says so.
    if (is.finite(ik) && sum(abs(x) <= ik & x < 0) >= 5 &&
        sum(abs(x) <= ik & x >= 0) >= 5) {
      bandwidth <- ik; method <- "ik"
    } else {
      bandwidth <- rule; method <- "rule"
    }
  }
  main <- rdd_fit(x, y, bandwidth)
  if (is.null(main)) stop("Too few points sit inside the bandwidth on one side of the cutoff.")
  jump <- main$jump; jump_se <- main$se
  # The interval comes from a slightly narrower window, the bandwidth times
  # n to the power minus one twentieth. A bandwidth chosen to make the estimate
  # as accurate as possible is wider than the one that makes an interval cover
  # as often as it claims, and this shrinkage is the coverage error rule of
  # Calonico, Cattaneo, and Farrell (2020), used by rdrobust for inference.
  h_inf <- bandwidth * length(x)^(-1 / 20)
  inf <- rdd_fit(x, y, h_inf)
  if (is.null(inf) || is.null(inf$rbc)) { inf <- main; h_inf <- bandwidth }

  # Each width in the sweep gets its range the same way as the headline, so
  # the highlighted one matches it exactly.
  shrink <- h_inf / bandwidth
  sweep <- do.call(rbind, lapply(c(0.5, 0.75, 1, 1.25, 1.5, 2), function(m) {
    f <- rdd_fit(x, y, bandwidth * m)
    if (is.null(f)) return(NULL)
    fi <- rdd_fit(x, y, bandwidth * m * shrink)
    ci <- if (is.null(fi)) f$ci else fi$ci
    data.frame(mult = m, bandwidth = bandwidth * m, est = f$jump,
               lo = ci[1], hi = ci[2], n = f$n)
  }))

  # A binned scatter for the figure: average the outcome within evenly spaced
  # slices of the running variable, so the plot reads without thousands of
  # dots. Each side is sliced on its own, so no slice straddles the cutoff and
  # mixes people who did and did not receive the program into one dot.
  side_bins <- function(sel, vals = y, nb = 12) {
    xs <- x[sel]; ys <- vals[sel]
    if (length(xs) < 2 || diff(range(xs)) == 0)
      return(data.frame(x = mean(xs), y = mean(ys)))
    brks <- seq(min(xs), max(xs), length.out = nb + 1)
    bin <- cut(xs, brks, include.lowest = TRUE)
    data.frame(x = xs, y = ys, bin = bin) %>%
      group_by(bin) %>%
      summarize(x = mean(x), y = mean(y), .groups = "drop") %>%
      filter(!is.na(x)) %>%
      select(x, y)
  }
  binned <- rbind(side_bins(x < 0), side_bins(x >= 0))

  # Fitted lines on each side within the bandwidth, for drawing.
  cf <- main$coef
  pred <- function(xx, dd) cf[1] + cf[2] * xx + cf[3] * dd + cf[4] * xx * dd
  gx_lo <- seq(-bandwidth, 0, length.out = 30)
  gx_hi <- seq(0, bandwidth, length.out = 30)
  line_lo <- data.frame(x = gx_lo, y = unname(pred(gx_lo, 0)))
  line_hi <- data.frame(x = gx_hi, y = unname(pred(gx_hi, 1)))

  # A received column that matches the side of the cutoff exactly is a sharp
  # design after all, and is read as one.
  fuzzy <- NULL
  if (!is.null(received_col)) {
    D <- d[[received_col]]
    if (!all(D == above)) {
      fuzzy <- rdd_fuzzy_fit(x, y, D, bandwidth, h_inf)
      if (is.null(fuzzy)) stop("Take up does not change at the cutoff inside the window, so a fuzzy estimate cannot be formed.")
      fs_sweep <- do.call(rbind, lapply(sweep$mult, function(m) {
        f <- rdd_fuzzy_fit(x, y, D, bandwidth * m, bandwidth * m * shrink)
        if (is.null(f)) return(NULL)
        data.frame(mult = m, bandwidth = bandwidth * m, est = f$tau,
                   lo = if (f$bounded) f$ci[1] else NA_real_,
                   hi = if (f$bounded) f$ci[2] else NA_real_, n = f$n)
      }))
      sweep <- fs_sweep
      kd <- abs(x) <= bandwidth; wd <- pmax(0, 1 - abs(x[kd]) / bandwidth)
      cd <- stats::lm.wfit(cbind(1, x[kd], above[kd], x[kd] * above[kd]), D[kd], wd)$coefficients
      pd <- function(xx, dd) cd[1] + cd[2] * xx + cd[3] * dd + cd[4] * xx * dd
      fuzzy$binned_d <- rbind(side_bins(x < 0, D), side_bins(x >= 0, D))
      fuzzy$line_lo_d <- data.frame(x = gx_lo, y = unname(pd(gx_lo, 0)))
      fuzzy$line_hi_d <- data.frame(x = gx_hi, y = unname(pd(gx_hi, 1)))
      fuzzy$naive <- mean(y[D == 1]) - mean(y[D == 0])
    }
  }

  out <- list(
    design = "rdd",
    n_total = nrow(data), n_used = nrow(d), n_in_band = main$n,
    cutoff = cutoff, bandwidth = bandwidth, bandwidth_method = method,
    jump = jump, se = jump_se, ci = inf$ci, inference_bandwidth = h_inf,
    rbc_est = inf$rbc$est, evidence_est = inf$rbc$est, evidence_se = inf$rbc$se,
    evidence_df = inf$rbc$df,
    p = 2 * pt(-abs(inf$rbc$est / inf$rbc$se), df = inf$rbc$df),
    sweep = sweep, density = density_test(x),
    binned = binned, line_lo = line_lo, line_hi = line_hi,
    outcome_sd = main$sd_y,
    naive = mean(y[above == 1]) - mean(y[above == 0]),
    outcome_col = outcome_col, running_col = running_col,
    fuzzy = !is.null(fuzzy), received_col = received_col
  )
  if (!is.null(fuzzy)) {
    weak <- fuzzy$first_F < 10 || !fuzzy$bounded
    out$jump_outcome <- jump
    out$jump <- fuzzy$tau
    out$takeup_jump <- fuzzy$jump_d
    out$first_F <- fuzzy$first_F
    out$weak <- weak
    out$ar_bounded <- fuzzy$bounded
    out$ci <- if (fuzzy$bounded) fuzzy$ci else
      fuzzy$tau_inf + c(-1, 1) * stats::qt(0.975, fuzzy$df) * fuzzy$se_inf
    out$evidence_est <- fuzzy$tau_inf
    out$evidence_se <- if (weak) NA_real_ else fuzzy$se_inf
    out$evidence_df <- fuzzy$df
    out$se <- fuzzy$se_inf
    out$p <- 2 * pt(-abs(fuzzy$tau_inf / fuzzy$se_inf), df = fuzzy$df)
    out$naive <- fuzzy$naive
    out$binned_d <- fuzzy$binned_d
    out$line_lo_d <- fuzzy$line_lo_d; out$line_hi_d <- fuzzy$line_hi_d
  }
  out
}

wire_its <- function(res) {
  list(kind = "its", series = df_rows(res$series),
       intervention = res$intervention_time)
}

wire_rdd <- function(res) {
  list(kind = "rdd", binned = df_rows(res$binned),
       line_lo = df_rows(res$line_lo), line_hi = df_rows(res$line_hi),
       sweep = if (is.null(res$sweep)) list() else df_rows(res$sweep),
       bandwidth = res$bandwidth,
       cutoff = 0,   # the plot works in centered coordinates
       fuzzy = isTRUE(res$fuzzy),
       takeup = if (isTRUE(res$fuzzy)) list(binned = df_rows(res$binned_d),
         line_lo = df_rows(res$line_lo_d), line_hi = df_rows(res$line_hi_d)) else NULL)
}

# Design detection

# A best guess at which design a file suits, from the shape of its columns.
# This is a suggestion, never a decision: the caller shows it and lets the user
# pick any design instead. The order of the checks matters, because a file can
# fit more than one and the earlier checks name the more specific structure.
detect_design <- function(df) {
  nm <- names(df)
  n <- nrow(df)
  num <- nm[vapply(df, is.numeric, logical(1))]

  is_binary <- function(col) {
    u <- unique(stats::na.omit(df[[col]]))
    length(u) <= 2 && all(u %in% c(0, 1))
  }
  bins <- num[vapply(num, is_binary, logical(1))]
  cont <- setdiff(num, bins)

  # Whole words only: substring matching read age_years as a clock. A time
  # column must also hold whole numbers, since a period count never reads 37.4.
  hint <- function(words) {
    nm[vapply(nm, function(x) {
      any(tolower(unlist(strsplit(x, "[^A-Za-z0-9]+"))) %in% words)
    }, logical(1))]
  }
  whole <- function(col) {
    v <- stats::na.omit(df[[col]])
    is.numeric(v) && length(v) > 0 && all(abs(v - round(v)) < 1e-9)
  }
  time_like <- hint(c("time", "t", "month", "months", "week", "weeks", "period",
                      "periods", "day", "days", "year", "years", "quarter", "wave", "date"))
  time_like <- time_like[vapply(time_like, whole, logical(1))]
  unit_like <- hint(c("unit", "site", "clinic", "school", "id", "county", "store",
                      "region", "district", "hospital", "firm"))

  # A running variable that a binary column splits at a threshold points to a
  # regression discontinuity, the most specific structure to spot.
  for (b in bins) {
    for (c in cont) {
      lo <- suppressWarnings(max(df[[c]][df[[b]] == 0], na.rm = TRUE))
      hi <- suppressWarnings(min(df[[c]][df[[b]] == 1], na.rm = TRUE))
      if (is.finite(lo) && is.finite(hi) && hi >= lo) {
        return(list(design = "rdd",
          reason = sprintf("Values of %s split cleanly at a cutoff on %s, which is the mark of a regression discontinuity.", b, c),
          confidence = "high"))
      }
    }
  }

  # Panels: a time column and a unit column that repeats. Within a panel the
  # adoption shape decides the design. A whole number column that is fixed
  # within each unit and takes several adoption periods points to waves of
  # adoption. A marker that singles out one unit points to a synthetic
  # control. Any other marker is a comparison group before and after.
  has_time <- length(time_like) > 0
  has_unit <- length(unit_like) > 0
  repeats <- has_unit && any(vapply(unit_like, function(u) {
    any(table(df[[u]]) > 1)
  }, logical(1)))
  if (has_time && repeats) {
    u <- unit_like[vapply(unit_like, function(x) any(table(df[[x]]) > 1), logical(1))][1]
    tt <- df[[time_like[1]]]
    fixed_in_unit <- function(col) {
      all(tapply(df[[col]], df[[u]], function(v) length(unique(v)) == 1))
    }
    for (col in setdiff(cont, c(time_like[1], u))) {
      v <- df[[col]]
      waves <- unique(v[!is.na(v) & v > min(tt, na.rm = TRUE) & v <= max(tt, na.rm = TRUE)])
      if (whole(col) && length(waves) >= 2 && fixed_in_unit(col)) {
        return(list(design = "staggered",
          reason = sprintf("Units are followed over time and %s gives each one an adoption period, with several different periods, which suits switching replications.", col),
          confidence = "high"))
      }
    }
    # Two or three long series, one marked, are a comparison time series
    # rather than a pool of donors for a synthetic control.
    nu <- length(unique(df[[u]]))
    for (b in bins) {
      if (nu <= 3 && fixed_in_unit(b) && length(unique(df[[b]])) == 2 &&
          min(table(df[[u]])) >= 12) {
        return(list(design = "cits",
          reason = sprintf("A few long series are followed over time and %s marks the one that got the program, which suits an interrupted time series with a comparison series.", b),
          confidence = "high"))
      }
    }
    for (b in bins) {
      if (fixed_in_unit(b) && length(unique(df[[u]][df[[b]] == 1])) == 1) {
        return(list(design = "synth",
          reason = sprintf("Units are followed over time and %s marks a single unit, which suits a synthetic control built from the others.", b),
          confidence = "high"))
      }
    }
  }
  if (has_time && repeats && length(bins) > 0) {
    return(list(design = "did",
      reason = "Units are observed over time and a marker separates those that adopt a change, which suits a before and after comparison.",
      confidence = "high"))
  }

  # Two series side by side with no unit column: each period appears once
  # with the marker at 1 and once at 0.
  if (has_time) {
    tcol <- time_like[1]
    for (b in bins) {
      tab <- table(df[[tcol]], df[[b]])
      if (ncol(tab) == 2 && all(tab <= 1) && mean(tab == 1) > 0.8 && nrow(tab) >= 12) {
        return(list(design = "cits",
          reason = sprintf("Each period appears once for the series %s marks and once for the other, which suits an interrupted time series with a comparison series.", b),
          confidence = "medium"))
      }
    }
  }

  # A time column whose values are mostly one per period is a single series,
  # which suits an interrupted time series.
  if (has_time) {
    tcol <- time_like[1]
    if (length(unique(df[[tcol]])) >= 0.8 * n) {
      return(list(design = "its",
        reason = "One value per time period suggests a single series, which suits an interrupted time series.",
        confidence = "medium"))
    }
  }

  # A binary treatment alongside a column that looks like an instrument, and a
  # separate outcome, points to instrumental variables.
  instr_like <- hint(c("instrument", "distance", "lottery", "assigned", "encouragement",
                       "draft", "offer", "eligible"))
  if (length(bins) > 0 && length(instr_like) > 0) {
    return(list(design = "iv",
      reason = sprintf("A treatment marker with a column that reads like an instrument (%s) suits instrumental variables.", instr_like[1]),
      confidence = "medium"))
  }

  # A pair of columns that look like a before and after measure of the same
  # thing, with no group marker, is the one group pretest posttest design.
  pre_like <- hint(c("before", "pre", "baseline", "pretest", "t1"))
  post_like <- hint(c("after", "post", "followup", "posttest", "t2"))
  if (length(bins) == 0 && length(pre_like) > 0 && length(post_like) > 0) {
    return(list(design = "prepost",
      reason = "A before measure and an after measure with no comparison group is the one group pretest posttest design.",
      confidence = "medium"))
  }

  # A treatment marker with a single outcome and nothing else to adjust with
  # is the posttest only design with nonequivalent groups.
  if (length(bins) > 0 && length(cont) == 1) {
    return(list(design = "posttest_only",
      reason = "A treatment marker and a single outcome, with no pretest and no traits to match on, is the posttest only design with nonequivalent groups.",
      confidence = "medium"))
  }

  # A single numeric column and nothing else is the one group posttest only
  # design, the weakest in the book.
  if (length(num) == 1 && ncol(df) <= 2) {
    return(list(design = "oneshot",
      reason = "One outcome column with no group marker and no time column is the one group posttest only design, which identifies no effect.",
      confidence = "high"))
  }

  # A binary treatment with other traits to match on suggests matched comparison.
  if (length(bins) > 0 && length(cont) >= 1) {
    return(list(design = "matching",
      reason = "A treatment marker with background traits suits a matched comparison.",
      confidence = "medium"))
  }

  list(design = "matching",
    reason = "No clear structure stood out, so the most general design is offered as a starting point.",
    confidence = "low")
}

# Instrumental variables, two stage least squares

# When take up of a program is tangled with the outcome through something
# unmeasured, an instrument offers a way out: a variable that shifts who takes
# the program but has no path to the outcome except through it. Two stage least
# squares uses only the part of take up that the instrument explains, setting
# aside the confounded remainder. The estimate is worthless if the instrument
# barely moves take up, so the first stage F statistic is computed and gated:
# below ten, by the Staiger and Stock rule of thumb, the instrument is weak and
# the result is not to be trusted. The interval reported is the Anderson and
# Rubin set, which stays honest whatever the strength of the instrument.
run_iv <- function(data, outcome_col, treat_col, instrument_col, controls = character(0)) {
  d <- data %>%
    filter(if_all(all_of(c(outcome_col, treat_col, instrument_col, controls)),
                  ~ !is.na(.x)))
  n <- nrow(d)
  y <- d[[outcome_col]]
  D <- d[[treat_col]]
  Z <- as.matrix(d[, instrument_col, drop = FALSE])
  Xc <- if (length(controls)) as.matrix(d[, controls, drop = FALSE]) else NULL

  one <- rep(1, n)
  W <- cbind(one, Xc)                       # exogenous columns, with intercept
  Zmat <- cbind(W, Z)                       # full instrument set
  Xmat <- cbind(W, D)                       # structural regressors
  k <- ncol(Xmat)

  # Projection onto the instrument space, the heart of two stage least
  # squares. The projection is applied column by column through a QR
  # decomposition rather than built as an n by n matrix, which would need
  # gigabytes of memory for a file of a few tens of thousands of rows.
  qz <- qr(Zmat)
  Xhat <- qr.fitted(qz, Xmat)
  XtPzX <- crossprod(Xhat, Xmat)
  beta <- solve(XtPzX, crossprod(Xhat, y))
  # Residuals use the actual treatment, not its projection, as theory requires.
  # The variance is heteroskedasticity consistent (HC1), as Stata's ivregress
  # gives on request. A common error variance is rarely credible when the
  # program changes who is in which group.
  resid <- as.numeric(y - Xmat %*% beta)
  bread <- solve(crossprod(Xhat))
  vcov <- (n / (n - k)) * bread %*% crossprod(Xhat * resid) %*% bread
  b_iv <- beta[k]; se_iv <- sqrt(vcov[k, k])

  # First stage strength. The F for the excluded instrument is an HC1 Wald
  # statistic, which for a single instrument is the effective F of Montiel
  # Olea and Pflueger (2013); the plain F overstates strength when the errors
  # are uneven.
  q <- ncol(Z)
  zcols <- (ncol(W) + 1):ncol(Zmat)
  bread_z <- solve(crossprod(Zmat))
  adj_z <- n / (n - ncol(Zmat))
  eD <- qr.resid(qz, D); ey <- qr.resid(qz, y)
  pD <- qr.coef(qz, D)[zcols]; py <- qr.coef(qz, y)[zcols]
  Vab <- function(a, b) (adj_z * bread_z %*% crossprod(Zmat * a, Zmat * b) %*% bread_z)[zcols, zcols, drop = FALSE]
  VDD <- Vab(eD, eD)
  first_F <- as.numeric(t(pD) %*% solve(VDD, pD)) / q

  # The Anderson and Rubin interval: every effect size the data cannot reject
  # once the outcome is adjusted by it. Its coverage holds however weak the
  # instrument, which the usual interval does not (Lee, McCrary, Moreira, and
  # Porter 2022). With one instrument the set solves a quadratic, and when the
  # instrument is weak it can be unbounded, which is itself the honest answer.
  ar_ci <- c(NA_real_, NA_real_)
  if (q == 1) {
    Vyy <- Vab(ey, ey)[1, 1]; VyD <- Vab(ey, eD)[1, 1]; vdd <- VDD[1, 1]
    cc <- stats::qf(0.95, 1, n - ncol(Zmat))
    A <- pD^2 - cc * vdd
    B <- -2 * (py * pD - cc * VyD)
    C0 <- py^2 - cc * Vyy
    disc <- B^2 - 4 * A * C0
    ar_ci <- if (A > 0 && disc >= 0) sort((-B + c(-1, 1) * sqrt(disc)) / (2 * A))
             else c(-Inf, Inf)
  }
  ar_bounded <- all(is.finite(ar_ci))

  # Ordinary least squares for contrast: the biased estimate the instrument fixes.
  ols <- lm.fit(Xmat, y)
  b_ols <- ols$coefficients[k]

  tcrit <- qt(0.975, n - k)
  # Points for a reduced form picture: how the outcome and take up each move
  # with the instrument, averaged within instrument levels.
  iv_levels <- sort(unique(round(Z[, 1], 3)))
  by_z <- data.frame(z = Z[, 1], y = y, d = D) %>%
    mutate(zbin = cut(z, breaks = min(24, length(iv_levels)))) %>%
    group_by(zbin) %>%
    summarize(z = mean(z), y = mean(y), d = mean(d), .groups = "drop") %>%
    filter(!is.na(z))

  list(
    design = "iv",
    n_total = nrow(data), n_used = n,
    late = as.numeric(b_iv), se = se_iv,
    ci = if (ar_bounded) ar_ci else c(b_iv - tcrit * se_iv, b_iv + tcrit * se_iv),
    wald_ci = c(b_iv - tcrit * se_iv, b_iv + tcrit * se_iv),
    ar_ci = ar_ci, ar_bounded = ar_bounded, interval_kind = if (ar_bounded) "ar" else "wald",
    p = 2 * pt(-abs(b_iv / se_iv), df = n - k),
    first_F = first_F, weak = first_F < 10 || !ar_bounded, evidence_df = n - k,
    evidence_se = if (first_F < 10 || !ar_bounded) NA_real_ else se_iv,
    ols = as.numeric(b_ols),
    naive = as.numeric(b_ols),
    by_z = by_z, outcome_col = outcome_col, treat_col = treat_col,
    instrument_col = instrument_col, controls = controls,
    outcome_sd = pooled_sd(y, D)
  )
}

wire_iv <- function(res) {
  list(kind = "iv", by_z = df_rows(res$by_z),
       first_F = res$first_F, weak = res$weak)
}

# Designs from the weaker end of the Shadish, Cook, and Campbell taxonomy

# One group, one measure after the program, nothing to compare against. The
# book keeps this design mostly to show why it fails: with no pretest and no
# control, there is no counterfactual, so no effect can be identified. The app
# includes it for the same reason, reporting only the treated average and
# saying plainly that a causal claim is out of reach.
run_oneshot <- function(data, outcome_col) {
  y <- data[[outcome_col]][!is.na(data[[outcome_col]])]
  list(design = "oneshot", n_used = length(y),
       mean = mean(y), sd = stats::sd(y),
       identified = FALSE, outcome_col = outcome_col)
}

# One group measured before and after the program. The pre to post change is
# easy to compute, but history, maturation, and regression to the mean all sit
# inside it, so the design cannot say the program caused the change. The paired
# difference is reported with those threats named.
run_prepost <- function(data, pre_col, post_col) {
  d <- data[!is.na(data[[pre_col]]) & !is.na(data[[post_col]]), ]
  diff <- d[[post_col]] - d[[pre_col]]
  n <- length(diff); est <- mean(diff); se <- stats::sd(diff) / sqrt(n)
  tcrit <- qt(0.975, n - 1)
  list(design = "prepost", n_used = n, est = est, se = se, evidence_df = n - 1,
       ci = c(est - tcrit * se, est + tcrit * se),
       p = 2 * pt(-abs(est / se), df = n - 1),
       pre_mean = mean(d[[pre_col]]), post_mean = mean(d[[post_col]]),
       outcome_sd = stats::sd(d[[pre_col]]),
       identified = FALSE, pre_col = pre_col, post_col = post_col)
}

# A treated group and a comparison group, each measured once after the program,
# with no pretest. The difference in means is easy, but with no pretest there is
# no way to check whether the groups started alike, so selection is wide open.
run_posttest_only <- function(data, outcome_col, treat_col) {
  d <- data[!is.na(data[[outcome_col]]) & !is.na(data[[treat_col]]), ]
  yt <- d[[outcome_col]][d[[treat_col]] == 1]
  yc <- d[[outcome_col]][d[[treat_col]] == 0]
  est <- mean(yt) - mean(yc)
  vt <- stats::var(yt) / length(yt); vc <- stats::var(yc) / length(yc)
  se <- sqrt(vt + vc)
  # An unpooled error needs unpooled degrees of freedom, the Welch count.
  dfw <- (vt + vc)^2 / (vt^2 / (length(yt) - 1) + vc^2 / (length(yc) - 1))
  tcrit <- qt(0.975, dfw)
  list(design = "posttest_only", n_used = nrow(d),
       n_treated = length(yt), n_control = length(yc),
       est = est, se = se, ci = c(est - tcrit * se, est + tcrit * se),
       evidence_df = dfw, p = 2 * pt(-abs(est / se), df = dfw),
       treated_mean = mean(yt), control_mean = mean(yc),
       outcome_sd = pooled_sd(d[[outcome_col]], d[[treat_col]]),
       identified = FALSE, outcome_col = outcome_col, treat_col = treat_col)
}

wire_prepost <- function(res) {
  list(kind = "prepost", pre = res$pre_mean, post = res$post_mean, est = res$est)
}
wire_posttest_only <- function(res) {
  list(kind = "posttest_only", treated = res$treated_mean,
       control = res$control_mean, est = res$est)
}
wire_oneshot <- function(res) list(kind = "oneshot", mean = res$mean)

# Difference in differences adjusted for unit traits, the doubly robust form of
# Sant'Anna and Zhao (2020). Parallel paths may be credible only among units
# alike on their traits; this estimator needs either the model of who adopts
# or the model of how comparison units change to be right, not both. Each unit
# is reduced to its change from the average before adoption to the average
# after, and its traits are read from the periods before adoption.
dr_did <- function(dy, D, X) {
  X <- as.matrix(X)
  Xi <- cbind(1, X)
  ps <- tryCatch(suppressWarnings(stats::glm.fit(Xi, D, family = stats::binomial())$fitted.values),
                 error = function(e) rep(mean(D), length(D)))
  ps <- pmin(pmax(ps, 1e-6), 1 - 1e-6)
  ctrl <- D == 0
  q <- qr(Xi[ctrl, , drop = FALSE])
  beta <- qr.coef(q, dy[ctrl]); beta[is.na(beta)] <- 0
  mu0 <- as.numeric(Xi %*% beta)
  w1 <- D / mean(D)
  odds <- ps * (1 - D) / (1 - ps)
  w0 <- odds / mean(odds)
  r <- dy - mu0
  list(att = mean(w1 * r) - mean(w0 * r), ps = ps)
}

did_unit_changes <- function(d, outcome_col, unit_col, treat_col, covariates) {
  key <- as.character(d[[unit_col]])
  pre <- d$post == 0
  m_pre <- tapply(d[[outcome_col]][pre], key[pre], mean)
  m_post <- tapply(d[[outcome_col]][!pre], key[!pre], mean)
  units <- intersect(names(m_pre), names(m_post))
  D <- tapply(d[[treat_col]], key, function(v) v[1])[units]
  X <- vapply(covariates, function(cv) {
    v <- tapply(d[[cv]][pre], key[pre], mean, na.rm = TRUE)[units]
    as.numeric(v)
  }, numeric(length(units)))
  X <- matrix(X, nrow = length(units), dimnames = list(units, covariates))
  ok <- stats::complete.cases(X)
  list(units = units[ok], dy = as.numeric(m_post[units] - m_pre[units])[ok],
       D = as.numeric(D)[ok], X = X[ok, , drop = FALSE])
}

# A fuzzy cutoff: crossing it raises the chance of receiving the program rather
# than deciding it. The effect for people the cutoff moves is the jump in the
# outcome divided by the jump in take up, a local Wald ratio (Hahn, Todd, and
# Van der Klaauw 2001). Both jumps come from the same window and kernel. The
# range is the Anderson and Rubin set built from the bias corrected fits, so it
# stays honest when the cutoff barely moves take up (Feir, Lemieux, and
# Marmer 2016), just as for an instrument.
rdd_fuzzy_fit <- function(x, y, D, bandwidth, inference_bandwidth = bandwidth) {
  jumps <- function(h, quad) {
    keep <- abs(x) <= h
    xk <- x[keep]; dk <- as.integer(xk >= 0)
    if (sum(dk == 1) < 5 || sum(dk == 0) < 5) return(NULL)
    w <- pmax(0, 1 - abs(xk) / h)
    X <- cbind(1, xk, dk, xk * dk)
    if (quad) X <- cbind(X, xk^2, xk^2 * dk)
    fy <- stats::lm.wfit(X, y[keep], w); fd <- stats::lm.wfit(X, D[keep], w)
    if (anyNA(fy$coefficients) || anyNA(fd$coefficients)) return(NULL)
    n <- length(xk); k <- ncol(X)
    bread <- solve(crossprod(X * sqrt(w)))
    cv <- function(u, v) ((n / (n - k)) * bread %*% crossprod(X * (w * u), X * (w * v)) %*% bread)[3, 3]
    list(a = unname(fy$coefficients[3]), b = unname(fd$coefficients[3]),
         Vaa = cv(fy$residuals, fy$residuals), Vbb = cv(fd$residuals, fd$residuals),
         Vab = cv(fy$residuals, fd$residuals), df = n - k, n = n)
  }
  main <- jumps(bandwidth, FALSE)
  inf <- jumps(inference_bandwidth, TRUE)
  if (is.null(inf)) inf <- jumps(bandwidth, TRUE)
  if (is.null(main) || is.null(inf) || abs(main$b) < 1e-12) return(NULL)
  cc <- stats::qt(0.975, inf$df)^2
  A <- inf$b^2 - cc * inf$Vbb
  B <- -2 * (inf$a * inf$b - cc * inf$Vab)
  C0 <- inf$a^2 - cc * inf$Vaa
  disc <- B^2 - 4 * A * C0
  ar <- if (A > 0 && disc >= 0) sort((-B + c(-1, 1) * sqrt(disc)) / (2 * A)) else c(-Inf, Inf)
  tau_inf <- inf$a / inf$b
  se_inf <- sqrt(max(0, inf$Vaa - 2 * tau_inf * inf$Vab + tau_inf^2 * inf$Vbb)) / abs(inf$b)
  list(tau = main$a / main$b, jump_y = main$a, jump_d = main$b,
       first_F = inf$b^2 / inf$Vbb, ci = ar, bounded = all(is.finite(ar)),
       tau_inf = tau_inf, se_inf = se_inf, df = inf$df, n = main$n)
}
