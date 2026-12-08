# Required Notice: Copyright Abhik Roy
# PolyForm Noncommercial License 1.0.0. See LICENSE.md.

# panel_designs.R
# Two designs for panels of units followed over time, both members of the
# interrupted time series family in Shadish, Cook, and Campbell. Synthetic
# control builds the comparison series for one treated unit out of a weighted
# blend of untreated ones. Switching replications handles units that adopt at
# different times, which the single adoption period of the before and after
# design cannot describe. Both are written in base R so every number can be
# traced, and the reference suite checks them against quadprog and against
# hand calculation.

# Synthetic control

# Euclidean projection onto the probability simplex, following Duchi and
# colleagues (2008). The weights of a synthetic control must be nonnegative
# and sum to one, so every step of the solver lands back on that set.
project_simplex <- function(v) {
  u <- sort(v, decreasing = TRUE)
  css <- cumsum(u)
  rho <- max(which(u - (css - 1) / seq_along(u) > 0))
  pmax(v - (css[rho] - 1) / rho, 0)
}

# Nonnegative least squares by the active set method of Lawson and Hanson
# (1974). It is exact rather than iterative: each pass adds the weight that
# most reduces the error, solves ordinary least squares on the weights in
# play, and steps back along the line whenever a weight would turn negative.
nnls <- function(A, b, tol = 1e-12) {
  n <- ncol(A)
  x <- rep(0, n); P <- rep(FALSE, n)
  grad <- function(x) as.numeric(crossprod(A, b - A %*% x))
  w <- grad(x)
  for (outer in seq_len(3 * n)) {
    if (all(P) || max(w[!P]) <= tol) break
    P[which(!P)[which.max(w[!P])]] <- TRUE
    for (inner in seq_len(3 * n)) {
      z <- rep(0, n)
      cf <- qr.coef(qr(A[, P, drop = FALSE]), b)
      cf[is.na(cf)] <- 0
      z[P] <- cf
      if (all(z[P] > tol)) { x <- z; break }
      Q <- P & z <= tol
      alpha <- min(x[Q] / (x[Q] - z[Q]))
      x <- x + alpha * (z - x)
      P <- P & x > tol
      x[!P] <- 0
    }
    w <- grad(x)
  }
  x
}

# Least squares with weights that are nonnegative and sum to one. The sum is
# enforced by a heavily weighted extra row, the standard way to fold an
# equality into nonnegative least squares, and the weights are then scaled to
# sum to exactly one. The reference suite checks the result against a
# quadratic programming solver.
simplex_ls <- function(A, b) {
  M <- 1e3 * max(1, sqrt(mean(A^2)))
  w <- nnls(rbind(A, rep(M, ncol(A))), c(b, M))
  if (sum(w) <= 0) return(rep(1 / ncol(A), ncol(A)))
  w / sum(w)
}

# The outcome as a period by unit matrix. A unit missing any period cannot
# be blended into a path it has holes in, so those units are set aside and
# counted rather than imputed.
panel_matrix <- function(d, outcome_col, unit_col, time_col) {
  times <- sort(unique(d[[time_col]]))
  units <- unique(as.character(d[[unit_col]]))
  Y <- matrix(NA_real_, length(times), length(units),
              dimnames = list(as.character(times), units))
  Y[cbind(match(d[[time_col]], times), match(as.character(d[[unit_col]]), units))] <-
    d[[outcome_col]]
  list(Y = Y, times = times)
}

# One synthetic control: weights that make the blend track the treated unit
# before adoption, then the gap between the two afterward.
synth_fit <- function(y1, Y0, pre) {
  w <- simplex_ls(Y0[pre, , drop = FALSE], y1[pre])
  synth <- as.numeric(Y0 %*% w)
  gap <- y1 - synth
  list(w = w, synth = synth, gap = gap,
       pre_rmspe = sqrt(mean(gap[pre]^2)),
       post_rmspe = sqrt(mean(gap[!pre]^2)),
       att = mean(gap[!pre]))
}

# Abadie, Diamond, and Hainmueller (2010). The weights are chosen on the
# outcome path before adoption, which Abadie (2021) recommends when the pre
# period is long enough to carry the fit by itself. Inference is by placebo
# in space: every donor is treated as if it had adopted, a synthetic control
# is built for it from the rest, and the treated unit's ratio of after to
# before fit error is ranked among all of them. A real effect shows as a
# ratio few placebos reach.
run_synth <- function(data, outcome_col, unit_col, time_col, treat_col, adopt_time) {
  d <- data[!is.na(data[[outcome_col]]) & !is.na(data[[unit_col]]) &
            !is.na(data[[time_col]]) & !is.na(data[[treat_col]]), , drop = FALSE]
  treated_units <- unique(as.character(d[[unit_col]][d[[treat_col]] == 1]))
  if (length(treated_units) != 1)
    stop("Synthetic control needs exactly one treated unit. With several, the switching replications design fits better.")
  pm <- panel_matrix(d, outcome_col, unit_col, time_col)
  Y <- pm$Y; times <- pm$times
  complete <- colSums(is.na(Y)) == 0
  if (!complete[treated_units]) stop("The treated unit is missing some periods.")
  dropped_units <- sum(!complete)
  Y <- Y[, complete, drop = FALSE]
  donors <- setdiff(colnames(Y), treated_units)
  pre <- times < adopt_time
  if (sum(pre) < 3 || sum(!pre) < 1 || length(donors) < 2)
    stop("Synthetic control needs at least three periods before adoption, one after, and two untreated units.")

  y1 <- Y[, treated_units]
  Y0 <- Y[, donors, drop = FALSE]
  main <- synth_fit(y1, Y0, pre)

  placebos <- lapply(donors, function(j) {
    others <- setdiff(donors, j)
    f <- synth_fit(Y[, j], Y[, others, drop = FALSE], pre)
    data.frame(unit = j, att = f$att, pre_rmspe = f$pre_rmspe,
               post_rmspe = f$post_rmspe, gap = I(list(f$gap)))
  })
  placebos <- do.call(rbind, placebos)
  ratio_main <- main$post_rmspe / max(main$pre_rmspe, 1e-12)
  ratios <- placebos$post_rmspe / pmax(placebos$pre_rmspe, 1e-12)
  rank_share <- (1 + sum(ratios >= ratio_main)) / (1 + length(ratios))

  # Placebos that never fit their own pre period say nothing about chance,
  # so the spread used for uncertainty keeps those within five times the
  # treated unit's pre period error, the screen used in the 2010 paper.
  good <- placebos$pre_rmspe <= 5 * main$pre_rmspe
  if (sum(good) < 3) good <- rep(TRUE, nrow(placebos))
  se <- stats::sd(placebos$att[good])
  if (!is.finite(se) || se <= 0) se <- NA_real_
  ci <- if (is.na(se)) c(NA_real_, NA_real_) else main$att + c(-1, 1) * qnorm(0.975) * se

  weights <- data.frame(unit = donors, weight = main$w)
  weights <- weights[order(-weights$weight), ]
  weights <- weights[weights$weight >= 0.001, , drop = FALSE]

  series <- data.frame(t = times, treated = unname(y1), synthetic = main$synth,
                       post = as.integer(!pre))
  gaps <- lapply(which(good), function(i) {
    data.frame(t = times, gap = placebos$gap[[i]])
  })

  list(
    design = "synth",
    n_total = nrow(data), n_used = nrow(d),
    treated_unit = treated_units, n_donors = length(donors),
    dropped_units = dropped_units, adopt_time = adopt_time,
    n_pre = sum(pre), n_post = sum(!pre),
    att = main$att, se = se, ci = ci,
    pre_rmspe = main$pre_rmspe, post_rmspe = main$post_rmspe,
    ratio = ratio_main, rank_share = rank_share,
    n_placebos = nrow(placebos), n_good_placebos = sum(good),
    weights = weights, series = series, placebo_gaps = gaps,
    naive = mean(y1[!pre]) - mean(rowMeans(Y0)[!pre]),
    outcome_sd = stats::sd(as.numeric(Y[pre, ])),
    outcome_col = outcome_col, unit_col = unit_col, time_col = time_col,
    treat_col = treat_col
  )
}

wire_synth <- function(res) {
  list(kind = "synth", series = df_rows(res$series),
       adopt = res$adopt_time,
       placebos = lapply(res$placebo_gaps, df_rows),
       gap = df_rows(data.frame(t = res$series$t,
                                gap = res$series$treated - res$series$synthetic)))
}

# Switching replications (staggered adoption)

# Units that adopt at different times break the ordinary two way fixed
# effects regression: Goodman-Bacon (2021) showed it compares later adopters
# against earlier adopters already treated, and with effects that grow over
# time those comparisons can flip the sign. Callaway and Sant'Anna (2021)
# avoid that by building every comparison as a clean two by two: one cohort,
# one period, against units not yet treated, measured from the period before
# the cohort adopted. Those pieces are then averaged with weights set by
# cohort size.

# The adoption period of each unit, read from a column that holds the first
# treated period, with zero or blank for a unit that never adopts.
unit_cohorts <- function(d, unit_col, first_col) {
  g <- tapply(d[[first_col]], as.character(d[[unit_col]]), function(v) {
    v <- v[!is.na(v)]
    if (length(v) == 0) 0 else v[1]
  })
  g[is.na(g)] <- 0
  g
}

# One group by time effect and the units behind it. The base period is the
# one just before the cohort adopted for periods after adoption, and the
# period just before t for periods before it, the varying base Callaway and
# Sant'Anna use for their pre period checks.
att_gt <- function(Y, cohort, g, t, times, control) {
  ti <- match(t, times)
  base <- if (t >= g) max(times[times < g]) else times[ti - 1]
  bi <- match(base, times)
  delta <- Y[ti, ] - Y[bi, ]
  in_g <- cohort == g & !is.na(delta)
  in_c <- if (control == "never") {
    cohort == 0
  } else {
    cohort == 0 | cohort > max(t, base)
  }
  in_c <- in_c & cohort != g & !is.na(delta)
  if (sum(in_g) == 0 || sum(in_c) == 0) return(NULL)
  list(est = mean(delta[in_g]) - mean(delta[in_c]), n_g = sum(in_g))
}

# Every cell, then the two summaries a reader needs: one overall effect
# across all treated cells, and the effect by periods since adoption.
staggered_core <- function(Y, cohort, times, cohorts, control) {
  k <- 0
  cap <- length(cohorts) * length(times)
  g_v <- t_v <- est_v <- n_v <- numeric(cap)
  for (g in cohorts) {
    for (t in times[-1]) {
      r <- att_gt(Y, cohort, g, t, times, control)
      if (!is.null(r)) {
        k <- k + 1
        g_v[k] <- g; t_v[k] <- t; est_v[k] <- r$est; n_v[k] <- r$n_g
      }
    }
  }
  if (k == 0) return(NULL)
  cells <- data.frame(g = g_v[1:k], t = t_v[1:k], e = t_v[1:k] - g_v[1:k],
                      est = est_v[1:k], n = n_v[1:k])
  post <- cells$t >= cells$g
  overall <- if (any(post)) sum(cells$est[post] * cells$n[post]) / sum(cells$n[post]) else NA_real_
  es <- sort(unique(cells$e))
  ev <- vapply(es, function(e) {
    s <- cells$e == e
    sum(cells$est[s] * cells$n[s]) / sum(cells$n[s])
  }, numeric(1))
  list(cells = cells, overall = overall, event = data.frame(e = es, est = ev))
}

# The two way fixed effects coefficient, computed by sweeping out unit and
# period means until nothing is left to sweep. It is shown beside the clean
# estimate as the number a routine regression would have reported.
twfe_coef <- function(y, D, unit, time, tol = 1e-10, max_iter = 500) {
  sweep_out <- function(v) {
    for (i in seq_len(max_iter)) {
      old <- v
      v <- v - ave(v, unit)
      v <- v - ave(v, time)
      if (max(abs(v - old)) < tol) break
    }
    v
  }
  dt <- sweep_out(D); yt <- sweep_out(y)
  if (sum(dt^2) < 1e-12) return(NA_real_)
  sum(dt * yt) / sum(dt^2)
}

run_staggered <- function(data, outcome_col, unit_col, time_col, first_col,
                          reps = 499, seed = 20260721) {
  d <- data[!is.na(data[[outcome_col]]) & !is.na(data[[unit_col]]) &
            !is.na(data[[time_col]]), , drop = FALSE]
  dropped_missing <- nrow(data) - nrow(d)
  pm <- panel_matrix(d, outcome_col, unit_col, time_col)
  Y <- pm$Y; times <- pm$times
  g_all <- unit_cohorts(d, unit_col, first_col)
  cohort <- unname(g_all[colnames(Y)])
  # A cohort that adopts after the last period is never seen treated, and
  # one that adopts in the first period has no before; both are read as
  # untreated and as unusable respectively, and the counts are kept.
  cohort[cohort > max(times)] <- 0
  first_period <- cohort > 0 & cohort <= min(times)
  Y <- Y[, !first_period, drop = FALSE]
  cohort <- cohort[!first_period]
  cohorts <- sort(unique(cohort[cohort > 0]))
  if (length(cohorts) == 0) stop("No unit adopts inside the observed periods.")
  control <- if (any(cohort == 0)) "never" else "notyet"

  core <- staggered_core(Y, cohort, times, cohorts, control)
  if (is.null(core) || !is.finite(core$overall))
    stop("No cohort has a usable comparison in any period after it adopts.")

  # A bootstrap over whole units, drawn within each cohort so every cohort and
  # the comparison units appear in every replicate.
  local_seed(seed)
  strata <- split(seq_along(cohort), cohort)
  boots <- replicate(reps, {
    pick <- unlist(lapply(strata, function(ix) ix[sample.int(length(ix), max(1, length(ix) - 1), TRUE)]))
    b <- staggered_core(Y[, pick, drop = FALSE], cohort[pick], times, cohorts, control)
    if (is.null(b)) c(NA_real_, rep(NA_real_, nrow(core$event)))
    else c(b$overall, b$event$est[match(core$event$e, b$event$e)])
  })
  boots <- matrix(boots, ncol = reps)
  se <- stats::sd(boots[1, ], na.rm = TRUE)
  ci <- unname(stats::quantile(boots[1, ], c(0.025, 0.975), na.rm = TRUE))
  ev_lo <- apply(boots[-1, , drop = FALSE], 1, stats::quantile, 0.025, na.rm = TRUE)
  ev_hi <- apply(boots[-1, , drop = FALSE], 1, stats::quantile, 0.975, na.rm = TRUE)
  event <- data.frame(e = core$event$e, est = core$event$est,
                      lo = unname(ev_lo), hi = unname(ev_hi))

  # Leads are the periods before adoption. Effects there are the pre trend
  # check: with parallel paths they sit near zero.
  leads <- event[event$e < 0 & is.finite(event$est), ]
  lead_worst <- if (nrow(leads)) leads$est[which.max(abs(leads$est))] else NA_real_

  long <- data.frame(y = as.numeric(Y), unit = rep(colnames(Y), each = length(times)),
                     t = rep(times, ncol(Y)),
                     g = rep(cohort, each = length(times)))
  long <- long[!is.na(long$y), ]
  long$D <- as.integer(long$g > 0 & long$t >= long$g)
  naive <- twfe_coef(long$y, long$D, long$unit, long$t)

  list(
    design = "staggered",
    n_total = nrow(data), n_used = sum(!is.na(Y)), dropped_missing = dropped_missing,
    n_units = ncol(Y), n_cohorts = length(cohorts), cohorts = cohorts,
    n_never = sum(cohort == 0), dropped_first = sum(first_period),
    control = control, n_periods = length(times),
    att = core$overall, se = se, ci = ci, cells = core$cells, event = event,
    lead_worst = lead_worst, naive = naive,
    outcome_sd = stats::sd(long$y[long$D == 0]),
    outcome_col = outcome_col, unit_col = unit_col, time_col = time_col,
    first_col = first_col
  )
}

wire_staggered <- function(res) {
  list(kind = "staggered", event = df_rows(res$event))
}
