# Required Notice: Copyright Abhik Roy
# PolyForm Noncommercial License 1.0.0. See LICENSE.md.

# cits.R
# Interrupted time series with a comparison series. A single series cannot
# tell the program apart from anything else that changed at the same moment.
# A second series that did not get the program, but would have felt the same
# shock, can: the change in the treated series at the interruption, less the
# change in the comparison series at the same moment, is what the program
# added. Each series gets its own level, trend, jump, and change in trend
# (Linden 2015), and the errors of each carry over from one period to the
# next as in the single series design, with one shared carryover.

run_cits <- function(data, outcome_col, time_col, treat_col, intervention_time) {
  d <- data[!is.na(data[[outcome_col]]) & !is.na(data[[time_col]]) &
            !is.na(data[[treat_col]]), , drop = FALSE]
  # One reading per series and period. Several units in a group, or several
  # rows for a period, are averaged into the group's series.
  agg <- stats::aggregate(d[[outcome_col]],
                          by = list(g = d[[treat_col]], t = d[[time_col]]), FUN = mean)
  rows_per_cell <- max(table(paste(d[[treat_col]], d[[time_col]])))
  agg <- agg[order(agg$g, agg$t), ]
  t <- agg$t; g <- agg$g; y <- agg$x
  post <- as.integer(t >= intervention_time)
  since <- ifelse(post == 1, t - intervention_time, 0)

  X <- cbind(1, t, g, g * t, post, since, g * post, g * since)
  colnames(X) <- c("int", "t", "g", "g_t", "post", "since", "g_post", "g_since")
  fit <- reml_ar1(X, y, group = g)
  b <- fit$coef; V <- fit$vcov
  level <- unname(b[7]); level_se <- sqrt(V[7, 7])
  slope <- unname(b[8]); slope_se <- sqrt(V[8, 8])
  tl <- stats::qt(0.975, fit$df[7]); ts <- stats::qt(0.975, fit$df[8])

  fitted_vals <- as.numeric(X %*% b)
  # The treated series had the program not arrived: its own level and trend,
  # plus the jump and change in trend the comparison series showed.
  cf <- b[1] + b[3] + (b[2] + b[4]) * t + b[5] * post + b[6] * since
  series <- data.frame(t = t, g = g, y = y, fit = fitted_vals,
                       cf = ifelse(g == 1, unname(cf), NA_real_), post = post)

  # A placebo interruption halfway through the period before the real one.
  # The two series should show no difference in change there.
  pre_t <- sort(unique(t[post == 0]))
  placebo <- NULL
  if (length(pre_t) >= 8) {
    fake <- pre_t[ceiling(length(pre_t) / 2) + 1]
    keep <- post == 0
    tp <- t[keep]; gp <- g[keep]; yp <- y[keep]
    pp <- as.integer(tp >= fake); sp <- ifelse(pp == 1, tp - fake, 0)
    Xp <- cbind(1, tp, gp, gp * tp, pp, sp, gp * pp, gp * sp)
    fp <- tryCatch(reml_ar1(Xp, yp, group = gp), error = function(e) NULL)
    if (!is.null(fp)) placebo <- list(time = fake, est = unname(fp$coef[7]),
                                      se = sqrt(fp$vcov[7, 7]))
  }

  treated_pre <- y[g == 1 & post == 0]
  list(
    design = "cits",
    n_total = nrow(data), n_used = nrow(d), rows_per_cell = rows_per_cell,
    n_pre = length(unique(t[post == 0])), n_post = length(unique(t[post == 1])),
    intervention_time = intervention_time,
    level = level, se = level_se,
    ci = c(level - tl * level_se, level + tl * level_se),
    p = 2 * stats::pt(-abs(level / level_se), fit$df[7]),
    slope_change = slope, slope_se = slope_se,
    slope_ci = c(slope - ts * slope_se, slope + ts * slope_se),
    treated_jump = unname(b[5] + b[7]), comparison_jump = unname(b[5]),
    ar1 = fit$rho, df = fit$df[7], evidence_df = fit$df[7],
    placebo = placebo, series = series,
    outcome_sd = stats::sd(treated_pre),
    naive = unname(b[5] + b[7]),
    outcome_col = outcome_col, time_col = time_col, treat_col = treat_col
  )
}

wire_cits <- function(res) {
  list(kind = "cits", series = df_rows(res$series), intervention = res$intervention_time)
}

# A hospital that began calling patients after discharge, against a similar
# hospital that did not, over four years of monthly readmission rates. A
# change in coding rules lowered both hospitals' rates by two points at the
# same month the program began, which a single series would credit to the
# program. The built in true effect of the calls is a further drop of three.
make_cits_sample <- function(seed = 5120) {
  local_seed(seed)
  months <- 1:48; start <- 25
  post <- as.integer(months >= start)
  one <- function(base, trend, effect) {
    e <- as.numeric(stats::arima.sim(list(ar = 0.4), length(months), sd = 0.9))
    round(base + trend * months - 2 * post + effect * post + e, 2)
  }
  data.frame(
    month = rep(months, 2),
    hospital = rep(c("Riverside", "Northgate"), each = length(months)),
    calls_program = rep(c(1, 0), each = length(months)),
    readmit_rate = c(one(18, 0.03, -3), one(16.5, 0.02, 0)))
}
