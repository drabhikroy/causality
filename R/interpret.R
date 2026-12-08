# Required Notice: Copyright Abhik Roy
# PolyForm Noncommercial License 1.0.0. See LICENSE.md.

# interpret.R
# The reading layer. Every sentence here is assembled from numbers the
# analysis already computed. How strongly a sentence speaks is set by the
# Bayes factor from R/evidence.R, so the confidence of the wording tracks the
# weight of the evidence rather than a tone dial or a p value. This is the
# last mile: the statistics are done, and this turns them into words a non
# specialist can act on.

library(dplyr)

# The evidence band for a result, read once so the headline, the cards, and
# the card colors cannot disagree about it.
band_of <- function(res) {
  ev <- evidence_for(res)
  if (isTRUE(ev$available)) ev$band else "inconclusive"
}

# An adjective for a result the evidence supports.
band_adjective <- function(band) {
  switch(band, strong = "clear", moderate = "moderate", "tentative")
}

# A balance table reads as good only when every trait sits under the 0.1
# rule of thumb after matching. The worst remaining trait sets the verdict,
# because one unbalanced confounder is enough to bias the estimate.
balance_verdict <- function(balance) {
  worst <- max(abs(balance$after), na.rm = TRUE)
  if (worst < 0.1) list(ok = TRUE, worst = worst)
  else list(ok = FALSE, worst = worst,
            trait = balance$covariate[which.max(abs(balance$after))])
}

# The opening sentence for any identified design, in one of three shapes:
# the evidence favors an effect, it favors none, or it cannot tell. The
# caller supplies the subject and the phrasing of the effect itself.
effect_headline <- function(band, what, est, ci, unit_word = "") {
  range_text <- sprintf("from %s to %s", fmt_num(ci[1]), fmt_num(ci[2]))
  if (band %in% c("strong", "moderate")) {
    sprintf("%s points to a %s effect of %s%s, with a plausible range %s.",
            what, band_adjective(band), fmt_signed(est), unit_word, range_text)
  } else if (band == "null") {
    sprintf("%s favors no effect. The estimate is %s%s, with a plausible range %s, and the data are more likely if the program did nothing.",
            what, fmt_signed(est), unit_word, range_text)
  } else {
    sprintf("%s shows no clear effect. The estimate is %s%s, but its range runs %s and the evidence is too weak to call either way.",
            what, fmt_signed(est), unit_word, range_text)
  }
}

# Matching

interpret_matching <- function(res) {
  band <- band_of(res)
  bal <- balance_verdict(res$balance)
  unit <- res$outcome_col

  headline <- effect_headline(band,
    sprintf("Set against similar people it did not serve, the evidence on %s", unit),
    res$att, res$ci, " points")

  balance_line <- if (bal$ok) {
    "Matching worked as intended. After pairing, every background trait differs between the groups by less than a tenth of a standard deviation, so the two groups are alike on what was measured."
  } else {
    sprintf(
      "Matching left some imbalance. The trait %s still differs by %s standard deviations after pairing, above the 0.1 mark. The estimate adjusts for it within the matched pairs, but an adjustment leans on a straight line where matching leans on likeness, so part of any gap could still trace to that trait.",
      bal$trait, fmt_num(bal$worst))
  }
  balance_line <- paste(balance_line, sprintf(
    "The estimate comes from the matched pairs with the same traits held constant, which removes what difference the pairing left (the plain average of the pair gaps is %s), and its range treats each pair as one unit.",
    fmt_signed(res$raw_diff)))

  coverage <- res$n_pairs / res$n_treated
  coverage_line <- if (coverage >= 0.85) {
    sprintf("The result speaks for most of the served group: %s of %s treated people found a close match.",
            res$n_pairs, res$n_treated)
  } else {
    sprintf("The result speaks for a subset. Only %s of %s treated people found a close enough match, so it describes those who resemble the comparison pool, not everyone served.",
            res$n_pairs, res$n_treated)
  }

  g <- res$sensitivity$breaking_gamma
  sens_line <- if (band %in% c("null", "inconclusive")) {
    "Because there is no clear effect here, a sensitivity bound has nothing to test: there is no finding for a hidden confounder to overturn."
  } else if (is.na(g)) {
    "Too few matched pairs differ in their outcomes for the sensitivity bound to be computed."
  } else if (is.infinite(g)) {
    "The result is sturdy against hidden bias. Even a confounder that tripled the odds of receiving the program would not be enough to overturn it."
  } else if (g <= 1.2) {
    sprintf("The result is fragile. A hidden confounder that shifted the odds of receiving the program by as little as %s to one would be enough to explain it away, so an unmeasured cause is a live worry.",
            fmt_num(g, 1))
  } else if (g <= 2) {
    sprintf("The result holds up to moderate hidden bias. A confounder would need to shift the odds of receiving the program by about %s to one before it could account for the finding.",
            fmt_num(g, 1))
  } else {
    sprintf("The result is sturdy against hidden bias. It would take a strong unmeasured confounder, one shifting the odds of receiving the program by roughly %s to one, to overturn it.",
            fmt_num(g, 1))
  }

  list(
    headline = headline,
    cards = list(
      list(title = "Whether the groups ended up comparable", body = balance_line),
      list(title = "Who the answer covers", body = coverage_line),
      list(title = "How much a hidden confounder could matter", body = sens_line)
    ),
    caveats = matching_caveats(res, bal, coverage)
  )
}

# The caveats an analyst would attach before showing this to anyone. Each
# names what the design cannot rule out, sized to the actual result rather
# than pasted boilerplate.
matching_caveats <- function(res, bal, coverage) {
  items <- c(
    "Matching balances only the traits provided here. Anything unmeasured that pushed people toward the program and also moved the outcome would still bias this estimate. Matching is not the same as a randomized trial.",
    sprintf("The estimate describes the people the program served, not the population at large. It is an effect for those who enrolled and found a match, %s of the treated group.",
            scales_pct(coverage)))
  if (!bal$ok) {
    items <- c(items, sprintf(
      "Residual imbalance on %s means the headline number should be read as an upper or lower bound rather than a point you can bank on.", bal$trait))
  }
  if (res$dropped_missing > 0) {
    items <- c(items, sprintf(
      "%s rows were set aside for missing values before matching. If those rows differ systematically, the matched sample is not a random slice of the whole.",
      fmt_num(res$dropped_missing, 0)))
  }
  items
}

# Untreated control group over time (difference in differences)

# Whether the drift the pre period shows is small enough to ignore. The
# drift is the bias a straight line divergence would add to the estimate;
# it is judged against the effect itself and against the spread of the
# outcome, using the same tenth of a standard deviation that matching uses
# for balance, so a near zero effect is not held to an impossible standard.
drift_ok <- function(res) {
  if (!is.finite(res$drift)) return(NA)
  abs(res$drift) <= max(0.25 * abs(res$did), 0.1 * res$outcome_sd)
}

interpret_did <- function(res) {
  band <- band_of(res)
  unit <- res$outcome_col
  headline <- effect_headline(band,
    sprintf("Against units that never adopted, the change in %s", unit),
    res$did, res$ci)

  ok <- drift_ok(res)
  trend_line <- if (is.na(ok)) {
    "There is only one period before adoption, so the parallel paths assumption cannot be checked. Read the result with that gap in mind."
  } else if (ok) {
    sprintf("The parallel paths check passes. Before adoption the two groups moved nearly in step. Their slopes differ by %s per period, which would add at most %s to the estimate, small beside the effect and the spread of the outcome.",
            fmt_signed(res$trend_gap), fmt_signed(res$drift))
  } else {
    sprintf("The parallel paths check raises a flag. Before adoption the two groups were already drifting apart by %s per period. Carried forward, that drift alone would account for %s of the estimate, so treat the headline with caution.",
            fmt_signed(res$trend_gap), fmt_signed(res$drift))
  }

  placebo_line <- if (is.null(res$placebo)) {
    "There were too few periods before adoption to run a placebo test."
  } else if (abs(res$placebo$est) < 0.5 * abs(res$did) || res$did == 0) {
    sprintf("A placebo test using a fake adoption point inside the pre period found little effect (%s), as it should when the comparison group is sound.",
            fmt_signed(res$placebo$est))
  } else {
    sprintf("A placebo test using a fake adoption point inside the pre period still found a sizable effect (%s), where none should exist. That points to a comparison group that was not tracking the treated units even before adoption.",
            fmt_signed(res$placebo$est))
  }

  adjust_line <- if (isTRUE(res$adjusted)) sprintf(
    "The estimate adjusts for %s, read from the periods before adoption, so the groups need only move in step among units alike on %s. It is doubly robust (Sant'Anna and Zhao 2020): it stands if either the model of which units adopt or the model of how comparison units change is right. Without the adjustment the estimate is %s. Its range comes from a bootstrap over units within each group.",
    paste(res$covariates, collapse = ", "),
    if (length(res$covariates) > 1) "them" else "it",
    fmt_signed(res$did_unadjusted)) else NULL
  error_line <- sprintf(
    "Repeated readings from one unit are not counted as independent. The range comes from a wild bootstrap over the %d units, which holds its coverage even when units are few. The usual clustered formula gives %s to %s%s.",
    res$clusters, fmt_num(res$ci_cr1[1]), fmt_num(res$ci_cr1[2]),
    if (res$clusters < 20) ", which tends to run too narrow with this few units" else "")

  list(
    headline = headline,
    cards = Filter(Negate(is.null), list(
      list(title = "Whether the groups moved in step beforehand", body = trend_line),
      list(title = "The placebo check", body = placebo_line),
      if (!is.null(adjust_line)) list(title = "What the traits change", body = adjust_line),
      list(title = "How the uncertainty was measured", body = error_line)
    )),
    caveats = did_caveats(res)
  )
}

did_caveats <- function(res) {
  items <- c(
    "This design assumes the two groups would have kept moving in step if the change had never happened. That cannot be proven, only checked against the pre period. Anything that hit one group and not the other at the same time would be mixed into this number.",
    "The result is an average across adopting units. Individual units may have gained more or less, and this does not describe any single one.")
  if (isFALSE(drift_ok(res))) {
    items <- c(items, "Because the pre period trends already diverged, the headline likely mixes a real effect with a difference that was building regardless. It should not be read as the change alone.")
  }
  if (res$clusters < 20) {
    items <- c(items, sprintf("With %d units, clustered errors are on the edge of what they handle well. Read the interval as approximate.", res$clusters))
  }
  if (res$dropped_missing > 0) {
    items <- c(items, sprintf(
      "%s rows were set aside for missing values. Uneven missingness across units or periods can tilt the averages that feed this estimate.",
      fmt_num(res$dropped_missing, 0)))
  }
  items
}

# A small formatting helper used only in prose.
scales_pct <- function(x) paste0(round(100 * x), " percent")

# The naive contrast, shown on purpose

# The number someone would report without any design at all. Showing it next
# to the design's estimate is the whole point: it makes the confounding
# visible instead of leaving it implied.
naive_contrast <- function(res) {
  switch(res$design,
    oneshot = list(value = res$mean, adjusted = res$mean,
      line = "There is no adjusted estimate to set beside the raw number, because this design supports none. The average is what the data give, and nothing about the program follows from it."),
    prepost = list(value = res$est, adjusted = res$est,
      line = "The before to after change is shown twice because this design offers no adjustment: there is no comparison group to subtract off ordinary growth or shared events. The raw change is the whole of it."),
    posttest_only = list(value = res$est, adjusted = res$est,
      line = "The gap is shown twice because this design offers no adjustment: with no pretest, nothing can be removed from it. Whatever difference existed between these groups beforehand is still inside this number."),
    matching = {
      d <- res$data
      raw <- mean(d[[res$outcome_col]][d[[res$treat_col]] == 1]) -
        mean(d[[res$outcome_col]][d[[res$treat_col]] == 0])
      list(value = raw, adjusted = res$att, line = sprintf(
        "A plain comparison of enrollees against everyone else gives %s points. The matched estimate is %s. The gap between them is the confounding that matching removed.",
        fmt_signed(raw), fmt_signed(res$att)))
    },
    did = {
      post <- res$data[res$data$post == 1, ]
      raw <- mean(post[[res$outcome_col]][post[[res$treat_col]] == 1]) -
        mean(post[[res$outcome_col]][post[[res$treat_col]] == 0])
      list(value = raw, adjusted = res$did, line = sprintf(
        "Comparing the two groups only after adoption gives %s. The design's estimate is %s. The difference is the fixed gap between groups that this design subtracts out.",
        fmt_signed(raw), fmt_signed(res$did)))
    },
    its = list(value = res$naive, adjusted = res$level, line = sprintf(
      "Simply averaging after against before gives %s. The segmented estimate of the immediate change is %s. The difference is the trend the series was already on, which a before and after average mistakes for an effect.",
      fmt_signed(res$naive), fmt_signed(res$level))),
    rdd = if (isTRUE(res$fuzzy)) list(value = res$naive, adjusted = res$jump, line = sprintf(
      "Comparing people who received the program against those who did not gives %s. The estimate at the cutoff is %s. The difference is who chooses to take part, which the cutoff sets aside by moving people into the program for a reason unrelated to them.",
      fmt_signed(res$naive), fmt_signed(res$jump))) else list(value = res$naive, adjusted = res$jump, line = sprintf(
      "Comparing everyone above the cutoff against everyone below gives %s. The estimate at the cutoff is %s. The difference is the score itself: people well above the cutoff differ from people well below for reasons the program did not cause, and only the jump at the cutoff sets that aside.",
      fmt_signed(res$naive), fmt_signed(res$jump))),
    iv = list(value = res$ols, adjusted = res$late, line = sprintf(
      "An ordinary comparison of enrollees against everyone else gives %s. The instrument based estimate is %s. The gap is the confounding that ordinary least squares cannot see and the instrument sidesteps, by using only the part of enrollment the instrument explains.",
      fmt_signed(res$ols), fmt_signed(res$late))),
    synth = list(value = res$naive, adjusted = res$att, line = sprintf(
      "Comparing %s after adoption against the plain average of every untreated unit gives %s. The synthetic control estimate is %s. The difference is how unlike the average unit %s was to begin with, which the weighted blend corrects for.",
      res$treated_unit, fmt_signed(res$naive), fmt_signed(res$att), res$treated_unit)),
    cits = list(value = res$treated_jump, adjusted = res$level, line = sprintf(
      "The treated series alone changes by %s at the interruption. The comparison series changed by %s at the same moment, from causes both series shared. The design credits the program with the difference, %s.",
      fmt_signed(res$treated_jump), fmt_signed(res$comparison_jump), fmt_signed(res$level))),
    staggered = list(value = res$naive, adjusted = res$att, line = sprintf(
      "An ordinary two way fixed effects regression gives %s. The wave by wave estimate is %s. The regression quietly compares later adopters against units already treated, and when effects grow over time those comparisons pull its answer off course.",
      fmt_signed(res$naive), fmt_signed(res$att))))
}

# The facts handed to an optional local model

# The model is given the finished findings, not the explanations of the app
# around them, and is asked only to put them in plainer words for one
# audience. It is told never to invent or change a number.
build_llm_prompt <- function(interp, audience, evidence = NULL) {
  facts <- c(interp$headline,
             if (!is.null(evidence)) evidence,
             vapply(interp$cards, function(c) c$body, character(1)),
             interp$caveats)
  paste0(
    "You are helping restate a completed statistical analysis for a ",
    audience, ". Rewrite the findings below as two to four short, plain ",
    "paragraphs separated by blank lines. Keep every number exactly as ",
    "written and use no more than four of them. Do not add findings, do ",
    "not drop any caveat, and do not sound more certain than the findings. ",
    "If a finding says a result is unclear, keep it unclear. Start with the ",
    "first sentence itself, with no introduction.\n\n",
    paste(facts, collapse = "\n"))
}

# Interrupted time series

# The level change leads because it answers the question most people bring to
# a series: did things shift when the program began. The slope reads second.
interpret_its <- function(res) {
  band <- band_of(res)
  headline <- effect_headline(band,
    "At the interruption, the series", res$level, res$ci)

  covers_zero <- res$slope_ci[1] <= 0 && res$slope_ci[2] >= 0
  slope_line <- if (covers_zero) {
    sprintf("The trend afterward runs roughly parallel to the trend before. The slope change of %s per period has a range from %s to %s that includes no change, so the effect reads as a one time shift in level.",
            fmt_signed(res$slope_change), fmt_num(res$slope_ci[1]), fmt_num(res$slope_ci[2]))
  } else {
    sprintf("The trend also changed. The slope moved by %s per period after the interruption, so the effect grows or fades over time rather than holding steady.",
            fmt_signed(res$slope_change))
  }

  error_line <- sprintf(
    "The interval allows for each period leaning on the one before it. Each period's error carries %s of the last one, estimated by restricted maximum likelihood, and the range uses %s degrees of freedom to reflect how short the series is.%s",
    fmt_num(res$ar1, 2), fmt_num(res$df, 1),
    if (isTRUE(res$rows_per_period > 1)) sprintf(" Several rows shared each period, so the series is their average, %d rows at most per period.", res$rows_per_period) else "")

  list(
    headline = headline,
    cards = list(
      list(title = "Whether the trend changed too", body = slope_line),
      list(title = "What the estimate is measured against", body = "The estimate compares the series after the interruption against its own earlier trend carried forward, not against a simple before and after average. That is what separates the program from wherever the series was already heading."),
      list(title = "How the uncertainty was measured", body = error_line)
    ),
    caveats = its_caveats(res)
  )
}

# Eight periods on a side is a floor for trusting a fitted trend, not a rule
# from the text; shorter series get the warning so the reader weighs it.
its_caveats <- function(res) {
  cav <- c("A single series has no comparison group, so anything else that changed at the same time as the program would be folded into this estimate. A comparison series that did not get the program, or a synthetic control, would guard against that.")
  if (is.finite(res$ar1) && abs(res$ar1) > 0.3) {
    cav <- c(cav, sprintf("The leftover errors carry %s from one period to the next, which is strong. The interval allows for it, but a seasonal pattern the straight lines miss would show up the same way.",
                          fmt_num(res$ar1, 2)))
  }
  if (res$n_pre < 8 || res$n_post < 8) {
    cav <- c(cav, sprintf("The series is short: %d periods before and %d after. A trend estimated from few points is unsteady, so the level change rests on a shaky baseline.",
                          res$n_pre, res$n_post))
  }
  cav
}

# Regression discontinuity

# Whether the density of the running variable jumps at the cutoff, read as
# a Bayes factor on the log density ratio with a prior scale of one half, a
# jump of about sixty percent. A factor under three means the data give no
# moderate reason to think people sorted across the line.
sorting_check <- function(res) {
  dt <- res$density
  if (is.null(dt)) return(list(ok = NA))
  bf <- normal_bf(dt$theta, dt$se, 0.5)
  list(ok = bf < 3, bf = bf, ratio = exp(dt$theta), lo = exp(dt$ci[1]), hi = exp(dt$ci[2]))
}

interpret_rdd <- function(res) {
  band <- band_of(res)
  headline <- if (isTRUE(res$fuzzy) && isTRUE(res$weak) && !isTRUE(res$ar_bounded)) {
    sprintf("Crossing the cutoff barely changes who receives the program, so the data cannot pin down its effect: the range the data cannot rule out has no end. Take up rises by %s at the cutoff.",
            fmt_signed(res$takeup_jump))
  } else if (isTRUE(res$fuzzy)) {
    effect_headline(band, "For people the cutoff moves into the program, the evidence", res$jump, res$ci)
  } else effect_headline(band, "At the cutoff, the evidence", res$jump, res$ci)

  bw_line <- sprintf(
    "%s The window is %s on either side of the cutoff and holds %d points. Across windows from half to double that width the estimate runs from %s to %s, which shows how much the answer rests on the window chosen.",
    if (identical(res$bandwidth_method, "ik"))
      "The window was chosen from the data by the Imbens and Kalyanaraman rule, which balances curvature against noise."
    else "The data were too thin near the cutoff for the Imbens and Kalyanaraman rule, so a plain rule set the window.",
    fmt_num(res$bandwidth), res$n_in_band,
    fmt_signed(min(res$sweep$est)), fmt_signed(max(res$sweep$est)))
  bw_line <- paste(bw_line, sprintf(
    "The range is bias corrected (Calonico, Cattaneo, and Titiunik 2014) and taken from a slightly narrower window of %s, so it allows for the curvature a straight line misses and need not center on the estimate.",
    fmt_num(res$inference_bandwidth)))

  sc <- sorting_check(res)
  sort_line <- if (is.na(sc$ok)) {
    "There were too few points near the cutoff to test whether people sorted across it."
  } else {
    sprintf("Just above the cutoff there are %s times as many people as just below, with a range from %s to %s. The Bayes factor for a pile up is %s, %s.",
            fmt_num(sc$ratio, 2), fmt_num(sc$lo, 2), fmt_num(sc$hi, 2), fmt_bf(sc$bf),
            if (sc$ok) "so there is no good reason to think people sorted themselves across the line"
            else "so people may have sorted themselves across the line, and the two sides may not be comparable")
  }

  fuzzy_line <- if (isTRUE(res$fuzzy)) sprintf(
    "The cutoff does not decide who receives the program; it raises the chance. Take up rises by %s at the cutoff and the outcome by %s, and the effect is the second divided by the first (Hahn, Todd, and Van der Klaauw 2001). The first stage F for that rise is %s%s. The range is the set of effects the data cannot reject, which keeps its coverage when the rise is small.",
    fmt_signed(res$takeup_jump), fmt_signed(res$jump_outcome), fmt_num(res$first_F, 1),
    if (isTRUE(res$weak)) ", below ten, so the cutoff is a weak lever and the estimate is unstable" else "") else NULL
  covers <- if (isTRUE(res$fuzzy))
    "This is the effect for people right at the cutoff whom crossing it moved into the program. It is silent about people who would have taken part, or stayed out, on either side."
  else "This is the effect for people right at the cutoff. It says nothing certain about people far above or far below it, where the program may work differently. That narrowness is the price the design pays for its strength at the threshold."

  list(
    headline = headline,
    cards = Filter(Negate(is.null), list(
      list(title = "Who the answer covers", body = covers),
      if (!is.null(fuzzy_line)) list(title = "How take up changes at the cutoff", body = fuzzy_line),
      list(title = "How much the window matters", body = bw_line),
      list(title = "Whether people sorted across the cutoff", body = sort_line)
    )),
    caveats = rdd_caveats(res)
  )
}

rdd_caveats <- function(res) {
  c(sprintf("The estimate uses the %d points within the window around the cutoff, not the whole file. Points far from the cutoff do not inform the jump.",
            res$n_in_band),
    "The design assumes people cannot precisely control which side of the cutoff they land on. If they can, for instance by retaking a test to clear a threshold, the two sides stop being comparable and the jump is no longer clean.",
    "A curved relationship between the running variable and the outcome can look like a jump. The straight lines fit here are a local approximation, trustworthy only near the cutoff.")
}

# Instrumental variables

# A weak instrument leads the headline, ahead of the estimate, because an
# estimate from a weak first stage should not be read at all.
interpret_iv <- function(res) {
  band <- band_of(res)
  headline <- if (res$weak && !res$ar_bounded) {
    sprintf("The instrument is too weak to answer the question: its first stage F is %s, and the range of effects the data cannot rule out has no end. The estimate of %s should be set aside until a stronger instrument is found.",
            fmt_num(res$first_F, 1), fmt_signed(res$late))
  } else if (res$weak) {
    sprintf("The instrument is weak: its first stage F is %s, below ten. The estimate of %s is not to be relied on, though the range that holds even for a weak instrument runs from %s to %s.",
            fmt_num(res$first_F, 1), fmt_signed(res$late), fmt_num(res$ci[1]), fmt_num(res$ci[2]))
  } else {
    effect_headline(band, "Using only the take up the instrument explains, the evidence",
                    res$late, res$ci)
  }

  strength_line <- if (res$weak) {
    sprintf("The first stage F statistic is %s. A weak instrument makes the estimate unstable, so the result above is reported but not to be relied on.",
            fmt_num(res$first_F, 1))
  } else {
    sprintf("The first stage F statistic is %s, above ten, so the instrument moves take up strongly enough for the estimate to stand.",
            fmt_num(res$first_F, 1))
  }
  strength_line <- paste(strength_line,
    "The F allows for uneven spread in the data (the effective F of Montiel Olea and Pflueger 2013). The range shown is the Anderson and Rubin set, every effect the data cannot reject, which keeps its coverage however weak the instrument is, where the usual range around the estimate does not.")

  if (length(res$controls)) strength_line <- paste(strength_line, sprintf(
    "The estimate holds %s constant, so the instrument need only be as good as random among people alike on %s.",
    paste(res$controls, collapse = ", "), if (length(res$controls) > 1) "them" else "it"))
  list(
    headline = headline,
    cards = list(
      list(title = "Whether the instrument is strong enough", body = strength_line),
      list(title = "Who the answer covers", body = "An instrument speaks only for the people it actually sways: those who take part because of the instrument and would not otherwise. It is silent about people who would always take part or never would, so the number is a local effect, not an average across everyone.")
    ),
    caveats = iv_caveats(res)
  )
}

iv_caveats <- function(res) {
  cav <- c(
    "The whole approach rests on the instrument having no path to the outcome except through the program. That assumption cannot be tested from the data; it has to be argued from how the instrument works.",
    "The estimate is a local one, for those the instrument moves. It need not match the effect for everyone, or the effect a broad rollout would produce.")
  if (res$weak) {
    cav <- c("The instrument is weak, first stage F below ten. Everything below should be read as unreliable until a stronger instrument is available.", cav)
  }
  cav
}

# Synthetic control

# A close fit before adoption is what licenses the gap after it. Half the
# treated unit's own standard deviation before adoption is the bar: a blend
# that misses by more than that is not tracking the unit's ups and downs.
synth_fit_ok <- function(res) {
  pre_sd <- stats::sd(res$series$treated[res$series$post == 0])
  res$pre_rmspe <= 0.5 * pre_sd
}

interpret_synth <- function(res) {
  band <- band_of(res)
  headline <- effect_headline(band,
    sprintf("Against a weighted blend of untreated units built to track %s before adoption, the evidence", res$treated_unit),
    res$att, res$ci)

  top <- utils::head(res$weights, 4)
  blend_line <- sprintf(
    "The blend uses %d of the %d untreated units. The largest weights go to %s. Before adoption it misses %s by %s on average, %s.",
    nrow(res$weights), res$n_donors,
    paste(sprintf("%s (%s)", top$unit, scales_pct(top$weight)), collapse = ", "),
    res$treated_unit, fmt_num(res$pre_rmspe),
    if (synth_fit_ok(res)) "a close fit" else "a loose fit that weakens everything after it")

  beaten <- round(res$rank_share * (res$n_placebos + 1)) - 1
  rank_line <- sprintf(
    "Every untreated unit was run through the same method as if it had adopted. Measured against how well each fit before adoption, the real gap is matched or beaten by %s of the %d runs.",
    if (beaten <= 0) "none" else as.character(beaten), res$n_placebos)

  list(
    headline = headline,
    cards = list(
      list(title = "How the comparison was built", body = blend_line),
      list(title = "How unusual the gap is", body = rank_line)
    ),
    caveats = synth_caveats(res)
  )
}

synth_caveats <- function(res) {
  cav <- c(
    "The method assumes the blend would have kept tracking the treated unit had nothing happened. A shock that hit only the treated unit at the same time would be read as the effect.",
    sprintf("The range around the estimate comes from the spread of the %d placebo runs that fit well before adoption, not from a sampling formula. With few untreated units it is coarse.",
            res$n_good_placebos))
  if (!synth_fit_ok(res)) {
    cav <- c(cav, "The blend does not track the treated unit closely before adoption, so the gap afterward may be partly a fitting error. A longer pre period or a better matched pool of untreated units would help.")
  }
  if (res$dropped_units > 0) {
    cav <- c(cav, sprintf("%d units with missing periods were left out of the pool.", res$dropped_units))
  }
  cav
}

# Switching replications

# The leads, effects in the periods before a wave adopts, should sit near
# zero. They are judged like the drift in the single adoption design.
staggered_leads_ok <- function(res) {
  if (!is.finite(res$lead_worst)) return(NA)
  abs(res$lead_worst) <= max(0.25 * abs(res$att), 0.1 * res$outcome_sd)
}

interpret_staggered <- function(res) {
  band <- band_of(res)
  headline <- effect_headline(band,
    sprintf("Across %d waves of adoption, each compared with units %s, the evidence", res$n_cohorts,
            if (res$control == "never") "that never adopted" else "not yet treated"),
    res$att, res$ci)

  ev <- res$event[res$event$e >= 0, ]
  shape_line <- if (nrow(ev) >= 2) {
    first <- ev$est[1]; last <- utils::tail(ev$est, 1)
    sprintf("In the first period of adoption the effect is %s. By %d periods in it is %s, so the effect %s with time. One number for the whole span averages over that.",
            fmt_signed(first), max(ev$e), fmt_signed(last),
            if (last > first + abs(first) * 0.25) "builds"
            else if (last < first - abs(first) * 0.25) "fades" else "holds roughly steady")
  } else {
    "Only one period after adoption is observed, so there is no way to say whether the effect grows or fades."
  }

  ok <- staggered_leads_ok(res)
  lead_line <- if (is.na(ok)) {
    "There are too few periods before adoption to check whether the waves moved in step with the comparison units beforehand."
  } else if (ok) {
    sprintf("Before adoption, the waves moved in step with the comparison units. The largest gap in any pre period is %s, small beside the effect.",
            fmt_signed(res$lead_worst))
  } else {
    sprintf("Before adoption, at least one wave was already moving apart from the comparison units, by as much as %s in a single period. Parallel paths are in doubt.",
            fmt_signed(res$lead_worst))
  }

  list(
    headline = headline,
    cards = list(
      list(title = "How the effect changes over time", body = shape_line),
      list(title = "Whether the waves moved in step beforehand", body = lead_line)
    ),
    caveats = staggered_caveats(res)
  )
}

staggered_caveats <- function(res) {
  cav <- c(
    "Each wave is compared only with units not yet treated, measured from the period just before that wave adopted. The approach assumes those units would have moved like the wave had it not adopted.",
    "The overall number weights each wave by its size. A wave of a few units counts for less than a large one.")
  if (res$dropped_first > 0) {
    cav <- c(cav, sprintf("%d units adopted in the very first period, so they have no before and were left out.", res$dropped_first))
  }
  if (res$control == "notyet") {
    cav <- c(cav, "No unit stays untreated throughout, so the comparison is units not yet treated. In the last periods, when almost everyone has adopted, comparisons thin out.")
  }
  cav
}

# Identification check

# The one assumption each design leans on hardest, surfaced as a pass or a
# warning that sits with the estimate rather than buried in the caveats. An
# effect is never shown without the state of the test that licenses it. A
# failure does not hide the number, it flags it.
identification_check <- function(res) {
  if (res$design %in% c("oneshot", "prepost", "posttest_only")) {
    return(identification_check_weak(res))
  }
  switch(res$design,
    matching = {
      bv <- balance_verdict(res$balance)
      list(ok = bv$ok, name = "Balance after matching",
        message = if (bv$ok)
          "Every matched trait sits inside the 0.1 standard difference band, so the two groups are comparable on what was measured."
        else sprintf("The trait %s still differs by %s standard differences after matching, past the 0.1 mark, so the groups are not yet comparable and the estimate leans on that imbalance.", bv$trait, fmt_num(bv$worst, 2)))
    },
    did = {
      ok <- drift_ok(res)
      list(ok = !isFALSE(ok), name = "Parallel trends before adoption",
        message = if (is.na(ok))
          "Only one period before adoption, so parallel trends cannot be checked."
        else if (ok)
          sprintf("Before adoption the two groups moved nearly in step. Any drift between them would shift the estimate by at most %s.", fmt_signed(res$drift))
        else sprintf("Before adoption the two groups were already diverging. Carried forward, that drift accounts for %s of the estimate.", fmt_signed(res$drift)))
    },
    its = {
      ok <- res$n_pre >= 8 && res$n_post >= 8
      list(ok = ok, name = "Enough periods to fix a trend",
        message = if (ok)
          sprintf("With %d periods before and %d after, the pre trend is estimated from enough points to carry it forward with some confidence.", res$n_pre, res$n_post)
        else sprintf("Only %d periods before and %d after. A trend fit to so few points is unsteady, so the level change rests on a shaky baseline.", res$n_pre, res$n_post))
    },
    cits = {
      ok <- cits_placebo_ok(res)
      list(ok = !isFALSE(ok), name = "No difference at a placebo interruption",
        message = if (is.na(ok))
          "Too few periods before the interruption to test a placebo one."
        else if (ok)
          sprintf("At a made up interruption in period %s, before the real one, the two series changed alike, a difference of %s. The comparison series tracks the treated one where it should.",
                  format(res$placebo$time), fmt_signed(res$placebo$est))
        else sprintf("At a made up interruption in period %s, before the real one, the two series already changed differently, by %s. The comparison series may not stand in for the treated one.",
                     format(res$placebo$time), fmt_signed(res$placebo$est)))
    },
    rdd = if (isTRUE(res$fuzzy) && isTRUE(res$weak)) list(ok = FALSE,
      name = "Take up changes at the cutoff",
      message = sprintf("Take up rises by only %s at the cutoff, a first stage F of %s. The cutoff is too weak a lever for the estimate to be relied on.",
                        fmt_signed(res$takeup_jump), fmt_num(res$first_F, 1))) else {
      sc <- sorting_check(res)
      list(ok = !isFALSE(sc$ok), name = "No sorting at the cutoff",
        message = if (is.na(sc$ok))
          "Too few points near the cutoff to test for sorting."
        else if (sc$ok)
          sprintf("The density of the running variable is smooth through the cutoff, a ratio of %s, so there is no sign people sorted themselves across the line.", fmt_num(sc$ratio, 2))
        else sprintf("The density jumps at the cutoff by a ratio of %s, which can mean people sorted across the line and the two sides are not comparable.", fmt_num(sc$ratio, 2)))
    },
    iv = list(ok = !res$weak, name = "Instrument strength, first stage F",
      message = if (!res$weak)
        sprintf("The first stage F is %s, above ten, so the instrument moves take up strongly enough for the estimate to stand.", fmt_num(res$first_F, 1))
      else sprintf("The first stage F is %s, below ten. The instrument is weak, so the estimate is unstable and should not be relied on.", fmt_num(res$first_F, 1))),
    synth = {
      ok <- synth_fit_ok(res)
      list(ok = ok, name = "Fit before adoption",
        message = if (ok)
          sprintf("The blend tracks %s closely before adoption, missing by %s on average, so the gap afterward can be read as the effect.", res$treated_unit, fmt_num(res$pre_rmspe))
        else sprintf("The blend misses %s by %s on average before adoption, too loose for the gap afterward to be read cleanly.", res$treated_unit, fmt_num(res$pre_rmspe)))
    },
    staggered = {
      ok <- staggered_leads_ok(res)
      list(ok = !isFALSE(ok), name = "Parallel paths before each wave",
        message = if (is.na(ok))
          "Too few periods before adoption to check parallel paths."
        else if (ok)
          sprintf("Before adopting, every wave moved nearly in step with its comparison units. The largest gap is %s.", fmt_signed(res$lead_worst))
        else sprintf("Before adopting, at least one wave was already drifting from its comparison units, by up to %s.", fmt_signed(res$lead_worst)))
    })
}

# The weaker designs: report the number, foreground the threats

# The three weak designs below report what the data hold and then say what is
# missing, which is the reason the text keeps them.
interpret_oneshot <- function(res) {
  headline <- sprintf("The group averaged %s after the program. With no before measure and no comparison group, no part of this can be credited to the program.",
                      fmt_num(res$mean, 1))
  list(headline = headline,
    cards = list(
      list(title = "Why no effect can be claimed", body = "An effect is a comparison against what would have happened otherwise. Here there is nothing to compare against: no earlier reading, no untreated group. The average is a description, not a result."),
      list(title = "What would rescue it", body = "Even one pretest, or a single comparison group, would open the door to an estimate. The book keeps this design mainly to make that point.")),
    caveats = c(
      "This is the weakest design in the book. It cannot separate the program from anything else that was true of these people.",
      "Report the average as a description only. Any causal reading of it would be unsupported."))
}

interpret_prepost <- function(res) {
  dir <- if (res$est >= 0) "rose" else "fell"
  headline <- sprintf("Scores %s by %s from before to after. Whether the program caused the change cannot be told apart from ordinary growth or other events over the same span.",
                      dir, fmt_signed(res$est))
  list(headline = headline,
    cards = list(
      list(title = "What could explain it besides the program", body = "History, meaning anything else that happened over the same period. Maturation, meaning natural growth. Regression to the mean, meaning a low starting group drifting up on its own. A single group before and after cannot rule these out."),
      list(title = "What would rescue it", body = "A comparison group measured over the same span would let you subtract off growth and shared events, which is the untreated control group design further down the list.")),
    caveats = c(
      "The pre to post change is real, but its cause is open. Do not read it as the program effect.",
      "Regression to the mean is the quiet trap here: if the group was chosen for low scores, some rise was coming regardless."))
}

interpret_posttest_only <- function(res) {
  headline <- sprintf("The two groups differ by %s after the program. With no before measure, there is no way to know they were alike to begin with, so selection is folded into this number.",
                      fmt_signed(res$est))
  list(headline = headline,
    cards = list(
      list(title = "Why selection is the worry", body = "Whoever chose or was chosen for the program may have differed from the comparison group from the start. With no pretest, none of that difference can be measured or removed, so it sits inside the gap."),
      list(title = "What would rescue it", body = "A pretest on both groups, or matching on background traits, would let you check and adjust for who started where. Those are the stronger designs.")),
    caveats = c(
      "Without a pretest the groups cannot be shown comparable, so read the gap as tangled with selection, not a clean effect.",
      "If people chose the program themselves, the gap likely overstates it."))
}

# Identification checks for the weaker designs always warn, because their
# defining feature is a missing safeguard.
identification_check_weak <- function(res) {
  switch(res$design,
    oneshot = list(ok = FALSE, name = "No counterfactual",
      message = "With no pretest and no comparison group, there is nothing to compare against, so no causal effect is identified. The average is descriptive only."),
    prepost = list(ok = FALSE, name = "No comparison group",
      message = "One group before and after cannot separate the program from history, maturation, or regression to the mean. The change is reported, but its cause is not established."),
    list(ok = FALSE, name = "No pretest to check comparability",
      message = "With no before measure, there is no way to confirm the groups started alike, so selection is folded into the gap. The difference is reported, but not as a clean effect."))
}

# Comparison interrupted time series

# The placebo difference is judged like the drift in the designs over time:
# small beside the effect, or beside a tenth of the outcome's spread.
cits_placebo_ok <- function(res) {
  if (is.null(res$placebo)) return(NA)
  abs(res$placebo$est) <= max(0.5 * abs(res$level), 0.1 * res$outcome_sd)
}

interpret_cits <- function(res) {
  band <- band_of(res)
  headline <- effect_headline(band,
    "At the interruption, against the comparison series, the evidence", res$level, res$ci)
  covers_zero <- res$slope_ci[1] <= 0 && res$slope_ci[2] >= 0
  slope_line <- if (covers_zero) {
    sprintf("After the interruption the two series keep their earlier difference in trend. The change of %s per period has a range from %s to %s that includes none, so the effect reads as a one time shift.",
            fmt_signed(res$slope_change), fmt_num(res$slope_ci[1]), fmt_num(res$slope_ci[2]))
  } else {
    sprintf("The treated series also changed course against the comparison series, by %s per period, so the effect grows or fades over time.",
            fmt_signed(res$slope_change))
  }
  compare_line <- sprintf(
    "Each series gets its own level, trend, jump, and change in trend. A single series would credit the program with its whole jump of %s, but the comparison series %s by %s at the same moment, which shows how much of the jump came from something both shared.",
    fmt_signed(res$treated_jump), if (res$comparison_jump < 0) "fell" else "rose",
    fmt_num(abs(res$comparison_jump)))
  error_line <- sprintf(
    "Each period's error carries %s of the last one within its own series, estimated by restricted maximum likelihood, and the range uses %s degrees of freedom.%s",
    fmt_num(res$ar1, 2), fmt_num(res$df, 1),
    if (isTRUE(res$rows_per_cell > 1)) sprintf(" Several rows shared a series and period, so each series is their average, %d rows at most.", res$rows_per_cell) else "")
  list(
    headline = headline,
    cards = list(
      list(title = "What the comparison series removes", body = compare_line),
      list(title = "Whether the trend changed too", body = slope_line),
      list(title = "How the uncertainty was measured", body = error_line)),
    caveats = cits_caveats(res))
}

cits_caveats <- function(res) {
  cav <- c("The comparison series must have felt everything the treated series felt at the interruption except the program. Something that changed for the treated series alone at that moment would be credited to the program.",
           "The comparison series must not be touched by the program itself, for example by people moving from one place to the other because of it.")
  if (res$n_pre < 8 || res$n_post < 8)
    cav <- c(cav, sprintf("The series are short: %d periods before and %d after. Trends fit to few points are unsteady.", res$n_pre, res$n_post))
  cav
}
