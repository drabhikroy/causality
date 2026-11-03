# Required Notice: Copyright Abhik Roy
# PolyForm Noncommercial License 1.0.0. See LICENSE.md.

# roles.R
# Which column plays which part in a design. A file someone brings will not use
# the names the built in samples use, so after an upload the app asks which
# column is the outcome, which marks treatment, and so on, starting from a
# reasonable guess. Everything downstream (validation, the estimators, the
# placebo test, and the exported script) reads from that one mapping, so a name
# chosen here is the name used everywhere.

# The parts each design needs, in the order they are asked for. Covariates is
# the only role that takes several columns.
DESIGN_ROLES <- list(
  oneshot       = c(outcome = "Outcome"),
  prepost       = c(pre = "Measure before", post = "Measure after"),
  posttest_only = c(outcome = "Outcome", treat = "Received the program, 0 or 1"),
  matching      = c(outcome = "Outcome", treat = "Received the program, 0 or 1",
                    covariates = "Traits to match on"),
  did           = c(outcome = "Outcome", unit = "Unit id", time = "Time period",
                    treat = "Ever adopts, 0 or 1"),
  its           = c(outcome = "Outcome", time = "Time period"),
  rdd           = c(outcome = "Outcome", running = "Running variable, the score"),
  iv            = c(outcome = "Outcome", treat = "Took the program, 0 or 1",
                    instrument = "Instrument")
)

# Which built in sample goes with which design. Kept here rather than read from
# the design registry in app.R, so this file can be loaded and tested alone.
DESIGNS_SPEC_KEY <- c(oneshot = "onegroup", prepost = "beforeafter1",
                      posttest_only = "twogroup", matching = "training",
                      did = "policy", its = "series", rdd = "cutoff",
                      iv = "instrument")

# Roles whose column must hold numbers. The unit id may be text.
NUMERIC_ROLES <- c("outcome", "pre", "post", "time", "running", "instrument",
                   "covariates")

# Split a column name into lowercase word pieces, so that matching works on
# whole words. Substrings mislead: age_years contains the letters of year.
name_tokens <- function(x) {
  unique(tolower(unlist(strsplit(x, "[^A-Za-z0-9]+"))))
}

has_token <- function(col, words) any(name_tokens(col) %in% words)

is_binary01 <- function(v) {
  u <- unique(stats::na.omit(v))
  is.numeric(v) && length(u) == 2 && all(u %in% c(0, 1))
}

# A time index holds whole numbers. Requiring that keeps a continuous measure
# such as an age or a score from being taken for a clock.
is_whole <- function(v) {
  v <- stats::na.omit(v)
  is.numeric(v) && length(v) > 0 && all(abs(v - round(v)) < 1e-9)
}

TIME_WORDS <- c("time", "t", "month", "week", "year", "period", "day", "date",
                "quarter", "wave", "months", "weeks", "years", "days", "periods")
UNIT_WORDS <- c("unit", "site", "clinic", "school", "id", "county", "store",
                "region", "district", "state", "firm", "hospital", "person")
SCORE_WORDS <- c("score", "running", "rating", "index", "income", "distance",
                 "points", "rank", "gpa")
INSTR_WORDS <- c("instrument", "distance", "lottery", "assigned", "encouragement",
                 "draft", "offer", "eligible")
PRE_WORDS <- c("before", "pre", "baseline", "pretest", "t1")
POST_WORDS <- c("after", "post", "followup", "posttest", "t2")

# A first guess at each role. When a file uses the sample names, those win, so
# the shipped example files map exactly. Otherwise the guess goes by column
# shape and name, and the person can change any of it before running.
guess_roles <- function(df, design) {
  nm <- names(df)
  spec <- sample_specs[[DESIGNS_SPEC_KEY[[design]]]]
  roles <- names(DESIGN_ROLES[[design]])
  num <- nm[vapply(df, is.numeric, logical(1))]
  bins <- num[vapply(num, function(c) is_binary01(df[[c]]), logical(1))]
  cont <- setdiff(num, bins)
  taken <- character(0)
  pick <- function(cands) {
    cands <- setdiff(cands, taken)
    if (length(cands)) cands[1] else NA_character_
  }
  by_word <- function(pool, words) pool[vapply(pool, has_token, logical(1), words)]

  out <- list()
  # Sample names first, so the bundled examples are mapped without guessing.
  for (r in roles) {
    want <- spec[[r]]
    if (!is.null(want) && all(want %in% nm)) {
      out[[r]] <- want
      taken <- c(taken, want)
    }
  }
  fill <- function(r, value) {
    if (is.null(out[[r]]) && !is.na(value)) {
      out[[r]] <<- value
      taken <<- c(taken, value)
    }
  }
  if ("treat" %in% roles) fill("treat", pick(bins))
  if ("time" %in% roles) {
    whole <- cont[vapply(cont, function(c) is_whole(df[[c]]), logical(1))]
    fill("time", pick(c(by_word(whole, TIME_WORDS), whole)))
  }
  if ("unit" %in% roles) {
    txt <- setdiff(nm, num)
    fill("unit", pick(c(by_word(nm, UNIT_WORDS), txt)))
  }
  if ("running" %in% roles) fill("running", pick(c(by_word(cont, SCORE_WORDS), cont)))
  if ("instrument" %in% roles) fill("instrument", pick(c(by_word(num, INSTR_WORDS), rev(cont))))
  if ("pre" %in% roles) fill("pre", pick(c(by_word(cont, PRE_WORDS), cont)))
  if ("post" %in% roles) fill("post", pick(c(by_word(cont, POST_WORDS), cont)))
  if ("outcome" %in% roles) fill("outcome", pick(c(cont, num)))
  if ("covariates" %in% roles && is.null(out$covariates)) {
    rest <- setdiff(num, taken)
    if (length(rest)) out$covariates <- rest
  }
  out
}

# Check a finished result before it is read or shown. Some failures only show
# after estimation: matching can find no pair inside the caliper, which leaves
# the effect undefined. Caught here, that becomes a sentence the person can act
# on rather than NaN on screen.
result_problem <- function(res) {
  if (identical(res$design, "matching") && (is.null(res$n_pairs) || res$n_pairs < 2))
    return("No served person found a close enough match, so there is no effect to estimate. Widen the caliper, or check that the two groups overlap on the chosen traits.")
  est <- switch(res$design, oneshot = res$mean, prepost = res$est,
                posttest_only = res$est, matching = res$att, did = res$did,
                its = res$level, rdd = res$jump, iv = res$late)
  if (is.null(est) || length(est) != 1 || !is.finite(est))
    return("The data did not support an estimate for this design. Check the column choices and that each group has enough data.")
  NULL
}

# Check a mapping against the data before any estimator sees it. Returns NULL
# when the run can go ahead, or one plain sentence naming what is wrong and how
# to fix it. Estimators that receive bad input either stop with an error that
# means nothing to a reader, or quietly return NaN; both are caught here first.
validate_roles <- function(df, design, spec, params = list()) {
  roles <- names(DESIGN_ROLES[[design]])
  labels <- DESIGN_ROLES[[design]]
  if (is.null(df) || nrow(df) == 0) return("The file has no rows of data.")

  for (r in roles) {
    v <- spec[[r]]
    if (is.null(v) || length(v) == 0 || any(is.na(v)) || any(!nzchar(v)))
      return(sprintf("Choose a column for %s.", tolower(labels[[r]])))
    miss <- setdiff(v, names(df))
    if (length(miss))
      return(sprintf("The column %s is not in the file.", miss[1]))
  }
  singles <- unlist(spec[setdiff(roles, "covariates")])
  if (anyDuplicated(singles))
    return("Each part needs its own column. The same column was chosen twice.")
  if (!is.null(spec$covariates) && any(spec$covariates %in% singles))
    return("A trait to match on cannot also be the outcome or the treatment marker.")

  for (r in intersect(roles, NUMERIC_ROLES)) {
    for (col in spec[[r]]) {
      if (!is.numeric(df[[col]]))
        return(sprintf("The column %s, chosen for %s, must hold numbers.",
                       col, tolower(labels[[r]])))
    }
  }

  # Rows with every needed value present are the ones the estimators will use.
  cols <- unique(unlist(spec[roles]))
  ok <- stats::complete.cases(df[, cols, drop = FALSE])
  d <- df[ok, , drop = FALSE]
  if (nrow(d) == 0) return("No row has a value in every chosen column.")

  if ("treat" %in% roles) {
    tv <- d[[spec$treat]]
    if (!all(tv %in% c(0, 1)))
      return(sprintf("The column %s must be coded 0 and 1 only. Recode it, for example yes as 1 and no as 0.", spec$treat))
    n1 <- sum(tv == 1); n0 <- sum(tv == 0)
    # Before and after counts units, not rows, and has its own check below that
    # says so; a row count worded as people would misdescribe a panel of sites.
    if (design != "did" && (n1 < 2 || n0 < 2))
      return("Both groups need at least two people: some coded 1 and some coded 0.")
  }

  switch(design,
    oneshot = if (nrow(d) < 2) "At least two observations are needed.",
    prepost = if (nrow(d) < 3) "At least three people with both measures are needed.",
    posttest_only = NULL,
    matching = {
      if (sum(d[[spec$treat]] == 1) < 5 || sum(d[[spec$treat]] == 0) < 5)
        "Matching needs at least five people in each group."
    },
    did = {
      a <- params$adopt
      tt <- d[[spec$time]]
      units1 <- unique(d[[spec$unit]][d[[spec$treat]] == 1])
      units0 <- unique(d[[spec$unit]][d[[spec$treat]] == 0])
      # Ever adopts describes a unit, so it must read the same on every row of
      # that unit. The estimator would not object to a marker that changes, and
      # would return a number for a comparison with no defined meaning.
      flips <- tapply(d[[spec$treat]], d[[spec$unit]], function(v) length(unique(v)) > 1)
      if (is.null(a) || !is.finite(a)) "Enter the period when adoption began."
      else if (any(flips))
        sprintf("The column %s changes value within unit %s. It should mark whether a unit ever adopts, so it must be the same on every row of that unit.",
                spec$treat, names(flips)[which(flips)[1]])
      else if (length(units1) < 2 || length(units0) < 2)
        "Each group needs at least two units."
      else if (sum(unique(tt) < a) < 2 || sum(unique(tt) >= a) < 1)
        sprintf("The adoption period %s needs at least two periods before it and one at or after it in the data.", format(a))
    },
    its = {
      a <- params$intervention
      tt <- d[[spec$time]]
      if (is.null(a) || !is.finite(a)) "Enter the period when the program began."
      else if (sum(tt < a) < 3 || sum(tt >= a) < 3)
        sprintf("The interruption at %s needs at least three periods on each side of it.", format(a))
    },
    rdd = {
      ct <- params$cutoff
      x <- d[[spec$running]]
      # The estimator fits a line on each side using only points inside its
      # bandwidth, so the count that matters is the count inside that window.
      # The bandwidth here is the same rule the estimator uses.
      if (is.null(ct) || !is.finite(ct)) return("Enter the cutoff value.")
      xc <- x - ct
      bw <- max(stats::sd(xc), diff(range(xc)) / 6)
      inwin <- abs(xc) <= bw
      if (sum(x < ct) < 5 || sum(x >= ct) < 5)
        sprintf("The cutoff %s needs at least five people on each side of it. The running variable spans %s to %s.",
                format(ct), format(min(x)), format(max(x)))
      else if (sum(inwin & xc < 0) < 3 || sum(inwin & xc >= 0) < 3)
        sprintf("Too few people sit close to the cutoff %s on one side for a line to be fit there. A cutoff nearer the middle of the running variable, or more data near it, would help.",
                format(ct))
    },
    iv = {
      z <- d[[spec$instrument]]
      if (length(unique(z)) < 2) "The instrument has the same value for everyone, so it cannot move take up."
      else if (nrow(d) < 10) "At least ten observations are needed."
    }
  )
}
