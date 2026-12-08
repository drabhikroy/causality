# Required Notice: Copyright Abhik Roy
# PolyForm Noncommercial License 1.0.0. See LICENSE.md.

# subgroups.R
# One place that maps a design and its column choices to its estimator, so the
# app, the subgroup runner, and the tests all call the designs the same way,
# and the subgroup runner, which asks whether the program worked differently
# for different kinds of people or sites.

# Optional parts a design can take. A single choice unless named in
# MULTI_ROLES. Each is left out of a run when it is not chosen.
OPTIONAL_ROLES <- list(
  prepost       = c(subgroup = "Compare subgroups by"),
  posttest_only = c(subgroup = "Compare subgroups by"),
  matching      = c(subgroup = "Compare subgroups by"),
  did           = c(covariates = "Traits to adjust for", subgroup = "Compare subgroups by"),
  rdd           = c(received = "Received the program, 0 or 1, if the cutoff is fuzzy",
                    subgroup = "Compare subgroups by"),
  iv            = c(controls = "Controls", subgroup = "Compare subgroups by")
)
MULTI_ROLES <- c("covariates", "controls")
SUBGROUP_DESIGNS <- names(OPTIONAL_ROLES)
MAX_SUBGROUPS <- 6

estimate_design <- function(design, df, spec, reps = 999) {
  opt <- function(x) if (length(x) && all(nzchar(x))) x else NULL
  switch(design,
    oneshot = run_oneshot(df, spec$outcome),
    prepost = run_prepost(df, spec$pre, spec$post),
    posttest_only = run_posttest_only(df, spec$outcome, spec$treat),
    matching = run_matching(df, spec$outcome, spec$treat, spec$covariates, caliper_mult = spec$caliper),
    did = run_did(df, spec$outcome, spec$unit, spec$time, spec$treat, adopt_time = spec$adopt,
                  reps = reps, covariates = opt(spec$covariates) %||% character(0)),
    its = run_its(df, spec$outcome, spec$time, intervention_time = spec$intervention),
    cits = run_cits(df, spec$outcome, spec$time, spec$treat, intervention_time = spec$intervention),
    synth = run_synth(df, spec$outcome, spec$unit, spec$time, spec$treat, adopt_time = spec$adopt),
    staggered = run_staggered(df, spec$outcome, spec$unit, spec$time, spec$first),
    rdd = run_rdd(df, spec$outcome, spec$running, cutoff = spec$cutoff,
                  received_col = opt(spec$received)),
    iv = run_iv(df, spec$outcome, spec$treat, spec$instrument,
                controls = opt(spec$controls) %||% character(0)))
}


# The design run separately within each level of the subgroup column. A level
# whose run fails, usually for too few rows, is reported as such rather than
# dropped in silence. With two levels the difference between them is given an
# interval and a Bayes factor, read on the same prior as the main result.
run_subgroups <- function(design, df, spec, subgroup_col, reps = 499) {
  if (!design %in% SUBGROUP_DESIGNS) return(NULL)
  v <- df[[subgroup_col]]
  levels <- sort(unique(stats::na.omit(v)))
  # Within a subgroup its own column is constant, so it is set aside from any
  # traits or controls the design would otherwise adjust for.
  if (!is.null(spec$covariates)) spec$covariates <- setdiff(spec$covariates, subgroup_col)
  if (!is.null(spec$controls)) spec$controls <- setdiff(spec$controls, subgroup_col)
  if (length(levels) < 2 || length(levels) > MAX_SUBGROUPS) return(NULL)
  rows <- lapply(levels, function(lv) {
    sub <- df[!is.na(v) & v == lv, , drop = FALSE]
    r <- tryCatch({
      res <- estimate_design(design, sub, spec, reps = reps)
      if (!is.null(result_problem(res))) stop(result_problem(res))
      res
    }, error = function(e) e)
    if (inherits(r, "error"))
      return(data.frame(level = as.character(lv), n = nrow(sub), est = NA_real_,
                        lo = NA_real_, hi = NA_real_, se = NA_real_, df = NA_real_,
                        note = conditionMessage(r), stringsAsFactors = FALSE))
    p <- effect_parts(r)
    data.frame(level = as.character(lv), n = nrow(sub), est = p$est,
               lo = r$ci[1], hi = r$ci[2], se = p$se, df = p$df, note = "",
               stringsAsFactors = FALSE)
  })
  tab <- do.call(rbind, rows)
  out <- list(column = subgroup_col, table = tab, difference = NULL)
  ok <- is.finite(tab$est) & is.finite(tab$se)
  if (length(levels) == 2 && all(ok)) {
    diff <- tab$est[1] - tab$est[2]
    se <- sqrt(sum(tab$se^2))
    dfd <- min(tab$df)
    tc <- if (is.finite(dfd)) stats::qt(0.975, dfd) else stats::qnorm(0.975)
    scale <- stats::sd(df[[spec$outcome %||% spec$post]], na.rm = TRUE)
    ev <- cauchy_evidence(diff, se, PRIOR_WIDTH * scale, if (is.finite(dfd)) dfd else Inf)
    out$difference <- list(first = tab$level[1], second = tab$level[2], est = diff,
                           ci = diff + c(-1, 1) * tc * se, bf = ev$bf)
  }
  out
}

wire_subgroups <- function(sg) {
  if (is.null(sg)) return(NULL)
  list(column = sg$column, rows = df_rows(sg$table[, c("level", "n", "est", "lo", "hi")]))
}

# The subgroup card. With two levels it reads the difference and its
# evidence; with more it reports the spread and leaves the comparison to the
# figure, since picking the two most different levels after the fact would
# overstate how different they are.
subgroup_words <- function(sg) {
  tab <- sg$table
  failed <- tab$level[!is.finite(tab$est)]
  fail_line <- if (length(failed)) sprintf(" The design could not be run for %s, usually because too few rows fall in it.",
                                           paste(failed, collapse = ", ")) else ""
  okt <- tab[is.finite(tab$est), , drop = FALSE]
  if (nrow(okt) < 2) return(paste0("The design was run separately for each value of ", sg$column, ", but fewer than two gave an estimate.", fail_line))
  each <- paste(sprintf("%s %s (from %s to %s, %d rows)", okt$level, fmt_signed(okt$est),
                        fmt_num(okt$lo), fmt_num(okt$hi), okt$n), collapse = "; ")
  lead <- sprintf("Run separately for each value of %s: %s.", sg$column, each)
  if (!is.null(sg$difference)) {
    d <- sg$difference
    band <- bf_band(d$bf)
    verdict <- switch(band,
      strong = "The data favor a real difference between them.",
      moderate = "The data lean toward a real difference between them.",
      null = "The data favor the two groups having the same effect.",
      "The data cannot tell whether the effect differs between them.")
    lead <- paste(lead, sprintf("The difference, %s less %s, is %s, with a range from %s to %s and a Bayes factor of %s. %s",
      d$first, d$second, fmt_signed(d$est), fmt_num(d$ci[1]), fmt_num(d$ci[2]), fmt_bf(d$bf), verdict))
  } else {
    lead <- paste(lead, "With more than two groups, read the ranges in the figure side by side; ranges that overlap widely do not show a difference.")
  }
  paste0(lead, fail_line, " Subgroups chosen after seeing the data can find differences that are chance; one named before the analysis is the stronger test.")
}

optional_summary <- function(design) {
  switch(design,
    did = "Adjust for unit traits, or compare subgroups.",
    rdd = "A fuzzy cutoff, or compare subgroups.",
    iv = "Hold controls constant, or compare subgroups.",
    "Compare the effect across subgroups.")
}

# Checks for the optional parts, in the same voice as the required ones.
validate_optional <- function(df, design, spec) {
  roles <- OPTIONAL_ROLES[[design]]
  if (is.null(roles)) return(NULL)
  required <- unlist(spec[names(DESIGN_ROLES[[design]])])
  for (r in names(roles)) {
    v <- spec[[r]]
    if (is.null(v)) next
    # A trait matched on can also split the sample: within each subgroup the
    # trait is constant and is simply set aside from the matching.
    req <- if (r == "subgroup") unlist(spec[setdiff(names(DESIGN_ROLES[[design]]), "covariates")]) else required
    miss <- setdiff(v, names(df))
    if (length(miss)) return(sprintf("The column %s is not in the file.", miss[1]))
    if (any(v %in% req))
      return(sprintf("The column %s is already used for a required part, so it cannot also be one of the optional parts.",
                     v[v %in% req][1]))
    if (r %in% c("covariates", "controls", "received")) {
      bad <- v[!vapply(v, function(cv) is.numeric(df[[cv]]), logical(1))]
      if (length(bad)) return(sprintf("The column %s must hold numbers.", bad[1]))
    }
  }
  if (!is.null(spec$received)) {
    rv <- stats::na.omit(df[[spec$received]])
    if (!all(rv %in% c(0, 1)))
      return(sprintf("The column %s must be coded 0 and 1 only, 1 for people who received the program.", spec$received))
  }
  if (!is.null(spec$subgroup)) {
    sv <- df[[spec$subgroup]]
    k <- length(unique(stats::na.omit(sv)))
    if (k < 2) return(sprintf("The column %s has only one value, so there are no subgroups to compare.", spec$subgroup))
    if (k > MAX_SUBGROUPS)
      return(sprintf("The column %s has %d values. Subgroups work for two to %d; group the values first, for example into ranges.",
                     spec$subgroup, k, MAX_SUBGROUPS))
    if (design == "did") {
      flips <- tapply(sv, df[[spec$unit]], function(v) length(unique(v)) > 1)
      if (any(flips, na.rm = TRUE))
        return(sprintf("The column %s changes within unit %s. Subgroups for this design are groups of units, so it must be the same on every row of a unit.",
                       spec$subgroup, names(flips)[which(flips)[1]]))
    }
  }
  NULL
}
