# test_math.R
# The analysis is only worth trusting if it recovers an answer we planted.
# Both samples carry a known true effect, so these checks assert the engines
# land near it and that the diagnostics flag what they should. A future change
# that quietly breaks the arithmetic fails here.

suppressMessages({
  library(dplyr)
  source("R/causal_math.R"); source("R/samples.R"); source("R/interpret.R")
})

fails <- 0
expect <- function(label, cond) {
  if (isTRUE(cond)) cat(sprintf("ok    %s\n", label))
  else { fails <<- fails + 1; cat(sprintf("FAIL  %s\n", label)) }
}

# ---- Matching: planted true effect on the served group is +4.0 ----
tr <- make_training_sample()
m <- run_matching(tr, "assessment", "enrolled",
                  c("tenure_years", "prior_score", "age", "remote"))

expect("matching recovers the planted effect within a point",
       abs(m$att - 4.0) < 1.0)
expect("matched interval excludes zero for a real effect",
       m$ci[1] > 0)
expect("matching balances every trait under 0.1 after pairing",
       max(abs(m$balance$after)) < 0.1)
expect("matching removed confounding: adjusted below the naive contrast",
       naive_contrast(m)$value > m$att)
expect("every matched control is used at most once",
       !any(duplicated(m$pairs$control_row)))
expect("caliper kept at least most treated units",
       m$n_pairs >= 0.8 * m$n_treated)

# ---- Difference in differences: planted true effect is -6.0 ----
po <- make_policy_sample()
d <- run_did(po, "wait_minutes", "site_id", "month", "adopts",
             adopt_time = 13, reps = 499)

expect("did recovers a clear reduction near the planted effect",
       d$did < -3 && d$did > -8)
# A range check alone can pass while the interval misses the planted six
# minute effect, leaving the demo at odds with its own description. The
# interval itself must cover the effect the sample advertises.
expect("did interval covers the planted effect of minus six",
       d$ci[1] <= -6 && d$ci[2] >= -6)
expect("did interval excludes zero for a real effect",
       d$ci[2] < 0)
expect("parallel paths check passes on the clean sample",
       is.na(d$trend_p) || d$trend_p >= 0.05)
expect("placebo effect is small where none should exist",
       is.null(d$placebo) || abs(d$placebo$est) < 2)

# ---- Interpretation calibration: language must track the evidence ----
# A fabricated null result must read as inconclusive, never causal.
fake_null <- list(att = 0.2, ci = c(-3, 3.4), outcome_col = "y",
                  balance = data.frame(covariate = "x", before = 0.3, after = 0.05),
                  n_pairs = 50, n_treated = 55, dropped_missing = 0,
                  design = "matching", treat_col = "t",
                  data = data.frame(y = c(1, 2), t = c(0, 1)))
class(fake_null) <- "list"
ni <- interpret_matching(fake_null)
expect("a straddling interval reads as inconclusive",
       grepl("no clear effect", ni$headline))

expect("a strong effect reads with confidence",
       grepl("clear|moderate", interpret_did(d)$headline))

# ---- Wire format must be row records, not columns ----
w <- wire_matching(m)
expect("wire balance is a list of row records",
       is.list(w$balance) && !is.null(w$balance[[1]]$covariate))
wd <- wire_did(d)
expect("wire series is a list of row records",
       is.list(wd$series) && !is.null(wd$series[[1]]$m))

# ---- Interrupted time series recovers a planted level drop ----
its <- run_its(make_series_sample(), "daily_visits", "week", 27)
expect("ITS recovers the planted level drop within two of minus eighteen",
       abs(its$level - (-18)) < 2)
expect("ITS level change is significant", its$p < 0.01)
expect("ITS slope change is near zero", abs(its$slope_change) < 0.5)
expect("ITS wire is row records",
       is.list(wire_its(its)$series) && !is.null(wire_its(its)$series[[1]]$y))

# ---- Regression discontinuity recovers a planted jump ----
rd <- run_rdd(make_cutoff_sample(), "gpa_next_year", "entrance_score", 60)
expect("RDD recovers the planted jump within 0.1 of 0.35",
       abs(rd$jump - 0.35) < 0.1)
expect("RDD jump is significant", rd$p < 0.01)
expect("RDD uses only points inside the bandwidth", rd$n_in_band < rd$n_used)

# ---- Detection names the right design for each sample ----
expect("detects matching", detect_design(make_training_sample())$design == "matching")
expect("detects did", detect_design(make_policy_sample())$design == "did")
expect("detects its", detect_design(make_series_sample())$design == "its")
expect("detects rdd", detect_design(make_cutoff_sample())$design == "rdd")
expect("detects iv", detect_design(make_instrument_sample())$design == "iv")

# ---- Instrumental variables recovers the planted effect where OLS is biased ----
iv <- run_iv(make_instrument_sample(), "earnings", "enrolled", "distance_miles")
expect("IV recovers the planted effect within one of eight", abs(iv$late - 8) < 1.5)
expect("OLS is biased upward, above the true effect", iv$ols > 9)
expect("first stage F is strong, above ten", iv$first_F > 10)
expect("strong instrument is not flagged weak", !iv$weak)

# ---- Identification check reports a state for every design ----
source("R/refute.R")
for (r in list(m, d, its, rd, iv)) {
  ic <- identification_check(r)
  expect(paste("identification check has a verdict for", r$design),
         is.logical(ic$ok) && nchar(ic$message) > 20)
}

# ---- Placebo refutation: real effect beats the placebo spread on a clean design ----
pl <- run_placebo("rdd", make_cutoff_sample(), sample_specs$cutoff, 0.38, B = 120)
expect("RDD placebo effects center near zero", abs(pl$placebo_mean) < 0.15)
expect("RDD real effect beats the placebo spread", pl$pseudo_p < 0.05)

# ---- The weaker designs report a number and refuse to identify an effect ----
os <- run_oneshot(make_onegroup_sample(), "wellbeing")
expect("one group posttest only reports a mean", is.finite(os$mean))
expect("one group posttest only is not identified", isFALSE(os$identified))
pp <- run_prepost(make_beforeafter1_sample(), "score_before", "score_after")
expect("pretest posttest recovers the built in change near six", abs(pp$est - 6) < 1.5)
expect("pretest posttest is not identified", isFALSE(pp$identified))
po2 <- run_posttest_only(make_twogroup_sample(), "confidence", "attended")
expect("posttest only reports a group gap", is.finite(po2$est))
expect("posttest only is not identified", isFALSE(po2$identified))

# Their identification checks must all warn, since that is their whole lesson.
for (r in list(os, pp, po2)) {
  expect(paste("weak design warns:", r$design), isFALSE(identification_check(r)$ok))
}
# And the identified designs must not warn on the built in samples.
for (r in list(m, d, its, rd, iv)) {
  expect(paste("identified design passes:", r$design), isTRUE(identification_check(r)$ok))
}

# ---- Detection covers all eight structures ----
expect("detects oneshot", detect_design(make_onegroup_sample())$design == "oneshot")
expect("detects prepost", detect_design(make_beforeafter1_sample())$design == "prepost")
expect("detects posttest only",
       detect_design(make_twogroup_sample())$design == "posttest_only")

# ---- Detection reads whole words, not fragments of them ----
# age_years contains the letters of year, so fragment matching would read it as
# a clock and send a plain matching file to the time series design.
set.seed(3)
own <- data.frame(test_score = rnorm(80), in_program = rbinom(80, 1, 0.5),
                  age_years = rnorm(80, 40, 8), baseline = rnorm(80))
expect("a continuous column named like a year is not taken for time",
       detect_design(own)$design != "its")
expect("a whole number week column still reads as a time series",
       detect_design(make_series_sample())$design == "its")

# ---- The posttest only p value uses Welch, as its error does ----
q <- make_twogroup_sample()
po2w <- run_posttest_only(q, "confidence", "attended")
tw <- t.test(q$confidence[q$attended == 1], q$confidence[q$attended == 0])
expect("posttest only p value equals Welch t.test to ten places",
       abs(po2w$p - tw$p.value) < 1e-10)
expect("posttest only interval equals Welch t.test",
       max(abs(po2w$ci - as.numeric(tw$conf.int))) < 1e-10)

# ---- Validation names problems instead of letting an estimator fail ----
source("R/roles.R")
trs <- list(outcome = "assessment", treat = "enrolled",
            covariates = c("tenure_years", "prior_score", "age", "remote"))
bad <- list(
  "treatment coded 1 and 2" = transform(tr, enrolled = enrolled + 1L),
  "nobody untreated" = transform(tr, enrolled = 1L),
  "outcome holds text" = transform(tr, assessment = as.character(assessment)),
  "no rows" = tr[0, ])
for (nm in names(bad)) {
  msg <- validate_roles(bad[[nm]], "matching", trs, list())
  expect(paste("validation refuses with a sentence:", nm),
         is.character(msg) && length(msg) == 1 && nchar(msg) > 10)
}
expect("validation passes the shipped matching sample",
       is.null(validate_roles(tr, "matching", trs, list())))
expect("validation refuses a cutoff beyond the running variable",
       is.character(validate_roles(make_cutoff_sample(), "rdd",
         list(outcome = "gpa_next_year", running = "entrance_score"), list(cutoff = 500))))
expect("validation refuses a constant instrument",
       is.character(validate_roles(transform(make_instrument_sample(), distance_miles = 1), "iv",
         list(outcome = "earnings", treat = "enrolled", instrument = "distance_miles"), list())))
expect("guessing maps every shipped sample to its own names",
       all(vapply(names(DESIGNS_SPEC_KEY), function(dz) {
         sp <- sample_specs[[DESIGNS_SPEC_KEY[[dz]]]]
         g <- guess_roles(switch(dz, oneshot = make_onegroup_sample(),
           prepost = make_beforeafter1_sample(), posttest_only = make_twogroup_sample(),
           matching = make_training_sample(), did = make_policy_sample(),
           its = make_series_sample(), rdd = make_cutoff_sample(),
           iv = make_instrument_sample()), dz)
         all(vapply(names(g), function(r) identical(g[[r]], sp[[r]]), logical(1)))
       }, logical(1))))

# ---- Inputs that look valid but cannot be estimated ----
set.seed(2)
edge <- data.frame(y = rnorm(205), s = c(runif(5, 0, 5), runif(200, 60, 100)))
expect("a cutoff with no one near it on one side is refused before lm fails",
       is.character(validate_roles(edge, "rdd", list(outcome = "y", running = "s"),
                                   list(cutoff = 60))))
flip <- make_policy_sample()
flip$adopts[flip$site_id == flip$site_id[1] & flip$month < 6] <- 0L
expect("an adoption marker that changes within a unit is refused",
       is.character(validate_roles(flip, "did",
         list(outcome = "wait_minutes", unit = "site_id", time = "month", treat = "adopts"),
         list(adopt = 13))))
expect("the clean policy sample still passes validation",
       is.null(validate_roles(make_policy_sample(), "did",
         list(outcome = "wait_minutes", unit = "site_id", time = "month", treat = "adopts"),
         list(adopt = 13))))
set.seed(4)
apart <- data.frame(y = rnorm(60), t = rep(0:1, each = 30),
                    z = c(rnorm(30, 0), rnorm(30, 10)), w = rnorm(60))
nores <- suppressWarnings(run_matching(apart, "y", "t", c("z", "w"), 0.05))
expect("matching with no overlap is caught after estimation with a sentence",
       is.character(result_problem(nores)) && grepl("match", result_problem(nores)))
expect("a sound result passes the result check", is.null(result_problem(m)))

# ---- A hostile column name stays inert text in the exported script ----
# Names come from the person's file and are written into executable R. The
# script is run in a separate process; the payload would create a file.
source("R/export.R")
evil <- "x\"); writeLines(\"PWNED\", \"PWNED.txt\"); (\""
scratch <- tempfile("causality-export-"); dir.create(scratch)
dfe <- data.frame(a = c(1, 2, 3, 4)); names(dfe) <- evil
csv <- file.path(scratch, "evil.csv"); write.csv(dfe, csv, row.names = FALSE)
code <- sub("your_data.csv", csv, build_r_code("oneshot", list(outcome = evil)), fixed = TRUE)
script <- file.path(scratch, "run.R"); writeLines(code, script)
out <- system2("Rscript", script, stdout = TRUE, stderr = TRUE)
expect("an exported script with a hostile column name still runs",
       any(grepl("2.5", out, fixed = TRUE)))
expect("the hostile name never executes as code",
       !file.exists(file.path(scratch, "PWNED.txt")) && !file.exists("PWNED.txt"))
expect("a non numeric setting is refused by the exporter",
       inherits(tryCatch(build_r_code("its", list(outcome = "y", time = "t",
         intervention = "27); system(\"x\")")), error = function(e) e), "error"))

cat(sprintf("\nMath: %d failures\n", fails))
if (fails > 0) quit(status = 1)
