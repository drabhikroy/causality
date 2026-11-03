# test_reference.R
# Each estimator checked against an implementation this project did not write.
# The math suite checks that estimates land near planted effects, which a wrong
# standard error or a subtly altered formula can still do. Here the numbers must
# agree with AER, MatchIt, and base R to machine precision. These packages are
# not dependencies of the app, so when one is missing the suite says so and
# fails rather than reporting a pass it did not earn.

need <- c("AER", "MatchIt", "sandwich", "lmtest")
missing <- need[!vapply(need, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing)) {
  cat("SKIP  reference packages not installed:", paste(missing, collapse = ", "), "\n")
  cat("      install them to run this suite: install.packages(c(",
      paste0('"', missing, '"', collapse = ", "), "))\n", sep = "")
  cat("\nReference: not run\n")
  quit(status = 1)
}

suppressMessages({
  library(dplyr); library(tidyr); library(tibble); library(purrr)
  library(AER); library(MatchIt)
  source("R/causal_math.R"); source("R/samples.R")
})

fails <- 0
same <- function(label, app, ref, tol = 1e-8) {
  ok <- isTRUE(abs(as.numeric(app) - as.numeric(ref)) <= tol)
  cat(sprintf("%s  %-46s app %.6f  ref %.6f\n", if (ok) "ok  " else "FAIL", label,
              as.numeric(app), as.numeric(ref)))
  if (!ok) fails <<- fails + 1
}

# Instrumental variables against AER::ivreg, including the standard error and
# the first stage F, which the weak instrument gate depends on.
d <- make_instrument_sample()
a <- run_iv(d, "earnings", "enrolled", "distance_miles")
r <- ivreg(earnings ~ enrolled | distance_miles, data = d)
same("iv estimate equals ivreg", a$late, coef(r)["enrolled"])
same("iv standard error equals ivreg", a$se, sqrt(vcov(r)["enrolled", "enrolled"]))
same("iv first stage F equals ivreg diagnostics", a$first_F,
     summary(r, diagnostics = TRUE)$diagnostics["Weak instruments", "statistic"], 1e-6)

# Interrupted time series against lm written out independently.
s <- make_series_sample()
a <- run_its(s, "daily_visits", "week", 27)
s$post <- as.integer(s$week >= 27); s$since <- pmax(0, s$week - 27)
r <- summary(lm(daily_visits ~ week + post + since, s))$coefficients
same("its level change equals lm", a$level, r["post", "Estimate"])
same("its level standard error equals lm", a$se, r["post", "Std. Error"])
same("its slope change equals lm", a$slope_change, r["since", "Estimate"])

# The two weak designs against t.test.
p <- make_beforeafter1_sample(); a <- run_prepost(p, "score_before", "score_after")
tt <- t.test(p$score_after, p$score_before, paired = TRUE)
same("pretest posttest change equals paired t.test", a$est, tt$estimate)
same("pretest posttest p value equals paired t.test", a$p, tt$p.value, 1e-12)
q <- make_twogroup_sample(); a <- run_posttest_only(q, "confidence", "attended")
tw <- t.test(q$confidence[q$attended == 1], q$confidence[q$attended == 0])
same("posttest only p value equals Welch t.test", a$p, tw$p.value, 1e-12)
same("posttest only interval equals Welch t.test", a$ci[1], tw$conf.int[1], 1e-10)

# Difference in differences point estimate against the saturated interaction.
po <- make_policy_sample()
a <- run_did(po, "wait_minutes", "site_id", "month", "adopts", adopt_time = 13, reps = 49)
po$post <- as.integer(po$month >= 13)
same("did estimate equals lm interaction", a$did,
     coef(lm(wait_minutes ~ adopts * post, po))["adopts:post"])

# Regression discontinuity against weighted lm at the same bandwidth.
c2 <- make_cutoff_sample(); a <- run_rdd(c2, "gpa_next_year", "entrance_score", 60)
x <- c2$entrance_score - 60; k <- abs(x) <= a$bandwidth; D <- as.integer(x >= 0)
r <- lm(c2$gpa_next_year[k] ~ x[k] * D[k], weights = pmax(0, 1 - abs(x[k]) / a$bandwidth))
same("rdd jump equals weighted lm", a$jump, coef(r)["D[k]"])

# Matching against MatchIt with the same greedy order and caliper rule.
tr <- make_training_sample(); cv <- c("tenure_years", "prior_score", "age", "remote")
a <- run_matching(tr, "assessment", "enrolled", cv)
m <- matchit(reformulate(cv, "enrolled"), data = tr, method = "nearest",
             distance = "glm", link = "linear.logit", caliper = 0.2,
             std.caliper = TRUE, replace = FALSE)
md <- match.data(m)
same("matching estimate equals MatchIt", a$att,
     coef(lm(assessment ~ enrolled, md, weights = weights))["enrolled"])
same("matching pair count equals MatchIt", a$n_pairs, sum(md$enrolled == 1), 0)

cat(sprintf("\nReference: %d failures\n", fails))
if (fails > 0) quit(status = 1)
