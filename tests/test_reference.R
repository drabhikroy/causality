# test_reference.R
# Each estimator checked against an implementation this project did not write.
# The math suite checks that estimates land near planted effects, which a wrong
# standard error or a subtly altered formula can still do. Here the numbers must
# agree with AER, MatchIt, sandwich, quadprog, nlme, and base R to machine precision. These packages are
# not dependencies of the app, so when one is missing the suite says so and
# fails rather than reporting a pass it did not earn.

need <- c("AER", "MatchIt", "sandwich", "lmtest", "quadprog", "nlme")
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
  source("R/causal_math.R"); source("R/panel_designs.R"); source("R/samples.R")
})

fails <- 0
same <- function(label, app, ref, tol = 1e-8) {
  ok <- isTRUE(abs(as.numeric(app) - as.numeric(ref)) <= tol)
  cat(sprintf("%s  %-46s app %.6f  ref %.6f\n", if (ok) "ok  " else "FAIL", label,
              as.numeric(app), as.numeric(ref)))
  if (!ok) fails <<- fails + 1
}

# Instrumental variables against AER::ivreg with HC1 errors from sandwich,
# the first stage strength against the HC1 Wald test on the first stage,
# and the Anderson and Rubin set against a direct search over effect sizes.
d <- make_instrument_sample()
a <- run_iv(d, "earnings", "enrolled", "distance_miles")
r <- ivreg(earnings ~ enrolled | distance_miles, data = d)
same("iv estimate equals ivreg", a$late, coef(r)["enrolled"])
same("iv HC1 error equals ivreg with vcovHC HC1", a$se,
     sqrt(sandwich::vcovHC(r, type = "HC1")["enrolled", "enrolled"]))
fs <- lm(enrolled ~ distance_miles, d)
same("iv first stage F equals the HC1 Wald test", a$first_F,
     coef(fs)["distance_miles"]^2 / sandwich::vcovHC(fs, type = "HC1")["distance_miles", "distance_miles"], 1e-6)
ar_ok <- function(b0) {
  f <- lm(I(earnings - b0 * enrolled) ~ distance_miles, d)
  coef(f)[2]^2 / sandwich::vcovHC(f, type = "HC1")[2, 2] <= qf(0.95, 1, nrow(d) - 2)
}
same("iv Anderson and Rubin lower end is the edge of the accepted set", ar_ok(a$ar_ci[1] + 1e-6) && !ar_ok(a$ar_ci[1] - 1e-6), TRUE, 0)
same("iv Anderson and Rubin upper end is the edge of the accepted set", ar_ok(a$ar_ci[2] - 1e-6) && !ar_ok(a$ar_ci[2] + 1e-6), TRUE, 0)

# Interrupted time series against nlme::gls with first order autocorrelated
# errors fit by REML, which ships with R.
s <- make_series_sample()
a <- run_its(s, "daily_visits", "week", 27)
s$post <- as.integer(s$week >= 27); s$since <- pmax(0, s$week - 27)
g <- nlme::gls(daily_visits ~ week + post + since, s,
               correlation = nlme::corAR1(), method = "REML")
same("its level change equals gls REML", a$level, coef(g)["post"], 1e-5)
same("its level error equals gls REML", a$se, sqrt(vcov(g)["post", "post"]), 1e-5)
same("its slope change equals gls REML", a$slope_change, coef(g)["since"], 1e-5)
same("its carryover equals gls REML", a$ar1,
     coef(g$modelStruct$corStruct, unconstrained = FALSE), 1e-4)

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
fit <- lm(wait_minutes ~ adopts * post, po)
same("did estimate equals lm interaction", a$did, coef(fit)["adopts:post"])
same("did clustered error equals vcovCL", a$se,
     sqrt(sandwich::vcovCL(fit, cluster = ~site_id, type = "HC1")["adopts:post", "adopts:post"]))
# The wild cluster bootstrap against a plain loop that rebuilds every
# replicate data set and refits it, with the same draws.
X <- cbind(1, po$adopts, po$post, po$adopts * po$post); f0 <- lm.fit(X, po$wait_minutes)
ids <- unique(as.character(po$site_id)); gi <- match(as.character(po$site_id), ids)
webb <- c(-sqrt(1.5), -1, -sqrt(0.5), sqrt(0.5), 1, sqrt(1.5))
set.seed(20260720); V <- matrix(sample(webb, length(ids) * 49, TRUE), length(ids), 49)
ts <- apply(V, 2, function(v) {
  f <- lm.fit(X, f0$fitted.values + f0$residuals * v[gi])
  (f$coefficients[4] - f0$coefficients[4]) / sqrt(cluster_vcov(X, f$residuals, po$site_id)$vcov[4, 4])
})
q <- quantile(ts, c(0.975, 0.025), names = FALSE)
same("did wild bootstrap lower end equals a refitting loop", a$ci[1], a$did - q[1] * a$se, 1e-8)
same("did wild bootstrap upper end equals a refitting loop", a$ci[2], a$did - q[2] * a$se, 1e-8)

# Regression discontinuity against weighted lm at the same bandwidth.
c2 <- make_cutoff_sample(); a <- run_rdd(c2, "gpa_next_year", "entrance_score", 60)
x <- c2$entrance_score - 60; k <- abs(x) <= a$bandwidth; D <- as.integer(x >= 0)
r <- lm(c2$gpa_next_year[k] ~ x[k] * D[k], weights = pmax(0, 1 - abs(x[k]) / a$bandwidth))
same("rdd jump equals weighted lm", a$jump, coef(r)["D[k]"])
same("rdd error equals vcovHC HC1", a$se, sqrt(sandwich::vcovHC(r, type = "HC1")["D[k]", "D[k]"]))
h <- a$inference_bandwidth; k <- abs(x) <= h
r2 <- lm(c2$gpa_next_year[k] ~ x[k] * D[k] + I(x[k]^2) * D[k], weights = pmax(0, 1 - abs(x[k]) / h))
se2 <- sqrt(sandwich::vcovHC(r2, type = "HC1")["D[k]", "D[k]"])
same("rdd bias corrected interval equals a local quadratic fit", a$ci[1],
     coef(r2)["D[k]"] - qt(0.975, df.residual(r2)) * se2)

# Matching against MatchIt with the same greedy order and caliper rule.
tr <- make_training_sample(); cv <- c("tenure_years", "prior_score", "age", "remote")
a <- run_matching(tr, "assessment", "enrolled", cv)
m <- matchit(reformulate(cv, "enrolled"), data = tr, method = "nearest",
             distance = "glm", link = "linear.logit", caliper = 0.2,
             std.caliper = TRUE, replace = FALSE)
md <- match.data(m)
same("matching pair gap equals MatchIt", a$raw_diff,
     coef(lm(assessment ~ enrolled, md, weights = weights))["enrolled"])
adj <- lm(reformulate(c("enrolled", cv), "assessment"), md, weights = weights)
same("matching adjusted estimate equals lm on the MatchIt sample", a$att, coef(adj)["enrolled"])
same("matching pair clustered error equals vcovCL", a$se,
     sqrt(sandwich::vcovCL(adj, cluster = ~subclass, type = "HC1")["enrolled", "enrolled"]))
same("matching pair count equals MatchIt", a$n_pairs, sum(md$enrolled == 1), 0)

# Synthetic control weights against quadprog, which solves the same
# constrained least squares problem by a different method.
sy <- make_synth_sample()
pm <- panel_matrix(sy, "resp_visits", "county", "quarter")
pre <- pm$times < 25
A <- pm$Y[pre, colnames(pm$Y) != "Lakeview"]; b <- pm$Y[pre, "Lakeview"]; J <- ncol(A)
qp <- quadprog::solve.QP(crossprod(A) + diag(1e-10, J), crossprod(A, b),
                         cbind(rep(1, J), diag(J)), c(1, rep(0, J)), meq = 1)
w <- simplex_ls(A, b)
same("synthetic weights equal quadprog, largest gap", max(abs(w - qp$solution)), 0, 1e-6)
same("synthetic fit error equals quadprog", sum((A %*% w - b)^2),
     sum((A %*% qp$solution - b)^2), 1e-6)

# The Bayes factor against the JZS t test of the BayesFactor package, when it
# is installed. It is optional, so a missing package is reported, not failed.
if (requireNamespace("BayesFactor", quietly = TRUE)) {
  source("R/evidence.R")
  set.seed(31)
  for (n in c(12, 40, 150)) {
    yb <- rnorm(n, 0.35)
    ref <- exp(BayesFactor::ttestBF(yb, rscale = sqrt(2) / 2)@bayesFactor$bf)
    app <- cauchy_evidence(mean(yb), sd(yb) / sqrt(n), sqrt(2) / 2 * sd(yb), n - 1)$bf
    same(sprintf("Bayes factor within 5 percent of JZS, n %d", n), app / ref, 1, 0.05)
  }
} else cat("SKIP  BayesFactor not installed, so the Bayes factor check did not run\n")

cat(sprintf("\nReference: %d failures\n", fails))
if (fails > 0) quit(status = 1)
