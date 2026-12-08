# test_features.R
# The comparison series, trait adjustment, controls for an instrument, the
# fuzzy cutoff, subgroups, planning, and the formatted reports. Each estimate
# is checked against a package or a direct calculation this project did not
# write, and each guard against bad input is tried with bad input.

suppressMessages({
  library(dplyr); library(tidyr); library(tibble); library(purrr)
  for (f in c("R/info.R", "R/causal_math.R", "R/panel_designs.R", "R/evidence.R", "R/samples.R",
              "R/interpret.R", "R/roles.R", "R/cits.R", "R/subgroups.R", "R/power.R",
              "R/report.R", "R/export.R")) source(f)
})

fails <- 0
check <- function(label, cond) {
  if (isTRUE(cond)) cat(sprintf("ok    %s\n", label))
  else { fails <<- fails + 1; cat(sprintf("FAIL  %s\n", label)) }
}
near <- function(a, b, tol = 1e-8) isTRUE(abs(as.numeric(a) - as.numeric(b)) <= tol)

# Comparison series against nlme::gls with a carryover inside each series.
cd <- make_cits_sample()
cr <- run_cits(cd, "readmit_rate", "month", "calls_program", 25)
s <- aggregate(cd$readmit_rate, by = list(g = cd$calls_program, tt = cd$month), FUN = mean)
s <- s[order(s$g, s$tt), ]; s$post <- as.integer(s$tt >= 25); s$since <- ifelse(s$post == 1, s$tt - 25, 0)
g <- nlme::gls(x ~ tt * g + post + since + g:post + g:since, data = s,
               correlation = nlme::corAR1(form = ~ 1 | g), method = "REML")
check("comparison series estimate equals gls REML", near(cr$level, coef(g)["g:post"], 1e-5))
check("comparison series error equals gls REML", near(cr$se, sqrt(vcov(g)["g:post", "g:post"]), 1e-5))
check("comparison series carryover equals gls REML",
      near(cr$ar1, coef(g$modelStruct$corStruct, unconstrained = FALSE), 1e-4))
check("comparison series range contains the planted drop of three", cr$ci[1] < -3 && -3 < cr$ci[2])
check("the comparison series removes the shared drop a single series would credit",
      cr$treated_jump < cr$level && abs(cr$comparison_jump + 2) < 1.2)
check("comparison series has a placebo interruption", !is.null(cr$placebo))
check("comparison series reads as its own design", identical(detect_design(cd)$design, "cits"))
check("comparison series evidence is available", isTRUE(evidence_for(cr)$available))
dup <- rbind(cd, cd)
check("comparison series averages repeated rows",
      near(run_cits(dup, "readmit_rate", "month", "calls_program", 25)$level, cr$level, 1e-8))

# Trait adjustment for the designs over time.
po <- make_policy_sample(); set.seed(2)
sites <- unique(po$site_id); x <- setNames(rnorm(length(sites)), sites)
po$x <- x[as.character(po$site_id)]
plain <- run_did(po, "wait_minutes", "site_id", "month", "adopts", adopt_time = 13, reps = 99)
po0 <- transform(po, post = as.integer(month >= 13))
uc <- did_unit_changes(po0, "wait_minutes", "site_id", "adopts", "x")
check("with no traits the doubly robust estimate is the plain change difference",
      near(dr_did(uc$dy, uc$D, matrix(0, length(uc$dy), 0))$att,
           mean(uc$dy[uc$D == 1]) - mean(uc$dy[uc$D == 0]), 1e-10))
# Paths that differ by a trait: the plain estimate is biased, the adjusted one is not.
set.seed(7); G <- 80; Tt <- 6
xx <- rnorm(G); D <- rbinom(G, 1, plogis(1.2 * xx)); u <- rep(seq_len(G), each = Tt); t <- rep(seq_len(Tt), G)
yy <- rnorm(G)[u] + 0.8 * xx[u] * t + 1 * D[u] * (t >= 4) + rnorm(G * Tt, sd = 0.5)
dd <- data.frame(y = yy, u, t, D = D[u], x = xx[u])
a0 <- run_did(dd, "y", "u", "t", "D", adopt_time = 4, reps = 99)
a1 <- run_did(dd, "y", "u", "t", "D", adopt_time = 4, reps = 299, covariates = "x")
check("the plain estimate is pulled away by paths that differ by trait", abs(a0$did - 1) > 0.5)
check("the doubly robust estimate recovers the planted effect", abs(a1$did - 1) < 0.35)
check("its bootstrap range holds the estimate and has width",
      a1$ci[1] < a1$did && a1$did < a1$ci[2] && diff(a1$ci) > 0.05)
check("the adjusted result keeps the plain estimate for contrast", near(a1$did_unadjusted, a0$did, 1e-10))
check("too few units for the traits is refused with a sentence",
      inherits(tryCatch(run_did(dd[dd$u <= 8, ], "y", "u", "t", "D", adopt_time = 4, reps = 9,
                                covariates = "x"), error = function(e) e), "error"))

# Controls for an instrument, against AER and sandwich.
iv_d <- make_instrument_sample(); set.seed(5); iv_d$age <- rnorm(nrow(iv_d), 40, 8)
ri <- run_iv(iv_d, "earnings", "enrolled", "distance_miles", controls = "age")
ref <- AER::ivreg(earnings ~ enrolled + age | distance_miles + age, data = iv_d)
check("instrument with a control equals ivreg", near(ri$late, coef(ref)["enrolled"], 1e-8))
check("its HC1 error equals sandwich", near(ri$se, sqrt(sandwich::vcovHC(ref, type = "HC1")["enrolled", "enrolled"]), 1e-8))
ar_ok <- function(b0) {
  f <- lm(I(earnings - b0 * enrolled) ~ distance_miles + age, iv_d)
  coef(f)["distance_miles"]^2 / sandwich::vcovHC(f, type = "HC1")["distance_miles", "distance_miles"] <=
    qf(0.95, 1, nrow(iv_d) - 3)
}
check("the Anderson and Rubin ends with a control are the edges of the accepted set",
      ar_ok(ri$ar_ci[1] + 1e-6) && !ar_ok(ri$ar_ci[1] - 1e-6) && ar_ok(ri$ar_ci[2] - 1e-6) && !ar_ok(ri$ar_ci[2] + 1e-6))

# The fuzzy cutoff.
cf <- make_cutoff_sample(); set.seed(4)
cf$took <- as.integer(runif(nrow(cf)) < ifelse(cf$entrance_score >= 60, 0.85, 0.15))
rf <- run_rdd(cf, "gpa_next_year", "entrance_score", 60, received_col = "took")
x <- cf$entrance_score - 60; k <- abs(x) <= rf$bandwidth; Dk <- as.integer(x >= 0); w <- pmax(0, 1 - abs(x[k]) / rf$bandwidth)
jy <- coef(lm(cf$gpa_next_year[k] ~ x[k] * Dk[k], weights = w))[3]
jd <- coef(lm(cf$took[k] ~ x[k] * Dk[k], weights = w))[3]
check("the fuzzy estimate is the outcome jump over the take up jump", near(rf$jump, jy / jd, 1e-8))
check("the fuzzy estimate keeps the outcome jump and the take up jump", near(rf$jump_outcome, jy, 1e-8) && near(rf$takeup_jump, jd, 1e-8))
h <- rf$inference_bandwidth; k2 <- abs(x) <= h; w2 <- pmax(0, 1 - abs(x[k2]) / h)
X2 <- cbind(1, x[k2], Dk[k2], x[k2] * Dk[k2], x[k2]^2, x[k2]^2 * Dk[k2])
ar_rd <- function(t0) {
  f <- lm.wfit(X2, cf$gpa_next_year[k2] - t0 * cf$took[k2], w2)
  V <- hc1_vcov(X2, f$residuals, w2)
  f$coefficients[3]^2 / V[3, 3] <= qt(0.975, sum(k2) - 6)^2
}
if (isTRUE(rf$ar_bounded)) {
  check("the fuzzy range ends are the edges of the accepted set",
        ar_rd(rf$ci[1] + 1e-6) && !ar_rd(rf$ci[1] - 1e-6) && ar_rd(rf$ci[2] - 1e-6) && !ar_rd(rf$ci[2] + 1e-6))
} else check("the fuzzy range on this sample is bounded", FALSE)
sharp <- run_rdd(cf, "gpa_next_year", "entrance_score", 60, received_col = "scholarship")
check("a received column that matches the cutoff exactly is read as sharp", !sharp$fuzzy)

# Subgroups.
tr <- make_training_sample()
sg <- run_subgroups("matching", tr, list(outcome = "assessment", treat = "enrolled",
  covariates = c("tenure_years", "prior_score", "age"), caliper = 0.2), "remote", reps = 99)
check("subgroups give one row per level", nrow(sg$table) == 2)
check("the subgroup difference is the first less the second",
      near(sg$difference$est, sg$table$est[1] - sg$table$est[2], 1e-10))
check("the subgroup difference has a Bayes factor", is.finite(sg$difference$bf))
check("the subgroup card reads without error", nchar(subgroup_words(sg)) > 50)
tiny <- tr; tiny$grp <- ifelse(seq_len(nrow(tiny)) <= 6, "few", "many")
sg2 <- run_subgroups("matching", tiny, list(outcome = "assessment", treat = "enrolled",
  covariates = c("tenure_years", "prior_score"), caliper = 0.2), "grp", reps = 99)
check("a subgroup too small to estimate is reported, not dropped",
      nrow(sg2$table) == 2 && any(!is.finite(sg2$table$est)) && any(nzchar(sg2$table$note)))
check("a subgroup that changes within a unit is refused for the designs over time",
      is.character(validate_optional(transform(po, sg = month %% 2), "did",
        list(outcome = "wait_minutes", unit = "site_id", time = "month", treat = "adopts", subgroup = "sg"))))
check("too many subgroup values are refused",
      is.character(validate_optional(transform(tr, sg = seq_len(nrow(tr)) %% 9), "matching",
        list(outcome = "assessment", treat = "enrolled", covariates = "age", subgroup = "sg"))))
check("a received column that is not 0 and 1 is refused",
      is.character(validate_optional(transform(cf, took = took * 2), "rdd",
        list(outcome = "gpa_next_year", running = "entrance_score", received = "took"))))

# Planning.
p2 <- list(n = 120, share = 0.5)
pl <- plan_summary("posttest_only", p2, 0.5)
ref_pow <- power.t.test(n = 60, delta = 0.5, sd = 1)$power
check("two group power is within a point of power.t.test", abs(pl$power - ref_pow) < 0.01)
pp <- plan_summary("prepost", list(n = 40, r = 0.5), 0.4)
check("paired power is within a point of power.t.test",
      abs(pp$power - power.t.test(n = 40, delta = 0.4, sd = 1, type = "paired")$power) < 0.01)
check("power rises with size", all(diff(pl$curve$power) >= -1e-12))
check("the size needed reaches the power wanted", {
  q <- p2; q$n <- pl$needed; s2 <- plan_se("posttest_only", q)
  plan_power(s2$se, s2$df, 0.5) >= 0.8 })
its_se <- its_plan_se(40, 0.3)
t <- 1:40; post <- as.integer(t >= 21); since <- ifelse(post == 1, t - 21, 0)
Sigma <- 0.3^abs(outer(t, t, "-")); X <- cbind(1, t, post, since)
check("time series planning uses the exact GLS variance",
      near(its_se$se, sqrt(solve(t(X) %*% solve(Sigma) %*% X)[3, 3]), 1e-10))
sim <- plan_simulate("posttest_only", p2, 0.5, reps = 200)
check("simulated power agrees with the formula within ten points", abs(sim$power - pl$power) < 0.1)
set.seed(3); keep <- runif(2); set.seed(3); k1 <- runif(1)
invisible(plan_simulate("posttest_only", p2, 0.5, reps = 3)); k2 <- runif(1)
check("planning leaves the caller's random stream alone", identical(keep, c(k1, k2)))

# The random stream: an estimator with its own seed must not reset the caller's.
set.seed(11); a <- runif(1); b <- runif(1)
set.seed(11); a2 <- runif(1); invisible(run_did(make_policy_sample(), "wait_minutes", "site_id", "month", "adopts", 13, reps = 9)); b2 <- runif(1)
check("the stream continues across an estimator call as if it were not there", identical(c(a, b), c(a2, b2)))

# Reports.
png1 <- tempfile(fileext = ".png"); grDevices::png(png1, 400, 240); graphics::par(mar = c(2, 2, 1, 1)); plot(1:10); grDevices::dev.off()
b64 <- paste0("data:image/png;base64,", gsub("[[:space:]]", "", jsonlite::base64_enc(readBin(png1, "raw", file.size(png1)))))
figs <- clean_figures(list(
  list(title = "<script>alert(1)</script>", note = "a & b", png = b64),
  list(title = "not an image", note = "", png = "data:image/svg+xml;base64,PHN2Zz4="),
  list(title = "bad bytes", note = "", png = "data:image/png;base64,AAAA"),
  list(title = "script", note = "", png = "javascript:alert(1)")))
check("only well formed PNG figures are kept", length(figs) == 1)
check("a PNG's size is read from its header", figs[[1]]$width == 400 && figs[[1]]$height == 240)
mres <- run_matching(tr, "assessment", "enrolled", c("tenure_years", "prior_score", "age", "remote"))
mint <- interpret_matching(mres)
html <- build_html_report(mres, mint, "Untreated control group, matched", figs)
check("the HTML report escapes a hostile figure title",
      !grepl("<script>", html, fixed = TRUE) && grepl("&lt;script&gt;", html, fixed = TRUE))
check("the HTML report embeds its figure", grepl("data:image/png;base64,", html, fixed = TRUE))
check("the HTML report carries the headline", grepl(substr(mint$headline, 1, 30), html, fixed = TRUE))
docx <- tempfile(fileext = ".docx")
build_docx_report(mres, mint, "Untreated control group, matched", figs, docx)
parts <- utils::unzip(docx, list = TRUE)$Name
check("the Word report holds its required parts",
      all(c("[Content_Types].xml", "_rels/.rels", "word/document.xml", "word/styles.xml",
            "word/_rels/document.xml.rels", "word/media/figure1.png") %in% parts))
ex <- tempfile(); utils::unzip(docx, exdir = ex)
if (requireNamespace("xml2", quietly = TRUE)) {
  doc_ok <- tryCatch({ xml2::read_xml(file.path(ex, "word", "document.xml")); TRUE }, error = function(e) FALSE)
  check("the Word body is well formed XML", doc_ok)
} else cat("SKIP  xml2 not installed, so the Word body was not parsed\n")
check("the Word body escapes a hostile title",
      !grepl("<script>", paste(readLines(file.path(ex, "word", "document.xml"), warn = FALSE), collapse = ""), fixed = TRUE))

# Exported scripts for the new options print the app's numbers.
scratch <- tempfile("features-export-"); dir.create(scratch)
last_number <- function(out) as.numeric(sub("^\\[1\\] ", "", utils::tail(out, 1)))
runs <- list(
  list("cits", cd, list(outcome = "readmit_rate", time = "month", treat = "calls_program", intervention = 25), cr, cr$level),
  list("did", dd, list(outcome = "y", unit = "u", time = "t", treat = "D", adopt = 4, covariates = "x"), a1, a1$did),
  list("rdd", cf, list(outcome = "gpa_next_year", running = "entrance_score", cutoff = 60, received = "took"), rf, rf$jump),
  list("iv", iv_d, list(outcome = "earnings", treat = "enrolled", instrument = "distance_miles", controls = "age"), ri, ri$late))
for (r in runs) {
  csv <- file.path(scratch, paste0(r[[1]], ".csv")); write.csv(r[[2]], csv, row.names = FALSE)
  code <- sub("your_data.csv", csv, build_r_code(r[[1]], r[[3]], r[[1]], r[[4]]), fixed = TRUE)
  sc <- file.path(scratch, paste0(r[[1]], ".R")); writeLines(code, sc)
  out <- system2("Rscript", sc, stdout = TRUE, stderr = TRUE)
  check(sprintf("the exported %s script with its options prints the app's estimate", r[[1]]),
        isTRUE(abs(last_number(out) - r[[5]]) < 1e-4))
}

cat(sprintf("\nFeatures: %d failures\n", fails))
if (fails > 0) quit(status = 1)
