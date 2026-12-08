# Required Notice: Copyright Abhik Roy
# PolyForm Noncommercial License 1.0.0. See LICENSE.md.

# export.R
# The two things a finished result can become and be carried away: a written
# summary for a reader, and a plain R script that reruns the analysis with no
# dependency on this app.

# Generate a standalone base R script that reproduces the current analysis. The
# script carries the same estimator the app used, written plainly, so a reader
# can rerun it and get the same number without the app. It needs only base R.
#
# Column names come from the person's own file, so they are untrusted text that
# ends up inside executable code. Every name passes through rq(), which writes it
# as an escaped R string literal, and every number through rn(), which accepts
# only a finite number. A column named x'; system("..."); ' therefore stays an
# inert string in the exported file instead of becoming a command.
rq <- function(x) encodeString(as.character(x), quote = '"')
rn <- function(x) {
  v <- suppressWarnings(as.numeric(x))
  if (length(v) != 1 || !is.finite(v)) stop("A setting in the export is not a number.")
  format(v, digits = 15)
}

build_r_code <- function(design, spec, design_name = design, res = NULL) {
  header <- c(
    "# Reproducible analysis exported from Causality.",
    if (design %in% c("its", "cits"))
      "# This script reruns the analysis in plain R, with the nlme package that installs with R."
    else "# This script reruns the analysis in plain R. It needs only base R.",
    paste0("# Design: ", design_name),
    "")
  load_block <- c(
    "# Point this at the file you analyzed. The column names below are the ones",
    "# chosen in the app for each part of the design.",
    "df <- read.csv(\"your_data.csv\", check.names = FALSE)",
    "")

  body <- switch(design,
    oneshot = c(
      paste0("outcome <- ", rq(spec$outcome)),
      "# This design supports no causal estimate: there is no pretest and no",
      "# comparison group, so there is nothing to compare the treated group",
      "# against. The average is the whole of what the data give.",
      "cat(\"Group average:\\n\"); print(mean(df[[outcome]], na.rm = TRUE))"),
    prepost = c(
      paste0("pre <- ", rq(spec$pre), "; post <- ", rq(spec$post)),
      "# The paired change from before to after. Its cause is not established:",
      "# history, maturation, and regression to the mean all sit inside it.",
      "print(t.test(df[[post]], df[[pre]], paired = TRUE))"),
    posttest_only = c(
      paste0("outcome <- ", rq(spec$outcome), "; treat <- ", rq(spec$treat)),
      "# The gap between groups measured only after the program. With no",
      "# pretest, whatever difference existed beforehand is still inside it.",
      "print(t.test(df[[outcome]][df[[treat]] == 1], df[[outcome]][df[[treat]] == 0]))"),
    matching = c(
      paste0("outcome <- ", rq(spec$outcome), "; treat <- ", rq(spec$treat)),
      paste0("covs <- c(", paste(rq(spec$covariates), collapse = ", "), ")"),
      paste0("caliper_mult <- ", rn(spec$caliper)),
      "d <- df[complete.cases(df[, c(outcome, treat, covs)]), ]",
      "# The formula is built from symbols, so a column name is only ever looked",
      "# up and never run, whatever characters it holds.",
      "f <- as.formula(call(\"~\", as.name(treat),",
      "  Reduce(function(a, b) call(\"+\", a, b), lapply(covs, as.name))))",
      "ps <- fitted(glm(f, data = d, family = binomial()))",
      "lp <- qlogis(pmin(pmax(ps, 1e-6), 1 - 1e-6))",
      "caliper <- caliper_mult * sd(lp)",
      "# Greedy one to one matching without replacement: treated people in order",
      "# of their score, each taking the nearest unused comparison person within",
      "# the caliper, exactly as the app does.",
      "ti <- which(d[[treat]] == 1); ti <- ti[order(-ps[ti])]",
      "ci <- which(d[[treat]] == 0); free <- rep(TRUE, length(ci))",
      "pt <- c(); pc <- c()",
      "for (i in ti) {",
      "  gap <- abs(lp[ci] - lp[i]); gap[!free] <- Inf; j <- which.min(gap)",
      "  if (is.finite(gap[j]) && gap[j] <= caliper) {",
      "    free[j] <- FALSE; pt <- c(pt, i); pc <- c(pc, ci[j])",
      "  }",
      "}",
      "cat(\"Matched pairs:\", length(pt), \"\\n\")",
      "# The matched pairs are then fit with the program and the same traits,",
      "# which removes what imbalance the pairing left. A trait that no longer",
      "# varies in the matched sample is set aside.",
      "rows <- c(pt, pc)",
      "X <- cbind(1, d[[treat]][rows], as.matrix(d[rows, covs, drop = FALSE]))",
      "q <- qr(X); X <- X[, sort(q$pivot[seq_len(q$rank)]), drop = FALSE]",
      "b <- lm.fit(X, d[[outcome]][rows])$coefficients",
      "cat(\"Plain average of the pair gaps:\\n\"); print(mean(d[[outcome]][pt] - d[[outcome]][pc]))",
      "cat(\"Effect on those served:\\n\"); print(unname(b[2]))"),
    did = c(
      paste0("outcome <- ", rq(spec$outcome), "; unit <- ", rq(spec$unit),
             "; time <- ", rq(spec$time), "; treat <- ", rq(spec$treat)),
      paste0("adopt <- ", rn(spec$adopt)),
      "post <- as.integer(df[[time]] >= adopt)",
      if (length(spec$covariates)) c(
        paste0("covs <- c(", paste(rq(spec$covariates), collapse = ", "), ")"),
        "# Doubly robust difference in differences (Sant'Anna and Zhao 2020).",
        "# Each unit becomes its change from the average before adoption to the",
        "# average after, with its traits read from the periods before.",
        "d <- df[complete.cases(df[, c(outcome, unit, time, treat)]), ]; d$post <- as.integer(d[[time]] >= adopt)",
        "key <- as.character(d[[unit]])",
        "pre_m <- tapply(d[[outcome]][d$post == 0], key[d$post == 0], mean)",
        "post_m <- tapply(d[[outcome]][d$post == 1], key[d$post == 1], mean)",
        "u <- intersect(names(pre_m), names(post_m))",
        "X <- sapply(covs, function(cv) tapply(d[[cv]][d$post == 0], key[d$post == 0], mean, na.rm = TRUE)[u])",
        "X <- matrix(X, nrow = length(u)); ok <- complete.cases(X)",
        "dy <- as.numeric(post_m[u] - pre_m[u])[ok]; D <- as.numeric(tapply(d[[treat]], key, function(v) v[1])[u])[ok]",
        "X <- X[ok, , drop = FALSE]",
        "Xi <- cbind(1, X)",
        "ps <- pmin(pmax(glm.fit(Xi, D, family = binomial())$fitted.values, 1e-6), 1 - 1e-6)",
        "b <- qr.coef(qr(Xi[D == 0, , drop = FALSE]), dy[D == 0]); b[is.na(b)] <- 0",
        "r <- dy - as.numeric(Xi %*% b)",
        "w1 <- D / mean(D); odds <- ps * (1 - D) / (1 - ps); w0 <- odds / mean(odds)",
        "cat(\"Doubly robust difference in differences estimate:\\n\")",
        "print(mean(w1 * r) - mean(w0 * r))")
      else c(
        "fit <- lm(df[[outcome]] ~ df[[treat]] * post)",
        "cat(\"Difference in differences estimate:\\n\")",
        "print(unname(coef(fit)[4]))")),
    its = c(
      paste0("outcome <- ", rq(spec$outcome), "; time <- ", rq(spec$time)),
      paste0("intervention <- ", rn(spec$intervention)),
      "d <- df[complete.cases(df[, c(outcome, time)]), ]",
      "# One reading per period: rows that share a period are averaged.",
      "s <- aggregate(d[[outcome]], by = list(tt = d[[time]]), FUN = mean)",
      "s <- s[order(s$tt), ]; yy <- s$x; tt <- s$tt",
      "post <- as.integer(tt >= intervention)",
      "since <- ifelse(post == 1, tt - intervention, 0)",
      "# Segmented regression with first order autocorrelated errors, fit by",
      "# restricted maximum likelihood, as the app does.",
      "fit <- nlme::gls(yy ~ tt + post + since, correlation = nlme::corAR1(), method = \"REML\")",
      "cat(\"Immediate level change at the interruption:\\n\")",
      "print(unname(coef(fit)[\"post\"]))"),
    rdd = c(
      paste0("outcome <- ", rq(spec$outcome), "; running <- ", rq(spec$running)),
      paste0("cutoff <- ", rn(spec$cutoff)),
      if (isTRUE(res$fuzzy)) c(
        paste0("received <- ", rq(spec$received)),
        "d <- df[complete.cases(df[, c(outcome, running, received)]), ]")
      else "d <- df[complete.cases(df[, c(outcome, running)]), ]",
      "x <- d[[running]] - cutoff; D <- as.integer(x >= 0)",
      paste0("bw <- ", if (!is.null(res$bandwidth)) rn(res$bandwidth) else "max(sd(x), diff(range(x)) / 6)",
             "  # the window the app used"),
      "keep <- abs(x) <= bw; w <- pmax(0, 1 - abs(x[keep]) / bw)",
      "fit <- lm(d[[outcome]][keep] ~ x[keep] * D[keep], weights = w)",
      if (isTRUE(res$fuzzy)) c(
        "# A fuzzy cutoff: the jump in the outcome over the jump in take up.",
        "take <- lm(d[[received]][keep] ~ x[keep] * D[keep], weights = w)",
        "cat(\"Effect for people the cutoff moves into the program:\\n\")",
        "print(unname(coef(fit)[3] / coef(take)[3]))")
      else "cat(\"Jump at the cutoff:\\n\"); print(unname(coef(fit)[3]))"),
    cits = c(
      paste0("outcome <- ", rq(spec$outcome), "; time <- ", rq(spec$time), "; treat <- ", rq(spec$treat)),
      paste0("intervention <- ", rn(spec$intervention)),
      "d <- df[complete.cases(df[, c(outcome, time, treat)]), ]",
      "# One reading per series and period: rows that share one are averaged.",
      "s <- aggregate(d[[outcome]], by = list(g = d[[treat]], tt = d[[time]]), FUN = mean)",
      "s <- s[order(s$g, s$tt), ]",
      "s$post <- as.integer(s$tt >= intervention); s$since <- ifelse(s$post == 1, s$tt - intervention, 0)",
      "# Each series its own level, trend, jump, and change in trend, with errors",
      "# that carry over within each series, fit by REML as the app does.",
      "fit <- nlme::gls(x ~ tt * g + post + since + g:post + g:since, data = s,",
      "                 correlation = nlme::corAR1(form = ~ 1 | g), method = \"REML\")",
      "cat(\"Change at the interruption beyond the comparison series:\\n\")",
      "print(unname(coef(fit)[\"g:post\"]))"),
    iv = c(
      paste0("outcome <- ", rq(spec$outcome), "; treat <- ", rq(spec$treat),
             "; instrument <- ", rq(spec$instrument)),
      paste0("ctrls <- c(", paste(rq(spec$controls %||% character(0)), collapse = ", "), ")"),
      "d <- df[complete.cases(df[, c(outcome, treat, instrument, ctrls)]), ]",
      "# Two stage least squares by hand: project treatment on the instrument",
      "# and any controls, then use that projection in the outcome equation. The",
      "# point estimate matches two stage least squares; the second stage",
      "# standard error from lm does not, which is why only the estimate is printed.",
      "W <- cbind(1, as.matrix(d[, ctrls, drop = FALSE])); Z <- cbind(W, d[[instrument]])",
      "first <- lm.fit(Z, d[[treat]]); dhat <- first$fitted.values",
      "b <- qr.coef(qr(cbind(W, dhat)), d[[outcome]])",
      "# Instrument strength as an HC1 Wald F, which allows for uneven spread.",
      "e <- first$residuals; n <- nrow(Z); k <- ncol(Z)",
      "B <- solve(crossprod(Z)); V <- n / (n - k) * B %*% crossprod(Z * e) %*% B",
      "cat(\"First stage F (instrument strength):\\n\")",
      "print(unname(first$coefficients[k]^2 / V[k, k]))",
      "cat(\"Instrument based estimate:\\n\"); print(unname(b[length(b)]))"),
    synth = c(
      paste0("outcome <- ", rq(spec$outcome), "; unit <- ", rq(spec$unit),
             "; time <- ", rq(spec$time), "; treat <- ", rq(spec$treat)),
      paste0("adopt <- ", rn(spec$adopt)),
      "times <- sort(unique(df[[time]]))",
      "units <- unique(as.character(df[[unit]]))",
      "Y <- matrix(NA_real_, length(times), length(units), dimnames = list(NULL, units))",
      "Y[cbind(match(df[[time]], times), match(as.character(df[[unit]]), units))] <- df[[outcome]]",
      "Y <- Y[, colSums(is.na(Y)) == 0, drop = FALSE]",
      "treated <- unique(as.character(df[[unit]][df[[treat]] == 1]))",
      "donors <- setdiff(colnames(Y), treated)",
      "pre <- times < adopt",
      "# Weights are nonnegative and sum to one, chosen so the blend of untreated",
      "# units tracks the treated unit before adoption. This is nonnegative least",
      "# squares by the Lawson and Hanson active set method, with the sum to one",
      "# folded in as a heavily weighted extra row, the same solver the app uses.",
      "nnls <- function(A, b, tol = 1e-12) {",
      "  n <- ncol(A); x <- rep(0, n); P <- rep(FALSE, n)",
      "  grad <- function(x) as.numeric(crossprod(A, b - A %*% x))",
      "  w <- grad(x)",
      "  for (outer in seq_len(3 * n)) {",
      "    if (all(P) || max(w[!P]) <= tol) break",
      "    P[which(!P)[which.max(w[!P])]] <- TRUE",
      "    for (inner in seq_len(3 * n)) {",
      "      z <- rep(0, n); cf <- qr.coef(qr(A[, P, drop = FALSE]), b)",
      "      cf[is.na(cf)] <- 0; z[P] <- cf",
      "      if (all(z[P] > tol)) { x <- z; break }",
      "      Q <- P & z <= tol; alpha <- min(x[Q] / (x[Q] - z[Q]))",
      "      x <- x + alpha * (z - x); P <- P & x > tol; x[!P] <- 0",
      "    }",
      "    w <- grad(x)",
      "  }",
      "  x",
      "}",
      "A <- Y[pre, donors, drop = FALSE]; b <- Y[pre, treated]",
      "M <- 1e3 * max(1, sqrt(mean(A^2)))",
      "w <- nnls(rbind(A, rep(M, ncol(A))), c(b, M)); w <- w / sum(w)",
      "gap <- Y[, treated] - as.numeric(Y[, donors, drop = FALSE] %*% w)",
      "cat(\"Weights:\\n\"); print(round(setNames(w, donors)[w >= 0.001], 3))",
      "cat(\"Average gap after adoption:\\n\"); print(mean(gap[!pre]))"),
    staggered = c(
      paste0("outcome <- ", rq(spec$outcome), "; unit <- ", rq(spec$unit),
             "; time <- ", rq(spec$time), "; first <- ", rq(spec$first)),
      "times <- sort(unique(df[[time]]))",
      "units <- unique(as.character(df[[unit]]))",
      "Y <- matrix(NA_real_, length(times), length(units), dimnames = list(NULL, units))",
      "Y[cbind(match(df[[time]], times), match(as.character(df[[unit]]), units))] <- df[[outcome]]",
      "g <- tapply(df[[first]], as.character(df[[unit]]), function(v) {",
      "  v <- v[!is.na(v)]; if (length(v)) v[1] else 0 })[colnames(Y)]",
      "g[g > max(times)] <- 0",
      "keep <- !(g > 0 & g <= min(times)); Y <- Y[, keep, drop = FALSE]; g <- g[keep]",
      "never <- any(g == 0)",
      "# Callaway and Sant'Anna: each wave against units not yet treated, measured",
      "# from the period just before that wave adopted.",
      "cells <- NULL",
      "for (gg in sort(unique(g[g > 0]))) for (ti in 2:length(times)) {",
      "  t <- times[ti]",
      "  base <- if (t >= gg) max(times[times < gg]) else times[ti - 1]",
      "  dlt <- Y[ti, ] - Y[match(base, times), ]",
      "  ctrl <- if (never) g == 0 else (g == 0 | g > max(t, base))",
      "  ctrl <- ctrl & g != gg & !is.na(dlt)",
      "  grp <- g == gg & !is.na(dlt)",
      "  if (any(grp) && any(ctrl)) cells <- rbind(cells, data.frame(g = gg, t = t,",
      "    est = mean(dlt[grp]) - mean(dlt[ctrl]), n = sum(grp)))",
      "}",
      "post <- cells[cells$t >= cells$g, ]",
      "cat(\"Overall effect across waves:\\n\"); print(sum(post$est * post$n) / sum(post$n))"))

  c(header, load_block, body, "",
    "# The app also computes standard errors, an identification check, and",
    "# refutation tests. This script reproduces the core estimate.")
}

# The design line takes its name from the caller, which holds the full name of
# every design, so the summary always matches the analysis it describes.
build_report <- function(res, interp, design_name = res$design) {
  nc <- naive_contrast(res)
  chk <- identification_check(res)
  ev <- evidence_line(evidence_for(res))
  head <- c(
    "CAUSALITY  quasi-experimental write up",
    paste0("Design: ", design_name),
    strrep("-", 68), "",
    interp$headline, "",
    if (!is.null(ev)) c(ev, "") else NULL,
    nc$line, "",
    paste0(if (isTRUE(chk$ok)) "Check passed: " else "Check warns: ", chk$name),
    chk$message, "")
  cards <- unlist(lapply(interp$cards, function(c) c(c$title, c$body, "")))
  cav <- c("CAVEATS", strrep("-", 68), paste0("- ", interp$caveats), "")
  foot <- c(strrep("-", 68),
    "Every statistic here was computed by the app on this machine.",
    "No language model produced or altered any number.")
  c(head, cards, cav, foot)
}
