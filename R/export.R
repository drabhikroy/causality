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

build_r_code <- function(design, spec, design_name = design) {
  header <- c(
    "# Reproducible analysis exported from Causality.",
    "# This script reruns the analysis in plain R. It needs only base R.",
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
      "ps <- fitted(glm(reformulate(sprintf(\"`%s`\", covs), sprintf(\"`%s`\", treat)),",
      "                 data = d, family = binomial()))",
      "lp <- qlogis(pmin(pmax(ps, 1e-6), 1 - 1e-6))",
      "caliper <- caliper_mult * sd(lp)",
      "# Greedy one to one matching without replacement: treated people in order",
      "# of their score, each taking the nearest unused comparison person within",
      "# the caliper, exactly as the app does.",
      "ti <- which(d[[treat]] == 1); ti <- ti[order(-ps[ti])]",
      "ci <- which(d[[treat]] == 0); free <- rep(TRUE, length(ci))",
      "diffs <- c()",
      "for (i in ti) {",
      "  gap <- abs(lp[ci] - lp[i]); gap[!free] <- Inf; j <- which.min(gap)",
      "  if (is.finite(gap[j]) && gap[j] <= caliper) {",
      "    free[j] <- FALSE; diffs <- c(diffs, d[[outcome]][i] - d[[outcome]][ci[j]])",
      "  }",
      "}",
      "cat(\"Matched pairs:\", length(diffs), \"\\n\")",
      "cat(\"Effect on those served:\\n\"); print(mean(diffs))"),
    did = c(
      paste0("outcome <- ", rq(spec$outcome), "; unit <- ", rq(spec$unit),
             "; time <- ", rq(spec$time), "; treat <- ", rq(spec$treat)),
      paste0("adopt <- ", rn(spec$adopt)),
      "post <- as.integer(df[[time]] >= adopt)",
      "fit <- lm(df[[outcome]] ~ df[[treat]] * post)",
      "cat(\"Difference in differences estimate:\\n\")",
      "print(unname(coef(fit)[4]))"),
    its = c(
      paste0("outcome <- ", rq(spec$outcome), "; time <- ", rq(spec$time)),
      paste0("intervention <- ", rn(spec$intervention)),
      "tt <- df[[time]]; post <- as.integer(tt >= intervention)",
      "since <- ifelse(post == 1, tt - intervention, 0)",
      "fit <- lm(df[[outcome]] ~ tt + post + since)",
      "cat(\"Immediate level change at the interruption:\\n\")",
      "print(unname(coef(fit)[\"post\"]))"),
    rdd = c(
      paste0("outcome <- ", rq(spec$outcome), "; running <- ", rq(spec$running)),
      paste0("cutoff <- ", rn(spec$cutoff)),
      "d <- df[complete.cases(df[, c(outcome, running)]), ]",
      "x <- d[[running]] - cutoff; D <- as.integer(x >= 0)",
      "bw <- max(sd(x), diff(range(x)) / 6)",
      "keep <- abs(x) <= bw; w <- pmax(0, 1 - abs(x[keep]) / bw)",
      "fit <- lm(d[[outcome]][keep] ~ x[keep] * D[keep], weights = w)",
      "cat(\"Jump at the cutoff:\\n\"); print(unname(coef(fit)[3]))"),
    iv = c(
      paste0("outcome <- ", rq(spec$outcome), "; treat <- ", rq(spec$treat),
             "; instrument <- ", rq(spec$instrument)),
      "# Two stage least squares by hand: project treatment on the instrument,",
      "# then use that projection in the outcome equation. The point estimate",
      "# matches two stage least squares; the second stage standard error from",
      "# lm does not, which is why only the estimate is printed.",
      "first <- lm(df[[treat]] ~ df[[instrument]])",
      "dhat <- fitted(first)",
      "second <- lm(df[[outcome]] ~ dhat)",
      "cat(\"First stage F (instrument strength):\\n\")",
      "print(unname(summary(first)$fstatistic[1]))",
      "cat(\"Instrument based estimate:\\n\"); print(unname(coef(second)[2]))"))

  c(header, load_block, body, "",
    "# The app also computes standard errors, an identification check, and",
    "# refutation tests. This script reproduces the core estimate.")
}

# The design line takes its name from the caller, which holds the full name of
# every design, so the summary always matches the analysis it describes.
build_report <- function(res, interp, design_name = res$design) {
  nc <- naive_contrast(res)
  head <- c(
    "CAUSALITY  quasi-experimental write up",
    paste0("Design: ", design_name),
    strrep("-", 68), "",
    interp$headline, "", nc$line, "")
  cards <- unlist(lapply(interp$cards, function(c) c(c$title, c$body, "")))
  cav <- c("CAVEATS", strrep("-", 68), paste0("- ", interp$caveats), "")
  foot <- c(strrep("-", 68),
    "Every statistic here was computed by the app on this machine.",
    "No language model produced or altered any number.")
  c(head, cards, cav, foot)
}

