# test_server.R
# The server driven end to end with uploads, which is the path a new user takes
# by default. The other suites test the estimators and the browser code apart;
# this one tests the seam between them: a file with its own column names must
# run, a mislabeled column must be refused without ending the session, and the
# downloads must describe the result on screen.

suppressMessages(library(shiny))
suppressMessages({ source("R/causal_math.R"); source("R/samples.R"); source("R/cits.R") })
`%||%` <- function(a, b) if (is.null(a)) b else a

fails <- 0
check <- function(label, cond) {
  if (isTRUE(cond)) cat(sprintf("ok    %s\n", label))
  else { cat(sprintf("FAIL  %s\n", label)); fails <<- fails + 1 }
}

app <- shiny::shinyAppFile("app.R")
tmp <- tempfile("causality-upload-"); dir.create(tmp)
write_csv <- function(df, name) {
  p <- file.path(tmp, name); utils::write.csv(df, p, row.names = FALSE); p
}
upload <- function(session, path) {
  session$setInputs(data_source = "upload")
  session$setInputs(file = data.frame(name = basename(path), size = file.size(path),
                                      type = "text/csv", datapath = path))
}

# testServer closes the session when an observer throws, and returns without
# raising. A crashed session also leaves no result, so every refusal check below
# also asserts the session is still open; checking for an empty result alone
# would pass on a crash.
alive <- function(session) {
  if (session$isClosed()) stop("the session ended, which in a browser grays out the app")
}

# What the browser would send back for each rendered select is its selected
# option, so the role inputs are read from the rendered HTML rather than
# recomputed here. That keeps this test honest about what the page shows.
# Values in the page are HTML escaped; a browser hands back the decoded text.
unescape <- function(x) {
  x <- gsub("&quot;", "\"", x, fixed = TRUE); x <- gsub("&#39;", "'", x, fixed = TRUE)
  x <- gsub("&lt;", "<", x, fixed = TRUE); x <- gsub("&gt;", ">", x, fixed = TRUE)
  gsub("&amp;", "&", x, fixed = TRUE)
}
send_rendered_roles <- function(session, output) {
  html <- as.character(output$column_map$html)
  sels <- regmatches(html, gregexpr('(?s)<select[^>]*id="role_[a-z_]+"[^>]*>.*?</select>',
                                    html, perl = TRUE))[[1]]
  for (s in sels) {
    id <- sub('(?s)^<select[^>]*id="(role_[a-z_]+)".*$', "\\1", s, perl = TRUE)
    chosen <- regmatches(s, regexpr('<option value="[^"]*" selected>', s))
    val <- if (length(chosen)) sub('<option value="([^"]*)" selected>', "\\1", chosen) else ""
    args <- list(unescape(val)); names(args) <- id
    do.call(session$setInputs, args)
  }
  if (grepl('id="role_covariates"', html, fixed = TRUE)) {
    boxes <- regmatches(html, gregexpr('<input[^>]*name="role_covariates"[^>]*>', html))[[1]]
    picked <- boxes[grepl("checked", boxes)]
    session$setInputs(role_covariates = unescape(sub('.*value="([^"]*)".*', "\\1", picked)))
  }
  html
}

# A user file with its own column names
set.seed(3)
n <- 400; age <- rnorm(n, 40, 8); base <- rnorm(n, 60, 10)
trt <- rbinom(n, 1, plogis(-3 + 0.05 * age))
own <- data.frame(test_score = 50 + 3 * trt + 0.2 * age + rnorm(n, 0, 5),
                  in_program = trt, age_years = age, baseline = base)
p_own <- write_csv(own, "own.csv")

testServer(app, {
  upload(session, p_own)
  check("detection reads a matching file as matching, not a time series",
        state$design == "matching")
  html <- send_rendered_roles(session, output)
  check("column map offers a control for every matching role",
        all(vapply(c("role_outcome", "role_treat", "role_covariates"),
                   grepl, logical(1), x = html, fixed = TRUE)))
  check("guess picks the binary column as the treatment marker",
        identical(input$role_treat, "in_program"))
  session$setInputs(caliper = "0.2", run = 1)
  check("a run on a file with its own column names produces a result",
        !is.null(state$result) && state$result$design == "matching")
  direct <- run_matching(own, input$role_outcome, "in_program", input$role_covariates, 0.2)
  check("the server estimate equals the engine called directly on the same columns",
        isTRUE(abs(state$result$att - direct$att) < 1e-10))
  check("the run remembers the columns it used for placebo and export",
        identical(state$runspec$treat, "in_program"))

  # The export must describe the result on screen, not whatever the chooser
  # shows after a later click.
  # The real download handler is called, so this tests what a user receives.
  session$setInputs(design = "rdd")
  code <- readLines(output$dl_code)
  check("export after switching design still describes the matched run",
        any(grepl("in_program", code, fixed = TRUE)) && !any(grepl("cutoff <-", code, fixed = TRUE)))
  report <- readLines(output$dl_report)
  check("the written summary names the design that was run",
        any(grepl("Design: Untreated control group, matched", report, fixed = TRUE)))
})

# Malformed files: each must produce a message, never end the session
tr <- make_training_sample()
cases <- list(
  "treatment coded 1 and 2" = transform(tr, enrolled = enrolled + 1L),
  "everyone treated" = transform(tr, enrolled = 1L),
  "outcome holds text" = transform(tr, assessment = paste0("v", assessment)),
  "three rows" = tr[1:3, ])
for (nm in names(cases)) {
  p <- write_csv(cases[[nm]], paste0(gsub(" ", "_", nm), ".csv"))
  survived <- tryCatch({
    testServer(app, {
      upload(session, p)
      session$setInputs(design = "matching")
      send_rendered_roles(session, output)
      session$setInputs(role_outcome = "assessment", role_treat = "enrolled",
                        role_covariates = c("tenure_years", "prior_score", "age", "remote"))
      session$setInputs(run = 1)
      alive(session)
      if (!is.null(state$result)) stop("a malformed file produced a result")
    })
    TRUE
  }, error = function(e) { cat("      ", conditionMessage(e), "\n"); FALSE })
  check(sprintf("malformed upload is refused cleanly: %s", nm), survived)
}

# The same column chosen for two roles is a mapping error, not a crash.
testServer(app, {
  upload(session, write_csv(make_cutoff_sample(), "cut.csv"))
  session$setInputs(design = "rdd", role_outcome = "gpa_next_year",
                    role_running = "gpa_next_year", cutoff = "60", run = 1)
  check("one column chosen for two roles is refused",
        is.null(state$result) && !session$isClosed())
})

# A cutoff outside the data would otherwise stop with an error inside lm.
testServer(app, {
  upload(session, write_csv(make_cutoff_sample(), "cut2.csv"))
  session$setInputs(design = "rdd")
  send_rendered_roles(session, output)
  session$setInputs(cutoff = "500", run = 1)
  check("a cutoff beyond the data is refused with a message",
        is.null(state$result) && !session$isClosed())
  session$setInputs(cutoff = "60", run = 2)
  check("the same session recovers and runs once the cutoff is fixed",
        !is.null(state$result) && abs(state$result$jump - 0.398) < 0.01)
  # Each design must be named for itself in the summary, not by a default.
  report <- readLines(output$dl_report)
  check("a discontinuity write up names its own design",
        any(grepl("Design: Regression discontinuity", report, fixed = TRUE)))
})

# Groups that never overlap pass validation but leave matching with no pairs.
# This reaches the guard around the estimators, so it is the case that shows the
# guard is still in place.
set.seed(4)
apart <- data.frame(y = rnorm(60), t = rep(0:1, each = 30),
                    z = c(rnorm(30, 0), rnorm(30, 10)), w = rnorm(60))
survived <- tryCatch({
  testServer(app, {
    upload(session, write_csv(apart, "apart.csv"))
    session$setInputs(design = "matching", role_outcome = "y", role_treat = "t",
                      role_covariates = c("z", "w"), caliper = "0.05", run = 1)
    alive(session)
    if (!is.null(state$result)) stop("a run with no matched pairs produced a result")
  })
  TRUE
}, error = function(e) { cat("      ", conditionMessage(e), "\n"); FALSE })
check("matching with no overlap is refused and the session survives", survived)

# A marker that changes within a unit gives the estimator nothing to object to:
# it returns a number for a comparison with no defined meaning. Only validation
# stands between that file and a wrong answer on screen.
flip <- make_policy_sample()
flip$adopts[flip$site_id == flip$site_id[1] & flip$month < 6] <- 0L
testServer(app, {
  upload(session, write_csv(flip, "flip.csv"))
  session$setInputs(design = "did", role_outcome = "wait_minutes", role_unit = "site_id",
                    role_time = "month", role_treat = "adopts", adopt = "13", run = 1)
  check("an adoption marker that changes within a unit gets no estimate",
        is.null(state$result) && !session$isClosed())
})

# A before and after file with its own adoption period
# The adoption period comes from the sidebar, so a file adopting at month 7
# must be estimated at month 7, not at the sample's month 13.
set.seed(11)
grid <- expand.grid(month = 1:16, clinic = sprintf("C%02d", 1:14))
grid$ever <- as.integer(grid$clinic %in% sprintf("C%02d", 1:6))
lvl <- setNames(rnorm(14, 40, 3), sprintf("C%02d", 1:14))
grid$wait <- lvl[grid$clinic] - 5 * grid$ever * (grid$month >= 7) + rnorm(nrow(grid), 0, 1.5)
testServer(app, {
  upload(session, write_csv(grid, "did7.csv"))
  check("detection reads a panel file as before and after", state$design == "did")
  send_rendered_roles(session, output)
  session$setInputs(adopt = "7", run = 1)
  check("a file adopting at period 7 is estimated near its planted effect",
        !is.null(state$result) && abs(state$result$did - (-5)) < 1)
  session$setInputs(placebo = 1)
  check("the placebo test runs on uploaded columns without ending the session",
        !session$isClosed())
})

# The bundled samples still give their advertised answers
testServer(app, {
  session$setInputs(data_source = "sample")
  want <- list(oneshot = c("mean", 68.1), prepost = c("est", 5.7),
               posttest_only = c("est", 5.75), matching = c("att", 4.36),
               did = c("did", -6.00), its = c("level", -18.5),
               rdd = c("jump", 0.398), iv = c("late", 7.79),
               synth = c("att", -5.53), staggered = c("att", 4.29),
               cits = c("level", -2.53))
  i <- 0
  for (d in names(want)) {
    i <- i + 1
    session$setInputs(design = d, run = i)
    got <- state$result[[want[[d]][1]]]
    check(sprintf("sample run for %s returns its known estimate", d),
          !is.null(got) && abs(got - as.numeric(want[[d]][2])) < 0.02)
  }
})


# A worked example chosen from the Start screen runs at once.
testServer(app, {
  session$setInputs(pick_sample = "synth:1")
  check("a worked example picked on the Start screen runs straight away",
        !is.null(state$result) && state$result$design == "synth")
  session$setInputs(pick_sample = "nonsense:2")
  check("an unknown example name is ignored", state$result$design == "synth" && !session$isClosed())
})

# Files in other formats, and the ones refused on purpose.
spss <- tempfile(fileext = ".sav")
lab <- make_training_sample()
lab$enrolled <- haven::labelled(lab$enrolled, c(no = 0, yes = 1))  # standards: allow, the function haven names it with
haven::write_sav(lab, spss)
testServer(app, {
  session$setInputs(data_source = "upload")
  session$setInputs(file = data.frame(name = "training.sav", size = file.size(spss),
                                      type = "", datapath = spss))
  check("an SPSS file with value labels is read and its design suggested",
        !is.null(state$upload) && state$design == "matching" && is.numeric(state$upload$enrolled))
})
rds <- tempfile(fileext = ".rds"); saveRDS(make_training_sample(), rds)
testServer(app, {
  session$setInputs(file = data.frame(name = "data.rds", size = file.size(rds), type = "", datapath = rds))
  check("an R data file is refused rather than opened",
        is.null(state$upload) && !session$isClosed())
})

# A header written as R code is read as a name, and nothing runs.
trap <- file.path(tmp, "SERVER_TRAP.txt")
hostile <- make_training_sample()
names(hostile)[names(hostile) == "age"] <- sprintf('file.create("%s")', trap)
testServer(app, {
  upload(session, write_csv(hostile, "hostile.csv"))
  send_rendered_roles(session, output)
  session$setInputs(role_outcome = "assessment", role_treat = "enrolled", caliper = "0.2", run = 1)
  check("a file whose header is code runs as ordinary data", !is.null(state$result))
  code <- readLines(output$dl_code)
  check("the exported script holds that header only as a quoted string",
        any(grepl("file.create(\\\"", code, fixed = TRUE)))
})
check("no header in an uploaded file was ever run", !file.exists(trap))

# Restating with no local model running is an answer, not an error.
testServer(app, {
  session$setInputs(pick_sample = "did:1")
  session$setInputs(restate = 1)
  check("restating with no model explains how to set one up",
        !session$isClosed() && isFALSE(model_text()$ok))
})


# Optional parts on a worked example: subgroups for matching, run in the
# same click as the main result.
testServer(app, {
  session$setInputs(data_source = "sample", design = "matching", opt_subgroup = "remote", run = 1)
  sg <- state$result$subgroups
  check("a subgroup chosen for a worked example is run with it",
        !is.null(sg) && nrow(sg$table) == 2 && !session$isClosed())
  check("the subgroup reading becomes a card",
        any(vapply(state$interp$cards, function(c) grepl("subgroup", c$title), logical(1))))
  session$setInputs(opt_subgroup = "person_id", run = 2)
  check("a subgroup column with hundreds of values is refused without ending the session",
        !session$isClosed())
})

# A fuzzy cutoff and trait adjustment through an upload.
cf <- make_cutoff_sample(); set.seed(4)
cf$took <- as.integer(runif(nrow(cf)) < ifelse(cf$entrance_score >= 60, 0.85, 0.15))
testServer(app, {
  upload(session, write_csv(cf, "fuzzy.csv"))
  session$setInputs(design = "rdd")
  send_rendered_roles(session, output)
  session$setInputs(cutoff = "60", opt_received = "took", run = 1)
  check("a fuzzy cutoff runs from an upload", isTRUE(state$result$fuzzy) && !session$isClosed())
})
po <- make_policy_sample(); set.seed(2)
sz <- setNames(rnorm(length(unique(po$site_id))), unique(po$site_id)); po$site_size <- sz[as.character(po$site_id)]
testServer(app, {
  upload(session, write_csv(po, "adjust.csv"))
  session$setInputs(design = "did")
  send_rendered_roles(session, output)
  session$setInputs(adopt = "13", opt_covariates = "site_size", run = 1)
  check("trait adjustment runs from an upload", isTRUE(state$result$adjusted) && !session$isClosed())
})

# Formatted reports from figures the page would send.
png1 <- tempfile(fileext = ".png"); grDevices::png(png1, 400, 240); graphics::par(mar = c(2, 2, 1, 1)); plot(1:10); grDevices::dev.off()
b64 <- paste0("data:image/png;base64,", gsub("[[:space:]]", "", jsonlite::base64_enc(readBin(png1, "raw", file.size(png1)))))
testServer(app, {
  session$setInputs(pick_sample = "cits:1")
  session$setInputs(report_request = list(fmt = "html", figs = list(list(title = "A figure", note = "A note", png = b64))))
  html <- paste(readLines(output$dl_report_html, warn = FALSE), collapse = "")
  check("the HTML report is built from the result on screen",
        grepl("comparison series", html) && grepl("data:image/png;base64,", html, fixed = TRUE))
  session$setInputs(report_request = list(fmt = "docx", figs = list(list(title = "A figure", note = "A note", png = b64))))
  parts <- utils::unzip(output$dl_report_docx, list = TRUE)$Name
  check("the Word report is built with its figure", "word/media/figure1.png" %in% parts)
  session$setInputs(report_request = list(fmt = "exe", figs = list()))
  check("an unknown report format is ignored", !session$isClosed())
})

# Planning follows its inputs and can be checked by simulation.
testServer(app, {
  session$setInputs(plan_design = "did", plan_effect = "0.4", plan_target = "0.8",
                    plan_n = "40", plan_share = "0.5", plan_pre = "6", plan_post = "6", plan_rho = "0.5")
  pl <- plan_now()
  check("the plan reads its inputs", pl$design == "did" && pl$inputs$n == 40 && pl$effect == 0.4)
  session$setInputs(plan_n = "100000000")
  check("a planned size beyond the limit is held to it", plan_now()$inputs$n == 1e5)
  session$setInputs(plan_design = "not-a-design")
  check("an unknown design falls back to the first", plan_now()$design == "matching")
  session$setInputs(plan_design = "posttest_only", plan_n = "120", plan_share = "0.5", plan_effect = "0.5")
  session$setInputs(plan_simulate = 1)
  check("the simulation check reports a power", is.finite(plan_sim()$power))
})

# The check that the file control sits in the static page lives in the live
# boot in run_tests.R, which reads the page as a browser receives it.

cat(sprintf("\nServer: %d failures\n", fails))
if (fails > 0) quit(status = 1)
