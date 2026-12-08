# test_sweeps.R
# The writing rules, enforced as a build gate. The house standards (no em or
# en dashes, no contractions, no blocked words, American spelling) come from
# house-standards/, the copy every app carries, with Causality's settings in
# standards.config.json. They are applied to every source and document and to
# the prose the interpretation engine assembles at run time, which matters
# most, because a sentence built at run time is the one a reviewer reads.

fails <- 0

report <- function(label, hits) {
  if (length(hits) > 0) {
    fails <<- fails + length(hits)
    cat(sprintf("FAIL  %s:\n", label))
    for (h in hits) cat("      ", h, "\n")
  } else {
    cat(sprintf("ok    %s\n", label))
  }
}

# Runs the shared standards and returns its findings, one per line.
house_standards <- function(root = ".", config = NULL) {
  args <- c("house-standards/standards.py", "--root", root)
  if (!is.null(config)) args <- c(args, "--config", config)
  out <- suppressWarnings(system2("python3", args, stdout = TRUE, stderr = TRUE))
  status <- attr(out, "status")
  if (!is.null(status) && status > 1) return(c("house-standards runner failed", out))
  out[!grepl("^[0-9]+ findings$", out)]
}

report("house writing standards in every file", house_standards())

src_files <- c("app.R", list.files("R", pattern = "[.]R$", full.names = TRUE),
               "www/plots.js", "www/notation.js", "www/guide.js", "www/app.css")

# Comment density, per source file, held to the ten to twenty five
# percent range CONTRIBUTING sets. A comment line counts only if it carries
#      words: a rule of dashes that frames a section explains nothing.
density_hits <- character(0)
# Files that are mostly words a reader sees, the Help text, the Start screen,
# and the data guide, explain themselves, and a constants file of a few
# lines has no meaningful share either way, so neither is held to the range.
content_files <- c("R/help.R", "R/modals.R", "R/start.R")
for (f in setdiff(src_files, c("www/app.css", content_files))) {
  lines <- readLines(f, warn = FALSE)
  body <- lines[nzchar(trimws(lines))]
  # Inside an R file a comment can also be a line of the browser code app.R
  # embeds, or a line of the script export.R writes out for the reader.
  pat <- if (grepl("[.]R$", f)) "^\\s*(#|//|\"#)" else "^\\s*(//|/[*]|[*])"
  is_comment <- grepl(pat, body)
  wordy <- is_comment & grepl("[A-Za-z]{2,}", body)
  # The license notice is required boilerplate, not explanation.
  wordy <- wordy & !grepl("Required Notice|PolyForm Noncommercial", body)
  if (sum(!is_comment) < 25) next
  share <- sum(wordy) / sum(!is_comment | wordy)
  if (share < 0.10 || share > 0.25)
    density_hits <- c(density_hits, sprintf("%s at %.0f percent", f, 100 * share))
}
report("comment density between ten and twenty five percent", density_hits)

# Runtime prose. Assemble every interpretation string the engine can
# produce and sweep those too, since they never sit in a source line.
suppressMessages({
  library(dplyr)
  for (f in c("R/info.R", "R/causal_math.R", "R/panel_designs.R", "R/evidence.R", "R/samples.R",
              "R/interpret.R", "R/cits.R", "R/roles.R", "R/subgroups.R", "R/power.R")) source(f)
})
po_tr <- make_policy_sample()
local({ set.seed(2); s <- unique(po_tr$site_id); v <- setNames(rnorm(length(s)), s)
        po_tr$site_size <<- v[as.character(po_tr$site_id)] })
cut_f <- make_cutoff_sample()
cut_f$took <- as.integer(stats::runif(nrow(cut_f)) < ifelse(cut_f$entrance_score >= 60, 0.85, 0.15))
results <- list(
  run_matching(make_training_sample(), "assessment", "enrolled",
               c("tenure_years", "prior_score", "age", "remote")),
  run_did(make_policy_sample(), "wait_minutes", "site_id", "month", "adopts",
          adopt_time = 13, reps = 199),
  run_its(make_series_sample(), "daily_visits", "week", 27),
  run_rdd(make_cutoff_sample(), "gpa_next_year", "entrance_score", 60),
  run_iv(make_instrument_sample(), "earnings", "enrolled", "distance_miles"),
  run_synth(make_synth_sample(), "resp_visits", "county", "quarter", "ban", 25),
  run_staggered(make_staggered_sample(), "math_score", "school", "year", "first_year", reps = 99),
  run_oneshot(make_onegroup_sample(), "wellbeing"),
  run_prepost(make_beforeafter1_sample(), "score_before", "score_after"),
  run_posttest_only(make_twogroup_sample(), "confidence", "attended"),
  run_cits(make_cits_sample(), "readmit_rate", "month", "calls_program", 25),
  run_did(po_tr, "wait_minutes", "site_id", "month", "adopts", adopt_time = 13, reps = 99,
          covariates = "site_size"),
  run_rdd(cut_f, "gpa_next_year", "entrance_score", 60, received_col = "took"),
  run_iv(make_instrument_sample(), "earnings", "enrolled", "distance_miles"))
sg_tr <- make_training_sample()
sg <- run_subgroups("matching", sg_tr, list(outcome = "assessment", treat = "enrolled",
  covariates = c("tenure_years", "prior_score", "age"), caliper = 0.2), "remote")
plan_prose <- unlist(lapply(names(PLAN_INPUTS), function(d) {
  p <- lapply(PLAN_INPUTS[[d]], function(z) z[[2]])
  c(vapply(PLAN_INPUTS[[d]], function(z) paste(z[[1]], z[[5]]), character(1)),
    plan_note(d, p))
}))
runtime_prose <- unlist(lapply(results, function(r) {
  x <- get(paste0("interpret_", r$design))(r)
  c(x$headline, vapply(x$cards, function(c) c$body, character(1)), x$caveats,
    naive_contrast(r)$line, identification_check(r)$message,
    evidence_line(evidence_for(r)))
}))
runtime_prose <- c(runtime_prose, subgroup_words(sg), plan_prose,
                   vapply(OPTIONAL_ROLES, paste, character(1), collapse = " "))
# The runtime prose goes through the same shared standards, written to a
# temporary folder with a config that reads it and keeps the method name
# exempt, as the project config does.
prose_dir <- tempfile("runtime-prose")
dir.create(prose_dir)
writeLines(runtime_prose, file.path(prose_dir, "runtime.txt"))
writeLines('{"extensions": [".txt"], "allowed_terms": ["instrumental variable", "doubly robust"]}',
           file.path(prose_dir, "config.json"))
report("house writing standards in runtime prose",
       house_standards(prose_dir, file.path(prose_dir, "config.json")))

cat(sprintf("\nSweeps: %d failures\n", fails))
if (fails > 0) quit(status = 1)
