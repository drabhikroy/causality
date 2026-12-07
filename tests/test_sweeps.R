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

src_files <- c("app.R", "R/causal_math.R", "R/samples.R", "R/interpret.R", "R/refute.R",
               "R/export.R", "R/modals.R", "R/roles.R",
               "www/plots.js", "www/notation.js",
               "www/app.css")

# ---- Comment density, per source file, held to the ten to twenty five
#      percent range CONTRIBUTING sets. A comment line counts only if it carries
#      words: a rule of dashes that frames a section explains nothing. ----
density_hits <- character(0)
for (f in setdiff(src_files, "www/app.css")) {
  lines <- readLines(f, warn = FALSE)
  body <- lines[nzchar(trimws(lines))]
  pat <- if (grepl("[.]R$", f)) "^\\s*#" else "^\\s*(//|/[*]|[*])"
  is_comment <- grepl(pat, body)
  wordy <- is_comment & grepl("[A-Za-z]{2,}", body)
  # The license notice is required boilerplate, not explanation.
  wordy <- wordy & !grepl("Required Notice|PolyForm Noncommercial", body)
  share <- sum(wordy) / sum(!is_comment | wordy)
  if (share < 0.10 || share > 0.25)
    density_hits <- c(density_hits, sprintf("%s at %.0f percent", f, 100 * share))
}
report("comment density between ten and twenty five percent", density_hits)

# ---- Runtime prose. Assemble every interpretation string the engine can
#      produce and sweep those too, since they never sit in a source line. ----
suppressMessages({
  library(dplyr)
  source("R/causal_math.R"); source("R/samples.R"); source("R/interpret.R")
})
tr <- make_training_sample()
mres <- run_matching(tr, "assessment", "enrolled",
                     c("tenure_years", "prior_score", "age", "remote"))
po <- make_policy_sample()
dres <- run_did(po, "wait_minutes", "site_id", "month", "adopts",
                adopt_time = 13, reps = 199)
ires <- run_its(make_series_sample(), "daily_visits", "week", 27)
rres <- run_rdd(make_cutoff_sample(), "gpa_next_year", "entrance_score", 60)
vres <- run_iv(make_instrument_sample(), "earnings", "enrolled", "distance_miles")
im <- interpret_matching(mres); id <- interpret_did(dres)
ii <- interpret_its(ires); ir <- interpret_rdd(rres); iv <- interpret_iv(vres)
gather <- function(x) c(x$headline, vapply(x$cards, function(c) c$body, character(1)), x$caveats)
runtime_prose <- c(
  gather(im), gather(id), gather(ii), gather(ir), gather(iv),
  naive_contrast(mres)$line, naive_contrast(dres)$line,
  naive_contrast(ires)$line, naive_contrast(rres)$line, naive_contrast(vres)$line,
  identification_check(mres)$message, identification_check(dres)$message,
  identification_check(vres)$message
)
# The runtime prose goes through the same shared standards, written to a
# temporary folder with a config that reads it and keeps the method name
# exempt, as the project config does.
prose_dir <- tempfile("runtime-prose")
dir.create(prose_dir)
writeLines(runtime_prose, file.path(prose_dir, "runtime.txt"))
writeLines('{"extensions": [".txt"], "allowed_terms": ["instrumental variable"]}',
           file.path(prose_dir, "config.json"))
report("house writing standards in runtime prose",
       house_standards(prose_dir, file.path(prose_dir, "config.json")))

cat(sprintf("\nSweeps: %d failures\n", fails))
if (fails > 0) quit(status = 1)
