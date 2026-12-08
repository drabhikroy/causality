# dom_fixture.R
# Prints, as one JSON object, what the browser suite needs from the R side:
# the design finder tree, the Show me parts, and the figure payload for every
# design run on its worked example. The browser suite then drives the real
# browser code against the real payloads, rather than against hand written
# stand ins that could drift from what the server sends.
suppressMessages({
  library(shiny); library(dplyr); library(tidyr); library(purrr); library(jsonlite)
  for (f in c("R/info.R", "R/causal_math.R", "R/panel_designs.R", "R/evidence.R", "R/samples.R",
              "R/interpret.R", "R/roles.R", "R/show_me.R", "R/start.R", "R/cits.R",
              "R/subgroups.R", "R/power.R")) source(f)
})
make <- list(oneshot = make_onegroup_sample, prepost = make_beforeafter1_sample,
             posttest_only = make_twogroup_sample, matching = make_training_sample,
             did = make_policy_sample, its = make_series_sample, rdd = make_cutoff_sample,
             iv = make_instrument_sample, synth = make_synth_sample,
             staggered = make_staggered_sample, cits = make_cits_sample)
spec_key <- DESIGNS_SPEC_KEY
wires <- lapply(names(make), function(k) {
  s <- sample_specs[[spec_key[[k]]]]
  df <- make[[k]]()
  res <- switch(k,
    oneshot = run_oneshot(df, s$outcome), prepost = run_prepost(df, s$pre, s$post),
    posttest_only = run_posttest_only(df, s$outcome, s$treat),
    matching = run_matching(df, s$outcome, s$treat, s$covariates),
    did = run_did(df, s$outcome, s$unit, s$time, s$treat, s$adopt, reps = 49),
    its = run_its(df, s$outcome, s$time, s$intervention),
    rdd = run_rdd(df, s$outcome, s$running, s$cutoff),
    iv = run_iv(df, s$outcome, s$treat, s$instrument),
    synth = run_synth(df, s$outcome, s$unit, s$time, s$treat, s$adopt),
    staggered = run_staggered(df, s$outcome, s$unit, s$time, s$first, reps = 49),
    cits = run_cits(df, s$outcome, s$time, s$treat, s$intervention))
  get(paste0("wire_", k))(res)
})
names(wires) <- names(make)
names_map <- lapply(names(make), function(k) k); names(names_map) <- names(make)
parts <- lapply(SHOW_ME_PARTS, function(p) list(label = p$label,
  tab = if (is.na(p$view)) NULL else p$view, selector = p$selector, text = p$text,
  press = isTRUE(p$press)))
# A subgroup payload and a fuzzy cutoff payload, so their figures are drawn
# from real output too.
sg <- run_subgroups("matching", make_training_sample(), list(outcome = "assessment",
  treat = "enrolled", covariates = c("tenure_years", "prior_score", "age"), caliper = 0.2), "remote")
wires$matching$subgroups <- wire_subgroups(sg)
cf <- make_cutoff_sample(); set.seed(4)
cf$took <- as.integer(runif(nrow(cf)) < ifelse(cf$entrance_score >= 60, 0.85, 0.15))
wires$rdd_fuzzy <- wire_rdd(run_rdd(cf, "gpa_next_year", "entrance_score", 60, received_col = "took"))
pl <- plan_summary("did", lapply(PLAN_INPUTS$did, function(z) z[[2]]), 0.3)
cat(toJSON(list(plan = wire_plan(pl), finder = list(tree = FINDER, reasons = FINDER_REASONS, names = names_map),
                parts = parts, wires = wires), auto_unbox = TRUE, null = "null", digits = NA))
