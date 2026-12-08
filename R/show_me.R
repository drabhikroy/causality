# Required Notice: Copyright Abhik Roy
# PolyForm Noncommercial License 1.0.0. See LICENSE.md.

# show_me.R
# Show me: a short guided walk through the parts of the app that a Help
# answer is about. Each step dims the window and closes a clear oval on one
# part, ringed in blue, while a pointer glides there and a card says what the
# part does, with Back, Next, and Done.
#
# The parts are named here once, with the view each one lives on, how to
# find it on screen, and one sentence about it. Help points at a part by its
# key and the browser reads the same list, so a Help answer and the walk it
# offers can never describe the same control in two ways. The walk itself
# lives in www/guide.js and the end of www/app.css.

SHOW_ME_PARTS <- list(
  ways = list(
    label = "Three ways in", view = "start", selector = ".ways", press = FALSE,
    text = "Start here. Try a worked example, bring your own file, or answer a few questions and let the app suggest a design."),
  examples = list(
    label = "Worked examples", view = "start", selector = "#way-examples", press = TRUE,
    text = "Each example has an effect built in at a known size, so you can watch a design recover it before trusting it with your own data."),
  finder = list(
    label = "Design finder", view = "start", selector = "#way-finder", press = TRUE,
    text = "A few plain questions about how your study was run, and the design that fits it."),
  source = list(
    label = "Data", view = "analyze", selector = "#side-data", press = FALSE,
    text = "Switch between your own file and the built in example for the current design. Excel, SPSS, Stata, CSV, and tab separated files all work."),
  design = list(
    label = "Study design", view = "analyze", selector = "#side-design", press = FALSE,
    text = "The design in force, in the notation of Shadish, Cook, and Campbell. Change opens every design, grouped the way the book groups them."),
  columns = list(
    label = "Columns", view = "analyze", selector = "#column_map", press = FALSE,
    text = "After a file loads, say which column plays each part. The app starts from a guess, and every choice can be changed."),
  settings_side = list(
    label = "Design settings", view = "analyze", selector = "#design_controls", press = FALSE,
    text = "Only the settings this design needs, such as the adoption period or the cutoff, starting from a sensible value."),
  run = list(
    label = "Run the analysis", view = "analyze", selector = "#run", press = TRUE,
    text = "Nothing is computed until this is pressed, and the result replaces the reading on the right."),
  check = list(
    label = "The identification check", view = "analyze", selector = ".ident-banner", press = FALSE,
    text = "The one assumption the design leans on hardest, tested and shown beside the estimate, so a number never appears without it."),
  contrast = list(
    label = "Two numbers", view = "analyze", selector = ".contrast-row", press = FALSE,
    text = "The plain comparison, crossed out, beside the design's estimate. The distance between them is what the design corrected."),
  evidence = list(
    label = "Strength of evidence", view = "analyze", selector = ".evidence", press = FALSE,
    text = "The size of the effect in standard deviations, a Bayes factor for an effect against none, and a credible range. No p values."),
  figures = list(
    label = "Figures", view = "analyze", selector = ".plot-wrap", press = FALSE,
    text = "Each figure can be saved as an SVG for editing or a PNG for a slide, with the buttons at its top right."),
  exports = list(
    label = "Save this result", view = "analyze", selector = ".save-bar", press = FALSE,
    text = "A Word or HTML report with every figure, a plain text summary, or an R script that reruns the analysis with no need for this app."),
  models = list(
    label = "Local models", view = NA, selector = "#open_models", press = TRUE,
    text = "Sets up an optional model on this computer that can put a result into plainer words. Nothing leaves the machine."),
  settings = list(
    label = "Settings", view = NA, selector = "#open_settings", press = TRUE,
    text = "Light and dark modes and five color settings, including settings for color vision differences.")
)

# The list as the browser reads it, set on the window before any other
# script runs. toJSON escapes every string, and a closing script tag inside
# the JSON is broken up the way JSON allows, so no sentence can end the
# script early.
show_me_script <- function(parts = SHOW_ME_PARTS) {
  wire <- lapply(parts, function(part) {
    list(label = part$label, tab = if (is.na(part$view)) NULL else part$view,
         selector = part$selector, text = part$text, press = isTRUE(part$press))
  })
  json <- jsonlite::toJSON(wire, auto_unbox = TRUE, null = "null")
  json <- gsub("</", "<\\/", json, fixed = TRUE)
  tags$script(HTML(paste0("window.CAUSALITY_SHOW_ME = ", json, ";")))
}

# One button that walks through the parts a Help answer is about, with what
# it covers written beside it, so a reader knows what the press will do. An
# unknown key stops the app at start rather than giving a dead button.
show_me_button <- function(keys) {
  missing <- setdiff(keys, names(SHOW_ME_PARTS))
  if (length(missing)) stop("Show me has no part named ", paste(missing, collapse = ", "))
  labels <- vapply(SHOW_ME_PARTS[keys], `[[`, "", "label")
  parts <- if (length(labels) > 1) {
    paste0(length(labels), " steps: ", paste(labels, collapse = ", "))
  } else labels
  div(class = "show-me",
    tags$button(type = "button", class = "show-me-link",
      `data-show-me` = paste(keys, collapse = " "),
      tags$span(class = "show-me-dot", `aria-hidden` = "true"), "Show me"),
    tags$span(class = "show-me-parts", parts))
}
