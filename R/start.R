# Required Notice: Copyright Abhik Roy
# PolyForm Noncommercial License 1.0.0. See LICENSE.md.

# start.R
# The screen the app opens on, and the design finder it offers.
#
# The opening screen asks one thing of a new reader: pick a way in. A worked
# example shows the app at work against a known answer, a file of their own
# goes straight to the analysis, and the finder helps someone who is not yet
# sure which design they have. Everything else waits until it is needed.

# Small line icons for the three ways in, drawn with the current text color
# so they follow every theme and palette.
start_icon <- function(which) {
  path <- switch(which,
    example = '<path d="M4 19h16M7 16V9M12 16V5M17 16v-4" />',
    file = '<path d="M6 3h8l4 4v14H6z" /><path d="M14 3v4h4M9 13h6M9 17h6" />',
    finder = '<circle cx="11" cy="11" r="6" /><path d="M20 20l-4.5-4.5M9 11h4M11 9v4" />')
  HTML(sprintf('<svg viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="1.8" stroke-linecap="round" stroke-linejoin="round" aria-hidden="true">%s</svg>', path))
}

start_view <- function(designs) {
  sample_order <- c("matching", "did", "staggered", "synth", "its", "cits", "rdd", "iv",
                    "posttest_only", "prepost", "oneshot")
  div(class = "start",
    div(class = "start-hero",
      div(class = "start-eyebrow", "Causal answers without random assignment"),
      h1(class = "start-title", "Did the program make the difference?"),
      tags$p(class = "start-lede",
        "Causality runs the quasi-experimental designs evaluators rely on, tests the assumption each one rests on, and tells you in plain words what your data can and cannot show."),
      div(class = "notation-host start-notation", `data-notation` = "matching")),

    div(class = "ways",
      tags$button(type = "button", class = "way", id = "way-examples",
        onclick = "Causality.toggleSamples()",
        span(class = "way-icon", start_icon("example")),
        span(class = "way-title", "Try a worked example"),
        span(class = "way-text", "Eleven small studies, each with an effect built in at a known size. See a design recover it."),
        span(class = "way-go", "Choose an example")),
      tags$button(type = "button", class = "way", id = "way-file",
        onclick = "Causality.startWithFile()",
        span(class = "way-icon", start_icon("file")),
        span(class = "way-title", "Use my own data"),
        span(class = "way-text", "CSV, Excel, SPSS, Stata, or SAS. The app reads the columns and suggests a design."),
        span(class = "way-go", "Choose a file")),
      tags$button(type = "button", class = "way", id = "way-finder",
        onclick = "Causality.openFinder()",
        span(class = "way-icon", start_icon("finder")),
        span(class = "way-title", "Help me choose a design"),
        span(class = "way-text", "A few plain questions about how your study was run, and the design that fits it."),
        span(class = "way-go", "Start the questions"))),

    tags$p(class = "start-plan",
      "Planning a study that has not run yet? ",
      tags$a(href = "#", onclick = "Causality.showView('plan'); return false;",
             "Work out how many units it needs.")),

    div(id = "start-samples", class = "start-samples",
      div(class = "section-label", "Worked examples"),
      div(class = "sample-grid",
        lapply(sample_order, function(key) {
          spec <- sample_specs[[designs[[key]]$spec]]
          tags$button(type = "button", class = "sample-pick",
            onclick = sprintf("Causality.pickSample('%s')", key),
            span(class = "sp-name", spec$label),
            span(class = "sp-design", designs[[key]]$name))
        }))),

    div(class = "section-label", "How a run goes"),
    div(class = "steps-strip",
      div(class = "step-item", span(class = "step-num", "1"),
        div(h3("Bring the data"), tags$p("One row per observation. Say which column is the outcome, which marks the program, and so on."))),
      div(class = "step-item", span(class = "step-num", "2"),
        div(h3("Check the design"), tags$p("Each design is shown in the notation of Shadish, Cook, and Campbell, with the assumption it needs."))),
      div(class = "step-item", span(class = "step-num", "3"),
        div(h3("Read the answer"), tags$p("The estimate beside the plain comparison, the strength of evidence, and the caveats an analyst would attach.")))),
    tags$p(class = "start-foot",
      "Everything runs on this computer. Nothing is uploaded, and every number comes from readable R code."))
}

# The design finder, as data the browser walks through. Each question has
# answers that lead to another question or to a design, with the reason the
# design fits. Keeping the tree here, beside the design list, means a new
# design is added to the finder in the same file review as everything else.
FINDER <- list(
  start = list(
    q = "Is there a group that did not get the program?",
    help = "A comparison group can be people, sites, or places that went without it.",
    a = list(
      list(label = "Yes, some did not get it", go = "how"),
      list(label = "No, everyone I measured got it", go = "pre_one"))),
  pre_one = list(
    q = "Did you measure the outcome before the program started?",
    help = "A before measure is the only thing that can stand in for a comparison group here.",
    a = list(
      list(label = "Yes, many times over a long stretch", note = "A series of readings, such as weekly counts", go = "series_compare"),
      list(label = "Yes, once before and once after", go = "prepost"),
      list(label = "No, only after", go = "oneshot"))),
  series_compare = list(
    q = "Is there a similar series that did not get the program?",
    help = "Another hospital, school, or region measured the same way over the same stretch, which felt the same outside events.",
    a = list(
      list(label = "Yes, a comparison series", go = "cits"),
      list(label = "No, only the one series", go = "its"))),
  how = list(
    q = "How was it decided who got the program?",
    help = "This is the question that matters most. A design works by copying how assignment happened.",
    a = list(
      list(label = "A score crossed a cutoff", note = "Such as a test score, an income line, or an age limit", go = "rdd"),
      list(label = "Something outside their control nudged who took part", note = "Such as distance, a lottery, or an offer that some received", go = "iv"),
      list(label = "People or places chose, or were chosen some other way", go = "when"))),
  when = list(
    q = "Did you measure the outcome before the program started?",
    help = "Without a before measure, nothing can show the groups started alike.",
    a = list(
      list(label = "Yes", go = "shape"),
      list(label = "No, only after", go = "posttest_only"))),
  shape = list(
    q = "Which of these sounds like your study?",
    help = "Pick the closest. You can change the design later.",
    a = list(
      list(label = "Individual people, with background traits recorded", note = "Such as staff who chose a course", go = "matching"),
      list(label = "Several units, all starting at the same time, followed over time", note = "Such as clinics that adopted a policy in one month", go = "did"),
      list(label = "Several units, starting at different times", note = "Such as schools adopting in waves", go = "staggered"),
      list(label = "One unit that adopted, and many that did not", note = "Such as one county, followed for years", go = "synth")))
)

FINDER_REASONS <- list(
  oneshot = "With no comparison group and no before measure, no design can identify an effect. The app will report the average and say what is missing, which is still worth seeing.",
  prepost = "One group measured before and after shows the change, but cannot separate the program from ordinary growth or other events. The app reports the change and names those rivals.",
  its = "A long series lets the earlier trend stand in for what would have happened, and the change at the interruption is the estimate.",
  cits = "The comparison series shows what the shared outside events did at the interruption, so the change in the treated series beyond it is the estimate.",
  rdd = "When a cutoff decides who gets the program, people just either side are alike but for the program, so the jump at the line is the effect.",
  iv = "Something that nudges take up but has no other path to the outcome lets the app use only the part of take up it explains, setting aside the self selected rest.",
  posttest_only = "Two groups measured only after can be compared, but selection cannot be ruled out. The app reports the gap with that stated.",
  matching = "Pairing each person who got the program with a similar person who did not removes differences on the traits you recorded.",
  did = "Comparing the change over time in adopting units against units that never adopted removes fixed differences between them.",
  staggered = "When adoption comes in waves, each wave is compared only with units not yet treated, which avoids the bias an ordinary regression has here.",
  synth = "A weighted blend of untreated units, built to track the treated one before adoption, stands in for what it would have done afterward."
)

finder_script <- function(designs) {
  names_map <- lapply(designs, function(d) d$name)
  json <- jsonlite::toJSON(list(tree = FINDER, reasons = FINDER_REASONS, names = names_map),
                           auto_unbox = TRUE)
  json <- gsub("</", "<\\/", json, fixed = TRUE)
  tags$script(HTML(paste0("window.CAUSALITY_FINDER = ", json, ";")))
}
