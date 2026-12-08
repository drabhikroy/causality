# Required Notice: Copyright Abhik Roy
# PolyForm Noncommercial License 1.0.0. See LICENSE.md.

# modals.R
# Two dialogs that are mostly words: the placebo result and the data format
# guide. They carry very little logic, so they sit apart from the interface
# and the server to keep both readable.

# The placebo result, read plainly. The share is the fraction of reshuffled
# runs whose effect matched or beat the real one. It is a rank, not a test
# with a cut point, so the reading describes where the real effect falls
# among the placebos rather than declaring it significant.
placebo_modal <- function(p, design) {
  beaten <- 1 - p$pseudo_p
  verdict <- if (p$pseudo_p <= 0.05) {
    "The real effect stands clear of the placebo spread. Reshuffled assignments almost never produce an effect this large, which is what a sound design should show."
  } else if (p$pseudo_p <= 0.15) {
    "The real effect is larger than most placebo runs, but not by a wide margin. Read it with some caution."
  } else {
    "The real effect sits within the range that reshuffled assignments produce by chance. That is a warning: the design may be picking up noise rather than an effect."
  }
  modalDialog(
    title = NULL, easyClose = TRUE, size = "l", footer = modalButton("Close"),
    h2("Placebo test"),
    tags$p(class = "modal-lede",
      sprintf("Assignment was reshuffled %d times and the design run again on each, building a spread of effects that carry no real signal.", p$n_runs)),
    div(class = "stat-strip",
      div(class = "stat-num", paste0(round(100 * beaten), "%")),
      div(class = "stat-lbl",
        "of placebo runs gave a smaller effect than the real one. Higher is better: it means the real effect is hard to reproduce by chance.")),
    tags$p(sprintf("Real effect: %s. Placebo effects centered at %s with a spread of %s.",
                   fmt_signed(p$real), fmt_signed(p$placebo_mean), fmt_num(p$placebo_sd, 2))),
    tags$p(verdict))
}

# The data guide is concrete on purpose: a schema table with a worked example
# row for each design, plus downloadable templates, because an abstract column
# list leaves a first time reader guessing at the exact shape.
guide_modal <- function(design) {
  modalDialog(
    title = NULL, easyClose = TRUE, size = "l",
    footer = modalButton("Close"),
    div(class = "modal-card",
      h2("How to format your data"),
      tags$p(class = "read-sub",
        "Causality reads a CSV, tab separated, Excel, SPSS, Stata, or SAS file: one row per observation, a header row of column names, and no merged cells or summary rows. Which columns it needs depends on the design. Column names can be anything: the names below are examples, and after a file is loaded the sidebar asks which column plays each part."),

      h3("One group, measured once after"),
      tags$p("The simplest file there is: one outcome column, one row per person. This design identifies no effect, so the app reports the average and says so."),
      tags$table(class = "schema-table",
        tags$thead(tags$tr(tags$th("column"), tags$th("meaning"), tags$th("example"))),
        tags$tbody(
          tags$tr(tags$td(span(class = "schema-req", "wellbeing")), tags$td("the outcome"), tags$td("71.2")))),

      h3("One group, before and after"),
      tags$p("Two columns holding the same measure at two times, one row per person. The change is reported, its cause left open."),
      tags$table(class = "schema-table",
        tags$thead(tags$tr(tags$th("column"), tags$th("meaning"), tags$th("example"))),
        tags$tbody(
          tags$tr(tags$td(span(class = "schema-req", "score_before")), tags$td("the earlier measure"), tags$td("61.0")),
          tags$tr(tags$td(span(class = "schema-req", "score_after")), tags$td("the later measure"), tags$td("67.5")))),

      h3("Two groups, measured only after"),
      tags$p("An outcome and a marker for who received the program. With no pretest the groups cannot be shown comparable, so the gap is reported with that stated."),
      tags$table(class = "schema-table",
        tags$thead(tags$tr(tags$th("column"), tags$th("meaning"), tags$th("example"))),
        tags$tbody(
          tags$tr(tags$td(span(class = "schema-req", "confidence")), tags$td("the outcome"), tags$td("66.4")),
          tags$tr(tags$td(span(class = "schema-req", "attended")), tags$td("1 if in the program, else 0"), tags$td("1")))),

      h3("Matched comparison"),
      tags$p("One row per person. You need an outcome, a column marking who received the program as 1 and who did not as 0, and one or more background traits to match on. Every other numeric column starts out ticked as a trait to match on, and any of them can be unticked."),
      tags$table(class = "schema-table",
        tags$thead(tags$tr(tags$th("column"), tags$th("meaning"), tags$th("example"))),
        tags$tbody(
          tags$tr(tags$td(span(class = "schema-req", "assessment")), tags$td("the outcome"), tags$td("74")),
          tags$tr(tags$td(span(class = "schema-req", "enrolled")), tags$td("1 if served, else 0"), tags$td("1")),
          tags$tr(tags$td("tenure_years"), tags$td("a trait to match on"), tags$td("6.2")),
          tags$tr(tags$td("prior_score"), tags$td("a trait to match on"), tags$td("68")))),
      downloadButton("dl_template_matching", "Download a matching template CSV", class = "hbtn"),

      h3("Untreated control group over time"),
      tags$p("One row per unit per time period. You need an outcome, a unit id, a time column, and a column marking which units ever adopt the change as 1 and which never do as 0. The same unit appears on many rows, once per period. The period when adoption began is set in the sidebar."),
      tags$table(class = "schema-table",
        tags$thead(tags$tr(tags$th("column"), tags$th("meaning"), tags$th("example"))),
        tags$tbody(
          tags$tr(tags$td(span(class = "schema-req", "wait_minutes")), tags$td("the outcome"), tags$td("39.1")),
          tags$tr(tags$td(span(class = "schema-req", "site_id")), tags$td("the unit id"), tags$td("Clinic 03")),
          tags$tr(tags$td(span(class = "schema-req", "month")), tags$td("the time period"), tags$td("14")),
          tags$tr(tags$td(span(class = "schema-req", "adopts")), tags$td("1 if the unit ever adopts, else 0"), tags$td("1")))),
      downloadButton("dl_template_did", "Download a before and after template CSV", class = "hbtn"),

      h3("Interrupted time series"),
      tags$p("One row per period, for a single series. You need an outcome and a time column. The interruption period is set in the sidebar, not in the file."),
      tags$table(class = "schema-table",
        tags$thead(tags$tr(tags$th("column"), tags$th("meaning"), tags$th("example"))),
        tags$tbody(
          tags$tr(tags$td(span(class = "schema-req", "daily_visits")), tags$td("the outcome"), tags$td("221.4")),
          tags$tr(tags$td(span(class = "schema-req", "week")), tags$td("the time period"), tags$td("27")))),

      h3("Interrupted time series with a comparison series"),
      tags$p("One row per series and period: the treated series and a comparison series stacked in one file. You need an outcome, a time column, and a marker that is 1 on the treated series and 0 on the comparison. Several units on either side are averaged into that side's series. The interruption period is set in the sidebar."),
      tags$table(class = "schema-table",
        tags$thead(tags$tr(tags$th("column"), tags$th("meaning"), tags$th("example"))),
        tags$tbody(
          tags$tr(tags$td(span(class = "schema-req", "readmit_rate")), tags$td("the outcome"), tags$td("17.4")),
          tags$tr(tags$td(span(class = "schema-req", "month")), tags$td("the time period"), tags$td("25")),
          tags$tr(tags$td(span(class = "schema-req", "calls_program")), tags$td("1 on the treated series, 0 on the comparison"), tags$td("1")))),

      h3("Regression discontinuity"),
      tags$p("One row per person. You need an outcome and a running variable, the score that decides who receives the program. The cutoff is set in the sidebar. When crossing the cutoff only raises the chance of receiving the program, add a 0 or 1 column for who actually received it under Optional parts, and the app estimates the effect for people the cutoff moved."),
      tags$table(class = "schema-table",
        tags$thead(tags$tr(tags$th("column"), tags$th("meaning"), tags$th("example"))),
        tags$tbody(
          tags$tr(tags$td(span(class = "schema-req", "gpa_next_year")), tags$td("the outcome"), tags$td("2.9")),
          tags$tr(tags$td(span(class = "schema-req", "entrance_score")), tags$td("the running variable"), tags$td("61.5")))),

      h3("Instrumental variables"),
      tags$p("One row per person. You need an outcome, a marker for who took the program, and an instrument: something that shifts take up but has no path to the outcome except through the program. Controls the instrument should be judged against, such as age or region, go under Optional parts."),
      tags$table(class = "schema-table",
        tags$thead(tags$tr(tags$th("column"), tags$th("meaning"), tags$th("example"))),
        tags$tbody(
          tags$tr(tags$td(span(class = "schema-req", "earnings")), tags$td("the outcome"), tags$td("48.3")),
          tags$tr(tags$td(span(class = "schema-req", "enrolled")), tags$td("1 if took the program, else 0"), tags$td("1")),
          tags$tr(tags$td(span(class = "schema-req", "distance_miles")), tags$td("the instrument"), tags$td("4.10")))),

      h3("Synthetic control"),
      tags$p("One row per unit per period, a balanced panel. You need an outcome, a unit id, a time column, and a marker that is 1 on every row of the one treated unit and 0 for every other unit. The adoption period is set in the sidebar. Units missing a period are left out of the pool."),
      tags$table(class = "schema-table",
        tags$thead(tags$tr(tags$th("column"), tags$th("meaning"), tags$th("example"))),
        tags$tbody(
          tags$tr(tags$td(span(class = "schema-req", "resp_visits")), tags$td("the outcome"), tags$td("71.4")),
          tags$tr(tags$td(span(class = "schema-req", "county")), tags$td("the unit id"), tags$td("Lakeview")),
          tags$tr(tags$td(span(class = "schema-req", "quarter")), tags$td("the time period"), tags$td("25")),
          tags$tr(tags$td(span(class = "schema-req", "ban")), tags$td("1 for the treated unit, else 0"), tags$td("1")))),

      h3("Switching replications"),
      tags$p("One row per unit per period. You need an outcome, a unit id, a time column, and a column giving the first period each unit was treated, the same on every row of that unit, with 0 or a blank for a unit that never adopts."),
      tags$table(class = "schema-table",
        tags$thead(tags$tr(tags$th("column"), tags$th("meaning"), tags$th("example"))),
        tags$tbody(
          tags$tr(tags$td(span(class = "schema-req", "math_score")), tags$td("the outcome"), tags$td("54.2")),
          tags$tr(tags$td(span(class = "schema-req", "school")), tags$td("the unit id"), tags$td("School 07")),
          tags$tr(tags$td(span(class = "schema-req", "year")), tags$td("the time period"), tags$td("9")),
          tags$tr(tags$td(span(class = "schema-req", "first_year")), tags$td("first period treated, 0 if never"), tags$td("8")))),

      h3("A few rules that keep results honest"),
      tags$ul(
        tags$li("The treatment column must be exactly 0 and 1, not text labels."),
        tags$li("Missing values are allowed; rows missing a needed column are set aside and counted for you."),
        tags$li("For designs over time, every unit needs at least one period before and one after the change to contribute."))
    )
  )
}

