# Required Notice: Copyright Abhik Roy
# PolyForm Noncommercial License 1.0.0. See LICENSE.md.

# plan_view.R
# The Plan view: choose a design, describe the study you could run, and see
# how small an effect it could find, how many units it would need, and how
# power grows with size. The inputs come from PLAN_INPUTS in power.R, so
# a design added there appears here without a change to this file.

PLAN_ORDER <- c("matching", "did", "staggered", "its", "cits", "synth", "rdd", "iv",
                "posttest_only", "prepost")

# The static part of the view: a heading, then a form beside the answer. The
# design list and the two shared inputs never change, so they are written
# once here; the inputs that depend on the design are rendered by the server.
plan_view <- function(designs) {
  div(class = "plan",
    div(class = "plan-head",
      div(class = "start-eyebrow", "Before the data exist"),
      h1(class = "plan-title", "Plan a study"),
      tags$p(class = "plan-lede",
        "Describe the study you could run. The app works out the smallest effect it could find, how many units it would need to find the effect you care about, and checks both by running its own estimators on simulated data.")),
    div(class = "plan-shell",
      div(class = "plan-form",
        div(class = "field",
          tags$label(`for` = "plan_design", "Design"),
          tags$select(id = "plan_design", class = "form-select",
            onchange = "Shiny.setInputValue('plan_design', this.value)",
            lapply(PLAN_ORDER, function(k) tags$option(value = k, designs[[k]]$name)))),
        div(class = "field",
          tags$label(`for` = "plan_effect", "Smallest effect worth finding"),
          tags$input(id = "plan_effect", type = "number", value = "0.3", min = "0.01", max = "5",
                     step = "0.05", onchange = "Shiny.setInputValue('plan_effect', this.value)"),
          div(class = "hint", "In standard deviations of the outcome. 0.2 is small, 0.5 medium, 0.8 large; an effect from a similar program is a better guide than these labels.")),
        div(class = "field",
          tags$label(`for` = "plan_target", "Power wanted"),
          tags$select(id = "plan_target", class = "form-select",
            onchange = "Shiny.setInputValue('plan_target', this.value)",
            tags$option(value = "0.8", "80 percent"), tags$option(value = "0.9", "90 percent"))),
        uiOutput("plan_inputs")),
      div(class = "plan-out", uiOutput("plan_result"))))
}

# One number field per input the design asks for. Each field reports its
# value as it changes, and carries its own limits so the browser refuses a
# value outside them before the server has to.
plan_inputs_ui <- function(design) {
  ins <- PLAN_INPUTS[[design]]
  lapply(names(ins), function(k) {
    z <- ins[[k]]
    id <- paste0("plan_", k)
    step <- if (z[[2]] < 1) "0.05" else "1"
    div(class = "field",
      tags$label(`for` = id, z[[1]]),
      tags$input(id = id, type = "number", value = z[[2]], min = z[[3]], max = z[[4]], step = step,
                 onchange = sprintf("Shiny.setInputValue('%s', this.value)", id)),
      div(class = "hint", z[[5]]))
  })
}

# Read the plan inputs, holding each to its limits, as with every number that
# arrives from the page.
read_plan_inputs <- function(design, input) {
  ins <- PLAN_INPUTS[[design]]
  out <- lapply(names(ins), function(k) {
    z <- ins[[k]]
    v <- suppressWarnings(as.numeric(input[[paste0("plan_", k)]]))
    if (length(v) != 1 || !is.finite(v)) v <- z[[2]]
    min(z[[4]], max(z[[3]], v))
  })
  names(out) <- names(ins)
  out
}

# The answer, in the same three cell strip the results use: the smallest
# effect the planned study can find, its power for the effect entered, and
# the size it would need. Below them sit the power curve, the button that
# checks the formula by simulation, and the result of that check when there
# is one. A search that finds no size within its range says so in words.
plan_result_ui <- function(pl, designs, sim = NULL) {
  unit <- PLAN_INPUTS[[pl$design]]$n[[1]]
  needed <- if (is.na(pl$needed)) "more than the planner searches" else format(pl$needed, big.mark = ",")
  div(class = "plan-result",
    div(class = "evidence",
      div(class = "ev-cell",
        div(class = "ev-lbl", "Smallest effect it can find"),
        div(class = "ev-num", fmt_num(pl$mde, 2)),
        div(class = "ev-note", sprintf("Standard deviations, at %d percent power, with the size entered.", round(100 * pl$target)))),
      div(class = "ev-cell",
        div(class = "ev-lbl", "Power for your effect"),
        div(class = "ev-num", paste0(round(100 * pl$power), " percent")),
        div(class = "ev-note", sprintf("The chance the range leaves out zero when the true effect is %s.", fmt_num(pl$effect, 2)))),
      div(class = "ev-cell",
        div(class = "ev-lbl", "Size needed"),
        div(class = "ev-num", needed),
        div(class = "ev-note", sprintf("%s, for %d percent power to find %s.", unit, round(100 * pl$target), fmt_num(pl$effect, 2))))),
    if (!is.null(pl$note)) tags$p(class = "plan-note", pl$note),
    div(class = "plot-wrap",
      div(class = "plot-head",
        div(div(class = "plot-title", "Power as the study grows"),
            div(class = "plot-note", "The line is power at each size for the effect entered. The diamond is the size entered, the dashed line the power wanted, and an open circle, after a simulation check, the simulated power.")),
        div(class = "plot-export",
          tags$button(type = "button", `data-export` = "plot-plan", `data-format` = "svg", "SVG"),
          tags$button(type = "button", `data-export` = "plot-plan", `data-format` = "png", "PNG"))),
      div(id = "plot-plan", class = "plot-host", `data-label` = "Power as the study grows")),
    div(class = "plan-sim",
      actionButton("plan_simulate", "Check by simulation", class = "btn"),
      span(class = "hint", "Runs the app's own estimator on 200 simulated studies of this size. It takes from a few seconds to a minute."),
      if (!is.null(sim)) tags$p(class = "plan-sim-out", sprintf(
        "In %d simulated studies with a true effect of %s, the range left out zero %d percent of the time, against %d percent from the formula. %s",
        sim$runs, fmt_num(pl$effect, 2), round(100 * sim$power), round(100 * pl$power),
        if (abs(sim$power - pl$power) > 0.1)
          "The two differ by more than ten points, so trust the simulation, which uses the estimator as it runs."
        else "The two agree."))),
    tags$p(class = "plan-foot", "Power here means the chance that the 95 percent range excludes zero. The formulas assume the design's own assumption holds; no number of units repairs a broken design."))
}
