# Required Notice: Copyright Abhik Roy
# PolyForm Noncommercial License 1.0.0. See LICENSE.md.

# help.R
# The Help dialog: everything a reader might need to look up, in short
# sections they open one at a time, grouped by the situation they are in.
#
# Help that arrives as one long page is help nobody reads, because finding the
# paragraph that matters costs more than guessing. Each section is a question
# a person would actually ask, closed until asked for, and where the answer is
# about parts of the screen a Show me button walks through them in place.

help_section <- function(question, ..., open = FALSE, show = NULL) {
  tags$details(class = "help-section", open = if (open) NA else NULL,
    tags$summary(question),
    div(class = "help-body", ..., if (length(show)) show_me_button(show)))
}

help_term <- function(term, meaning) {
  div(class = "help-term", tags$span(class = "term-name", term),
      tags$span(class = "term-meaning", meaning))
}

# The groups are a list on the left; only one group's questions show at a
# time, so a reader looking for the last group does not scroll past the rest.
help_groups <- function() {
  list(
    "Getting started" = tagList(
      help_section("What does this app do", open = TRUE,
        tags$p("It estimates whether a program, policy, or change caused a difference in an outcome when people were not randomly assigned to it. Each study design is a way to stand in for what would have happened without the program, and the app runs the design that fits how your study was done."),
        tags$p("Every result shows the plain comparison beside the design's estimate, tests the assumption the design rests on, and says plainly when a design cannot support a causal claim."),
        show = c("ways", "examples", "finder")),
      help_section("Where do I start if I have never done this",
        tags$p("Open a worked example from the Start screen. Each one has an effect built in at a known size, so you can see what a good result looks like before bringing your own data. Then try the design finder, which asks how your study was run and suggests a design."),
        show = c("examples", "finder")),
      help_section("How does a run go",
        tags$p("Load your data, check the design and which column plays each part, then press Run the analysis. The result appears on the right, starting with a one sentence answer."),
        show = c("source", "design", "columns", "settings_side", "run"))),

    "Your data" = tagList(
      help_section("Which files can I bring",
        tags$p(sprintf("CSV, tab separated text, Excel (.xlsx and .xls), SPSS (.sav), Stata (.dta), and SAS (.sas7bdat), up to %d MB. Value labels from SPSS and Stata are read as their numbers, which is how a 0 and 1 treatment column should arrive.", MAX_UPLOAD_MB)),
        tags$p("R data files (.rds and .RData) are refused, because they can carry code that runs when opened. Save the data with write.csv() and load the CSV instead.")),
      help_section("What shape should the data be in",
        tags$p("One row per observation with a header row of column names. Column names can be anything; after a file loads, the sidebar asks which column plays each part. The Data format button lists the columns every design needs, with an example row and a template for the common designs."),
        show = c("columns")),
      help_section("What happens to missing values",
        tags$p("Rows missing a value the design needs are set aside, and the result says how many. Nothing is filled in. A unit that never adopts can be left blank in a first treated period column, which is read as never.")),
      help_section("Does my data leave this computer",
        tags$p("No. Every number is computed here. The optional local model, if you set one up, receives only the finished sentences of a result, never the data, and it runs on this machine too."))),

    "Choosing a design" = tagList(
      help_section("How do I know which design fits",
        tags$p("Use the design finder on the Start screen, or the link under the design in the sidebar. It asks whether there is a comparison group, how people came to get the program, and what was measured when. When you load a file, the app also guesses a design from its columns and says why; the guess never locks anything."),
        show = c("finder", "design")),
      help_section("Why are there designs that identify nothing",
        tags$p("The one group designs and the posttest only design are in the book, and in the app, to show what is missing. They report what the data hold and say plainly why no effect follows. Seeing that is often the best argument for collecting a pretest or a comparison group.")),
      help_section("When should I use synthetic control",
        tags$p("When one unit, such as a county, a school, or a state, adopted a change and many similar units did not, and you have many periods before the change. The app builds a weighted blend of the untreated units that tracks the treated one before adoption, then reads the gap afterward.")),
      help_section("When should I use switching replications",
        tags$p("When different units adopted at different times. An ordinary regression with unit and period effects compares later adopters against units already treated, which can badly mislead when effects grow over time. This design compares each wave only with units not yet treated.")),
      help_section("When should I add a comparison series",
        tags$p("Whenever a similar place, measured the same way over the same stretch, did not get the program. A single series credits the program with everything that changed at the interruption, including a new coding rule or a bad winter. The comparison series shows what those shared events did, and only the change beyond it is counted.")),
      help_section("What are the optional parts",
        tags$p("Under the settings in the sidebar, some designs offer more. Each is left out unless you choose it."),
        help_term("Traits to adjust for", "For a control group over time: unit traits measured before adoption, such as size or location. The groups then need to move in step only among units alike on those traits."),
        help_term("Controls", "For an instrument: traits the instrument should be judged against, such as region, when it is only as good as random within them."),
        help_term("A fuzzy cutoff", "For a regression discontinuity where crossing the cutoff raises the chance of receiving the program rather than deciding it. Name the column that records who received it."),
        help_term("Compare subgroups by", "A column with two to six values, such as remote and onsite. The design is run within each, and with two the difference gets its own range and Bayes factor. A subgroup named before seeing the results is the stronger test."))),

    "Reading a result" = tagList(
      help_section("What do the two numbers at the top mean",
        tags$p("The crossed out number is the plain comparison anyone could make without a design. The number beside it is the design's estimate. The distance between them is what the design corrected for, shown rather than asserted."),
        show = c("contrast")),
      help_section("Why are there no p values",
        tags$p("A p value answers a question nobody asks, the chance of data this extreme if the effect were exactly zero, and the American Statistical Association warns against letting it carry a verdict. The app reports the size of the effect, a Bayes factor comparing an effect against none, and a credible range for the effect instead."),
        help_term("Standardized size", "The effect divided by the spread of the outcome, so effects on different scales can be compared."),
        help_term("Bayes factor", "How many times more likely the data are if there is an effect than if there is none. Above 3 favors an effect, below one in 3 favors none, and between is too weak to call."),
        help_term("Credible range", "Where the effect most plausibly lies, given the data and a prior that expects moderate effects."),
        show = c("evidence")),
      help_section("What is the identification check",
        tags$p("Every design leans hardest on one assumption: balance for matching, parallel trends for the designs over time, no sorting at a cutoff, a strong instrument, a close fit before adoption for synthetic control. The app tests that assumption and shows the verdict beside the estimate. A warning does not hide the number; it flags it."),
        show = c("check")),
      help_section("How is each range worked out",
        tags$p("Each design uses the interval that holds its stated coverage on data like an evaluation's: few units, short series, uneven spread. Every one was checked by generating data with a known effect hundreds of times and counting how often the range contained it."),
        help_term("Matching", "The matched pairs fit with the matching traits held constant, with each pair treated as one unit."),
        help_term("Control group over time", "A wild bootstrap over units, which holds up with as few as six units."),
        help_term("Interrupted time series", "Errors that carry over from one period to the next, fit by restricted maximum likelihood."),
        help_term("Regression discontinuity", "A bias corrected range that allows for curvature a straight line misses."),
        help_term("Instrumental variables", "The Anderson and Rubin range, which stays honest however weak the instrument."),
        help_term("Switching replications and synthetic control", "A bootstrap over units within each wave, and the spread of placebo runs.")),
      help_section("What does the placebo test do",
        tags$p("It pretends the program happened somewhere or sometime it did not, many times over, and asks how often those fake programs show an effect as large as the real one. A real effect should rarely be matched."))),

    "Keeping your work" = tagList(
      help_section("How do I take a result with me",
        tags$p("Every result has a Save this result row just below its headline. Word report and HTML report build a formatted report with the answer, the checks, the evidence, every figure on screen, and the caveats; the HTML report is one file that opens in any browser. Plain text gives the same reading without figures, and R script reruns the analysis in R with no need for this app. Each figure also saves on its own as an SVG for editing or a PNG for a slide."),
        show = c("figures", "exports"))),

    "Planning a study" = tagList(
      help_section("What does Plan do",
        tags$p("Before the data exist, Plan works out how small an effect a study of a given size could find, how many units it would need to find the effect you care about, and how power grows with size. Choose Plan in the header, pick a design, and describe the study."),
        help_term("Smallest effect worth finding", "In standard deviations of the outcome. An effect a similar program achieved is a better guide than labels such as small or medium."),
        help_term("Power", "The chance that the 95 percent range leaves out zero when the true effect is the one entered. Eighty percent is the usual floor.")),
      help_section("How sure are the numbers",
        tags$p("They come from standard formulas for each design, which rest on the values entered, such as how closely a unit's periods resemble one another. Check by simulation runs the app's own estimator on 200 simulated studies of the planned size and reports how often it found the effect. When the two disagree, trust the simulation."))),

    "Local model" = tagList(
      help_section("What does the local model do",
        tags$p("It is optional. After a result is computed, it can restate the finished findings in plainer words for a general reader. It never sees your data, never produces a number, and its wording appears beneath the computed text so the two can be compared."),
        show = c("models")),
      help_section("How do I set one up",
        tags$p("Open Local models in the header. It walks through three steps: choose whether to install Ollama yourself or let the app download it into its own folder, start it, and pick a model. The app can check this computer first, with your permission, to suggest which models will run well."))),

    "When something goes wrong" = tagList(
      help_section("The app says a column must be coded 0 and 1",
        tags$p("Treatment and marker columns must hold only 0 and 1. Recode text labels such as yes and no, or 1 and 2, before loading.")),
      help_section("The analysis could not finish",
        tags$p("Check that each part of the design has its own column, that numeric parts hold numbers, and that each group has enough rows. The message names the first problem it finds.")),
      help_section("Nothing happens when I press Restate",
        tags$p("No local model is answering. Open Local models in the header; the status line at the top says what is installed and running."))),

    "About" = tagList(
      tags$dl(class = "about-grid",
        tags$dt("Version"), tags$dd(paste(APP_NAME, APP_VERSION)),
        tags$dt("Latest"), tags$dd(tags$a(href = APP_LATEST, target = "_blank", rel = "noopener",
                                          "The most recent release on GitHub")),
        tags$dt("License"), tags$dd(tags$a(href = "https://polyformproject.org/licenses/noncommercial/1.0.0",
                                           target = "_blank", rel = "noopener",
                                           "PolyForm Noncommercial License 1.0.0"),
                                    ". Personal, academic, nonprofit, and government use are permitted."),
        tags$dt("Copyright"), tags$dd("Copyright 2026 Abhik Roy."),
        tags$dt("Fonts"), tags$dd("Inter, Fraunces, and IBM Plex Mono, under the SIL Open Font License 1.1.")),
      help_section("Sources",
        tags$p("Shadish, W. R., Cook, T. D., and Campbell, D. T. (2002). Experimental and Quasi-Experimental Designs for Generalized Causal Inference. Houghton Mifflin."),
        tags$p("Abadie, A., Diamond, A., and Hainmueller, J. (2010). Synthetic control methods for comparative case studies. Journal of the American Statistical Association, 105, 493 to 505."),
        tags$p("Callaway, B., and Sant'Anna, P. H. C. (2021). Difference in differences with multiple time periods. Journal of Econometrics, 225, 200 to 230."),
        tags$p("Imbens, G., and Kalyanaraman, K. (2012). Optimal bandwidth choice for the regression discontinuity estimator. Review of Economic Studies, 79, 933 to 959."),
        tags$p("McCrary, J. (2008). Manipulation of the running variable in the regression discontinuity design. Journal of Econometrics, 142, 698 to 714."),
        tags$p("Rosenbaum, P. R. (2002). Observational Studies. Springer."),
        tags$p("Rouder, J. N., Speckman, P. L., Sun, D., Morey, R. D., and Iverson, G. (2009). Bayesian t tests for accepting and rejecting the null hypothesis. Psychonomic Bulletin and Review, 16, 225 to 237."),
        tags$p("Wasserstein, R. L., and Lazar, N. A. (2016). The ASA statement on p values. The American Statistician, 70, 129 to 133.")))
  )
}

help_body <- function() {
  groups <- help_groups()
  ids <- paste0("help-g", seq_along(groups))
  tagList(
    div(class = "help-top",
      tags$p(class = "help-lede", "Pick a group, then the question that matches what you are trying to do. The reading explains each result as you go, so none of this is needed to use the app."),
      tags$button(type = "button", class = "btn", onclick = "Causality.openTourFromHelp()",
                  "Take the short tour")),
    div(class = "help-layout",
      div(class = "help-groups", role = "tablist", `aria-orientation` = "vertical",
        lapply(seq_along(groups), function(i) {
          tags$button(type = "button", class = "help-group-btn", role = "tab",
            id = paste0(ids[i], "-tab"), `aria-controls` = ids[i],
            `aria-selected` = if (i == 1) "true" else "false",
            onclick = sprintf("Causality.helpGroup('%s')", ids[i]),
            names(groups)[i])
        })),
      div(lapply(seq_along(groups), function(i) {
        div(id = ids[i], class = paste("help-panel", if (i == 1) "is-on"),
            role = "tabpanel", `aria-labelledby` = paste0(ids[i], "-tab"),
            groups[[i]])
      }))))
}
