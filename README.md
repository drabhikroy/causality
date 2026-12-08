# Causality

[![License](https://img.shields.io/badge/license-PolyForm%20Noncommercial%201.0.0-blue)](LICENSE.md)
[![Shiny](https://img.shields.io/badge/Shiny-R-276DC3?logo=r&logoColor=white)](#requirements)
[![Release](https://img.shields.io/github/v/release/drabhikroy/causality)](https://github.com/drabhikroy/causality/releases/latest)

Causality is an R Shiny application for quasi-experimental analysis. It
helps researchers examine whether a program, policy, or change may have
caused a difference in an outcome when random assignment is not
available.

A simple comparison can show what happened among people who received an
intervention. Causal analysis asks a harder question: what would have
happened to those same people if the intervention had not occurred?
Causality provides eleven quasi-experimental designs that help estimate that
missing comparison while making assumptions and limitations visible.

The app runs entirely on your computer. Nothing is uploaded, and every
statistic is calculated locally using readable code.

![The Causality reading panel for a matched comparison: the design in
Shadish, Cook, and Campbell notation beside a one sentence answer, a Save this
result row with Word report, HTML report, Plain text, and R script, a passed
balance check under the heading Does the design hold up, and the plain
comparison of +6.77 crossed out beside the design estimate of +4.36 under the
heading What the design changes](docs/screenshot-operator.png)

## What it does

The designs, names, and notation follow Shadish, Cook, and Campbell,
*Experimental and Quasi-Experimental Designs for Generalized Causal
Inference*.

Notation reads left to right in time:

- **O** represents an observation
- **X** represents the treatment or intervention
- A dashed rule between groups indicates groups were not formed
  through random assignment

### Without a control group

- One group posttest only (`X O`)
- One group pretest posttest (`O X O`)

These designs do not identify an effect. The app reports what the data
show and explains what information is missing.

### Control group without a pretest

- Posttest only with nonequivalent groups

The app reports the difference between groups while noting that
selection differences may be part of the result.

### Control group with a pretest

- Propensity score matching with adjustable caliper, balance table,
  common support plot, Love plot, and Rosenbaum sensitivity bounds. The
  estimate adjusts for the matching traits within the matched pairs, with
  errors clustered on the pair
- An untreated control group over time (difference in differences) with a
  wild cluster bootstrap interval that holds up with few units, the usual
  clustered errors beside it, a parallel trends check, placebo period checks,
  and event study output. Unit traits measured before adoption can be added,
  which makes the estimate doubly robust (Sant'Anna and Zhao 2020)

### Interrupted time series

- Segmented regression on a single time series, reporting changes in level
  and trend, with errors that carry over from one period to the next, fit by
  restricted maximum likelihood with Satterthwaite degrees of freedom
- Interrupted time series with a comparison series: a similar series that did
  not get the program shows what shared events did at the interruption, and
  only the change beyond it is credited to the program (Linden 2015)
- Synthetic control: a weighted blend of untreated units built to track one
  treated unit before adoption, with a placebo run for every untreated unit
- Switching replications, for units that adopt at different times, estimated
  wave by wave against units not yet treated (Callaway and Sant'Anna), with
  an event study and the ordinary two way fixed effects estimate shown beside
  it for contrast

### Regression discontinuity

Local linear estimation around a cutoff using a triangular kernel, with the
window chosen from the data by the Imbens and Kalyanaraman rule, a bias corrected
interval (Calonico, Cattaneo, and Titiunik), the estimate repeated
across six window widths, and the McCrary density test for sorting at the
cutoff. When crossing the cutoff only raises the chance of receiving the
program, a fuzzy design estimates the effect for people the cutoff moves, with
an interval that stays honest when that rise is small.

### Instrumental variables

Two stage least squares with heteroskedasticity consistent errors, an
effective first stage F to flag weak instruments, and the Anderson and Rubin interval, which
keeps its coverage however weak the instrument is. Controls can be added when
the instrument is only as good as random within groups.

### Across designs

- **Subgroups.** A column with two to six values splits the sample; the design
  runs within each, with a figure of the estimates side by side and, for two
  groups, a range and Bayes factor for the difference.
- **Planning.** Before the data exist, the Plan view works out the smallest
  effect a study of a given size could find, the size needed for a given
  effect, and a curve of power against size, and checks those numbers by
  running the app's own estimator on simulated studies.
- **Reports.** A Word or HTML report with the answer, the checks, the
  evidence, every figure, and the caveats, beside the plain text write up and
  a reproducible R script.

### How the methods were checked

Every estimate is checked against an established package (AER, MatchIt,
sandwich, nlme, quadprog) to machine precision in `tests/test_reference.R`.
Every interval is also checked for coverage: `tests/validation_study.R`
generates data with a known effect many times over and counts how often the
interval contains it. The results are in [docs/VALIDATION.md](docs/VALIDATION.md).

### Evidence without p values

Every result reports the size of the effect in standard deviations of the
outcome, a Bayes factor for an effect against none, and a credible range for
the effect. The Bayes factor uses a Cauchy prior with a scale of 0.707
standard deviations (Rouder and colleagues, 2009), and the app says so when
the verdict would change at half or double that scale.

## What it does not do

Causality focuses on common quasi-experimental designs and keeps
calculations visible through readable code written with base R and
dplyr.

The current version does not include:

- Drawing-based DAG tools
- Causal machine learning methods
- Covariates in synthetic control or switching replications, which match on
  the outcome path alone
- Package-based variance estimators; every error is written out in base R and
  checked against an independent package

## Requirements

R 4.1 or later, with:

- `shiny`
- `bslib`
- `dplyr`
- `tidyr`
- `purrr`
- `readr`
- `tibble`
- `jsonlite`

Three packages are optional, and the app runs without them: `curl` for the
local model, `readxl` for Excel files, and `haven` for SPSS, Stata, and SAS
files.

Install the required packages:

```r
install.packages(c("shiny", "bslib", "dplyr", "tidyr", "purrr", "readr",
                   "tibble", "jsonlite"))
```

## Install

From the project folder:

```r
shiny::runApp(".", launch.browser = TRUE)
```

## Using Causality

The app opens on a Start screen with three ways in: a worked example for every
design, your own file, or a design finder that asks how your study was run and
suggests the design that fits it. Plan, in the header, is for studies that
have not run yet.

![The Causality Start screen: the question "Did the program make the
difference?", a design notation diagram, and three large choices to try a
worked example, use your own data, or get help choosing a
design](docs/screenshot-start.png)

A typical workflow:

1. Load your own file or choose a worked example. A worked example runs as
   soon as you pick it, so its result is on screen right away.
2. Check the suggested design, or pick another.
3. Say which column plays each part of the design.
4. Run the analysis and read the answer, the check, and the evidence.
5. Save a Word or HTML report, the written summary, or a reproducible R
   script from the Save this result row just below the answer. Each figure
   also saves on its own as an SVG or a PNG.

A result reads from top to bottom in titled sections: whether the design
holds up, what the design changes compared with a plain comparison, how strong
the evidence is, the figures, a reading of the result in plain language, the
caveats an analyst would attach, and ways to go further.

Each design includes guidance about what the method can and cannot
identify. When a design cannot support a causal conclusion, the app
states that limitation rather than presenting an unsupported effect.

Each design includes a built-in sample with a known true effect so the
calculations can be checked against a fixed answer.

Help, in the header, groups its answers by the situation you are in, and a
Show me button walks through the parts of the screen an answer is about.

![Show me in Help: the window dimmed, a single blue ring around the
identification check, and a card explaining it](docs/screenshot-show-me.png)

## Your data

To analyze your own data, choose **My file**. The app reads CSV, tab
separated, Excel, SPSS, Stata, and SAS files up to 50 MB, reviews the columns,
and suggests a design with an explanation. The suggestion does not lock the
user into that design. All eleven designs remain available through the design
selector.

Column names can be anything. After a file is loaded, the sidebar asks
which column plays each part of the chosen design, starting from a guess
that can be changed. The app checks those choices before running and names
any problem, such as a treatment column that is not coded 0 and 1.

The **Data format** button provides the required columns and an example
row for each design. Under **Optional parts**, below the settings, some designs
take more: unit traits to adjust for, controls for an instrument, a column of
who received the program at a fuzzy cutoff, or a column of subgroups to
compare.

R data files (`.rds`, `.RData`) are refused, because they can carry code that
runs when they are opened. Save the data as a CSV and load that instead.

## Local model

The local model is optional. Causality can connect to Ollama for optional
rewriting of completed explanations.

Every statistic and analysis sentence is produced locally by the
application. The optional local model only receives completed sentences
and is used to make wording easier to read. Its answer appears beneath the
computed reading, labeled with the model that wrote it.

The model cannot:

- Produce a statistical value
- Change a statistical value
- Add a finding

**Local models** in the header sets one up in three steps: use Ollama
installed on your computer or let the app download it into its own folder,
check the computer, with your permission, to see which models will run well,
then download, choose, or remove a model. If no local model is running, the
app displays the original computed explanation.

## Accessibility

Causality is designed to keep results readable across different visual
settings.

Features include:

- Dark mode by default
- Light mode option
- Five color settings: standard, deuteranopia, protanopia, tritanopia, and
  grays only
- WCAG 2.2 contrast checks across both themes and all five color settings,
  and checks that the group colors stay apart under simulated color vision
- Visual information encoded through shape as well as color
- Visible keyboard focus
- Reduced motion support, including a still version of the Show me walk
- Interactive targets meeting accessibility size requirements
- Figures carry titles that screen readers announce

## How it works

Every result begins with the simple comparison followed by the adjusted
estimate. The difference between them shows the amount of adjustment
made by the design.

Each result includes an identification check based on the main
assumption of the design:

- Balance for matching
- Parallel trends for difference in differences and for each wave of
  switching replications
- Series length for time series
- Fit before adoption for synthetic control
- The density test for sorting at the cutoff for regression discontinuity
- Instrument strength for instrumental variables

For designs that cannot identify an effect, the app states that
limitation directly.

When appropriate, placebo refutation is available. Assignment is
reshuffled 200 times, the design is rerun, and the share of placebo
results smaller than the observed effect is reported.

Every result exports two files:

- A written summary
- A standalone R script that reruns the analysis

Plan, in the header, works out what a study of a given size could find
before any data exist.

![The Plan view for an untreated control group over time: a form with the
number of units, the share adopting, periods before and after, and the
correlation between a unit's periods, beside three cells giving the smallest
detectable effect, the power for the effect entered, and the size needed,
above a curve of power against size](docs/screenshot-plan.png)

Every figure saves as an SVG or a PNG.

![The Figures section for switching replications: the effect by periods
since adoption, hollow points near zero before adoption and filled points
rising after it, with a save button for SVG and one for PNG, above the cards
under Reading the result](docs/screenshot-figures.png)

## For developers

### Project layout

```text
app.R                 interface, server, and browser code
R/info.R              name, tagline, and version
R/causal_math.R       estimators, variances, and detection
R/panel_designs.R     synthetic control and switching replications
R/cits.R              interrupted time series with a comparison series
R/subgroups.R         optional parts, the shared design dispatch, subgroups
R/power.R             planning formulas and their simulation check
R/plan_view.R         the Plan view
R/report.R            Word and HTML reports
R/evidence.R          standardized sizes, Bayes factors, credible ranges
R/interpret.R         explanations, caveats, and identification checks
R/samples.R           built-in samples
R/refute.R            placebo refutation
R/roles.R             column roles, guesses, and validation
R/export.R            written summary and reproducible R script
R/formats.R           file readers
R/appearance.R        color settings, read from the stylesheet
R/runtime.R           local model runtime setup
R/models.R            model catalog, preferences, and restating
R/start.R             Start screen and design finder
R/help.R              Help
R/show_me.R           parts of the screen for Show me
R/modals.R            placebo result and data format guide
www/app.css           design system, themes, and colors
www/fonts/            bundled fonts and their license
www/notation.js       design notation diagrams
www/plots.js          SVG figures and figure export
www/guide.js          the Show me walk
data/                 example CSV files
docs/                 README screenshots
tests/                test suites
```

### Tests and standards gates

Run the test suite with:

```bash
Rscript tests/run_tests.R
```

The test suite includes:

- Estimator checks that confirm designs recover known effects and
  avoid unsupported identification
- Reference checks that hold each estimator, standard errors included, to an
  independent implementation in AER, MatchIt, sandwich, nlme, quadprog, and
  base R
- Feature checks for the comparison series, trait adjustment, controls, the
  fuzzy cutoff, subgroups, planning, and the Word and HTML reports
- A validation study, run on its own with `Rscript tests/validation_study.R`,
  that measures how often each interval contains a known effect
- Server checks that drive uploads in several formats, malformed files, files
  whose headers are written as R code, and downloads end to end
- Contrast checks across themes and palettes, and separation checks under
  simulated color vision
- Writing checks for source code and generated explanations, from the shared
  copy in `house-standards/`
- Browser checks for the views, appearance controls, design finder, notation
  diagrams, figures, and the Show me walk
- Application startup checks

The browser suite requires:

```bash
cd tests && npm install && cd ..
```

The reference and server suites require packages the app itself does not
need:

```r
install.packages(c("AER", "MatchIt", "sandwich", "lmtest", "quadprog",
                   "haven", "readxl", "xml2", "BayesFactor"),
                 repos = "https://cloud.r-project.org")
```

## Contributing

Issues and pull requests are welcome.

See [CONTRIBUTING.md](CONTRIBUTING.md) for testing requirements, writing
conventions, accessibility checks, and the process for adding study
designs.

## Releases

Release history is available in [CHANGELOG.md](CHANGELOG.md).

## Citing

If this software supports published work, please cite it.

GitHub reads [CITATION.cff](CITATION.cff) and provides a formatted
citation from the repository sidebar.

## License

[PolyForm Noncommercial License 1.0.0](LICENSE.md). The full text is also at
<https://polyformproject.org/licenses/noncommercial/1.0.0>.

Personal use, personal study, hobby projects, teaching, academic research, and
use by charitable, educational, nonprofit, public research, public health, and
government organizations are permitted. Commercial use is not permitted without
a separate license.

Required notice: Copyright 2026 Abhik Roy.

The fonts in `www/fonts/` (Inter, Fraunces, and IBM Plex Mono) are released
under the SIL Open Font License 1.1, included as `www/fonts/OFL.txt`.
