# Changelog

Notable changes to this project are recorded here. The format follows
[Keep a Changelog](https://keepachangelog.com/en/1.1.0/), and versions follow
[Semantic Versioning](https://semver.org/spec/v2.0.0.html).

## [1.0.0] - 2026-12-08

Causality 1.0.0 is the first full release: eleven quasi-experimental designs,
evidence reported without p values, and a simpler way in for anyone who has
never run one of these analyses before.

### Added

- Interrupted time series with a comparison series, which removes events both
  series shared at the interruption.
- Optional parts under the settings: unit traits for a doubly robust control
  group over time, controls for an instrument, a fuzzy cutoff for regression
  discontinuity, and subgroups for six designs.
- A Plan view that works out the smallest detectable effect, the size needed,
  and a curve of power against size for every design, and checks them by
  simulation with the app's own estimators.
- Word and HTML reports with every figure on screen.
- A Start screen with three ways in: a worked example for every design, your
  own file, or a design finder that asks how the study was run and suggests the
  design that fits it.
- Synthetic control, which builds a weighted blend of untreated units to stand
  in for one treated unit, with placebo runs for every untreated unit.
- Switching replications, for units that adopt at different times, estimated
  wave by wave against units not yet treated after Callaway and Sant'Anna, with
  an event study and the ordinary two way fixed effects estimate shown crossed
  out beside it.
- Evidence without p values. Every result now reports its standardized size, a
  Bayes factor for an effect against none, and a credible range, with a note
  whenever the verdict depends on the prior.
- A wild cluster bootstrap interval for the untreated control group over time,
  which holds its coverage with as few as six units.
- Interrupted time series errors that carry over from one period to the next,
  fit by restricted maximum likelihood with Satterthwaite degrees of freedom.
  In series of 24 to 96 periods its intervals cover the truth 91 to 95 percent
  of the time, where Newey and West errors covered 76 to 86 percent.
- For regression discontinuity, a window chosen from the data by the Imbens and
  Kalyanaraman rule, a bias corrected interval taken from a coverage
  tuned window, a figure of the estimate across six window widths, and the
  McCrary density test for sorting at the cutoff.
- Matching now adjusts for the matching traits within the matched pairs and
  clusters errors on the pair. Sensitivity bounds test a harmful effect in its
  own direction.
- Instrumental variables report heteroskedasticity consistent errors, an effective
  first stage F, and the Anderson and Rubin interval, which keeps its coverage
  however weak the instrument.
- A validation study, tests/validation_study.R, that measures the coverage of
  every interval against data with a known effect. The results are in
  docs/VALIDATION.md.
- Every figure saves as an SVG or a PNG, with axes a reader can use away from
  the app.
- Excel, SPSS, Stata, SAS, and tab separated files, alongside CSV.
- Help, grouped by situation, with a Show me button that walks through the
  parts of the screen an answer is about, and an About section with the
  version, license, and a link to the latest release.
- Settings with light and dark modes and five color settings, deuteranopia and
  protanopia now separate, each checked for contrast and for separation under
  simulated color vision.
- A local model setup in three steps: use Ollama installed on the computer or
  let the app download it into its own folder, check the computer with
  permission to see which models fit, then download, choose, or remove a model.
  The answer appears beneath the computed reading, labeled with the model.
- Fonts that ship with the app, so opening it contacts no font service.

### Security

- Column names from an uploaded file were turned into model formulas as text,
  so a header written as R code could run when matching or the before and after
  design was estimated. Formulas are now built from symbols, and an exported
  script builds them the same way, so a column name is only ever read as a
  name. Tests try both attacks.
- R data files are refused, since they can carry code that runs when opened.
- The controls that download, start, or remove the local model act only for
  someone at the computer running the app.
- Releases are created as drafts and published by hand.

### Changed

- A result now reads from top to bottom in titled sections, from whether the
  design holds up to ways to go further, with more room around each part and
  figures at full width. The reports and downloads sit together in a Save this
  result row just below the answer.
- The sidebar has more space between its steps and stays in view while a long
  result scrolls.
- The Worked examples tiles on the Start screen are all the same size.
- The Show me ring moves more slowly, and around a large part of the screen it
  shows a single steady ring in place of several moving ones.
- The app mark in the header no longer overflows its space, and its treated row
  uses the same orange as the notation elsewhere in the app.
- The interface is rebuilt on Bootstrap 5, with a header shared with the other
  apps in this family: Local models, then Help and Settings.
- Two stage least squares works through a QR decomposition rather than an n
  by n matrix, so instrumental variables runs on large files.
- Every GitHub Action is pinned to a full commit, Dependabot watches them, and
  a test workflow runs every suite on each push.

## [0.7.3] - 2026-11-03

### Fixed

- A file with its own column names was refused unless every column carried the
  name used by the bundled sample, so the default upload path could not analyze
  ordinary data. After a file loads, the sidebar now asks which column plays
  each part of the design, starting from a guess.
- A malformed file, such as a treatment column coded 1 and 2, stopped an
  estimator with an error that ended the session. Choices are now checked before
  a run, and any remaining failure produces a message and leaves the app open.
- Detection matched fragments of column names, so a column such as age_years was
  read as a clock and a matching file was sent to the time series design. Names
  are now matched on whole words, and a time column must hold whole numbers.
- The file control sat inside a panel that redrew when detection changed the
  design, which cleared the chosen file from view while the server still held it.
- The exported R script was built from the design selected in the chooser rather
  than the result on screen, and for matching it described the method instead of
  running it. Every exported script now reproduces the estimate on screen.
- Column names written into the exported script were not escaped, so a malicious
  name could have run as code when the script was sourced.
- The written summary named the design correctly only for matching; every other
  design was labeled a comparison group over time.
- Before and after analyses fixed adoption at period 13 for every file. The
  adoption period is now set in the sidebar.
- The posttest only p value paired an unpooled standard error with pooled
  degrees of freedom. It now uses the Welch correction and matches t.test.
- The bundled before and after sample drew an interval that excluded its own
  advertised six minute effect. A typical draw now stands in its place.

### Added

- A server test suite driving uploads, malformed files, and the download
  handlers end to end.
- A reference test suite checking each estimator against an established
  package (AER, MatchIt) or base R, standard errors included.
- A release workflow that publishes a GitHub release from this changelog
  whenever a version tag is pushed.

## [0.7.2] - 2026-07-23

### Fixed

- The Skip control in the walkthrough had no styling of its own, so it rendered
  at the same weight as Back and Next instead of reading as an exit, and the
  action group was not held to the right of the progress dots. Both rules are
  now present.
- The version recorded in `CITATION.cff` disagreed with the released tag.
- The documented dependency list omitted tibble, which the sample generators
  call directly, and did not mention that httr is needed only for the optional
  local model layer.

### Added

- A changelog, and a screenshot of the reading panel on the project page.

## [0.7.1] - 2026-07-23

First public release. Earlier version numbers belong to development and were
never published.

### Added

- Eight quasi-experimental designs, named and grouped as in Shadish, Cook, and
  Campbell, *Experimental and Quasi-Experimental Designs for Generalized Causal
  Inference*: one group posttest only, one group pretest posttest, posttest only
  with nonequivalent groups, matched comparison, untreated control over time,
  interrupted time series, regression discontinuity, and instrumental variables.
- Design notation in the standard O and X form, shown in the chooser and above
  every result. A single series carries no comparison rule, and
  instrumental variables carries a path diagram instead, since it is not a row design.
- A design chooser grouped under the headings the text uses, opened from the
  sidebar and reachable at any point in a session.
- Design detection from the shape of an uploaded file, offered as a suggestion
  with its reasoning and overridable in one click.
- An identification check on every result, testing the assumption its design
  leans on hardest and reporting the verdict beside the estimate. The three
  designs that cannot support a causal claim report what the data hold and then
  state plainly what is missing.
- The plain comparison shown crossed out beside the adjusted estimate, so the
  confounding a design removed is visible rather than asserted.
- Rosenbaum sensitivity bounds for matched comparison, reporting how strong an
  unmeasured confounder would need to be to overturn the result.
- A minimum detectable effect on every result that supports one, reported in
  place of observed power, which only restates the p value.
- Placebo refutation for the designs where reshuffling is fast and clean,
  reporting the share of placebo runs that rival the real effect.
- Export of any result as a written summary or as a standalone base R script
  that reruns the analysis with no dependency on this app.
- An optional local language model, through Ollama, that restates a finished
  reading in plainer words and cannot produce or alter a number.
- A first run walkthrough, reachable afterward from the header and skippable at
  any slide.
- Dark and light modes with four color settings covering standard vision,
  deuteranopia and protanopia, tritanopia, and monochrome.
- Example data for every design under `data/`, one file per design.
- A test gate of five suites: estimators against planted effects, contrast
  across all eight theme and palette combinations, writing sweeps over source
  and generated prose, browser checks under jsdom, and a live boot.

### Notes

All computation stays on the local machine. Estimators are written in base R and
dplyr rather than pulled from specialist packages, so every number traces to
readable code and the app remains self contained. A drawing based DAG engine,
causal machine learning, synthetic controls, staggered adoption event studies,
and package backed clustered variance estimators are natural extensions and are
not part of this release.

[1.0.0]: https://github.com/drabhikroy/causality/releases/tag/v1.0.0
[0.7.3]: https://github.com/drabhikroy/causality/releases/tag/v0.7.3
[0.7.2]: https://github.com/drabhikroy/causality/releases/tag/v0.7.2
[0.7.1]: https://github.com/drabhikroy/causality/releases/tag/v0.7.1
