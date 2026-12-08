# Contributing to Causality

Thank you for considering a contribution. This is a noncommercial open source
project under the PolyForm Noncommercial License 1.0.0, and contributions are
accepted under those same terms.

## Before you start

Open an issue describing the change before writing code. A new study design, a
UI change, and a bug fix each want a different conversation, and an issue saves
you from building something that does not fit the design.

One request in particular. This project takes its design names, groupings, and
notation from Shadish, Cook, and Campbell, *Experimental and Quasi-Experimental
Designs for Generalized Causal Inference*. A proposal that departs from that
source should say so plainly in the issue and give a reason, because matching
the standard text is what lets a reader trust the labels.

## Running the app

```r
shiny::runApp(".", launch.browser = TRUE)
```

Requires R 4.1 or later with shiny, bslib, dplyr, tidyr, purrr, readr, tibble,
and jsonlite. Three packages are optional and the app runs without them: curl
for the local model, readxl for Excel files, and haven for SPSS, Stata, and SAS
files.

## Running the tests

```sh
Rscript tests/run_tests.R
```

The gate must pass before a pull request is reviewed. It runs seven suites:

- **Estimators.** Every design is checked against an effect planted at a known
  size in its sample data. The three designs that identify nothing are checked
  for the opposite property: that they refuse to report an effect and their
  identification check warns.
- **Contrast.** Every color pair that carries meaning is checked against WCAG
  2.2 in all ten theme and palette combinations, and the group and verdict
  colors are checked for separation in Oklab under simulated deuteranopia,
  protanopia, and tritanopia. The colors are read from `www/app.css` through
  `R/appearance.R`, the same function the Settings swatches use.
- **Writing sweeps.** The house writing standards (no em or en dashes, no
  contractions, no blocked words, American spelling) across every file and
  the prose the app generates at run time, plus comment density. The rules
  live in `house-standards/`, the copy every app carries, so change them in
  the house-standards repository; this app's settings are in
  `standards.config.json`.
- **DOM.** The browser code under jsdom: the views, the appearance controls,
  the tour, every path through the design finder, every notation diagram,
  every figure built from a real payload, and the Show me walk. The payloads
  come from `tests/dom_fixture.R`, so the browser code is tested against what
  the server actually sends.
- **Reference.** Each estimator, standard errors and the first stage F
  included, agrees with AER, MatchIt, sandwich, quadprog, or base R to machine
  precision. The
  estimator suite checks answers land near planted effects, which a wrong
  formula can still do; this one cannot be satisfied that way.
- **Server.** The app driven end to end through uploads with their own column
  names, SPSS files with value labels, refused R data files, headers written as
  R code that must never run, malformed files that must be refused with a
  message rather than end the session, and the real download handlers.
- **Live boot.** The app starts, serves its page, and carries the file control
  in the static page.

The DOM suite needs jsdom, which is scoped to the test folder:

```sh
cd tests && npm install && cd ..
```

The reference suite needs packages the app does not depend on. Without them it
fails and says which are missing, rather than reporting a pass it did not earn:

```r
install.packages(c("AER", "MatchIt", "sandwich", "lmtest", "quadprog", "haven", "readxl"))
```

## Adding a study design

Designs are registered in one place, but a complete design touches several
files. The checklist below is the whole contract; the estimator suite will fail
until the parts that produce numbers are present, and the sweeps will fail if
the prose is missing.

1. **Estimator** in `R/causal_math.R`, or in `R/panel_designs.R` for a design
   on a panel of units over time. A function `run_yourdesign()` returning a
   list carrying at least `design`, the point estimate, either `se` or a `ci`
   pair, and `outcome_sd`, the spread the effect is read against. Set
   `identified = FALSE` if the design cannot support a causal claim, which is
   how the interface knows to warn rather than report. Build any model formula
   with `safe_formula()`, never from text, since column names come from the
   reader's file.
2. **Wire format** in the same file. A `wire_yourdesign()` returning only what
   the figure needs, as row records rather than columns.
3. **Evidence** in `R/evidence.R`. A branch in `effect_parts()` naming the
   estimate, so the design gets a standardized size and a Bayes factor.
4. **Reading** in `R/interpret.R`. An `interpret_yourdesign()` returning
   `headline`, `cards`, and `caveats`, plus a branch in `naive_contrast()` and
   one in `identification_check()` naming the assumption the design leans on
   hardest. Readings speak through Bayes factors and intervals, never p values.
5. **Sample** in `R/samples.R`. A generator with a planted effect of a known
   size and a `sample_specs` entry describing its columns. The planted effect
   must be one the estimator can actually recover, since the suite checks it.
6. **Registration** in `app.R`. An entry in `DESIGNS` with its name, notation,
   and description, membership in the right group in `DESIGN_GROUPS`, and
   branches in `run_design()`, `sample_frame()`, `results_subhead()`,
   `upload_hint()`, and `design_plots()`.
7. **Roles** in `R/roles.R`. An entry in `DESIGN_ROLES` naming each part the
   design needs, its sample in `DESIGNS_SPEC_KEY`, and any checks it needs in
   `validate_roles()`, so a bad file is refused with a sentence rather than
   reaching the estimator.
8. **Notation** in `www/notation.js`. The design in O and X form, following the
   text. A design with no comparison group must not draw the dashed rule, since
   that rule means two nonequivalent groups.
9. **Figure** in `www/plots.js`. A draw function, with axes, and an entry in
   `DRAW` and `FIRST_HOST`.
10. **Detection and the finder.** A rule in `detect_design()` that recognizes
    the column shape, placed so that more specific rules run before more
    general ones, and a path to the design in `FINDER` in `R/start.R` with its
    reason in `FINDER_REASONS`.
11. **Documentation.** A schema section in `guide_modal()` in `R/modals.R`, a
    branch in `build_r_code()` in `R/export.R` so the design can be exported as
    a standalone script, and a Help answer in `R/help.R` saying when to use it.

A design that cannot support a causal claim is welcome. Three of the ten are
there precisely to be refused, because the text keeps them for the same reason.
Report what the data hold, then say plainly what is missing.

## Style

The codebase follows a few conventions that the sweeps enforce:

- No em dashes or en dashes anywhere, including comments.
- No contractions in code, comments, or interface text.
- Comments explain why a choice was made, not what the next line does.
- Comment density between ten and twenty five percent in logic files.
- Effects are reported as sizes, Bayes factors, and intervals. A p value may be
  computed for a reference check, but it never decides the wording a reader
  sees.
- Browser code lives inline in `app.R` or in a file under `www/` that the app
  reads and embeds. Nothing is linked as an external script, because a linked
  script that fails to load leaves the interface silently inert.

## Accessibility

Accessibility is not a later pass. Any contribution that touches the interface
should preserve the following, all of which are checked or reviewed:

- Contrast at 4.5 to 1 for text and 3 to 1 for marks, across both themes and
  all five color settings.
- Meaning carried by shape as well as color.
- Keyboard reachability, with visible focus.
- Touch targets of at least 44 pixels.
- Motion that honors the reduced motion preference.
