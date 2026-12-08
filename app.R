# Causality: quasi-experimental analysis without random assignment.
# Required Notice: Copyright Abhik Roy
# Licensed under the PolyForm Noncommercial License 1.0.0. See LICENSE.md.

# app.R
# A workbench for reading effects from studies that could not be randomized.
# Eleven designs from Shadish, Cook, and Campbell ship in it, each paired with the
# estimator that fits it. The statistics are ordinary and transparent; the
# only place a language model may help is restating a finished answer in
# plainer words, and even that runs locally and never touches a number.
#
# The file is ordered as the design list, the browser code, the page, and the
# server. Content a reader reads rather than operates, meaning Help, the Start
# screen, and the data guide, lives in R/ so this file stays about wiring.
#
# Every script is embedded into the page rather than linked as a separate
# file, because a linked file can fail to load in some run environments and
# leave the whole interface inert. If the page renders, the behavior is there.

library(shiny)
suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
  library(jsonlite)
})

source("R/info.R")
source("R/causal_math.R")
source("R/panel_designs.R")
source("R/evidence.R")
source("R/samples.R")
source("R/interpret.R")
source("R/refute.R")
source("R/roles.R")
source("R/export.R")
source("R/formats.R")
source("R/appearance.R")
source("R/runtime.R")
source("R/models.R")
source("R/show_me.R")
source("R/help.R")
source("R/start.R")
source("R/modals.R")

# Shiny refuses an upload over this size before it reaches R.
options(shiny.maxRequestSize = MAX_UPLOAD_MB * 1024^2)

# The designs, grouped as Shadish, Cook, and Campbell group them: designs
# without control groups, designs with a control group but no pretest,
# designs with both, interrupted time series and its relatives, regression
# discontinuity, and instrumental variables, which the text treats as a
# separate approach to the same problem. This list is the single source the
# chooser, the detector, and the run handler all read from.
DESIGN_GROUPS <- list(
  list(group = "Without a control group",
       note = "One group only. These identify no effect on their own; the app runs them to show what is missing.",
       designs = c("oneshot", "prepost")),
  list(group = "Control group, no pretest",
       note = "Two groups compared after the fact. Selection cannot be checked without a pretest.",
       designs = c("posttest_only")),
  list(group = "Control group and pretest",
       note = "The workhorse quasi-experiments. A comparison group plus a before measure supports a real estimate.",
       designs = c("matching", "did")),
  list(group = "Interrupted time series",
       note = "Series with a known interruption point, alone, against a comparison series or a synthetic one, or adopted in waves.",
       designs = c("its", "cits", "synth", "staggered")),
  list(group = "Regression discontinuity",
       note = "Assignment decided by a cutoff on a measured score.",
       designs = c("rdd")),
  list(group = "Instrumental variables",
       note = "For take up tangled with the outcome through something unmeasured.",
       designs = c("iv"))
)

DESIGNS <- list(
  oneshot  = list(name = "One group posttest only", notation = "X  O",
                  sub = "One group, measured once after. No effect is identifiable.",
                  spec = "onegroup", strength = "none"),
  prepost  = list(name = "One group pretest posttest", notation = "O  X  O",
                  sub = "One group, before and after. Growth and history are not separable.",
                  spec = "beforeafter1", strength = "weak"),
  posttest_only = list(name = "Posttest only, nonequivalent groups", notation = "X  O / _  O",
                  sub = "Two groups, measured once after. Selection is unchecked.",
                  spec = "twogroup", strength = "weak"),
  matching = list(name = "Untreated control group, matched", notation = "O  X  O / O  _  O",
                  sub = "Pair served people with similar others on measured traits.",
                  spec = "training", strength = "strong"),
  did      = list(name = "Untreated control group over time", notation = "O O X O O / O O _ O O",
                  sub = "Two groups tracked across a change that starts at one time.",
                  spec = "policy", strength = "strong"),
  its      = list(name = "Simple interrupted time series", notation = "O O O X O O O",
                  sub = "One series, a change at a known time.",
                  spec = "series", strength = "moderate"),
  cits     = list(name = "Interrupted time series with a comparison series",
                  notation = "O O O X O O O / O O O _ O O O",
                  sub = "One series interrupted at a known time, against a similar series that was not.",
                  spec = "comparison", strength = "strong"),
  synth    = list(name = "Synthetic control", notation = "O O X O O / S S _ S S",
                  sub = "One treated unit against a weighted blend of untreated units.",
                  spec = "synthetic", strength = "strong"),
  staggered = list(name = "Switching replications", notation = "O X O O / O O X O / O O O O",
                  sub = "Units adopt at different times. Each wave is compared with units not yet treated.",
                  spec = "switching", strength = "strong"),
  rdd      = list(name = "Regression discontinuity", notation = "C  O  X  O",
                  sub = "Assignment by a score cutoff.",
                  spec = "cutoff", strength = "strong"),
  iv       = list(name = "Instrumental variables", notation = "Z to D to Y",
                  sub = "An instrument for tangled take up.",
                  spec = "instrument", strength = "strong")
)

STRENGTH_WORDS <- c(none = "Identifies nothing", weak = "Weak", moderate = "Moderate",
                    strong = "Strong")

# The stylesheet and the browser code are read from disk and embedded.
app_css <- paste(readLines("www/app.css", warn = FALSE), collapse = "\n")
read_js <- function(name) paste(readLines(file.path("www", name), warn = FALSE), collapse = "\n")
brand_icon <- paste(readLines("icons/causality-icon-transparent.svg", warn = FALSE), collapse = "\n")

`%||%` <- function(a, b) if (is.null(a) || (length(a) == 1 && identical(a, ""))) b else a

# The small interaction layer: views, appearance, the tour, the chooser, the
# design finder, and the Help groups. It runs without a server round trip and
# is present the moment the page renders.
bootstrap_js <- "
window.Causality = (function () {
  var PALETTE_CLASS = { standard: '', deutan: 'cb-deut', protan: 'cb-prot',
                        tritan: 'cb-trit', mono: 'cb-mono' };
  function send(name, value) {
    if (window.Shiny && Shiny.setInputValue) Shiny.setInputValue(name, value, { priority: 'event' });
  }
  function repaintVisuals() {
    if (window.CausalityNotation) window.CausalityNotation.repaint();
    if (window.CausalityPlots) window.CausalityPlots.redraw();
  }

  function showView(name) {
    var views = document.querySelectorAll('.view');
    for (var i = 0; i < views.length; i++) {
      views[i].classList.toggle('is-on', views[i].getAttribute('data-view') === name);
    }
    var tabs = document.querySelectorAll('[data-view-tab]');
    for (var j = 0; j < tabs.length; j++) {
      tabs[j].setAttribute('aria-selected', String(tabs[j].getAttribute('data-view-tab') === name));
    }
    // The sticky sidebar sits just under the header, whose height depends
    // on the fonts, so it is measured rather than assumed.
    var hdr = document.querySelector('.app-header');
    if (hdr) document.documentElement.style.setProperty('--header-h', hdr.offsetHeight + 'px');
    // A figure drawn while its view was hidden had no width to fit, so it is
    // drawn again once the view shows.
    if (name === 'plan' && window.CausalityPlots) window.CausalityPlots.redrawPlan();
    window.scrollTo(0, 0);
    // Shiny pauses outputs it believes are hidden. A view revealed by a class
    // change is not something it hears about, so it is told.
    if (window.jQuery) jQuery(document).trigger('shown');
    send('view', name);
    repaintVisuals();
  }

  function setTheme(mode, quiet) {
    var light = mode === 'light';
    document.body.classList.toggle('light-mode', light);
    var b = document.getElementById('theme-toggle');
    if (b) b.textContent = light ? 'Switch to dark mode' : 'Switch to light mode';
    try { window.localStorage.setItem('causality-theme', light ? 'light' : 'dark'); } catch (e) {}
    if (!quiet) send('theme_mode', light ? 'light' : 'dark');
    repaintVisuals();
  }

  function setPalette(name, quiet) {
    if (!PALETTE_CLASS.hasOwnProperty(name)) return;
    Object.keys(PALETTE_CLASS).forEach(function (k) {
      if (PALETTE_CLASS[k]) document.body.classList.remove(PALETTE_CLASS[k]);
    });
    if (PALETTE_CLASS[name]) document.body.classList.add(PALETTE_CLASS[name]);
    var all = document.querySelectorAll('[data-palette]');
    for (var i = 0; i < all.length; i++) {
      all[i].setAttribute('aria-checked', String(all[i].getAttribute('data-palette') === name));
    }
    try { window.localStorage.setItem('causality-palette', name); } catch (e) {}
    if (!quiet) send('palette', name);
    repaintVisuals();
  }

  // The tour is defined here rather than in a separate file so the button
  // that opens it can never call into something that failed to load.
  var TOUR = [
    { t: 'What this app is for',
      b: 'Causality answers one kind of question: did a program, a policy, or a change cause a difference in some outcome. Not whether they moved together, but whether one caused the other.' },
    { t: 'Why a plain comparison misleads',
      b: 'People who take a program often differ from people who do not, before the program touches them. Compare the two groups directly and you measure both the program and those differences at once.' },
    { t: 'What a design does',
      b: 'Each study design stands in for what would have happened otherwise. Matching finds lookalikes. Designs over time use a comparison group or a blend of untreated units. A cutoff design uses people either side of a threshold.' },
    { t: 'Two numbers, every time',
      b: 'Every result shows the plain comparison crossed out beside the design estimate. The distance between them is what the design corrected, shown rather than asserted.' },
    { t: 'Evidence, not significance',
      b: 'Instead of a p value, each result reports the size of the effect, a Bayes factor for an effect against none, and a range where the effect most plausibly lies.' },
    { t: 'The assumption is always on screen',
      b: 'Each design leans on one assumption hardest. The app tests it and shows the verdict beside the estimate, so a number never appears without the check that licenses it.' },
    { t: 'Everything stays on your machine',
      b: 'Every statistic is computed here and nothing is uploaded. An optional local model can reword a finished result, and even that runs on your own computer.' }
  ];
  var tourIdx = 0, tourRoot = null, tourReturn = null;

  function tourClose() {
    if (tourRoot && tourRoot.parentNode) tourRoot.parentNode.removeChild(tourRoot);
    tourRoot = null;
    document.removeEventListener('keydown', tourKey);
    if (tourReturn && tourReturn.focus) tourReturn.focus();
  }
  function tourKey(e) {
    if (e.key === 'Escape') tourClose();
    if (e.key === 'ArrowRight') tourStep(1);
    if (e.key === 'ArrowLeft') tourStep(-1);
  }
  function tourStep(d) {
    tourIdx = Math.min(TOUR.length - 1, Math.max(0, tourIdx + d));
    tourPaint();
  }
  function button(cls, text, fn) {
    var b = document.createElement('button');
    b.type = 'button'; b.className = cls; b.textContent = text; b.onclick = fn;
    return b;
  }
  function tourPaint() {
    if (!tourRoot) return;
    var s = TOUR[tourIdx], last = tourIdx === TOUR.length - 1;
    // Built with DOM calls rather than an HTML string, so no nested quoting
    // is needed and there is nothing for an escape to get wrong.
    tourRoot.innerHTML = '';
    var card = document.createElement('div');
    card.className = 'wt-card';
    card.setAttribute('role', 'dialog');
    card.setAttribute('aria-modal', 'true');
    card.setAttribute('aria-labelledby', 'wt-title');
    var step = document.createElement('div');
    step.className = 'wt-step';
    step.textContent = 'Step ' + (tourIdx + 1) + ' of ' + TOUR.length;
    var h = document.createElement('h2');
    h.className = 'wt-title'; h.id = 'wt-title'; h.textContent = s.t;
    var p = document.createElement('p');
    p.className = 'wt-body'; p.textContent = s.b;
    var foot = document.createElement('div');
    foot.className = 'wt-foot';
    var dots = document.createElement('div');
    dots.className = 'wt-dots';
    for (var i = 0; i < TOUR.length; i++) {
      var dot = document.createElement('span');
      dot.className = i === tourIdx ? 'wt-dot on' : 'wt-dot';
      dots.appendChild(dot);
    }
    var acts = document.createElement('div');
    acts.className = 'wt-actions';
    // Skip is a visible way out on every slide but the last, where the
    // primary action already closes the tour.
    if (!last) acts.appendChild(button('wt-btn quiet', 'Skip', tourClose));
    if (tourIdx > 0) acts.appendChild(button('wt-btn', 'Back', function () { tourStep(-1); }));
    var fwd = button('wt-btn primary', last ? 'Start' : 'Next',
      function () { if (last) tourClose(); else tourStep(1); });
    acts.appendChild(fwd);
    foot.appendChild(dots); foot.appendChild(acts);
    card.appendChild(step); card.appendChild(h); card.appendChild(p); card.appendChild(foot);
    tourRoot.appendChild(card);
    fwd.focus();
  }
  function tourOpen() {
    tourClose();
    tourReturn = document.activeElement;
    tourIdx = 0;
    tourRoot = document.createElement('div');
    tourRoot.className = 'wt-overlay';
    tourRoot.onclick = function (e) { if (e.target === tourRoot) tourClose(); };
    document.body.appendChild(tourRoot);
    document.addEventListener('keydown', tourKey);
    tourPaint();
  }

  // The design finder walks the question tree from R/start.R. Every piece of
  // text reaches the page through textContent.
  var finderRoot = null, finderPath = [];
  function finderClose() {
    if (finderRoot && finderRoot.parentNode) finderRoot.parentNode.removeChild(finderRoot);
    finderRoot = null;
  }
  function finderPaint() {
    var F = window.CAUSALITY_FINDER;
    if (!F || !finderRoot) return;
    var at = finderPath[finderPath.length - 1];
    var card = finderRoot.firstChild;
    card.innerHTML = '';
    var head = document.createElement('div');
    head.className = 'finder-progress';
    var body = document.createElement('div');
    if (F.tree[at]) {
      var node = F.tree[at];
      head.textContent = 'Question ' + finderPath.length;
      var q = document.createElement('h2'); q.className = 'finder-q'; q.id = 'finder-title';
      q.textContent = node.q;
      var hp = document.createElement('p'); hp.className = 'finder-help'; hp.textContent = node.help;
      var list = document.createElement('div'); list.className = 'finder-answers';
      node.a.forEach(function (a) {
        var b = document.createElement('button');
        b.type = 'button'; b.className = 'finder-answer';
        b.textContent = a.label;
        if (a.note) { var sm = document.createElement('small'); sm.textContent = a.note; b.appendChild(sm); }
        b.onclick = function () { finderPath.push(a.go); finderPaint(); };
        list.appendChild(b);
      });
      body.appendChild(q); body.appendChild(hp); body.appendChild(list);
    } else {
      head.textContent = 'The design that fits';
      var res = document.createElement('div'); res.className = 'finder-result';
      var t = document.createElement('h3'); t.id = 'finder-title'; t.textContent = F.names[at];
      var why = document.createElement('p'); why.textContent = F.reasons[at];
      var nh = document.createElement('div'); nh.className = 'notation-host';
      nh.setAttribute('data-notation', at);
      var row = document.createElement('div'); row.className = 'btn-cluster';
      row.appendChild(button('btn btn-primary', 'Use this design', function () {
        finderClose(); selectDesign(at); showView('analyze');
      }));
      row.appendChild(button('btn', 'See its worked example', function () {
        finderClose(); pickSample(at);
      }));
      res.appendChild(t); res.appendChild(why); res.appendChild(nh); res.appendChild(row);
      body.appendChild(res);
    }
    var nav = document.createElement('div'); nav.className = 'finder-nav';
    nav.appendChild(button('btn btn-quiet', finderPath.length > 1 ? 'Back' : 'Close', function () {
      if (finderPath.length > 1) { finderPath.pop(); finderPaint(); } else finderClose();
    }));
    nav.appendChild(button('btn btn-quiet', 'Close', finderClose));
    card.appendChild(head); card.appendChild(body); card.appendChild(nav);
    var first = card.querySelector('.finder-answer, .btn-primary');
    if (first) first.focus();
    if (window.CausalityNotation) window.CausalityNotation.paint();
  }
  function openFinder() {
    finderClose();
    finderPath = ['start'];
    finderRoot = document.createElement('div');
    finderRoot.className = 'wt-overlay';
    finderRoot.onclick = function (e) { if (e.target === finderRoot) finderClose(); };
    var card = document.createElement('div');
    card.className = 'wt-card';
    card.setAttribute('role', 'dialog');
    card.setAttribute('aria-modal', 'true');
    card.setAttribute('aria-labelledby', 'finder-title');
    finderRoot.appendChild(card);
    document.body.appendChild(finderRoot);
    finderPaint();
  }

  function selectDesign(which) {
    var opts = document.querySelectorAll('[data-design]');
    for (var i = 0; i < opts.length; i++) {
      opts[i].setAttribute('aria-pressed', String(opts[i].getAttribute('data-design') === which));
    }
    send('design', which);
    closeChooser();
  }
  function closeChooser() {
    var c = document.getElementById('design-chooser');
    if (c) { c.classList.remove('open'); c.setAttribute('aria-hidden', 'true'); }
  }
  function setSource(src) {
    var b = document.querySelectorAll('[data-source]');
    for (var i = 0; i < b.length; i++) {
      b[i].setAttribute('aria-pressed', String(b[i].getAttribute('data-source') === src));
    }
    var drop = document.getElementById('file-field');
    if (drop) drop.style.display = src === 'sample' ? 'none' : '';
    send('data_source', src);
  }
  function pickSample(key) {
    setSource('sample');
    showView('analyze');
    send('pick_sample', key + ':' + Date.now());
  }

  return {
    showView: showView,
    setTheme: setTheme,
    toggleTheme: function () {
      setTheme(document.body.classList.contains('light-mode') ? 'dark' : 'light');
    },
    setPalette: setPalette,
    selectDesign: selectDesign,
    openChooser: function () {
      var c = document.getElementById('design-chooser');
      if (c) {
        c.classList.add('open'); c.setAttribute('aria-hidden', 'false');
        var b = c.querySelector('[aria-pressed=true], .design-opt');
        if (b) b.focus();
      }
    },
    closeChooser: closeChooser,
    openTour: tourOpen,
    // The tour opens over the page, so Help closes first and the tour
    // starts once the dialog has gone.
    openTourFromHelp: function () {
      var m = document.querySelector('.modal.show [data-bs-dismiss=modal], .modal.in [data-dismiss=modal]');
      if (m) m.click();
      setTimeout(tourOpen, 350);
    },
    openFinder: openFinder,
    toggleSamples: function () {
      var s = document.getElementById('start-samples');
      if (!s) return;
      s.classList.toggle('is-on');
      if (s.classList.contains('is-on')) {
        var first = s.querySelector('.sample-pick');
        if (first) first.focus();
      }
    },
    pickSample: pickSample,
    // A formatted report: the figures on screen go to the server as PNG
    // images, drawn in the light theme so they print well on paper.
    prepareReport: function (fmt) {
      if (!window.CausalityPlots) return;
      window.CausalityPlots.collectFigures(function (figs) {
        send('report_request', { fmt: fmt, figs: figs, t: Date.now() });
      });
    },
    startWithFile: function () {
      setSource('upload');
      showView('analyze');
      var f = document.getElementById('file');
      if (f) f.click();
    },
    setSource: setSource,
    helpGroup: function (id) {
      var panels = document.querySelectorAll('.help-panel');
      for (var i = 0; i < panels.length; i++) panels[i].classList.toggle('is-on', panels[i].id === id);
      var tabs = document.querySelectorAll('.help-group-btn');
      for (var j = 0; j < tabs.length; j++) {
        tabs[j].setAttribute('aria-selected', String(tabs[j].getAttribute('aria-controls') === id));
      }
    }
  };
})();

document.addEventListener('DOMContentLoaded', function () {
  var theme = null, palette = null;
  try {
    theme = window.localStorage.getItem('causality-theme');
    palette = window.localStorage.getItem('causality-palette');
  } catch (e) {}
  window.Causality.setTheme(theme === 'light' ? 'light' : 'dark', true);
  if (palette) window.Causality.setPalette(palette, true);
  document.addEventListener('keydown', function (e) {
    if (e.key === 'Escape') window.Causality.closeChooser();
  });
});

(function register() {
  if (window.Shiny && Shiny.addCustomMessageHandler) {
    Shiny.addCustomMessageHandler('set-palette', function (p) { window.Causality.setPalette(p, true); });
    Shiny.addCustomMessageHandler('set-theme', function (t) { window.Causality.setTheme(t, true); });
    Shiny.addCustomMessageHandler('causality-download', function (fmt) {
      var link = document.getElementById(fmt === 'docx' ? 'dl_report_docx' : 'dl_report_html');
      if (link) link.click();
    });
    Shiny.addCustomMessageHandler('scroll-to', function (id) {
      var el = document.getElementById(id);
      if (el) el.scrollIntoView({ behavior: 'smooth', block: 'start' });
    });
    // A Settings card that holds a model card reports the choice through
    // its attribute, read here, so the model name never passes through an
    // inline script string.
    document.addEventListener('click', function (e) {
      var m = e.target && e.target.closest ? e.target.closest('[data-model]') : null;
      if (!m) return;
      Shiny.setInputValue('pull_choice', m.getAttribute('data-model'), { priority: 'event' });
    });
  } else {
    setTimeout(register, 50);
  }
})();
"

# The page

# The header is the same on both views: the brand returns to Start, the
# switch moves between the two views, and the links open dialogs.
header_bar <- div(class = "app-header",
  tags$a(class = "brand", href = "#", onclick = "Causality.showView('start'); return false;",
    `aria-label` = paste(APP_NAME, "home"),
    span(class = "brand-icon", HTML(brand_icon)),
    span(class = "brand-text",
      span(class = "brand-mark", APP_NAME),
      span(class = "brand-tag", APP_TAG))),
  div(class = "view-switch", role = "tablist", `aria-label` = "Views",
    tags$button(type = "button", class = "view-btn", role = "tab", `data-view-tab` = "start",
      `aria-selected` = "true", onclick = "Causality.showView('start')", "Start"),
    tags$button(type = "button", class = "view-btn", role = "tab", `data-view-tab` = "analyze",
      `aria-selected` = "false", onclick = "Causality.showView('analyze')", "Analyze"),
    tags$button(type = "button", class = "view-btn", role = "tab", `data-view-tab` = "plan",
      `aria-selected` = "false", onclick = "Causality.showView('plan')", "Plan")),
  div(class = "header-spacer"),
  # One thing the app can set up for you, then two places to look things up,
  # with a gap between them because they are different kinds of thing.
  div(class = "header-links",
    actionLink("open_models", "Local models", class = "header-link"),
    span(class = "nav-gap", `aria-hidden` = "true"),
    actionLink("open_help", "Help", class = "header-link"),
    actionLink("open_settings", "Settings", class = "header-link")))

# The sidebar is numbered in the order a run is built: data, then design,
# then columns and settings, then the run itself. A reader who follows the
# numbers never has to wonder what comes next.
sidebar <- div(class = "sidebar",
  div(class = "side-step", id = "side-data",
    div(class = "side-head", span(class = "step-num", "1"), span(class = "side-label", "Data")),
    div(class = "seg", role = "group", `aria-label` = "Data source",
      tags$button(type = "button", class = "seg-btn", `data-source` = "upload",
        `aria-pressed` = "true", onclick = "Causality.setSource('upload')", "My file"),
      tags$button(type = "button", class = "seg-btn", `data-source` = "sample",
        `aria-pressed` = "false", onclick = "Causality.setSource('sample')", "Worked example")),
    # The file control is part of the static page. Inside a rendered output it
    # would be rebuilt whenever the design changed, clearing the chosen file
    # from view while the server still held it.
    div(id = "file-field", class = "field", style = "margin-top: 10px;",
      tags$label(class = "file-drop", `for` = "file",
        span(class = "fd-main", "Choose a file"),
        span(class = "fd-sub", "CSV, Excel, SPSS, Stata, or SAS"),
        tags$input(id = "file", type = "file", accept = paste(file_accept(), collapse = ","),
                   `aria-label` = "Choose a data file")),
      uiOutput("file_name")),
    uiOutput("source_detail")),
  div(class = "side-step", id = "side-design",
    div(class = "side-head", span(class = "step-num", "2"), span(class = "side-label", "Study design")),
    uiOutput("design_current"),
    uiOutput("detect_note")),
  div(class = "side-step",
    uiOutput("column_map"),
    uiOutput("design_controls"),
    uiOutput("optional_parts")),
  actionButton("run", "Run the analysis", class = "run-btn"),
  div(class = "side-actions",
    actionButton("show_guide", "Data format", class = "btn"),
    actionButton("reset", "Clear result", class = "btn btn-quiet")),
  div(class = "sidebar-foot",
    paste0(APP_NAME, " ", APP_VERSION, ". Copyright Abhik Roy, released under the PolyForm Noncommercial License 1.0.0.")))

# Bootstrap 5 through bslib, the same base the other apps in this family use,
# with every color it brings overridden by the app's own tokens in app.css.
ui <- fluidPage(
  theme = bslib::bs_theme(version = 5),
  title = APP_NAME,
  tags$head(
    tags$meta(name = "viewport", content = "width=device-width, initial-scale=1"),
    # No favicon is requested; the icon's letterforms do not survive at that size.
    tags$link(rel = "icon", href = "data:,"),
    tags$style(HTML(app_css)),
    show_me_script(),
    finder_script(DESIGNS),
    tags$script(HTML(read_js("notation.js"))),
    tags$script(HTML(read_js("plots.js"))),
    tags$script(HTML(bootstrap_js)),
    tags$script(HTML(read_js("guide.js")))
  ),
  header_bar,
  tags$main(
    div(class = "view is-on", `data-view` = "start", start_view(DESIGNS)),
    div(class = "view", `data-view` = "analyze",
      div(class = "shell", sidebar, div(class = "stage", uiOutput("results")))),
    div(class = "view", `data-view` = "plan", plan_view(DESIGNS))),
  # Hidden download links the report buttons trigger once the figures arrive.
  div(class = "visually-hidden", `aria-hidden` = "true",
    downloadButton("dl_report_html", "HTML report", tabindex = "-1"),
    downloadButton("dl_report_docx", "Word report", tabindex = "-1")),

  # The design chooser sits outside the views so it can cover everything.
  div(id = "design-chooser", class = "chooser", `aria-hidden` = "true",
    onclick = "if (event.target === this) Causality.closeChooser()",
    div(class = "chooser-panel", role = "dialog", `aria-modal` = "true",
      `aria-labelledby` = "chooser-title",
      div(class = "chooser-head",
        div(h2(id = "chooser-title", "Choose a study design"),
          div(class = "chooser-sub",
            "Grouped as in Shadish, Cook, and Campbell. Notation reads left to right in time: O is an observation, X is the treatment, and a dashed line marks groups not formed at random.")),
        tags$button(class = "btn", type = "button", onclick = "Causality.closeChooser()", "Close")),
      div(class = "chooser-body", uiOutput("design_groups"))))
)

# The server

server <- function(input, output, session) {

  # One place holds everything the session knows: the design in force, the
  # last result and its reading, the frame and settings that produced it
  # (kept so the placebo test can reuse them), and any detection note.
  state <- reactiveValues(design = "matching", result = NULL, interp = NULL,
                          detect = NULL, upload = NULL, file_name = NULL,
                          rundata = NULL, runspec = NULL)
  model_text <- reactiveVal(NULL)

  # Preferences are read once when a session starts and pushed to the page,
  # so the palette and theme a reader chose last time are in place before
  # anything is drawn. Each change is written back as it happens.
  prefs <- read_prefs()
  pref_url <- reactiveVal(prefs$ollama_url)
  pref_model <- reactiveVal(prefs$ollama_model)
  session$sendCustomMessage("set-palette", prefs$palette)
  session$sendCustomMessage("set-theme", prefs$theme)
  observeEvent(input$palette, write_prefs(list(palette = input$palette)), ignoreInit = TRUE)
  observeEvent(input$theme_mode, write_prefs(list(theme = input$theme_mode)), ignoreInit = TRUE)

  # A new design or a new file makes the old result describe something no
  # longer on screen, so it goes.
  clear_result <- function() {
    state$result <- NULL; state$interp <- NULL; model_text(NULL)
  }

  observeEvent(input$design, {
    if (input$design %in% names(DESIGNS)) {
      state$design <- input$design
      state$detect <- NULL
    }
  })

  # The design in force, with its notation, a button that opens the grouped
  # chooser, and a way into the finder for anyone unsure.
  output$design_current <- renderUI({
    d <- DESIGNS[[state$design]]
    div(class = "current-design",
      div(class = "cd-top",
        span(class = "cd-name", d$name),
        tags$button(class = "cd-change", type = "button",
          onclick = "Causality.openChooser()", "Change")),
      div(class = "cd-sub", d$sub),
      div(class = "notation-host in-card", `data-notation` = state$design, `data-compact` = NA),
      tags$button(class = "cd-finder", type = "button", onclick = "Causality.openFinder()",
                  "Not sure? Answer a few questions"))
  })

  # The chooser body, built from the group list so the order and the group
  # names come from one place and match the book.
  output$design_groups <- renderUI({
    cur <- state$design
    tagList(lapply(DESIGN_GROUPS, function(g) {
      div(class = "chooser-group",
        div(class = "cg-head", span(class = "cg-name", g$group), span(class = "cg-note", g$note)),
        div(class = "cg-items",
          lapply(g$designs, function(key) {
            d <- DESIGNS[[key]]
            tags$button(class = paste("design-opt", paste0("strength-", d$strength)),
              type = "button", `data-design` = key,
              `aria-pressed` = tolower(as.character(key == cur)),
              onclick = sprintf("Causality.selectDesign('%s')", key),
              span(class = "d-title", d$name),
              span(class = "d-notation", d$notation),
              span(class = "d-sub", d$sub),
              span(class = "d-strength", STRENGTH_WORDS[[d$strength]]))
          })))
    }))
  })

  # A file arrives: read it in whatever format it is, guess the design from
  # its columns, and say what was guessed and why. The guess never locks
  # anything.
  observeEvent(input$file, {
    fp <- input$file
    if (is.null(fp)) return(NULL)
    got <- read_any(fp$datapath, fp$name)
    if (!isTRUE(got$ok)) {
      state$upload <- NULL; state$file_name <- NULL
      showNotification(got$message, type = "error", duration = NULL)
      return(NULL)
    }
    state$upload <- got$data
    state$file_name <- sprintf("%s, %s rows, %s columns", fp$name,
                               format(nrow(got$data), big.mark = ","), ncol(got$data))
    det <- detect_design(state$upload)
    state$design <- det$design
    state$detect <- det
    clear_result()
  })

  # The name of the file in use, with its size, so a reader can see at a
  # glance which file the run will read.
  output$file_name <- renderUI({
    if (is.null(state$file_name)) return(NULL)
    div(class = "file-name", state$file_name)
  })

  output$detect_note <- renderUI({
    det <- state$detect
    if (is.null(det)) return(NULL)
    div(class = paste0("detect-note conf-", det$confidence),
      span(class = "dn-head", sprintf("Suggested from your columns: %s", DESIGNS[[det$design]]$name)),
      span(class = "dn-reason", det$reason))
  })

  # With the worked example chosen, the sidebar says what it is and what
  # effect it holds; with no file yet, it says what the design needs.
  output$source_detail <- renderUI({
    src <- input$data_source %||% "upload"
    spec <- design_spec(state$design)
    if (src == "sample") {
      div(class = "field", style = "margin-top: 10px;",
        tags$strong(spec$label),
        div(class = "hint", spec$blurb))
    } else if (is.null(state$upload)) {
      div(class = "hint", upload_hint(state$design))
    } else NULL
  })

  # After an upload, one control per part of the design, filled with a first
  # guess. A choice already made survives a redraw as long as the column
  # still exists, so changing design does not wipe the work.
  output$column_map <- renderUI({
    if ((input$data_source %||% "upload") == "sample") return(NULL)
    df <- state$upload
    if (is.null(df)) return(NULL)
    design <- state$design
    roles <- DESIGN_ROLES[[design]]
    guess <- guess_roles(df, design)
    cols <- names(df)
    tagList(
      div(class = "side-head", span(class = "step-num", "3"), span(class = "side-label", "Columns")),
      div(class = "hint", style = "margin: -4px 0 10px;", "Check which column plays each part."),
      lapply(names(roles), function(r) {
        id <- paste0("role_", r)
        prev <- isolate(input[[id]])
        if (r == "covariates") {
          sel <- if (length(prev) && all(prev %in% cols)) prev else guess$covariates
          div(class = "field role-field",
            checkboxGroupInput(id, roles[[r]], choices = cols, selected = sel))
        } else {
          sel <- if (length(prev) == 1 && prev %in% cols) prev else guess[[r]] %||% ""
          div(class = "field role-field",
            selectInput(id, roles[[r]], choices = c("Choose a column" = "", cols),
                        selected = sel, selectize = FALSE))
        }
      }))
  })

  # Each design shows only the settings it needs, starting from a value read
  # from the data where one makes sense.
  output$design_controls <- renderUI({
    d <- state$design
    src <- input$data_source %||% "upload"
    df <- state$upload
    guess <- if (src != "sample" && !is.null(df)) guess_roles(df, d) else list()
    mid <- function(role, fallback) {
      col <- guess[[role]]
      if (src == "sample" || is.null(col) || !is.numeric(df[[col]])) return(fallback)
      signif(stats::median(df[[col]], na.rm = TRUE), 4)
    }
    number_field <- function(id, label, value, hint) {
      div(class = "field",
        tags$label(`for` = id, label),
        tags$input(id = id, type = "number", value = value, step = "any",
          onchange = sprintf("Shiny.setInputValue('%s', this.value)", id)),
        div(class = "hint", hint))
    }
    ctl <- switch(d,
      matching = div(class = "control-row",
        tags$label(`for` = "caliper", "Caliper width",
          span(class = "control-val", id = "caliper_val", "0.20")),
        tags$input(id = "caliper", type = "range", min = "0.05", max = "0.5",
          step = "0.05", value = "0.20",
          oninput = paste(
            "document.getElementById('caliper_val').textContent = (+this.value).toFixed(2);",
            "Shiny.setInputValue('caliper', this.value)")),
        div(class = "hint", "How close a match must be, in standard deviations of the score. Smaller is stricter.")),
      did = number_field("adopt", "Adoption period", mid("time", sample_specs$policy$adopt),
        "The first period in which adopting units had the change."),
      synth = number_field("adopt", "Adoption period", mid("time", sample_specs$synthetic$adopt),
        "The first period in which the treated unit had the change."),
      its = number_field("intervention", "Interruption period", mid("time", sample_specs$series$intervention),
        "The first period in which the program was in place."),
      cits = number_field("intervention", "Interruption period", mid("time", sample_specs$comparison$intervention),
        "The first period in which the treated series had the program."),
      rdd = number_field("cutoff", "Cutoff value", mid("running", sample_specs$cutoff$cutoff),
        "The score at or above which the program applies."),
      NULL)
    if (is.null(ctl)) return(NULL)
    tagList(div(class = "side-head", style = "margin-top: 8px;",
                span(class = "step-num", if (src == "sample") "3" else "4"),
                span(class = "side-label", "Settings")), ctl)
  })

  # Optional parts sit in a closed section under the settings, so a first run
  # needs none of them and they never crowd the required choices. They work
  # for a worked example too, on its own columns.
  output$optional_parts <- renderUI({
    d <- state$design
    roles <- OPTIONAL_ROLES[[d]]
    if (is.null(roles)) return(NULL)
    src <- input$data_source %||% "upload"
    df <- if (src == "sample") sample_frame(d) else state$upload
    if (is.null(df)) return(NULL)
    cols <- names(df)
    num <- cols[vapply(df, is.numeric, logical(1))]
    taken_roles <- if (src == "sample") sample_roles(d)
                   else setNames(lapply(names(DESIGN_ROLES[[d]]), function(r) input[[paste0("role_", r)]]),
                                 names(DESIGN_ROLES[[d]]))
    taken <- unlist(taken_roles)
    taken_traits <- unlist(taken_roles$covariates)
    chosen <- any(vapply(names(roles), function(r) {
      v <- isolate(input[[paste0("opt_", r)]]); length(v) > 0 && any(nzchar(v)) }, logical(1)))
    tags$details(class = "optional-parts", open = if (chosen) NA,
      tags$summary(class = "optional-summary", span("Optional parts"),
        span(class = "optional-note", optional_summary(d))),
      lapply(names(roles), function(r) {
        id <- paste0("opt_", r)
        prev <- isolate(input[[id]])
        pool <- if (r == "subgroup") setdiff(cols, setdiff(taken, taken_traits)) else setdiff(num, taken)
        if (r %in% MULTI_ROLES) {
          div(class = "field role-field",
            checkboxGroupInput(id, roles[[r]], choices = pool, selected = intersect(prev, pool)))
        } else {
          sel <- if (length(prev) == 1 && prev %in% pool) prev else ""
          div(class = "field role-field",
            selectInput(id, roles[[r]], choices = c("None" = "", pool),
                        selected = sel, selectize = FALSE))
        }
      }))
  })

  # Formatted reports. The page gathers the figures as PNG images and sends
  # them; the server checks them, builds the file, and asks the page to click
  # the matching hidden download link.
  report_file <- reactiveVal(NULL)
  observeEvent(input$report_request, {
    req <- input$report_request
    res <- state$result
    if (is.null(res) || is.null(req$fmt) || !req$fmt %in% c("html", "docx")) return(NULL)
    figs <- clean_figures(req$figs)
    path <- tempfile(fileext = paste0(".", req$fmt))
    ok <- tryCatch({
      name <- design_full_name(res$design)
      if (req$fmt == "html") writeLines(build_html_report(res, state$interp, name, figs), path, useBytes = TRUE)
      else build_docx_report(res, state$interp, name, figs, path)
      TRUE
    }, error = function(e) { showNotification(conditionMessage(e), type = "error", duration = NULL); FALSE })
    if (!ok) return(NULL)
    report_file(list(path = path, fmt = req$fmt))
    session$sendCustomMessage("causality-download", req$fmt)
  })
  report_handler <- function(fmt) downloadHandler(
    filename = function() paste0("causality-", state$result$design %||% "result", "-report.", fmt),
    content = function(path) {
      rf <- report_file()
      if (is.null(rf) || rf$fmt != fmt || !file.exists(rf$path))
        return(writeLines("Use the report buttons under a result to build this file.", path))
      file.copy(rf$path, path, overwrite = TRUE)
    })
  output$dl_report_html <- report_handler("html")
  output$dl_report_docx <- report_handler("docx")

  # Planning. The numbers follow the inputs at once; the simulation runs only
  # when asked, since it runs the estimator hundreds of times.
  plan_sim <- reactiveVal(NULL)
  plan_now <- reactive({
    d <- input$plan_design %||% PLAN_ORDER[1]
    if (!d %in% names(PLAN_INPUTS)) d <- PLAN_ORDER[1]
    p <- read_plan_inputs(d, input)
    eff <- suppressWarnings(as.numeric(input$plan_effect %||% 0.3))
    if (!is.finite(eff) || eff <= 0) eff <- 0.3
    eff <- min(5, eff)
    target <- suppressWarnings(as.numeric(input$plan_target %||% 0.8))
    if (!target %in% c(0.8, 0.9)) target <- 0.8
    plan_summary(d, p, eff, target)
  })
  observeEvent(list(input$plan_design, input$plan_effect, input$plan_target), plan_sim(NULL), ignoreInit = TRUE)
  output$plan_inputs <- renderUI(plan_inputs_ui(input$plan_design %||% PLAN_ORDER[1]))
  output$plan_result <- renderUI({
    pl <- plan_now()
    session$sendCustomMessage("causality-plan", wire_plan(pl, plan_sim()))
    plan_result_ui(pl, DESIGNS, plan_sim())
  })
  observeEvent(input$plan_simulate, {
    pl <- plan_now()
    sim <- withProgress(message = "Running 200 simulated studies", value = 0.5,
      tryCatch(plan_simulate(pl$design, pl$inputs, pl$effect, reps = 200), error = function(e) NULL))
    plan_sim(sim)
  })
  for (id in c("plan_inputs", "plan_result")) outputOptions(output, id, suspendWhenHidden = FALSE)

  # The data guide opens on request; it is reference, not a step.
  observeEvent(input$show_guide, showModal(guide_modal(state$design)))

  # Clearing asks first. A result is cheap to lose and dear to recompute on a
  # large file.
  observeEvent(input$reset, {
    showModal(modalDialog(
      title = "Clear the result",
      "This clears the current result. Your data and design stay as they are.",
      easyClose = TRUE,
      footer = tagList(modalButton("Keep it"),
                       actionButton("reset_confirm", "Clear it", class = "btn btn-primary"))))
  })
  observeEvent(input$reset_confirm, { clear_result(); removeModal() })

  # The one place data enters the analysis. Validation catches the failures
  # that can be named in advance; anything it misses is caught around the run,
  # so a bad file produces a message and leaves the app running.
  do_run <- function() {
    design <- state$design
    src <- input$data_source %||% "upload"
    df <- if (src == "sample") sample_frame(design) else state$upload
    if (is.null(df)) {
      showNotification("Choose a file first, or switch the data to the worked example.", type = "warning")
      return(invisible(NULL))
    }
    spec <- if (src == "sample") optional_choices(design, input, sample_roles(design))
            else mapped_roles(design, input)
    params <- read_params(design, input, src)
    df <- prepare_frame(design, df, spec)
    problem <- validate_roles(df, design, spec, params)
    if (is.null(problem)) problem <- validate_optional(df, design, spec)
    if (!is.null(problem)) {
      showNotification(problem, type = "warning", duration = NULL)
      return(invisible(NULL))
    }
    spec <- c(spec, params)
    out <- withProgress(message = "Running the analysis", value = 0.4,
      tryCatch(run_design(design, df, spec), error = function(e) e))
    if (inherits(out, "error")) {
      showNotification(paste("The analysis could not finish:", conditionMessage(out),
                             "Check the column choices and try again."),
                       type = "error", duration = NULL)
      return(invisible(NULL))
    }
    model_text(NULL)
    session$sendCustomMessage("causality-plot", out$wire)
    state$result <- out$res
    state$interp <- out$interp
    state$rundata <- df
    state$runspec <- spec
  }
  # Run is the only control that computes anything.
  observeEvent(input$run, do_run())

  # A worked example picked on the Start screen or in the finder: set the
  # design, switch to the example data, and run it at once.
  observeEvent(input$pick_sample, {
    key <- sub(":.*$", "", input$pick_sample)
    if (!key %in% names(DESIGNS)) return(NULL)
    state$design <- key
    state$detect <- NULL
    design <- key
    df <- sample_frame(design)
    spec <- c(sample_roles(design), read_params(design, list(), "sample"))
    out <- tryCatch(run_design(design, df, spec), error = function(e) e)
    if (inherits(out, "error")) {
      showNotification(conditionMessage(out), type = "error")
      return(NULL)
    }
    model_text(NULL)
    session$sendCustomMessage("causality-plot", out$wire)
    state$result <- out$res; state$interp <- out$interp
    state$rundata <- df; state$runspec <- spec
  })

  output$results <- renderUI({
    res <- state$result
    if (is.null(res)) return(empty_state(state$design))
    reading_panel(res, state$interp)
  })

  # The Analyze view starts hidden, and Shiny would otherwise hold back every
  # output in it until it noticed the view, which a class change does not
  # announce. These outputs are small, so they are always kept current.
  for (id in c("results", "design_current", "detect_note", "source_detail", "column_map",
               "design_controls", "file_name", "design_groups", "optional_parts")) {
    outputOptions(output, id, suspendWhenHidden = FALSE)
  }

  # Placebo refutation for the designs where reshuffling is fast and clean.
  observeEvent(input$placebo, {
    res <- state$result; df <- state$rundata; spec <- state$runspec
    if (is.null(res) || is.null(df) || is.null(spec)) return(NULL)
    real <- switch(res$design, did = res$did, its = res$level, rdd = res$jump)
    p <- withProgress(message = "Running 200 placebo versions", value = 0.5,
      tryCatch(run_placebo(res$design, df, spec, real, B = 200,
                           intervention = if (res$design == "its") res$intervention_time),
               error = function(e) e))
    if (inherits(p, "error")) {
      showNotification(paste("The placebo test could not finish:", conditionMessage(p)),
                       type = "error", duration = NULL)
      return(NULL)
    }
    showModal(placebo_modal(p, res$design))
  })

  # Restating with a local model. The answer appears below the computed
  # reading, labeled with the model that wrote it, and never replaces it.
  output$model_controls <- renderUI({
    held <- tryCatch(ollama_status(pref_url())$models, error = function(e) character(0))
    div(class = "model-row-ctl",
      actionButton("restate", "Restate with the local model", class = "btn"),
      if (length(held) > 1)
        selectInput("restate_model", NULL, choices = held, selectize = FALSE,
                    selected = isolate(pref_model()), width = "180px"))
  })

  observeEvent(input$restate, {
    interp <- state$interp
    res <- state$result
    if (is.null(interp)) return(NULL)
    model <- input$restate_model %||% pref_model()
    prompt <- build_llm_prompt(interp, "general audience", evidence_line(evidence_for(res)))
    out <- withProgress(message = "Asking the local model", value = 0.5,
                        restate_with_model(prompt, pref_url(), model))
    model_text(if (isTRUE(out$ok)) list(ok = TRUE, text = out$text, model = model)
               else list(ok = FALSE, text = out$message))
    if (isTRUE(out$ok)) session$sendCustomMessage("scroll-to", "model-answer-block")
  })

  # The answer arrives as one string with blank lines in it. It is split
  # into paragraphs and labeled with the model that wrote it, so a reader
  # can always tell whose words they are reading.
  output$model_out <- renderUI({
    answer <- model_text()
    if (is.null(answer)) return(NULL)
    if (!isTRUE(answer$ok)) {
      return(div(class = "model-trouble",
        tags$p(answer$text),
        actionButton("open_setup", "Set up a local model", class = "btn btn-primary")))
    }
    parts <- trimws(unlist(strsplit(answer$text, "\n[[:space:]]*\n")))
    parts <- parts[nzchar(parts)]
    div(id = "model-answer-block", class = "model-answer-block",
      div(class = "model-answer-head",
        span(class = "model-badge", answer$model),
        span(class = "model-note", "A rewording of the findings above. The numbers above are the computed ones.")),
      lapply(parts, function(p) tags$p(class = "model-answer", p)))
  })

  # Downloads build their file from current state at request time, so what
  # leaves the app always matches what is on screen. The design comes from the
  # result, not the chooser, since someone may pick a new design and export
  # before running it.
  output$dl_report <- downloadHandler(
    filename = function() paste0("causality-", state$result$design %||% "result", "-writeup.txt"),
    content = function(path) {
      if (is.null(state$result)) return(writeLines("Run an analysis first; there is no result to write up yet.", path))
      d <- state$result$design
      writeLines(build_report(state$result, state$interp, design_full_name(d)), path)
    })
  output$dl_code <- downloadHandler(
    filename = function() paste0("causality-", state$result$design %||% "result", "-reproduce.R"),
    content = function(path) {
      if (is.null(state$result)) return(writeLines("# Run an analysis first; there is no result to reproduce yet.", path))
      d <- state$result$design
      writeLines(build_r_code(d, state$runspec, design_full_name(d), state$result), path)
    })
  template <- function(key, maker) downloadHandler(
    filename = function() paste0("causality-template-", key, ".csv"),
    content = function(path) readr::write_csv(maker(), path))
  output$dl_template_matching <- template("matching", make_training_sample)
  output$dl_template_did <- template("before-after", make_policy_sample)

  # Help and Settings open as dialogs rather than views: they are things to
  # consult and leave, not places to work.
  observeEvent(input$open_help, {
    showModal(modalDialog(title = NULL, size = "xl", easyClose = TRUE,
      footer = modalButton("Close"),
      h2("Help"), help_body()))
  })

  observeEvent(input$open_settings, {
    cur <- input$palette %||% prefs$palette
    showModal(modalDialog(title = NULL, size = "l", easyClose = TRUE,
      footer = modalButton("Close"),
      h2("Settings"),
      div(class = "settings-group",
        div(class = "settings-label", "Appearance"),
        tags$button(id = "theme-toggle", type = "button", class = "btn",
          onclick = "Causality.toggleTheme()",
          if (identical(input$theme_mode %||% prefs$theme, "light")) "Switch to dark mode"
          else "Switch to light mode")),
      div(class = "settings-group",
        div(class = "settings-label", "Color settings"),
        div(class = "palette-list", role = "radiogroup", `aria-label` = "Color settings",
          lapply(PALETTE_NAMES, function(p) {
            tags$button(type = "button", class = "palette-choice", role = "radio",
              `data-palette` = p, `aria-checked` = if (p == cur) "true" else "false",
              onclick = sprintf("Causality.setPalette('%s')", p),
              span(class = "pc-name", PALETTE_LABELS[[p]][1]),
              span(class = "pc-note", PALETTE_LABELS[[p]][2]),
              palette_swatch(p))
          })),
        tags$p(class = "hint", "Deuteranopia and protanopia are separate settings because the two lose the red to green axis differently: under protanopia the red end also darkens, so colors that stay apart for one can collapse for the other.")),
      div(class = "settings-group",
        div(class = "settings-label", "Local model"),
        textInput("ollama_url", "Address", value = isolate(pref_url())),
        textInput("ollama_model", "Model name", value = isolate(pref_model())),
        tags$p(class = "hint", "Used only by Restate with the local model. Local models in the header sets one up.")),
      tags$p(class = "colophon", paste0(APP_NAME, " ", APP_VERSION,
        ". Built with R and Shiny. Copyright Abhik Roy, released under the PolyForm Noncommercial License 1.0.0."))))
  })

  # Settings fields are checked for shape before they are stored, and an
  # address that names another computer is said out loud, since anything
  # sent to it leaves this machine.
  observeEvent(input$ollama_url, {
    if (!valid_model_address(input$ollama_url)) return(NULL)
    pref_url(input$ollama_url)
    write_prefs(list(ollama_url = input$ollama_url))
    if (!is_local_address(input$ollama_url)) {
      showNotification("That address is another computer, not this one. When you ask for a restatement, the findings will be sent there. Use localhost to keep everything on this machine.",
                       type = "warning", duration = 12)
    }
  }, ignoreInit = TRUE)
  observeEvent(input$ollama_model, {
    if (!valid_model_name(input$ollama_model)) return(NULL)
    pref_model(input$ollama_model)
    write_prefs(list(ollama_model = input$ollama_model))
  }, ignoreInit = TRUE)

  # Local model setup, in three steps. Which step a reader is on is a fact
  # about the machine, computed from what is installed and running rather
  # than remembered.
  setup_note <- reactiveVal(NULL)
  machine <- reactiveVal(NULL)
  setup_tick <- reactiveVal(0)
  runtime_now <- reactive({ setup_tick(); runtime_state(pref_url()) })

  show_models_modal <- function() {
    showModal(modalDialog(title = NULL, size = "l", easyClose = TRUE,
      footer = modalButton("Close"),
      h2("Set up a local language model"),
      tags$p(class = "modal-lede", paste0(
        "Optional. A model rewords a finished result in plainer sentences and never changes a number. Nothing in ",
        APP_NAME, " depends on one, and everything below happens on this machine.")),
      uiOutput("model_setup")))
  }
  observeEvent(input$open_models, show_models_modal())
  observeEvent(input$open_setup, { removeModal(); show_models_modal() })

  output$model_setup <- renderUI({
    st <- runtime_now()
    route <- input$setup_route %||% prefs$setup_route
    rep <- machine()
    opts <- model_options()
    state_of <- c(route = "done",
      runtime = if (st$running) "done" else if (st$installed) "part" else "now",
      model = if (length(st$models) > 0) "done" else if (st$installed) "now" else "wait")
    step <- function(number, key, title, body) {
      s <- state_of[[key]]
      div(class = paste0("setup-step is-", s),
        div(class = "step-head",
          span(class = "step-number", number), h3(title),
          span(class = "step-state", switch(s, done = "Done", part = "Almost", wait = "Waiting", "Now"))),
        div(class = "step-body", body))
    }
    status_line <- if (st$running) {
      div(class = "setup-status ready", tags$strong("A runtime is answering on this machine."),
        span(if (length(st$models)) paste("Models present:", paste(st$models, collapse = ", "))
             else "No model has been downloaded into it yet."))
    } else if (st$installed) {
      div(class = "setup-status partial", tags$strong("The runtime is installed but not answering."),
        span("Starting it takes a few seconds."))
    } else {
      div(class = "setup-status missing", tags$strong("No runtime found on this machine."),
        span("Nothing is installed and nothing has been downloaded."))
    }
    route_body <- tagList(
      radioButtons("setup_route", NULL,
        choiceNames = list("Use Ollama installed on this computer. The app checks for it and tells you what to run.",
                           "Let the app download Ollama into its own folder and run it from there."),
        choiceValues = c("guided", "managed"), selected = route),
      tags$p(class = "step-note", if (identical(route, "managed"))
        "Nothing is installed into the system, and deleting that one folder undoes all of it."
        else "The app runs nothing on your behalf in this route. It only checks whether the runtime has appeared."))
    runtime_body <- if (identical(route, "managed") && st$managed_available) {
      tagList(
        tags$p(if (is.na(st$managed_path))
          "A one time download from the vendor's release page, checked against the checksum published with it before it is opened."
          else paste("Installed in this app's own folder at", st$managed_path, "and removable from here.")),
        div(class = "btn-cluster",
          if (is.na(st$managed_path)) actionButton("run_install", "Download and install", class = "btn btn-primary"),
          actionButton("run_start", "Start it", class = "btn"),
          actionButton("run_recheck", "Check again", class = "btn"),
          if (!is.na(st$managed_path)) actionButton("drop_runtime", "Remove the runtime", class = "btn btn-quiet")))
    } else if (identical(route, "managed")) {
      tagList(tags$p(paste("A managed runtime is not offered on", st$platform$label, "yet. The first route works everywhere.")),
        div(class = "btn-cluster", actionButton("run_recheck", "Check again", class = "btn")))
    } else {
      tagList(tags$p("On this machine that is one line in a terminal:"),
        tags$code(class = "pull-line", st$command),
        div(class = "btn-cluster",
          if (st$installed && !st$running) actionButton("run_start", "Start it", class = "btn"),
          actionButton("run_recheck", "Check again", class = "btn")))
    }
    fits <- if (is.null(rep)) NULL else model_fit(rep)
    picked <- input$pull_choice %||% (if (is.null(rep)) "" else recommended_model(rep))
    model_body <- tagList(
      if (is.null(rep)) {
        div(class = "setup-scan",
          tags$p("The app can check this computer so the list says which models will run well here. It reads the operating system, the memory, the core count, and whether a graphics processor is present. Nothing else, and nothing leaves this machine."),
          actionButton("scan_machine", "Check this computer", class = "btn"))
      } else {
        div(class = "setup-scan",
          tags$p(sprintf("%s, %s of memory, %s cores%s.", rep$os,
            if (is.finite(rep$ram_gb)) paste0(rep$ram_gb, " GB") else "an unknown amount",
            if (is.finite(rep$cores)) rep$cores else "an unknown number of",
            if (isTRUE(rep$accelerated)) ", with graphics acceleration" else "")),
          tags$p(tags$strong(paste("Suggested here:", recommended_model(rep)))))
      },
      div(class = "model-grid", role = "radiogroup", `aria-label` = "Choose a model",
        lapply(seq_along(opts), function(i) {
          m <- opts[[i]]
          fit <- if (is.null(fits)) NULL else fits[i]
          chosen <- identical(picked, m$id)
          held <- any(sub(":.*$", "", st$models) == m$id)
          tags$button(type = "button",
            class = paste0("model-card", if (!is.null(fit)) paste0(" fit-", gsub(" ", "-", fit)),
                           if (chosen) " selected"),
            role = "radio", `aria-checked` = if (chosen) "true" else "false",
            `data-model` = m$id,
            h4(m$name),
            div(class = "card-flags",
              if (!is.null(fit)) span(class = "fit", fit),
              if (held) span("Already downloaded")),
            tags$ul(tags$li(m$download), tags$li(m$memory), tags$li(m$speed)),
            tags$p(tags$strong("Good for: "), m$good),
            tags$p(class = "tradeoff", tags$strong("The catch: "), m$tradeoff))
        })),
      if (st$installed) {
        already <- nzchar(picked) && any(sub(":.*$", "", st$models) == picked)
        div(class = "btn-cluster",
          if (already) actionButton("use_model", paste("Use", picked), class = "btn btn-primary")
          else actionButton("run_pull", if (nzchar(picked)) paste("Download", picked) else "Pick a model above",
                            class = if (nzchar(picked)) "btn btn-primary" else "btn",
                            disabled = if (nzchar(picked)) NULL else NA),
          if (already) actionButton("drop_model", paste("Remove", picked), class = "btn btn-quiet"))
      } else tags$p(class = "step-note", "A model can be downloaded here once a runtime exists."))
    tagList(status_line,
      div(class = "step-stack",
        step("1", "route", "Choose how to set it up", route_body),
        step("2", "runtime", "Get the runtime running", runtime_body),
        step("3", "model", "Pick and download a model", model_body)),
      if (!is.null(setup_note())) div(class = "setup-note", role = "status", setup_note()))
  })

  observeEvent(input$setup_route, write_prefs(list(setup_route = input$setup_route)), ignoreInit = TRUE)

  # These controls act on the machine running the app, so they only act for
  # someone sitting at that machine. The address comes from the socket, not
  # from anything the page sends.
  local_client <- client_is_local(session$request)
  remote_refused <- function() {
    if (local_client) return(FALSE)
    setup_note("This copy of Causality is being reached over a network, so it will not download, start, remove, or read anything on the computer serving it. Run Causality on your own computer to set up a model.")
    TRUE
  }
  # R answers one request at a time, so presses that arrive during a long
  # install queue up. Anything within a minute of a run starting is dropped.
  run_started <- reactiveVal(0)
  too_soon <- function() {
    now <- as.numeric(Sys.time())
    if (now - run_started() < 60) return(TRUE)
    run_started(now)
    FALSE
  }

  observeEvent(input$scan_machine, { if (!remote_refused()) machine(machine_report()) })
  observeEvent(input$run_recheck, { setup_tick(setup_tick() + 1); setup_note(NULL) })
  observeEvent(input$run_install, {
    if (remote_refused()) return(NULL)
    if (too_soon()) { setup_note("That is already running. A first install takes several minutes."); return(NULL) }
    withProgress(message = "Setting up the runtime", value = 0.1, {
      res <- managed_install(function(text) setProgress(detail = text))
      if (isTRUE(res$ok)) {
        started <- managed_start(pref_url(), function(text) setProgress(detail = text))
        setup_note(paste(res$message, started$message))
      } else setup_note(res$message)
    })
    run_started(0); setup_tick(setup_tick() + 1)
  })
  observeEvent(input$run_start, {
    if (remote_refused()) return(NULL)
    if (too_soon()) { setup_note("The server is already starting. Give it a moment."); return(NULL) }
    res <- withProgress(message = "Starting the runtime", value = 0.5,
                        managed_start(pref_url(), function(text) setProgress(detail = text)))
    run_started(0); setup_note(res$message); setup_tick(setup_tick() + 1)
  })
  # Choosing a model that is already downloaded makes it the one Restate
  # uses, without downloading it again.
  observeEvent(input$use_model, {
    name <- input$pull_choice
    req(valid_model_name(name))
    pref_model(name); write_prefs(list(ollama_model = name)); model_text(NULL)
    setup_note(paste(name, "is the model this app will use."))
  })
  observeEvent(input$run_pull, {
    if (remote_refused()) return(NULL)
    name <- input$pull_choice
    req(name)
    res <- withProgress(message = paste("Downloading", name), value = 0.3,
                        pull_model(name, function(text) setProgress(detail = text)))
    setup_note(res$message)
    if (isTRUE(res$ok)) { pref_model(name); write_prefs(list(ollama_model = name)); model_text(NULL) }
    setup_tick(setup_tick() + 1)
  })
  # Removal asks first. A download can be repeated; a deletion of several
  # gigabytes the reader did not mean to make cannot be undone from here.
  observeEvent(input$drop_model, {
    name <- input$pull_choice
    req(valid_model_name(name))
    showModal(modalDialog(title = paste("Remove", name),
      "This deletes the model from the runtime's store on this machine. It can be downloaded again at any time.",
      footer = tagList(modalButton("Keep it"),
                       actionButton("drop_model_ok", paste("Remove", name), class = "btn btn-primary"))))
  })
  observeEvent(input$drop_model_ok, {
    if (remote_refused()) return(NULL)
    name <- input$pull_choice
    removeModal()
    res <- remove_model(name)
    setup_note(res$message); setup_tick(setup_tick() + 1); show_models_modal()
  })
  observeEvent(input$drop_runtime, {
    showModal(modalDialog(title = "Remove the runtime",
      "This deletes the folder this app downloaded, with every model inside it. Nothing outside that folder is touched.",
      footer = tagList(modalButton("Keep it"),
                       actionButton("drop_runtime_ok", "Remove it", class = "btn btn-primary"))))
  })
  observeEvent(input$drop_runtime_ok, {
    if (remote_refused()) return(NULL)
    removeModal()
    res <- remove_runtime()
    setup_note(res$message); setup_tick(setup_tick() + 1); show_models_modal()
  })
}

# Reading panel pieces

# One figure: a title and a note saying how to read it, the two save
# buttons, and the empty host the browser code draws into.
plot_card <- function(title, note, host_id) {
  div(class = "plot-wrap",
    div(class = "plot-head",
      div(div(class = "plot-title", title), div(class = "plot-note", note)),
      div(class = "plot-export",
        tags$button(type = "button", `data-export` = host_id, `data-format` = "svg",
                    `aria-label` = paste("Save", title, "as SVG"), "SVG"),
        tags$button(type = "button", `data-export` = host_id, `data-format` = "png",
                    `aria-label` = paste("Save", title, "as PNG"), "PNG"))),
    div(id = host_id, class = "plot-host", `data-label` = title))
}

# The identification check, always shown with the estimate. The mark beside
# the name is a check or a warning sign, so the verdict reads by shape too.
identification_banner <- function(res) {
  chk <- identification_check(res)
  div(class = paste("ident-banner", if (chk$ok) "ident-ok" else "ident-warn"),
    div(class = "ident-head",
      span(class = paste("ident-mark", if (chk$ok) "check" else "hold"), `aria-hidden` = "true"),
      span(class = "ident-name",
        paste0(if (chk$ok) "Check passed: " else "Check warns: ", chk$name))),
    div(class = "ident-msg", chk$message))
}

# Three readings of the strength of evidence, side by side: the standardized
# size, the Bayes factor, and the credible range.
evidence_strip <- function(res) {
  ev <- evidence_for(res)
  if (!isTRUE(ev$available)) return(NULL)
  tagList(
    div(class = "evidence",
      div(class = "ev-cell",
        div(class = "ev-lbl", "Standardized size"),
        div(class = "ev-num", fmt_signed(ev$d, 2)),
        div(class = "ev-note", sprintf("A %s effect, in standard deviations of the outcome.", size_words(ev$d)))),
      div(class = "ev-cell",
        div(class = "ev-lbl", "Bayes factor"),
        div(class = "ev-num", fmt_bf(ev$bf)),
        div(class = "ev-note", paste0(toupper(substr(ev$words, 1, 1)), substring(ev$words, 2), "."))),
      div(class = "ev-cell",
        div(class = "ev-lbl", "Credible range"),
        div(class = "ev-num", paste(fmt_num(ev$cri[1]), "to", fmt_num(ev$cri[2]))),
        div(class = "ev-note", "Where the effect most plausibly lies, 95 percent."))),
    if (!ev$steady) tags$p(class = "evidence-line", sprintf(
      "The verdict moves with the prior: at half its width the factor is %s, at double it is %s.",
      fmt_bf(ev$bf_low), fmt_bf(ev$bf_high))))
}

design_plots <- function(design, res = NULL) {
  base <- design_plot_cards(design)
  extra <- list(
    if (isTRUE(res$fuzzy)) plot_card("How take up changes at the cutoff",
      "The share receiving the program on each side. The jump at the cutoff is the denominator of the estimate.", "plot-takeup"),
    if (!is.null(res$subgroups)) plot_card(paste("The effect within each value of", res$subgroups$column),
      "Each estimate with its range. Ranges that overlap widely do not show a difference.", "plot-subgroups"))
  extra <- Filter(Negate(is.null), extra)
  if (!length(extra)) return(base)
  tagList(base, div(class = if (length(extra) > 1) "plot-grid" else NULL, extra))
}

design_plot_cards <- function(design) {
  switch(design,
    oneshot = plot_card("The one number this design yields",
      "There is nothing to compare against, so the figure shows the average alone.", "plot-simple"),
    prepost = plot_card("Before and after, one group",
      "The bars are what the design gives. What it cannot give is a reason to credit the program.", "plot-simple"),
    posttest_only = plot_card("The two group means, measured only after",
      "The bars are what the design gives. What it cannot give is a reason to credit the program.", "plot-simple"),
    matching = div(class = "plot-grid",
      plot_card("Where the two groups overlap",
        "Matches can only form inside the shaded band, where both groups appear.", "plot-overlap"),
      plot_card("Balance before and after matching",
        "Each trait as an open marker before and a filled marker after. Filled markers inside the 0.1 lines pass.", "plot-love")),
    did = div(class = "plot-grid",
      plot_card("How each group moved over time",
        "Adopting units are filled circles, comparison units open squares.", "plot-trend"),
      plot_card("The gap between groups, against adoption",
        "Hollow before adoption, filled after. Flat then a step is the parallel paths story.", "plot-event")),
    its = plot_card("The series, its fit, and the trend carried forward",
      "The dashed line is the earlier trend extended past the interruption. The distance from it after the mark is the effect.", "plot-its"),
    cits = plot_card("The treated series against the comparison series",
      "Filled circles are the treated series, open squares the comparison. The dashed line is what the treated series would have done: its own trend plus the comparison series' change.", "plot-cits"),
    synth = div(class = "plot-grid",
      plot_card("The treated unit and its synthetic blend",
        "Close tracking before the dashed line is what licenses the gap after it.", "plot-synth"),
      plot_card("The gap, against every placebo run",
        "A real effect is the one line that leaves the bundle after adoption.", "plot-synthgap")),
    staggered = plot_card("The effect by periods since adoption",
      "Hollow points before adoption should sit near zero. Filled points after are the effect, with their range.", "plot-staggered"),
    rdd = div(class = "plot-grid",
      plot_card("The jump at the cutoff",
        "A line is fit on each side of the cutoff inside the shaded window. The vertical gap where they meet is the estimate.", "plot-rdd"),
      plot_card("How much the window matters",
        "The estimate and its range at windows from half to double the chosen width.", "plot-sweep")),
    plot_card("The first stage: does the instrument move take up?",
      "Take up against the instrument. A visible slope is a strong instrument; a flat cloud is the weak instrument the F statistic warns about.",
      "plot-iv"))
}

# The whole reading for one result, in the order a reader needs it: what was
# found, whether the design's assumption held, how far the design moved the
# plain comparison, how strong the evidence is, then the figures, the
# reasoning, the caveats, and what can be taken away.
reading_panel <- function(res, interp) {
  nc <- naive_contrast(res)
  section <- function(label, ...) tags$section(class = "read-section",
    tags$h2(class = "sec-head", label), ...)
  tagList(
    tags$article(class = "reading",
      # The answer first: which design, the headline, and the diagram of the
      # design beside it, with the ways to save the result right below, where
      # they are seen without scrolling to the end.
      tags$header(class = "read-top",
        div(class = "read-top-main",
          div(class = "result-designtag",
            span(class = "rd-label", "Design"),
            span(class = "rd-name", DESIGNS[[res$design]]$name)),
          h1(class = "read-head", interp$headline),
          div(class = "read-sub", results_subhead(res))),
        div(class = "notation-host result-notation", `data-notation` = res$design)),
      div(class = "save-bar", role = "group", `aria-label` = "Save this result",
        span(class = "save-label", "Save this result"),
        tags$button(type = "button", class = "btn save-btn", onclick = "Causality.prepareReport('docx')", "Word report"),
        tags$button(type = "button", class = "btn save-btn", onclick = "Causality.prepareReport('html')", "HTML report"),
        downloadButton("dl_report", "Plain text", class = "btn save-btn", icon = NULL),
        downloadButton("dl_code", "R script", class = "btn save-btn", icon = NULL)),

      section("Does the design hold up", identification_banner(res)),
      if (res$design != "oneshot") section("What the design changes",
        div(class = "contrast-row",
          div(class = "contrast-cell is-naive",
            div(class = "cc-label", "Plain comparison"),
            div(class = "cc-num", fmt_signed(nc$value))),
          div(class = "contrast-arrow", `aria-hidden` = "true", HTML("&rarr;")),
          div(class = "contrast-cell is-honest",
            div(class = "cc-label", "Design estimate"),
            div(class = "cc-num", fmt_signed(nc$adjusted)))),
        tags$p(class = "contrast-line", nc$line))
      else tags$p(class = "contrast-line", nc$line),
      if (isTRUE(evidence_for(res)$available)) section("How strong the evidence is", evidence_strip(res)),
      section("Figures",
        design_plots(res$design, res),
        if (res$design == "matching") sensitivity_strip(res)),
      section("Reading the result",
        div(class = "rcards", lapply(interp$cards, function(c) {
          div(class = "rcard", h3(class = "rcard-title", c$title), tags$p(class = "rcard-body", c$body))
        }))),
      section("Caveats an analyst would attach",
        tags$ul(class = "caveat-list", lapply(interp$caveats, tags$li))),
      section("Go further",
        div(class = "result-actions",
          if (res$design %in% c("did", "its", "rdd"))
            actionButton("placebo", "Run a placebo test", class = "btn"),
          uiOutput("model_controls", inline = TRUE)),
        uiOutput("model_out"))))
}

# One line under the headline saying how much data stood behind it.
results_subhead <- function(res) {
  switch(res$design,
    oneshot = sprintf("%d observations, no comparison.", res$n_used),
    prepost = sprintf("%d paired observations.", res$n_used),
    posttest_only = sprintf("%d in the program and %d in the comparison group.", res$n_treated, res$n_control),
    matching = sprintf("%d matched pairs from %d served people, caliper %s.",
                       res$n_pairs, res$n_treated, fmt_num(res$caliper_mult, 2)),
    did = sprintf("%d adopting and %d comparison units across %d periods.",
                  res$n_units_treated, res$n_units_control, res$n_pre + res$n_post),
    its = sprintf("%d periods before the interruption and %d after.", res$n_pre, res$n_post),
    cits = sprintf("Two series, %d periods before the interruption and %d after.", res$n_pre, res$n_post),
    synth = sprintf("%s against %d untreated units, %d periods before adoption and %d after.",
                    res$treated_unit, res$n_donors, res$n_pre, res$n_post),
    staggered = sprintf("%d units in %d waves, %d never treated, across %d periods.",
                        res$n_units, res$n_cohorts, res$n_never, res$n_periods),
    rdd = sprintf("%d of %d points fall within the window around the cutoff%s.", res$n_in_band, res$n_used,
                  if (isTRUE(res$fuzzy)) sprintf(", where take up rises by %s", fmt_signed(res$takeup_jump)) else ""),
    iv = sprintf("%d observations, first stage F %s.", res$n_used, fmt_num(res$first_F, 1)))
}

design_full_name <- function(design) DESIGNS[[design]]$name

sensitivity_strip <- function(res) {
  g <- res$sensitivity$breaking_gamma
  div(class = "stat-strip",
    div(class = "stat-num", if (is.na(g)) "not available" else if (is.infinite(g)) "above 3"
                            else fmt_num(g, 1)),
    div(class = "stat-lbl", "is how strong an unmeasured confounder would need to be, as an odds factor, to overturn this result. Higher is sturdier."))
}

upload_hint <- function(design) {
  switch(design,
    oneshot = "Needs an outcome. One row per person, measured after the program.",
    prepost = "Needs a before measure and an after measure, one row per person.",
    posttest_only = "Needs an outcome and a 0 or 1 column for who received the program.",
    matching = "Needs an outcome, a 0 or 1 treatment column, and background traits to match on.",
    did = "Needs an outcome, a unit id, a time column, and a 0 or 1 column marking units that ever adopt.",
    its = "Needs an outcome and a time column, one row per period, for a single series.",
    cits = "Needs an outcome, a time column, and a 0 or 1 column marking the treated series, one row per series and period.",
    synth = "Needs an outcome, a unit id, a time column, and a 0 or 1 column marking the one treated unit.",
    staggered = "Needs an outcome, a unit id, a time column, and the first period each unit was treated, 0 if never.",
    rdd = "Needs an outcome and a running variable. Set the cutoff below.",
    iv = "Needs an outcome, a 0 or 1 treatment column, and an instrument that shifts the treatment.")
}

empty_state <- function(design) {
  div(class = "empty",
    div(class = "notation-host", `data-notation` = design),
    h2("Ready when you are"),
    tags$p(sprintf("The design is %s. Choose a file, or switch the data to the worked example, then press Run the analysis.",
                   DESIGNS[[design]]$name)),
    tags$button(type = "button", class = "btn", onclick = sprintf("Causality.pickSample('%s')", design),
                "Run the worked example"))
}

design_spec <- function(design) sample_specs[[DESIGNS[[design]]$spec]]

# The bundled example for a design, generated fresh so it always matches the
# effect its description promises.
sample_frame <- function(design) {
  switch(design,
    oneshot = make_onegroup_sample(), prepost = make_beforeafter1_sample(),
    posttest_only = make_twogroup_sample(), matching = make_training_sample(),
    did = make_policy_sample(), its = make_series_sample(), cits = make_cits_sample(),
    rdd = make_cutoff_sample(),
    iv = make_instrument_sample(), synth = make_synth_sample(),
    staggered = make_staggered_sample())
}

sample_roles <- function(design) {
  spec <- design_spec(design)
  spec[intersect(names(spec), names(DESIGN_ROLES[[design]]))]
}

# Only the roles this design asks for are read, so a choice left over from a
# different design cannot leak into the run.
mapped_roles <- function(design, input) {
  roles <- names(DESIGN_ROLES[[design]])
  out <- lapply(roles, function(r) input[[paste0("role_", r)]])
  names(out) <- roles
  optional_choices(design, input, out)
}

# The optional parts, read for both a file and a worked example. A choice
# left blank is dropped, so a run without it is the ordinary run.
optional_choices <- function(design, input, spec = list()) {
  for (r in names(OPTIONAL_ROLES[[design]])) {
    v <- input[[paste0("opt_", r)]]
    v <- v[!is.na(v) & nzchar(v)]
    spec[[r]] <- if (length(v)) v else NULL
  }
  spec
}

# Values arrive from the browser as text, so each passes through as.numeric;
# one that does not parse falls back to the default rather than reaching an
# estimator or the exported script as text. With the worked example the
# example's own settings are used, whatever the boxes hold.
read_params <- function(design, input, src) {
  num <- function(x, fallback) {
    v <- suppressWarnings(as.numeric(x))
    if (length(v) == 1 && is.finite(v)) v else fallback
  }
  adopt_default <- if (design == "synth") sample_specs$synthetic$adopt else sample_specs$policy$adopt
  inter_default <- if (design == "cits") sample_specs$comparison$intervention else sample_specs$series$intervention
  if (identical(src, "sample")) {
    return(list(caliper = 0.2, adopt = adopt_default,
                intervention = inter_default,
                cutoff = sample_specs$cutoff$cutoff))
  }
  # The caliper slider offers 0.05 to 0.5. A value outside that range, from a
  # tampered request or a stale page, is held to it rather than trusted.
  list(caliper = min(0.5, max(0.05, num(input$caliper, 0.2))),
       adopt = num(input$adopt, adopt_default),
       intervention = num(input$intervention, inter_default),
       cutoff = num(input$cutoff, sample_specs$cutoff$cutoff))
}

# Run one design and return the result, its reading, and the figure payload.
# Kept apart from the server so a single guard around it catches any failure.
run_design <- function(design, df, spec) {
  res <- estimate_design(design, df, spec)
  # A result that cannot be read stops here with a sentence the person can
  # act on, before the reading code sees an undefined value.
  problem <- result_problem(res)
  if (!is.null(problem)) stop(problem, call. = FALSE)
  # Subgroups are run after the main result, each level on its own. Their
  # failures are reported in their own table and never stop the main run.
  sg <- spec$subgroup
  if (length(sg) == 1 && nzchar(sg) && design %in% SUBGROUP_DESIGNS) {
    res$subgroups <- tryCatch(run_subgroups(design, df, spec, sg), error = function(e) NULL)
  }
  interp <- switch(design,
    oneshot = interpret_oneshot(res), prepost = interpret_prepost(res),
    posttest_only = interpret_posttest_only(res), matching = interpret_matching(res),
    did = interpret_did(res), its = interpret_its(res), cits = interpret_cits(res),
    synth = interpret_synth(res), staggered = interpret_staggered(res),
    rdd = interpret_rdd(res), iv = interpret_iv(res))
  interp$cards <- Filter(Negate(is.null), interp$cards)
  if (!is.null(res$subgroups)) {
    interp$cards <- c(interp$cards, list(list(title = "Whether the effect differs by subgroup",
                                              body = subgroup_words(res$subgroups))))
  }
  wire <- switch(design,
    oneshot = wire_oneshot(res), prepost = wire_prepost(res),
    posttest_only = wire_posttest_only(res), matching = wire_matching(res),
    did = wire_did(res), its = wire_its(res), cits = wire_cits(res),
    synth = wire_synth(res), staggered = wire_staggered(res),
    rdd = wire_rdd(res), iv = wire_iv(res))
  wire$subgroups <- wire_subgroups(res$subgroups)
  list(res = res, interp = interp, wire = wire)
}

shinyApp(ui, server)
