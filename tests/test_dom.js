// test_dom.js
// The browser code, tested where it lives. The interaction layer is inline in
// app.R rather than a separate file, because a separate file that fails to
// load leaves every button dead. This suite pulls that block out of app.R and
// drives it under jsdom, together with the notation builder, the figures, and
// the Show me walk, fed with real payloads from tests/dom_fixture.R.

const { JSDOM } = require('jsdom');
const fs = require('fs');
const { execFileSync } = require('child_process');

let fails = 0;
function check(label, cond) {
  if (cond) { console.log('ok    ' + label); }
  else { console.log('FAIL  ' + label); fails++; }
}

const fixture = JSON.parse(execFileSync('Rscript', ['tests/dom_fixture.R'],
  { encoding: 'utf8', maxBuffer: 64 * 1024 * 1024 }));

// The inline bootstrap sits between its assignment line and a lone closing
// quote, which is how the R source delimits it.
const appSrc = fs.readFileSync('app.R', 'utf8').split('\n');
const start = appSrc.findIndex(l => l.startsWith('bootstrap_js <- "'));
let end = -1;
for (let i = start + 1; i < appSrc.length; i++) {
  if (appSrc[i] === '"') { end = i; break; }
}
check('inline bootstrap block found in app.R', start >= 0 && end > start);
const bootstrapJs = appSrc.slice(start + 1, end).join('\n');

const page = `<!DOCTYPE html><body>
  <div class="view-switch"><button data-view-tab="start"></button><button data-view-tab="analyze"></button></div>
  <div class="view is-on" data-view="start"><div class="ways" id="ways"></div>
    <div id="start-samples" class="start-samples"><button class="sample-pick"></button></div></div>
  <div class="view" data-view="analyze"><div id="side-data"></div>
    <button data-source="upload" aria-pressed="true"></button><button data-source="sample" aria-pressed="false"></button>
    <div id="file-field"></div><button id="run">Run</button>
    <div id="plot-host-area"></div></div>
  <div id="design-chooser" class="chooser" aria-hidden="true">
    <button class="design-opt" data-design="matching" aria-pressed="true"></button>
    <button class="design-opt" data-design="rdd" aria-pressed="false"></button></div>
  <button data-palette="standard" aria-checked="true"></button><button data-palette="mono" aria-checked="false"></button>
  <button id="theme-toggle"></button><button id="open_help"></button>
</body>`;
const dom = new JSDOM(page, { runScripts: 'outside-only', pretendToBeVisual: true });
const window = dom.window, doc = window.document;
window.matchMedia = () => ({ matches: true });
window.scrollTo = () => {};
const sent = [];
const handlers = {};
window.Shiny = {
  setInputValue: (k, v) => sent.push([k, v]),
  addCustomMessageHandler: (k, fn) => { handlers[k] = fn; }
};
window.CAUSALITY_FINDER = fixture.finder;
window.CAUSALITY_SHOW_ME = fixture.parts;
window.eval(fs.readFileSync('www/notation.js', 'utf8'));
window.eval(fs.readFileSync('www/plots.js', 'utf8'));
window.eval(bootstrapJs);
window.eval(fs.readFileSync('www/guide.js', 'utf8'));

// Views
check('Causality global is defined', typeof window.Causality === 'object');
window.Causality.showView('analyze');
check('showing Analyze hides Start',
  !doc.querySelector('[data-view=start]').classList.contains('is-on') &&
  doc.querySelector('[data-view=analyze]').classList.contains('is-on'));
check('the header tab follows the view',
  doc.querySelector('[data-view-tab=analyze]').getAttribute('aria-selected') === 'true');
check('the server hears the view', sent.some(s => s[0] === 'view' && s[1] === 'analyze'));

// Appearance
window.Causality.setTheme('light');
check('light mode applies its class', doc.body.classList.contains('light-mode'));
check('the theme button offers the way back',
  doc.getElementById('theme-toggle').textContent === 'Switch to dark mode');
window.Causality.toggleTheme();
check('toggle returns to dark', !doc.body.classList.contains('light-mode'));
const classes = { deutan: 'cb-deut', protan: 'cb-prot', tritan: 'cb-trit', mono: 'cb-mono' };
Object.keys(classes).forEach(p => {
  window.Causality.setPalette(p);
  check('palette ' + p + ' applies only its own class',
    doc.body.classList.contains(classes[p]) &&
    Object.values(classes).filter(c => c !== classes[p]).every(c => !doc.body.classList.contains(c)));
});
check('the chosen palette is marked checked',
  doc.querySelector('[data-palette=mono]').getAttribute('aria-checked') === 'true');
window.Causality.setPalette('not-a-palette');
check('an unknown palette name changes nothing', doc.body.classList.contains('cb-mono'));
window.Causality.setPalette('standard');
check('standard clears every palette class',
  Object.values(classes).every(c => !doc.body.classList.contains(c)));

// Tour
window.Causality.openTour();
check('tour overlay mounted', !!doc.querySelector('.wt-overlay'));
const dots = doc.querySelectorAll('.wt-dot').length;
check('one dot per slide', dots === 7);
check('the tour card is a labeled dialog',
  doc.querySelector('.wt-card').getAttribute('aria-labelledby') === 'wt-title');
check('skip offered on the first slide', doc.querySelector('.wt-btn.quiet').textContent === 'Skip');
for (let i = 0; i < dots - 1; i++) doc.querySelector('.wt-btn.primary').click();
check('skip withdrawn on the final slide', !doc.querySelector('.wt-btn.quiet'));
doc.querySelector('.wt-btn.primary').click();
check('tour closes on Start', !doc.querySelector('.wt-overlay'));

// Design finder: every path through the tree ends at a real design.
const tree = fixture.finder.tree;
const designs = Object.keys(fixture.finder.reasons);
let leaves = 0, dead = 0;
(function walk(node, seen) {
  tree[node].a.forEach(a => {
    if (tree[a.go]) { if (seen.indexOf(a.go) < 0) walk(a.go, seen.concat(a.go)); }
    else if (designs.indexOf(a.go) >= 0) leaves++;
    else dead++;
  });
})('start', ['start']);
check('every finder answer leads to a question or a design', dead === 0);
check('the finder reaches all eleven designs', new Set(
  Object.values(tree).flatMap(n => n.a.map(a => a.go)).filter(g => designs.includes(g))).size === 11);
window.Causality.openFinder();
check('the finder opens with its first question',
  doc.querySelector('.finder-q').textContent === tree.start.q);
doc.querySelectorAll('.finder-answer')[0].click();
doc.querySelectorAll('.finder-answer')[1].click();
check('answering walks to the instrument design',
  doc.querySelector('.finder-result h3').textContent === fixture.finder.names.iv);
const before = sent.length;
doc.querySelector('.finder-result .btn-primary').click();
check('using the suggestion selects it and closes the finder',
  !doc.querySelector('.finder-result') && sent.slice(before).some(s => s[0] === 'design' && s[1] === 'iv'));

// Worked examples: picking one switches the source and asks the server to run it.
window.Causality.pickSample('synth');
check('picking an example switches the source to the example',
  doc.querySelector('[data-source=sample]').getAttribute('aria-pressed') === 'true' &&
  doc.getElementById('file-field').style.display === 'none');
check('picking an example asks the server to run it',
  sent.some(s => s[0] === 'pick_sample' && /^synth:/.test(s[1])));

// Notation, one diagram per design.
['oneshot', 'prepost', 'posttest_only', 'matching', 'did', 'its', 'rdd', 'synth', 'staggered'].forEach(k => {
  const svg = window.CausalityNotation.diagram(k, {});
  check('notation renders for ' + k, !!svg && svg.querySelectorAll('text').length >= 2);
});
check('iv notation is a path diagram',
  window.CausalityNotation.diagram('iv', {}).querySelectorAll('circle').length === 4);
check('one group design has no nonequivalence rule',
  window.CausalityNotation.diagram('prepost', {}).querySelectorAll('line[stroke-dasharray]').length === 0);
check('switching replications draws a rule between each pair of rows',
  window.CausalityNotation.diagram('staggered', {}).querySelectorAll('line[stroke-dasharray]').length === 2);
check('the glyph columns sit in the middle of every full size diagram',
  ['oneshot', 'prepost', 'posttest_only', 'matching', 'did', 'its', 'rdd', 'synth', 'staggered'].every(k => {
    const svg = window.CausalityNotation.diagram(k, {});
    const w = +svg.getAttribute('viewBox').split(' ')[2];
    const xs = [...svg.querySelectorAll('[data-glyph]')].map(t => +t.getAttribute('x'));
    return Math.abs((Math.min(...xs) + Math.max(...xs)) / 2 - w / 2) < 18;
  }));
check('the caption is set below the diagram as centered text',
  (() => {
    const host = doc.createElement('div');
    host.setAttribute('data-notation', 'matching');
    doc.body.appendChild(host);
    window.CausalityNotation.paint();
    const cap = host.querySelector('.notation-caption');
    host.remove();
    return !!cap && /pretest and posttest/.test(cap.textContent);
  })());
check('the compact sidebar diagram carries no caption',
  (() => {
    const host = doc.createElement('div');
    host.setAttribute('data-notation', 'did'); host.setAttribute('data-compact', '');
    doc.body.appendChild(host);
    window.CausalityNotation.paint();
    const none = !host.querySelector('.notation-caption');
    host.remove();
    return none;
  })());

// Figures, taken from the real payloads.
const hosts = { oneshot: ['plot-simple'], prepost: ['plot-simple'], posttest_only: ['plot-simple'],
  matching: ['plot-overlap', 'plot-love', 'plot-subgroups'], did: ['plot-trend', 'plot-event'], its: ['plot-its'],
  cits: ['plot-cits'], rdd: ['plot-rdd', 'plot-sweep'], rdd_fuzzy: ['plot-rdd', 'plot-sweep', 'plot-takeup'],
  iv: ['plot-iv'], synth: ['plot-synth', 'plot-synthgap'], staggered: ['plot-staggered'] };
check('the figure handler is registered', typeof handlers['causality-plot'] === 'function');
let nanFree = true;
const scanNaN = () => Array.from(doc.querySelectorAll('#plot-host-area svg *')).every(n =>
  Array.from(n.attributes).every(a => a.value.indexOf('NaN') < 0 && a.value.indexOf('Infinity') < 0));
Object.keys(hosts).forEach(k => {
  const area = doc.getElementById('plot-host-area');
  area.innerHTML = hosts[k].map(h => '<div id="' + h + '" data-label="' + h + '"></div>').join('');
  handlers['causality-plot'](fixture.wires[k]);
  hosts[k].forEach(h => {
    const svg = doc.querySelector('#' + h + ' svg');
    check('figure ' + h + ' draws for ' + k,
      !!svg && svg.querySelectorAll('circle, rect, path, line, text').length > 3);
    check('figure ' + h + ' carries its title for screen readers',
      !!svg && !!svg.querySelector('title'));
  });
  if (!scanNaN()) { nanFree = false; console.log('  NaN in ' + k); }
});
check('no figure attribute holds NaN or Infinity', nanFree);

// The planning figure arrives on its own message.
check('the planning handler is registered', typeof handlers['causality-plan'] === 'function');
doc.getElementById('plot-host-area').innerHTML = '<div id="plot-plan" data-label="Power"></div>';
handlers['causality-plan'](fixture.plan);
const planSvg = doc.querySelector('#plot-plan svg');
check('the power curve draws', !!planSvg && !!planSvg.querySelector('path'));
check('the power curve holds no NaN', scanNaN());

// Show me: a walk starts, names its part, and ends on Escape.
window.causalityShowMe.start(['run', 'models']);
check('the walk lays its layer over the page', !!doc.querySelector('.beacon'));
check('the walk counts its steps', /Step 1 of 2/.test(doc.querySelector('.walk-count').textContent));
check('the walk titles the part', doc.querySelector('.walk-title').textContent === fixture.parts.run.label);
doc.dispatchEvent(new window.KeyboardEvent('keydown', { key: 'Escape' }));
check('Escape ends the walk', !doc.querySelector('.beacon'));
window.causalityShowMe.start(['not-a-part']);
check('an unknown part starts nothing', !doc.querySelector('.beacon'));

console.log('\nDOM: ' + fails + ' failures');
process.exit(fails > 0 ? 1 : 0);
