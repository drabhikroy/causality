/* plots.js
   The figures, built by hand as SVG rather than through a chart library so
   the accessibility choices hold in every theme and palette. Colors are read
   from CSS custom properties at draw time, so a palette switch redraws with
   the right values, and every group is told apart by marker shape as well as
   by color. Each figure can also be saved as an SVG or a PNG for a report.

   Copyright Abhik Roy. Released under the PolyForm Noncommercial License
   1.0.0. See LICENSE.md. */

(function () {
  var current = null;   // last payload, kept so a palette change can redraw

  function tok(name) {
    return getComputedStyle(document.body).getPropertyValue(name).trim() || '#888';
  }
  function el(tag, attrs, txt) {
    var e = document.createElementNS('http://www.w3.org/2000/svg', tag);
    for (var k in attrs) if (attrs.hasOwnProperty(k)) e.setAttribute(k, attrs[k]);
    if (txt !== undefined) e.textContent = txt;
    return e;
  }
  // A fresh drawing surface in a host. The figure's title becomes its
  // accessible name, so a screen reader announces what the figure shows.
  function frame(hostId, H) {
    var host = document.getElementById(hostId);
    if (!host) return null;
    host.innerHTML = '';
    var W = host.clientWidth || 640;
    var svg = el('svg', { viewBox: '0 0 ' + W + ' ' + H, width: '100%',
      height: H, role: 'img' });
    var label = host.getAttribute('data-label');
    if (label) svg.appendChild(el('title', {}, label));
    host.appendChild(svg);
    return { svg: svg, W: W, H: H };
  }

  // Axis ticks at round values, so a figure saved for a report can be read
  // without the app around it. Gridlines are faint and sit under the data.
  function niceTicks(lo, hi, n) {
    var span = hi - lo;
    if (!(span > 0)) return [lo];
    var step = Math.pow(10, Math.floor(Math.log(span / n) / Math.LN10));
    var err = (span / n) / step;
    if (err >= 7.5) step *= 10; else if (err >= 3.5) step *= 5; else if (err >= 1.5) step *= 2;
    var out = [];
    for (var v = Math.ceil(lo / step) * step; v <= hi + step * 1e-6; v += step) out.push(+v.toFixed(10));
    return out;
  }
  function tickText(v) {
    var a = Math.abs(v);
    return a >= 1000 ? Math.round(v).toLocaleString('en-US') :
      a >= 10 || v === Math.round(v) ? String(Math.round(v * 10) / 10) : String(Math.round(v * 100) / 100);
  }
  function yAxis(svg, Y, lo, hi, pad, W) {
    niceTicks(lo, hi, 4).forEach(function (v) {
      svg.appendChild(el('line', { x1: pad.l, y1: Y(v), x2: W - pad.r, y2: Y(v),
        stroke: tok('--br'), 'stroke-width': 0.6, opacity: 0.7 }));
      svg.appendChild(el('text', { x: pad.l - 6, y: Y(v) + 3, 'text-anchor': 'end',
        fill: tok('--m'), 'font-size': 10, 'font-family': tok('--ff-mono') }, tickText(v)));
    });
  }
  function xAxis(svg, X, lo, hi, H, pad, whole) {
    niceTicks(lo, hi, 6).forEach(function (v) {
      if (whole && v !== Math.round(v)) return;
      svg.appendChild(el('text', { x: X(v), y: H - pad.b + 14, 'text-anchor': 'middle',
        fill: tok('--m'), 'font-size': 10, 'font-family': tok('--ff-mono') }, tickText(v)));
    });
  }

  // Overlap plot: two propensity score histograms facing each other.
  // Two histograms share a baseline and grow in opposite directions, so the
  // eye reads overlap as the region where both fill in rather than by comparing
  // two separate charts. The shaded band marks common support, the only place
  // a match can form.
  function drawOverlap(data) {
    var f = frame('plot-overlap', 240);
    if (!f) return;
    var svg = f.svg, W = f.W, H = f.H;
    var tHist = data.hist.treated, cHist = data.hist.control;
    var pad = { l: 46, r: 16, t: 16, b: 40 };
    var plotW = W - pad.l - pad.r;
    var mid = pad.t + (H - pad.t - pad.b) / 2;
    var maxCount = Math.max.apply(null, tHist.concat(cHist)) || 1;
    var barW = plotW / tHist.length;
    var half = mid - pad.t;

    var s0 = data.support[0], s1 = data.support[1];
    svg.appendChild(el('rect', { x: pad.l + s0 * plotW, y: pad.t,
      width: (s1 - s0) * plotW, height: H - pad.t - pad.b,
      fill: tok('--sf2'), opacity: 0.7 }));

    function bars(hist, up, color) {
      hist.forEach(function (c, i) {
        var h = (c / maxCount) * half * 0.92;
        var x = pad.l + i * barW;
        var y = up ? (mid - h) : mid;
        svg.appendChild(el('rect', { x: x + 1, y: y, width: Math.max(barW - 2, 1),
          height: h, fill: color, rx: 2, stroke: tok('--bg'), 'stroke-width': 0.5 }));
      });
    }
    bars(tHist, true, tok('--treat'));
    bars(cHist, false, tok('--compare'));

    svg.appendChild(el('line', { x1: pad.l, y1: mid, x2: W - pad.r, y2: mid,
      stroke: tok('--br'), 'stroke-width': 1 }));
    svg.appendChild(el('text', { x: pad.l + 2, y: pad.t + 12,
      fill: tok('--treat'), 'font-size': 11, 'font-family': tok('--ff-mono') },
      'Served group'));
    svg.appendChild(el('text', { x: pad.l + 2, y: H - pad.b + 6,
      fill: tok('--compare'), 'font-size': 11, 'font-family': tok('--ff-mono') },
      'Comparison'));
    svg.appendChild(el('text', { x: W / 2, y: H - 8, fill: tok('--m'),
      'font-size': 11, 'text-anchor': 'middle', 'font-family': tok('--ff-mono') },
      'Estimated chance of receiving the program'));
  }

  // Love plot: standardized differences before and after matching.
  // A fixed axis of plus or minus 0.6 keeps the plot comparable across runs, so
  // a caliper change moves the markers against a stable ruler rather than a
  // rescaled one that would hide the movement.
  function drawLove(data) {
    var rows = data.balance;
    var f = frame('plot-love', 58 + rows.length * 34);
    if (!f) return;
    var svg = f.svg, W = f.W;
    var pad = { l: 130, r: 24, t: 14 };
    var plotW = W - pad.l - pad.r;
    // The axis reaches just past the largest difference, before or after,
    // so the markers use the width instead of crowding the middle.
    var biggest = 0;
    rows.forEach(function (r) { biggest = Math.max(biggest, Math.abs(r.before), Math.abs(r.after)); });
    var maxAbs = Math.min(1.5, Math.max(0.2, Math.ceil(biggest * 1.15 / 0.05) * 0.05));
    // The axis runs from minus to plus the same amount so a trait that
    // flips sign after matching is drawn where it lands, never under a label.
    function X(v) { return pad.l + (v + maxAbs) / (2 * maxAbs) * plotW; }

    [-0.1, 0.1].forEach(function (t) {
      svg.appendChild(el('line', { x1: X(t), y1: pad.t, x2: X(t),
        y2: pad.t + rows.length * 34, stroke: tok('--br'),
        'stroke-width': 1, 'stroke-dasharray': '3 3' }));
    });
    svg.appendChild(el('line', { x1: X(0), y1: pad.t, x2: X(0),
      y2: pad.t + rows.length * 34, stroke: tok('--br'), 'stroke-width': 1 }));

    rows.forEach(function (r, i) {
      var y = pad.t + i * 34 + 17;
      svg.appendChild(el('text', { x: pad.l - 10, y: y + 4, 'text-anchor': 'end',
        fill: tok('--t'), 'font-size': 12, 'font-family': tok('--ff-body') },
        r.covariate));
      var xb = X(Math.max(-maxAbs, Math.min(maxAbs, r.before)));
      var xa = X(Math.max(-maxAbs, Math.min(maxAbs, r.after)));
      svg.appendChild(el('line', { x1: xb, y1: y, x2: xa, y2: y,
        stroke: tok('--m'), 'stroke-width': 1.5 }));
      svg.appendChild(el('circle', { cx: xb, cy: y, r: 5, fill: 'none',
        stroke: tok('--compare'), 'stroke-width': 2 }));
      var afterOk = Math.abs(r.after) < 0.1;
      svg.appendChild(el('circle', { cx: xa, cy: y, r: 5,
        fill: afterOk ? tok('--good') : tok('--warn'),
        stroke: tok('--bg'), 'stroke-width': 1 }));
    });
    var yb = pad.t + rows.length * 34 + 14;
    svg.appendChild(el('text', { x: X(0), y: yb, 'text-anchor': 'middle',
      fill: tok('--m'), 'font-size': 10, 'font-family': tok('--ff-mono') }, '0'));
    svg.appendChild(el('text', { x: X(0.1) + 2, y: yb, fill: tok('--m'),
      'font-size': 10, 'font-family': tok('--ff-mono') }, '0.1'));
    svg.appendChild(el('text', { x: X(-0.1) - 2, y: yb, 'text-anchor': 'end', fill: tok('--m'),
      'font-size': 10, 'font-family': tok('--ff-mono') }, '-0.1'));
    if (maxAbs >= 0.3) {
      [-maxAbs, maxAbs].forEach(function (t) {
        svg.appendChild(el('text', { x: X(t), y: yb, 'text-anchor': t < 0 ? 'start' : 'end',
          fill: tok('--m'), 'font-size': 10, 'font-family': tok('--ff-mono') }, t.toFixed(2)));
      });
    }
    svg.appendChild(el('text', { x: pad.l + plotW / 2, y: yb + 18, 'text-anchor': 'middle',
      fill: tok('--m'), 'font-size': 11, 'font-family': tok('--ff-mono') },
      'Standardized difference between the groups'));
  }

  // Trend plot: mean outcome per period for each group.
  // The y range is padded by fifteen percent so the lines never touch the frame
  // edge, which otherwise reads as clipping. Group identity is carried by marker
  // shape as well as color so the figure survives a monochrome palette.
  function drawTrend(data) {
    var f = frame('plot-trend', 250);
    if (!f) return;
    var svg = f.svg, W = f.W, H = f.H;
    var s = data.series;
    var pad = { l: 48, r: 18, t: 18, b: 30 };
    var xs = s.map(function (d) { return d.t; });
    var ys = s.map(function (d) { return d.m; });
    var xmin = Math.min.apply(null, xs), xmax = Math.max.apply(null, xs);
    var ymin = Math.min.apply(null, ys), ymax = Math.max.apply(null, ys);
    var yp = (ymax - ymin) * 0.15 || 1; ymin -= yp; ymax += yp;
    function X(t) { return pad.l + (t - xmin) / (xmax - xmin) * (W - pad.l - pad.r); }
    function Y(v) { return H - pad.b - (v - ymin) / (ymax - ymin) * (H - pad.t - pad.b); }
    yAxis(svg, Y, ymin, ymax, pad, W); xAxis(svg, X, xmin, xmax, H, pad, true);

    var ax = X(data.adopt);
    svg.appendChild(el('line', { x1: ax, y1: pad.t, x2: ax, y2: H - pad.b,
      stroke: tok('--accent'), 'stroke-width': 1.5, 'stroke-dasharray': '5 4' }));
    svg.appendChild(el('text', { x: ax + 4, y: pad.t + 10, fill: tok('--accent'),
      'font-size': 10, 'font-family': tok('--ff-mono') }, 'X begins'));

    function series(gval, color, shape) {
      var pts = s.filter(function (d) { return d.g === gval; })
                 .sort(function (a, b) { return a.t - b.t; });
      var path = pts.map(function (d, i) {
        return (i ? 'L' : 'M') + X(d.t) + ' ' + Y(d.m); }).join(' ');
      svg.appendChild(el('path', { d: path, fill: 'none', stroke: color,
        'stroke-width': 2 }));
      pts.forEach(function (d) {
        if (shape === 'circle')
          svg.appendChild(el('circle', { cx: X(d.t), cy: Y(d.m), r: 3.5,
            fill: color, stroke: tok('--bg'), 'stroke-width': 1 }));
        else
          svg.appendChild(el('rect', { x: X(d.t) - 3.5, y: Y(d.m) - 3.5,
            width: 7, height: 7, fill: 'none', stroke: color, 'stroke-width': 2 }));
      });
    }
    series(1, tok('--treat'), 'circle');
    series(0, tok('--compare'), 'square');
    svg.appendChild(el('line', { x1: pad.l, y1: H - pad.b, x2: W - pad.r,
      y2: H - pad.b, stroke: tok('--br'), 'stroke-width': 1 }));
    svg.appendChild(el('line', { x1: pad.l, y1: pad.t, x2: pad.l, y2: H - pad.b,
      stroke: tok('--br'), 'stroke-width': 1 }));
  }

  // Event study: gap between groups per period, against the pre-adoption
  //      period. Flat before, a step after, is the parallel paths story.
  // The vertical range is symmetric around zero so a rise and a fall of equal
  // size look equal, and the pre-adoption points are hollow to separate the
  // assumption check from the effect it licenses.
  function drawEvent(data) {
    var f = frame('plot-event', 220);
    if (!f) return;
    var svg = f.svg, W = f.W, H = f.H;
    var ev = data.event;
    var pad = { l: 48, r: 16, t: 18, b: 34 };
    var ps = ev.map(function (d) { return d.period; });
    var rs = ev.map(function (d) { return d.rel; });
    var pmin = Math.min.apply(null, ps), pmax = Math.max.apply(null, ps);
    var rmax = Math.max(Math.abs(Math.min.apply(null, rs)),
                        Math.abs(Math.max.apply(null, rs))) * 1.2 || 1;
    function X(p) { return pad.l + (p - pmin) / (pmax - pmin) * (W - pad.l - pad.r); }
    function Y(v) { return pad.t + (rmax - v) / (2 * rmax) * (H - pad.t - pad.b); }
    yAxis(svg, Y, -rmax, rmax, pad, W);

    svg.appendChild(el('line', { x1: pad.l, y1: Y(0), x2: W - pad.r, y2: Y(0),
      stroke: tok('--br'), 'stroke-width': 1 }));
    svg.appendChild(el('line', { x1: X(0), y1: pad.t, x2: X(0), y2: H - pad.b,
      stroke: tok('--accent'), 'stroke-width': 1.5, 'stroke-dasharray': '5 4' }));

    var path = ev.map(function (d, i) {
      return (i ? 'L' : 'M') + X(d.period) + ' ' + Y(d.rel); }).join(' ');
    svg.appendChild(el('path', { d: path, fill: 'none', stroke: tok('--treat'),
      'stroke-width': 2 }));
    ev.forEach(function (d) {
      var pre = d.period < 0;
      svg.appendChild(el('circle', { cx: X(d.period), cy: Y(d.rel), r: 4,
        fill: pre ? 'none' : tok('--treat'),
        stroke: pre ? tok('--compare') : tok('--bg'), 'stroke-width': pre ? 2 : 1 }));
    });
    svg.appendChild(el('text', { x: W / 2, y: H - 8, fill: tok('--m'),
      'font-size': 11, 'text-anchor': 'middle', 'font-family': tok('--ff-mono') },
      'Periods relative to adoption'));
  }

  // Interrupted time series: the series, the fitted segments, and the
  //      pre trend carried forward as a dashed counterfactual. The distance
  //      between the series and that dashed line after the interruption is the
  //      effect the design claims.
  function drawITS(data) {
    var f = frame('plot-its', 260);
    if (!f) return;
    var svg = f.svg, W = f.W, H = f.H;
    var s = data.series;
    var pad = { l: 48, r: 18, t: 18, b: 34 };
    var xs = s.map(function (d) { return d.t; });
    var vals = s.map(function (d) { return d.y; })
      .concat(s.map(function (d) { return d.cf; }));
    var xmin = Math.min.apply(null, xs), xmax = Math.max.apply(null, xs);
    var ymin = Math.min.apply(null, vals), ymax = Math.max.apply(null, vals);
    var yp = (ymax - ymin) * 0.12 || 1; ymin -= yp; ymax += yp;
    function X(t) { return pad.l + (t - xmin) / (xmax - xmin) * (W - pad.l - pad.r); }
    function Y(v) { return H - pad.b - (v - ymin) / (ymax - ymin) * (H - pad.t - pad.b); }
    yAxis(svg, Y, ymin, ymax, pad, W); xAxis(svg, X, xmin, xmax, H, pad, true);

    var iv = data.intervention;
    svg.appendChild(el('line', { x1: X(iv), y1: pad.t, x2: X(iv), y2: H - pad.b,
      stroke: tok('--accent'), 'stroke-width': 1.5, 'stroke-dasharray': '5 4' }));
    svg.appendChild(el('text', { x: X(iv) + 4, y: pad.t + 10, fill: tok('--accent'),
      'font-size': 10, 'font-family': tok('--ff-mono') }, 'X begins'));

    // Counterfactual: the pre trend carried across the whole window.
    var cfPath = s.map(function (d, i) {
      return (i ? 'L' : 'M') + X(d.t) + ' ' + Y(d.cf); }).join(' ');
    svg.appendChild(el('path', { d: cfPath, fill: 'none', stroke: tok('--compare'),
      'stroke-width': 1.5, 'stroke-dasharray': '4 4' }));

    // Fitted segments, split at the interruption so the break shows.
    function seg(pre) {
      var pts = s.filter(function (d) { return pre ? d.post === 0 : d.post === 1; });
      if (!pts.length) return;
      var p = pts.map(function (d, i) {
        return (i ? 'L' : 'M') + X(d.t) + ' ' + Y(d.fit); }).join(' ');
      svg.appendChild(el('path', { d: p, fill: 'none', stroke: tok('--treat'),
        'stroke-width': 2 }));
    }
    seg(true); seg(false);

    // The observed points, small, so the fit and counterfactual lead the eye.
    s.forEach(function (d) {
      svg.appendChild(el('circle', { cx: X(d.t), cy: Y(d.y), r: 2.4,
        fill: tok('--m') }));
    });

    svg.appendChild(el('text', { x: pad.l, y: H - 8, fill: tok('--compare'),
      'font-size': 10, 'font-family': tok('--ff-mono') },
      'dashed line: earlier trend carried forward'));
  }

  // Regression discontinuity: binned averages of the outcome against the
  //      running variable, with a fitted line on each side of the cutoff. The
  //      vertical gap at the cutoff is the estimate.
  function drawRDD(data) {
    drawCutoff('plot-rdd', data.binned, data.line_lo, data.line_hi, data.bandwidth,
               'Running variable, centered at the cutoff');
  }
  // Fuzzy cutoff: the share receiving the program on each side, the
  //      denominator of the estimate.
  function drawTakeup(data) {
    if (!data.fuzzy || !data.takeup) return;
    drawCutoff('plot-takeup', data.takeup.binned, data.takeup.line_lo, data.takeup.line_hi,
               data.bandwidth, 'Share receiving the program, by the centered score');
  }
  function drawCutoff(hostId, b, lo, hi, bandwidth, xlabel) {
    var f = frame(hostId, 260);
    if (!f) return;
    var svg = f.svg, W = f.W, H = f.H;
    var data = { bandwidth: bandwidth };
    var pad = { l: 48, r: 18, t: 18, b: 36 };
    var allx = b.map(function (d) { return d.x; })
      .concat(lo.map(function (d) { return d.x; }), hi.map(function (d) { return d.x; }));
    var ally = b.map(function (d) { return d.y; })
      .concat(lo.map(function (d) { return d.y; }), hi.map(function (d) { return d.y; }));
    var xmin = Math.min.apply(null, allx), xmax = Math.max.apply(null, allx);
    var ymin = Math.min.apply(null, ally), ymax = Math.max.apply(null, ally);
    var yp = (ymax - ymin) * 0.12 || 1; ymin -= yp; ymax += yp;
    function X(v) { return pad.l + (v - xmin) / (xmax - xmin) * (W - pad.l - pad.r); }
    function Y(v) { return H - pad.b - (v - ymin) / (ymax - ymin) * (H - pad.t - pad.b); }
    yAxis(svg, Y, ymin, ymax, pad, W);

    // The window the fit uses, shaded, so a reader can see which points
    // inform the jump and which only show the wider shape.
    if (data.bandwidth) {
      var bl = Math.max(xmin, -data.bandwidth), br = Math.min(xmax, data.bandwidth);
      svg.appendChild(el('rect', { x: X(bl), y: pad.t, width: X(br) - X(bl),
        height: H - pad.t - pad.b, fill: tok('--sf2'), opacity: 0.8 }));
    }
    // The cutoff sits at zero in centered coordinates.
    svg.appendChild(el('line', { x1: X(0), y1: pad.t, x2: X(0), y2: H - pad.b,
      stroke: tok('--accent'), 'stroke-width': 1.5, 'stroke-dasharray': '5 4' }));
    svg.appendChild(el('text', { x: X(0) + 4, y: pad.t + 10, fill: tok('--accent'),
      'font-size': 10, 'font-family': tok('--ff-mono') }, 'cutoff'));

    // Binned points, filled circles above the cutoff and open squares below,
    // so the split reads by shape as well as by color and position.
    b.forEach(function (d) {
      if (d.x >= 0) {
        svg.appendChild(el('circle', { cx: X(d.x), cy: Y(d.y), r: 3.5,
          fill: tok('--treat'), stroke: tok('--bg'), 'stroke-width': 0.5 }));
      } else {
        svg.appendChild(el('rect', { x: X(d.x) - 3.5, y: Y(d.y) - 3.5, width: 7, height: 7,
          fill: 'none', stroke: tok('--compare'), 'stroke-width': 1.8 }));
      }
    });

    function fitLine(pts, color) {
      var p = pts.map(function (d, i) {
        return (i ? 'L' : 'M') + X(d.x) + ' ' + Y(d.y); }).join(' ');
      svg.appendChild(el('path', { d: p, fill: 'none', stroke: color,
        'stroke-width': 2.5 }));
    }
    fitLine(lo, tok('--compare'));
    fitLine(hi, tok('--treat'));

    svg.appendChild(el('text', { x: W / 2, y: H - 8, fill: tok('--m'),
      'font-size': 11, 'text-anchor': 'middle', 'font-family': tok('--ff-mono') }, xlabel));
  }

  // Instrumental variables: the first stage. Program take up against the
  //      instrument, which is the variation the estimate is built on. A visibly
  //      sloped cloud is a strong instrument; a flat one is the weak instrument
  //      the F statistic warns about.
  function drawIV(data) {
    var f = frame('plot-iv', 250);
    if (!f) return;
    var svg = f.svg, W = f.W, H = f.H;
    var b = data.by_z;
    var pad = { l: 52, r: 18, t: 18, b: 40 };
    var xs = b.map(function (d) { return d.z; });
    var ds = b.map(function (d) { return d.d; });
    var xmin = Math.min.apply(null, xs), xmax = Math.max.apply(null, xs);
    var ymin = Math.min.apply(null, ds), ymax = Math.max.apply(null, ds);
    var yp = (ymax - ymin) * 0.15 || 0.1; ymin = Math.max(0, ymin - yp); ymax = Math.min(1, ymax + yp);
    function X(v) { return pad.l + (v - xmin) / (xmax - xmin) * (W - pad.l - pad.r); }
    function Y(v) { return H - pad.b - (v - ymin) / (ymax - ymin) * (H - pad.t - pad.b); }
    yAxis(svg, Y, ymin, ymax, pad, W);

    svg.appendChild(el('line', { x1: pad.l, y1: H - pad.b, x2: W - pad.r,
      y2: H - pad.b, stroke: tok('--br'), 'stroke-width': 1 }));
    svg.appendChild(el('line', { x1: pad.l, y1: pad.t, x2: pad.l, y2: H - pad.b,
      stroke: tok('--br'), 'stroke-width': 1 }));

    // A simple least squares line through the binned take up rates.
    var n = b.length, sx = 0, sy = 0, sxx = 0, sxy = 0;
    b.forEach(function (d) { sx += d.z; sy += d.d; sxx += d.z * d.z; sxy += d.z * d.d; });
    var slope = (n * sxy - sx * sy) / (n * sxx - sx * sx);
    var icept = (sy - slope * sx) / n;
    svg.appendChild(el('line', { x1: X(xmin), y1: Y(icept + slope * xmin),
      x2: X(xmax), y2: Y(icept + slope * xmax),
      stroke: tok('--accent'), 'stroke-width': 2 }));

    b.forEach(function (d) {
      svg.appendChild(el('circle', { cx: X(d.z), cy: Y(d.d), r: 3.5,
        fill: tok('--treat'), stroke: tok('--bg'), 'stroke-width': 0.5 }));
    });

    svg.appendChild(el('text', { x: 8, y: pad.t + 4, fill: tok('--m'),
      'font-size': 11, 'font-family': tok('--ff-mono') }, 'take up'));
    svg.appendChild(el('text', { x: W / 2, y: H - 10, fill: tok('--m'),
      'font-size': 11, 'text-anchor': 'middle', 'font-family': tok('--ff-mono') },
      'The instrument'));
    var lbl = data.weak ? 'first stage F ' + data.first_F.toFixed(1) + ': weak'
                        : 'first stage F ' + data.first_F.toFixed(1) + ': strong';
    svg.appendChild(el('text', { x: W - pad.r, y: pad.t + 4, 'text-anchor': 'end',
      fill: data.weak ? tok('--bad') : tok('--good'),
      'font-size': 11, 'font-family': tok('--ff-mono') }, lbl));
  }


  // The window sweep for a discontinuity: the estimate and its interval at
  // several window widths, with the chosen one marked. A row of intervals
  // that overlap and sit on the same side of zero says the answer does not
  // hang on the choice of window.
  function drawSweep(data) {
    var rows = data.sweep || [];
    if (!rows.length) return;
    var f = frame('plot-sweep', 220);
    if (!f) return;
    var svg = f.svg, W = f.W, H = f.H;
    var pad = { l: 52, r: 18, t: 16, b: 40 };
    // A fuzzy cutoff can leave a range with no end; it is drawn to the edge
    // of the figure with an open end, and the scale is set by the rest.
    var fin = function (v) { return typeof v === 'number' && isFinite(v); };
    var vals = [0];
    rows.forEach(function (d) { [d.est, d.lo, d.hi].forEach(function (v) { if (fin(v)) vals.push(v); }); });
    var lo = Math.min.apply(null, vals);
    var hi = Math.max.apply(null, vals);
    var yp = (hi - lo) * 0.1 || 1; lo -= yp; hi += yp;
    var slot = (W - pad.l - pad.r) / rows.length;
    function Y(v) { return H - pad.b - (v - lo) / (hi - lo) * (H - pad.t - pad.b); }
    yAxis(svg, Y, lo, hi, pad, W);
    svg.appendChild(el('line', { x1: pad.l, y1: Y(0), x2: W - pad.r, y2: Y(0),
      stroke: tok('--br'), 'stroke-width': 1 }));
    rows.forEach(function (d, i) {
      var cx = pad.l + slot * i + slot / 2;
      var chosen = Math.abs(d.mult - 1) < 1e-9;
      var open = !fin(d.lo) || !fin(d.hi);
      var ln = { x1: cx, y1: fin(d.lo) ? Y(d.lo) : H - pad.b, x2: cx, y2: fin(d.hi) ? Y(d.hi) : pad.t,
        stroke: chosen ? tok('--accent') : tok('--m'), 'stroke-width': chosen ? 2.5 : 1.5 };
      if (open) ln['stroke-dasharray'] = '3 3';
      svg.appendChild(el('line', ln));
      if (chosen) {
        svg.appendChild(el('rect', { x: cx - 5, y: Y(d.est) - 5, width: 10, height: 10,
          fill: tok('--accent'), transform: 'rotate(45 ' + cx + ' ' + Y(d.est) + ')' }));
      } else {
        svg.appendChild(el('circle', { cx: cx, cy: Y(d.est), r: 4, fill: tok('--treat') }));
      }
      svg.appendChild(el('text', { x: cx, y: H - pad.b + 16, 'text-anchor': 'middle',
        fill: chosen ? tok('--t') : tok('--m'), 'font-size': 11,
        'font-family': tok('--ff-mono') }, d.mult + 'x'));
    });
    svg.appendChild(el('text', { x: W / 2, y: H - 6, 'text-anchor': 'middle',
      fill: tok('--m'), 'font-size': 11, 'font-family': tok('--ff-mono') },
      'Window width, as a multiple of the chosen one'));
  }

  // Shared scales for a path figure over time.
  function timeScales(xs, ys, W, H, pad) {
    var xmin = Math.min.apply(null, xs), xmax = Math.max.apply(null, xs);
    var ymin = Math.min.apply(null, ys), ymax = Math.max.apply(null, ys);
    var yp = (ymax - ymin) * 0.12 || 1; ymin -= yp; ymax += yp;
    return {
      X: function (t) { return pad.l + (t - xmin) / ((xmax - xmin) || 1) * (W - pad.l - pad.r); },
      Y: function (v) { return H - pad.b - (v - ymin) / (ymax - ymin) * (H - pad.t - pad.b); },
      xmin: xmin, xmax: xmax, ymin: ymin, ymax: ymax
    };
  }
  function pathOf(pts, X, Y, key) {
    return pts.map(function (d, i) {
      return (i ? 'L' : 'M') + X(d.t) + ' ' + Y(d[key]); }).join(' ');
  }
  function adoptionLine(svg, X, x, H, pad, label) {
    svg.appendChild(el('line', { x1: X(x), y1: pad.t, x2: X(x), y2: H - pad.b,
      stroke: tok('--accent'), 'stroke-width': 1.5, 'stroke-dasharray': '5 4' }));
    svg.appendChild(el('text', { x: X(x) + 4, y: pad.t + 10, fill: tok('--accent'),
      'font-size': 10, 'font-family': tok('--ff-mono') }, label));
  }

  // Synthetic control: the treated unit and its blend over time. The treated
  // path is solid with filled circles, the blend dashed with open squares, so
  // the two read apart in any palette.
  function drawSynth(data) {
    var f = frame('plot-synth', 260);
    if (!f) return;
    var svg = f.svg, W = f.W, H = f.H;
    var s = data.series;
    var pad = { l: 48, r: 18, t: 18, b: 34 };
    var sc = timeScales(s.map(function (d) { return d.t; }),
      s.map(function (d) { return d.treated; }).concat(s.map(function (d) { return d.synthetic; })),
      W, H, pad);
    yAxis(svg, sc.Y, sc.ymin, sc.ymax, pad, W); xAxis(svg, sc.X, sc.xmin, sc.xmax, H, pad, true);
    adoptionLine(svg, sc.X, data.adopt, H, pad, 'X begins');
    svg.appendChild(el('path', { d: pathOf(s, sc.X, sc.Y, 'synthetic'), fill: 'none',
      stroke: tok('--compare'), 'stroke-width': 2, 'stroke-dasharray': '6 4' }));
    svg.appendChild(el('path', { d: pathOf(s, sc.X, sc.Y, 'treated'), fill: 'none',
      stroke: tok('--treat'), 'stroke-width': 2.2 }));
    s.forEach(function (d) {
      svg.appendChild(el('circle', { cx: sc.X(d.t), cy: sc.Y(d.treated), r: 3,
        fill: tok('--treat'), stroke: tok('--bg'), 'stroke-width': 0.8 }));
      svg.appendChild(el('rect', { x: sc.X(d.t) - 3, y: sc.Y(d.synthetic) - 3, width: 6,
        height: 6, fill: 'none', stroke: tok('--compare'), 'stroke-width': 1.5 }));
    });
    svg.appendChild(el('text', { x: pad.l, y: H - 8, fill: tok('--m'), 'font-size': 10,
      'font-family': tok('--ff-mono') }, 'solid: treated unit    dashed: its synthetic blend'));
  }

  // The gap between the treated unit and its blend, drawn over the same gap
  // for every placebo run. A real effect is the one line that leaves the
  // bundle after adoption.
  function drawSynthGap(data) {
    var f = frame('plot-synthgap', 240);
    if (!f) return;
    var svg = f.svg, W = f.W, H = f.H;
    var pad = { l: 48, r: 18, t: 18, b: 34 };
    var all = data.gap.map(function (d) { return d.gap; });
    (data.placebos || []).forEach(function (p) {
      p.forEach(function (d) { all.push(d.gap); });
    });
    var sc = timeScales(data.gap.map(function (d) { return d.t; }), all.concat([0]), W, H, pad);
    yAxis(svg, sc.Y, sc.ymin, sc.ymax, pad, W); xAxis(svg, sc.X, sc.xmin, sc.xmax, H, pad, true);
    svg.appendChild(el('line', { x1: pad.l, y1: sc.Y(0), x2: W - pad.r, y2: sc.Y(0),
      stroke: tok('--br'), 'stroke-width': 1 }));
    adoptionLine(svg, sc.X, data.adopt, H, pad, 'X begins');
    (data.placebos || []).forEach(function (p) {
      svg.appendChild(el('path', { d: pathOf(p, sc.X, sc.Y, 'gap'), fill: 'none',
        stroke: tok('--m'), 'stroke-width': 1, opacity: 0.45 }));
    });
    svg.appendChild(el('path', { d: pathOf(data.gap, sc.X, sc.Y, 'gap'), fill: 'none',
      stroke: tok('--treat'), 'stroke-width': 2.6 }));
    svg.appendChild(el('text', { x: pad.l, y: H - 8, fill: tok('--m'), 'font-size': 10,
      'font-family': tok('--ff-mono') }, 'thick: treated unit    thin: each placebo run'));
  }

  // Switching replications: the effect by periods since adoption, with its
  // interval. Hollow markers before adoption are the parallel paths check,
  // filled markers after are the effect.
  function drawStaggered(data) {
    var f = frame('plot-staggered', 260);
    if (!f) return;
    var svg = f.svg, W = f.W, H = f.H;
    var ev = data.event.filter(function (d) { return isFinite(d.est); });
    var pad = { l: 52, r: 18, t: 18, b: 38 };
    var es = ev.map(function (d) { return d.e; });
    var vals = [0];
    ev.forEach(function (d) {
      vals.push(d.est);
      if (isFinite(d.lo)) vals.push(d.lo);
      if (isFinite(d.hi)) vals.push(d.hi);
    });
    var emin = Math.min.apply(null, es) - 0.5, emax = Math.max.apply(null, es) + 0.5;
    var ymin = Math.min.apply(null, vals), ymax = Math.max.apply(null, vals);
    var yp = (ymax - ymin) * 0.1 || 1; ymin -= yp; ymax += yp;
    function X(e) { return pad.l + (e - emin) / (emax - emin) * (W - pad.l - pad.r); }
    function Y(v) { return H - pad.b - (v - ymin) / (ymax - ymin) * (H - pad.t - pad.b); }
    yAxis(svg, Y, ymin, ymax, pad, W); xAxis(svg, X, emin + 0.5, emax - 0.5, H, pad, true);
    svg.appendChild(el('line', { x1: pad.l, y1: Y(0), x2: W - pad.r, y2: Y(0),
      stroke: tok('--br'), 'stroke-width': 1 }));
    svg.appendChild(el('line', { x1: X(-0.5), y1: pad.t, x2: X(-0.5), y2: H - pad.b,
      stroke: tok('--accent'), 'stroke-width': 1.5, 'stroke-dasharray': '5 4' }));
    ev.forEach(function (d) {
      var pre = d.e < 0;
      var color = pre ? tok('--compare') : tok('--treat');
      if (isFinite(d.lo) && isFinite(d.hi)) {
        svg.appendChild(el('line', { x1: X(d.e), y1: Y(d.lo), x2: X(d.e), y2: Y(d.hi),
          stroke: color, 'stroke-width': 1.6 }));
      }
      svg.appendChild(el('circle', { cx: X(d.e), cy: Y(d.est), r: 4.2,
        fill: pre ? tok('--sf') : color, stroke: color, 'stroke-width': 2 }));
    });
    svg.appendChild(el('text', { x: W / 2, y: H - 8, fill: tok('--m'), 'font-size': 11,
      'text-anchor': 'middle', 'font-family': tok('--ff-mono') },
      'Periods since adoption'));
  }

  function drawSimple(data) {
    var f = frame('plot-simple', 220);
    if (!f) return;
    var svg = f.svg, W = f.W, H = f.H;
    var bars;
    if (data.kind === 'oneshot') {
      bars = [{ label: 'Group average', v: data.mean, hue: tok('--treat') }];
    } else if (data.kind === 'prepost') {
      bars = [{ label: 'Before', v: data.pre, hue: tok('--compare') },
              { label: 'After', v: data.post, hue: tok('--treat') }];
    } else {
      bars = [{ label: 'Comparison', v: data.control, hue: tok('--compare') },
              { label: 'Program', v: data.treated, hue: tok('--treat') }];
    }
    var pad = { l: 60, r: 20, t: 20, b: 40 };
    var maxv = Math.max.apply(null, bars.map(function (b) { return b.v; })) * 1.15;
    var plotH = H - pad.t - pad.b;
    var slot = (W - pad.l - pad.r) / bars.length;
    var bw = Math.min(90, slot * 0.5);

    svg.appendChild(el('line', { x1: pad.l, y1: H - pad.b, x2: W - pad.r,
      y2: H - pad.b, stroke: tok('--br'), 'stroke-width': 1 }));
    bars.forEach(function (b, i) {
      var h = (b.v / maxv) * plotH;
      var cx = pad.l + slot * i + slot / 2;
      svg.appendChild(el('rect', { x: cx - bw / 2, y: H - pad.b - h,
        width: bw, height: h, fill: b.hue, rx: 3 }));
      svg.appendChild(el('text', { x: cx, y: H - pad.b - h - 6,
        'text-anchor': 'middle', fill: tok('--t'), 'font-size': 12,
        'font-family': tok('--ff-mono') }, b.v.toFixed(1)));
      svg.appendChild(el('text', { x: cx, y: H - pad.b + 16,
        'text-anchor': 'middle', fill: tok('--m'), 'font-size': 11,
        'font-family': tok('--ff-body') }, b.label));
    });
  }


  // Interrupted time series with a comparison series: both series, each
  //      with its fitted segments, and the treated series' counterfactual as a
  //      dashed line, its own trend plus the comparison series' change.
  function drawCITS(data) {
    var f = frame('plot-cits', 280);
    if (!f) return;
    var svg = f.svg, W = f.W, H = f.H;
    var s = data.series;
    var pad = { l: 48, r: 18, t: 18, b: 34 };
    var vals = [];
    s.forEach(function (d) { vals.push(d.y); if (d.cf !== null && isFinite(d.cf)) vals.push(d.cf); });
    var sc = timeScales(s.map(function (d) { return d.t; }), vals, W, H, pad);
    var X = sc.X, Y = sc.Y;
    yAxis(svg, Y, sc.ymin, sc.ymax, pad, W); xAxis(svg, X, sc.xmin, sc.xmax, H, pad, true);
    adoptionLine(svg, X, data.intervention, H, pad, 'X begins');
    function group(g) { return s.filter(function (d) { return d.g === g; }).sort(function (a, b) { return a.t - b.t; }); }
    var tr = group(1), cm = group(0);
    var cf = tr.filter(function (d) { return d.post === 1; });
    if (cf.length) {
      var last = tr.filter(function (d) { return d.post === 0; }).slice(-1);
      var pts = last.map(function (d) { return { t: d.t, cf: d.fit }; }).concat(cf);
      svg.appendChild(el('path', { d: pathOf(pts, X, Y, 'cf'), fill: 'none', stroke: tok('--treat'),
        'stroke-width': 1.6, 'stroke-dasharray': '5 4', opacity: 0.8 }));
    }
    [[cm, tok('--compare'), false], [tr, tok('--treat'), true]].forEach(function (gr) {
      [0, 1].forEach(function (post) {
        var seg = gr[0].filter(function (d) { return d.post === post; });
        if (seg.length) svg.appendChild(el('path', { d: pathOf(seg, X, Y, 'fit'), fill: 'none',
          stroke: gr[1], 'stroke-width': 2.2 }));
      });
      gr[0].forEach(function (d) {
        if (gr[2]) svg.appendChild(el('circle', { cx: X(d.t), cy: Y(d.y), r: 2.6, fill: gr[1] }));
        else svg.appendChild(el('rect', { x: X(d.t) - 2.6, y: Y(d.y) - 2.6, width: 5.2, height: 5.2,
          fill: 'none', stroke: gr[1], 'stroke-width': 1.3 }));
      });
    });
    svg.appendChild(el('text', { x: pad.l, y: H - 8, fill: tok('--m'), 'font-size': 10,
      'font-family': tok('--ff-mono') }, 'dashed line: treated series without the program'));
  }

  // Effects by subgroup: one estimate and range per level, on a shared
  //      scale with zero marked, so overlapping ranges read at a glance.
  function drawSubgroups(data) {
    var sg = data.subgroups;
    if (!sg || !sg.rows || !sg.rows.length) return;
    var rows = sg.rows;
    var f = frame('plot-subgroups', Math.max(140, 44 * rows.length + 50));
    if (!f) return;
    var svg = f.svg, W = f.W, H = f.H;
    var pad = { l: 120, r: 24, t: 14, b: 36 };
    var fin = function (v) { return typeof v === 'number' && isFinite(v); };
    var vals = [0];
    rows.forEach(function (d) { [d.est, d.lo, d.hi].forEach(function (v) { if (fin(v)) vals.push(v); }); });
    var lo = Math.min.apply(null, vals), hi = Math.max.apply(null, vals);
    var xp = (hi - lo) * 0.1 || 1; lo -= xp; hi += xp;
    function X(v) { return pad.l + (v - lo) / (hi - lo) * (W - pad.l - pad.r); }
    xAxis(svg, X, lo, hi, H, pad, false);
    svg.appendChild(el('line', { x1: X(0), y1: pad.t, x2: X(0), y2: H - pad.b,
      stroke: tok('--br'), 'stroke-width': 1.2 }));
    var step = (H - pad.t - pad.b) / rows.length;
    rows.forEach(function (d, i) {
      var cy = pad.t + step * i + step / 2;
      svg.appendChild(el('text', { x: pad.l - 10, y: cy + 4, 'text-anchor': 'end', fill: tok('--t'),
        'font-size': 12, 'font-family': tok('--ff-body') }, String(d.level) + ' (' + d.n + ')'));
      if (!fin(d.est)) {
        svg.appendChild(el('text', { x: pad.l + 6, y: cy + 4, fill: tok('--m'), 'font-size': 11,
          'font-family': tok('--ff-body') }, 'could not be estimated'));
        return;
      }
      if (fin(d.lo) && fin(d.hi)) svg.appendChild(el('line', { x1: X(d.lo), y1: cy, x2: X(d.hi), y2: cy,
        stroke: tok('--treat'), 'stroke-width': 2 }));
      svg.appendChild(el('circle', { cx: X(d.est), cy: cy, r: 5, fill: tok('--treat') }));
    });
  }

  // Planning: power against the planned size for the effect entered.
  var planData = null;
  function drawPlan() {
    var data = planData;
    if (!data || !data.curve || !data.curve.length) return;
    var f = frame('plot-plan', 240);
    if (!f) return;
    var svg = f.svg, W = f.W, H = f.H;
    var pad = { l: 52, r: 18, t: 16, b: 38 };
    var c = data.curve;
    var xmin = c[0].n, xmax = c[c.length - 1].n;
    function X(v) { return pad.l + (v - xmin) / ((xmax - xmin) || 1) * (W - pad.l - pad.r); }
    function Y(v) { return H - pad.b - v * (H - pad.t - pad.b); }
    yAxis(svg, Y, 0, 1, pad, W); xAxis(svg, X, xmin, xmax, H, pad, true);
    svg.appendChild(el('line', { x1: pad.l, y1: Y(data.target), x2: W - pad.r, y2: Y(data.target),
      stroke: tok('--accent'), 'stroke-width': 1.3, 'stroke-dasharray': '5 4' }));
    svg.appendChild(el('path', { d: c.map(function (d, i) { return (i ? 'L' : 'M') + X(d.n) + ' ' + Y(d.power); }).join(' '),
      fill: 'none', stroke: tok('--treat'), 'stroke-width': 2.4 }));
    var here = c.reduce(function (a, b) { return Math.abs(b.n - data.n) < Math.abs(a.n - data.n) ? b : a; });
    if (data.n >= xmin && data.n <= xmax) {
      svg.appendChild(el('rect', { x: X(data.n) - 5, y: Y(here.power) - 5, width: 10, height: 10,
        fill: tok('--accent'), transform: 'rotate(45 ' + X(data.n) + ' ' + Y(here.power) + ')' }));
    }
    if (data.sim && isFinite(data.sim.power)) {
      svg.appendChild(el('circle', { cx: X(data.n), cy: Y(data.sim.power), r: 5, fill: 'none',
        stroke: tok('--compare'), 'stroke-width': 2 }));
    }
    svg.appendChild(el('text', { x: W / 2, y: H - 6, 'text-anchor': 'middle', fill: tok('--m'),
      'font-size': 11, 'font-family': tok('--ff-mono') }, 'Planned size'));
  }

  // Every figure in the result, as PNG images for a report. The figures are
  // redrawn in the light theme for paper, their SVG captured, the theme put
  // back, and only then painted to images, so the screen flickers at most
  // once.
  function collectFigures(done) {
    var light = document.body.classList.contains('light-mode');
    if (!light) { document.body.classList.add('light-mode'); render(0); }
    var hosts = document.querySelectorAll('#results .plot-host');
    var items = [];
    for (var i = 0; i < hosts.length; i++) {
      var svg = hosts[i].querySelector('svg');
      if (!svg) continue;
      var box = svg.viewBox.baseVal;
      var copy = svg.cloneNode(true);
      copy.setAttribute('xmlns', 'http://www.w3.org/2000/svg');
      copy.setAttribute('width', box.width); copy.setAttribute('height', box.height);
      copy.insertBefore(el('rect', { x: 0, y: 0, width: box.width, height: box.height, fill: '#ffffff' }), copy.firstChild);
      var wrap = hosts[i].closest('.plot-wrap');
      var note = wrap && wrap.querySelector('.plot-note');
      items.push({ text: new XMLSerializer().serializeToString(copy), w: box.width, h: box.height,
                   title: hosts[i].getAttribute('data-label') || '', note: note ? note.textContent : '' });
    }
    if (!light) { document.body.classList.remove('light-mode'); render(0); }
    var out = [];
    (function next(k) {
      if (k >= items.length) { done(out); return; }
      var it = items[k];
      var img = new Image();
      img.onload = function () {
        var canvas = document.createElement('canvas');
        canvas.width = it.w * 2; canvas.height = it.h * 2;
        var ctx = canvas.getContext('2d');
        ctx.scale(2, 2); ctx.drawImage(img, 0, 0);
        out.push({ title: it.title, note: it.note, png: canvas.toDataURL('image/png') });
        next(k + 1);
      };
      img.onerror = function () { next(k + 1); };
      img.src = 'data:image/svg+xml;charset=utf-8,' + encodeURIComponent(it.text);
    })(0);
  }

  var DRAW = {
    matching: [drawOverlap, drawLove],
    did: [drawTrend, drawEvent],
    its: [drawITS],
    cits: [drawCITS],
    rdd: [drawRDD, drawSweep, drawTakeup],
    iv: [drawIV],
    synth: [drawSynth, drawSynthGap],
    staggered: [drawStaggered]
  };
  var FIRST_HOST = {
    matching: 'plot-overlap', did: 'plot-trend', its: 'plot-its', cits: 'plot-cits', rdd: 'plot-rdd',
    iv: 'plot-iv', synth: 'plot-synth', staggered: 'plot-staggered'
  };

  // The results mount a moment after the plot message arrives, so drawing
  // waits for its hosts to exist, retrying a few times before giving up
  // rather than drawing into nothing.
  function render(tries) {
    tries = tries || 0;
    if (!current) return;
    var host = FIRST_HOST[current.kind] || 'plot-simple';
    if (!document.getElementById(host)) {
      if (tries < 25) setTimeout(function () { render(tries + 1); }, 40);
      return;
    }
    (DRAW[current.kind] || [drawSimple]).forEach(function (fn) { fn(current); });
    drawSubgroups(current);
  }

  // Saving a figure. The drawn SVG is copied with a solid background, given
  // explicit dimensions, and either saved as it is or painted onto a canvas
  // at three times its size for a crisp PNG. The fonts named in the figure
  // carry system fallbacks, so text still renders where they are missing.
  function saveBlob(blob, name) {
    var url = URL.createObjectURL(blob);
    var a = document.createElement('a');
    a.href = url; a.download = name;
    document.body.appendChild(a); a.click(); a.remove();
    setTimeout(function () { URL.revokeObjectURL(url); }, 2000);
  }
  function exportFigure(hostId, format) {
    var host = document.getElementById(hostId);
    var svg = host && host.querySelector('svg');
    if (!svg) return;
    var box = svg.viewBox.baseVal;
    var copy = svg.cloneNode(true);
    copy.setAttribute('xmlns', 'http://www.w3.org/2000/svg');
    copy.setAttribute('width', box.width);
    copy.setAttribute('height', box.height);
    var bg = el('rect', { x: 0, y: 0, width: box.width, height: box.height, fill: tok('--sf') });
    copy.insertBefore(bg, copy.firstChild);
    var text = new XMLSerializer().serializeToString(copy);
    var design = (current && current.kind) || 'figure';
    var base = 'causality-' + design + '-' + hostId.replace('plot-', '');
    if (format === 'svg') {
      saveBlob(new Blob([text], { type: 'image/svg+xml' }), base + '.svg');
      return;
    }
    var img = new Image();
    var scale = 3;
    img.onload = function () {
      var canvas = document.createElement('canvas');
      canvas.width = box.width * scale; canvas.height = box.height * scale;
      var ctx = canvas.getContext('2d');
      ctx.scale(scale, scale);
      ctx.drawImage(img, 0, 0);
      canvas.toBlob(function (blob) { if (blob) saveBlob(blob, base + '.png'); }, 'image/png');
    };
    img.src = 'data:image/svg+xml;charset=utf-8,' + encodeURIComponent(text);
  }

  // Export buttons carry their figure and format as attributes, and one
  // listener reads them, so the buttons work however often the results are
  // rebuilt.
  document.addEventListener('click', function (e) {
    var b = e.target && e.target.closest ? e.target.closest('[data-export]') : null;
    if (!b) return;
    exportFigure(b.getAttribute('data-export'), b.getAttribute('data-format'));
  });

  window.CausalityPlots = { redraw: function () { render(0); drawPlan(); }, exportFigure: exportFigure,
    redrawPlan: function () { setTimeout(drawPlan, 30); }, collectFigures: collectFigures };

  // Registration keeps trying until Shiny is present, so load order against
  // shiny.js can never leave the handler unregistered.
  (function register() {
    if (window.Shiny && Shiny.addCustomMessageHandler) {
      Shiny.addCustomMessageHandler('causality-plot', function (payload) {
        current = payload;
        render(0);
      });
      Shiny.addCustomMessageHandler('causality-plan', function (payload) {
        planData = payload;
        var tries = 0;
        (function wait() {
          if (document.getElementById('plot-plan')) { drawPlan(); return; }
          if (tries++ < 25) setTimeout(wait, 40);
        })();
      });
    } else {
      setTimeout(register, 50);
    }
  })();

  // A figure message can arrive while the previous result is still on the
  // page, so a draw may land in hosts about to be replaced. Drawing again
  // each time the result or the plan is put on the page closes that gap.
  (function hook() {
    if (!window.jQuery) { setTimeout(hook, 50); return; }
    window.jQuery(document).on('shiny:value', function (e) {
      if (e.name === 'results') setTimeout(function () { render(0); }, 30);
      if (e.name === 'plan_result') setTimeout(drawPlan, 30);
    });
  })();

  var rt;
  window.addEventListener('resize', function () {
    clearTimeout(rt); rt = setTimeout(function () { render(0); drawPlan(); }, 120);
  });
})();
