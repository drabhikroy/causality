/* guide.js
   Show me: a guided walk through the parts of the app a Help answer is
   about. On the first step the page dims and a clear oval closes in on
   the part from beyond the edges of the window, ringed in blue rings
   that draw themselves as they turn. A pointer glides to the part, and
   presses it where the part is something to press, and a card beside it
   says what the part does, with the step count, Back, and Next or Done.
   Each later step glides the oval and the pointer to the next part.
   Escape or Done ends the walk. With reduced motion asked for, the oval,
   pointer, and card are simply in place, with one still ring.

   Copyright Abhik Roy. Released under the PolyForm Noncommercial
   License 1.0.0. See LICENSE.md.

   The parts themselves, their labels, views, selectors, and sentences,
   come from R/show_me.R through window.CAUSALITY_SHOW_ME, so this file
   knows how to walk but not what any part of the app is called. Every
   piece of text reaches the page through textContent, never as markup. */
(function () {
  "use strict";

  // The pointer, a plain arrow cursor drawn in a 24 unit box.
  var POINTER = "M5 2l14 10-6.5 1.2 3.8 7.3-2.6 1.3-3.8-7.3L5 19z";
  var SVG = "http://www.w3.org/2000/svg";
  // How long a step waits for its part to appear after a tab switch,
  // since Shiny draws a tab's outputs only once the tab is on show.
  var WAIT_MS = 1500;
  var POLL_MS = 50;

  var walk = null;

  function parts() {
    return window.CAUSALITY_SHOW_ME || {};
  }

  function reduced() {
    return !!(window.matchMedia &&
      window.matchMedia("(prefers-reduced-motion: reduce)").matches);
  }

  // The first element the selector matches that takes up room on screen.
  // A control inside a closed panel matches but has no size, and an oval
  // around nothing would point at the wrong place.
  function findPart(key) {
    var part = parts()[key];
    if (!part) return null;
    var found = document.querySelectorAll(part.selector);
    for (var i = 0; i < found.length; i++) {
      var box = found[i].getBoundingClientRect();
      if (box.width > 0 && box.height > 0) return found[i];
    }
    return null;
  }

  // Brings a view forward the same way the header switch does, so the app
  // records the change. The names are compared as text rather than built
  // into a selector.
  function showTab(tab) {
    if (!tab || !window.Causality || !window.Causality.showView) return;
    window.Causality.showView(tab);
  }

  // Calls back with the part once it is on screen, or with null once the
  // wait runs out. A newer step cancels an older wait.
  function waitFor(key, done) {
    var started = Date.now();
    var ticket = walk.ticket;
    (function look() {
      if (!walk || walk.ticket !== ticket) return;
      var element = findPart(key);
      if (element || Date.now() - started > WAIT_MS) {
        done(element);
      } else {
        later(look, POLL_MS);
      }
    })();
  }

  // Timers belong to the walk, so ending it stops every one of them.
  function later(fn, ms) {
    var id = window.setTimeout(fn, ms);
    if (walk) walk.timers.push(id);
    return id;
  }

  function clearTimers() {
    if (!walk) return;
    walk.timers.forEach(function (id) { window.clearTimeout(id); });
    walk.timers = [];
  }

  function make(tag, className, parent) {
    var element = document.createElement(tag);
    if (className) element.className = className;
    if (parent) parent.appendChild(element);
    return element;
  }

  // The layer over the window: the oval with its rings, the pointer,
  // and the card. It takes no pointer events except on the card, so the
  // app underneath stays usable while a step is on show.
  function build() {
    var layer = make("div", "beacon");
    var iris = make("div", "iris", layer);
    // Rings after "circle_draw_rotate" by Gus Gonzalez,
    // https://codepen.io/gusgogus/pen/MwPgXB, as the Help in the other
    // apps uses them (styled at the end of styles.css).
    var gyro = make("div", "walk-gyro", iris);
    gyro.setAttribute("aria-hidden", "true");
    for (var i = 0; i < 5; i++) {
      var ring = document.createElementNS(SVG, "svg");
      ring.setAttribute("viewBox", "0 0 100 100");
      ring.setAttribute("preserveAspectRatio", "none");
      var ellipse = document.createElementNS(SVG, "ellipse");
      ellipse.setAttribute("cx", "50");
      ellipse.setAttribute("cy", "50");
      ellipse.setAttribute("rx", "48");
      ellipse.setAttribute("ry", "48");
      ellipse.setAttribute("pathLength", "100");
      ring.appendChild(ellipse);
      gyro.appendChild(ring);
    }

    var hand = make("div", "walk-hand", layer);
    hand.setAttribute("aria-hidden", "true");
    var arrow = document.createElementNS(SVG, "svg");
    arrow.setAttribute("viewBox", "0 0 24 24");
    arrow.setAttribute("width", "42");
    arrow.setAttribute("height", "42");
    var path = document.createElementNS(SVG, "path");
    path.setAttribute("d", POINTER);
    arrow.appendChild(path);
    hand.appendChild(arrow);
    make("span", "walk-press", hand);

    var card = make("div", "walk-card", layer);
    card.setAttribute("role", "dialog");
    card.setAttribute("aria-live", "polite");
    var count = make("p", "walk-count", card);
    var title = make("h2", "walk-title", card);
    title.id = "walk-title";
    card.setAttribute("aria-labelledby", "walk-title");
    var text = make("p", "walk-text", card);
    var note = make("p", "walk-note", card);
    var buttons = make("div", "walk-buttons", card);
    var back = make("button", "btn walk-back", buttons);
    back.type = "button";
    back.textContent = "Back";
    var next = make("button", "btn btn-primary walk-next", buttons);
    next.type = "button";

    back.addEventListener("click", function () { go(walk.index - 1); });
    next.addEventListener("click", function () {
      if (walk.index >= walk.keys.length - 1) stop(); else go(walk.index + 1);
    });

    document.body.appendChild(layer);
    return { layer: layer, iris: iris, hand: hand, card: card, count: count,
             title: title, text: text, note: note, back: back, next: next };
  }

  // The oval for a part: a circle, or an ellipse for wide parts, with
  // generous room and never smaller than 96 pixels across, so even a
  // small button is clear. A part larger than the window, such as the
  // map, gets an oval that still fits on screen.
  function ovalFor(box) {
    return {
      cx: box.left + box.width / 2,
      cy: box.top + box.height / 2,
      width: Math.min(Math.max(96, box.width * 1.18 + 28),
                      window.innerWidth * 0.96),
      height: Math.min(Math.max(96, box.height * 1.35 + 28),
                       window.innerHeight * 0.96)
    };
  }

  function setOval(oval) {
    walk.view.iris.classList.toggle("is-large",
      oval.width > window.innerWidth * 0.55 || oval.height > window.innerHeight * 0.55);
    var style = walk.view.iris.style;
    style.left = (oval.cx - oval.width / 2) + "px";
    style.top = (oval.cy - oval.height / 2) + "px";
    style.width = oval.width + "px";
    style.height = oval.height + "px";
  }

  // An oval far wider than the window, centered on the part, so the
  // first step is seen closing in from the edges.
  function openOval(oval) {
    var wide = Math.hypot(window.innerWidth, window.innerHeight) * 2.4;
    return { cx: oval.cx, cy: oval.cy, width: wide, height: wide };
  }

  // The card sits below the part where there is room, above it where
  // there is not, and inside the foot of the part when the part fills
  // the window, so it never covers the part's middle.
  function placeCard(oval) {
    var card = walk.view.card;
    var high = card.offsetHeight || 180;
    var wide = card.offsetWidth || 360;
    var left = Math.max(12, Math.min(window.innerWidth - wide - 12,
                                     oval.cx - wide / 2));
    var bottom = oval.cy + oval.height / 2;
    var top = oval.cy - oval.height / 2;
    var y;
    if (bottom + 16 + high + 12 <= window.innerHeight) {
      y = bottom + 16;
    } else if (top - 16 - high >= 12) {
      y = top - 16 - high;
    } else {
      y = Math.max(12, Math.min(window.innerHeight - high - 12,
                                bottom - high - 40));
    }
    card.style.left = left + "px";
    card.style.top = y + "px";
  }

  function placeCenter() {
    var card = walk.view.card;
    card.style.left = Math.max(12, (window.innerWidth -
      (card.offsetWidth || 360)) / 2) + "px";
    card.style.top = Math.max(12, (window.innerHeight -
      (card.offsetHeight || 180)) / 2) + "px";
  }

  function moveHand(x, y) {
    var style = walk.view.hand.style;
    style.left = x + "px";
    style.top = y + "px";
  }

  // Measures the part again and moves everything to it, for a page that
  // scrolls or a window that changes size while a step is on show.
  function follow() {
    if (!walk || !walk.element) return;
    // Until the first oval has closed, the glide in from the edges is
    // still to come, and moving now would cut it short.
    if (!walk.view.iris.classList.contains("is-closed")) return;
    if (!walk.element.isConnected) {
      walk.element = findPart(walk.keys[walk.index]);
      if (!walk.element) return;
    }
    var box = walk.element.getBoundingClientRect();
    // A tab that is still filling in can push the part back out of view
    // after it was scrolled to, so the part is brought back whenever it
    // has left the window entirely.
    if (box.bottom < 0 || box.top > window.innerHeight) {
      walk.element.scrollIntoView({ block: "center", inline: "nearest" });
      box = walk.element.getBoundingClientRect();
    }
    var oval = ovalFor(box);
    setOval(oval);
    moveHand(box.left + Math.min(box.width * 0.5, 160),
             box.top + Math.min(box.height * 0.55, 60));
    placeCard(oval);
  }

  function press() {
    var hand = walk.view.hand;
    hand.classList.remove("is-pressing");
    void hand.offsetWidth;
    hand.classList.add("is-pressing");
  }

  function showCard() {
    var view = walk.view;
    view.card.classList.add("is-on");
    view.next.focus({ preventScroll: true });
  }

  // Moves the walk to a step: brings its tab forward, waits for the part
  // to be on screen, then glides the oval, the pointer, and the card.
  function go(index) {
    if (!walk || index < 0 || index >= walk.keys.length) return;
    clearTimers();
    walk.index = index;
    walk.ticket += 1;
    var key = walk.keys[index];
    var part = parts()[key];
    var view = walk.view;
    var still = reduced();
    var many = walk.keys.length > 1;

    view.card.classList.remove("is-on");
    view.hand.classList.remove("is-pressing");
    view.count.textContent = many ?
      "Step " + (index + 1) + " of " + walk.keys.length : "";
    view.count.hidden = !many;
    view.title.textContent = part.label;
    view.text.textContent = part.text;
    view.note.textContent = "";
    view.note.hidden = true;
    view.back.style.visibility = index > 0 ? "visible" : "hidden";
    view.next.textContent = index === walk.keys.length - 1 ? "Done" : "Next";

    showTab(part.tab);
    waitFor(key, function (element) {
      walk.element = element;
      if (!element) {
        // The part is not on screen, most often because nothing has been
        // run yet. The card says so plainly in the middle of a fully dimmed
        // window rather than pointing at nothing.
        var ran = !!document.querySelector('.reading .read-head');
        view.note.textContent = ran ?
          "This part is not on screen right now. It appears once the " +
          "view needs it, such as after a design that uses it is run." :
          "This part appears once an analysis has run. Try a worked " +
          "example from the Start screen, then press Show me again.";
        view.note.hidden = false;
        view.iris.classList.remove("is-closed");
        setOval({ cx: window.innerWidth / 2, cy: window.innerHeight / 2,
                  width: 0, height: 0 });
        view.hand.hidden = true;
        placeCenter();
        later(showCard, still ? 0 : 200);
        return;
      }
      view.hand.hidden = false;
      element.scrollIntoView({ block: "nearest", inline: "nearest" });
      var box = element.getBoundingClientRect();
      var oval = ovalFor(box);
      if (!view.iris.classList.contains("is-closed")) {
        // From wide open to the part. The wide oval is laid out first so
        // the browser has a starting point to glide from.
        setOval(openOval(oval));
        void view.iris.offsetWidth;
        window.requestAnimationFrame(function () {
          window.requestAnimationFrame(function () {
            if (!walk) return;
            view.iris.classList.add("is-closed");
            follow();
          });
        });
      } else {
        follow();
      }
      moveHand(box.left + Math.min(box.width * 0.5, 160),
               box.top + Math.min(box.height * 0.55, 60));
      placeCard(oval);
      later(showCard, still ? 0 : 650);
      if (part.press && !still) later(press, 900);
    });
  }

  function onKey(event) {
    if (!walk) return;
    if (event.key === "Escape") {
      event.preventDefault();
      event.stopPropagation();
      stop();
      return;
    }
    // Tab stays inside the card while it is on show, the way it stays
    // inside any dialog.
    if (event.key === "Tab") {
      var view = walk.view;
      var stops = [view.back, view.next].filter(function (button) {
        return button.style.visibility !== "hidden";
      });
      var at = stops.indexOf(document.activeElement);
      event.preventDefault();
      var step = event.shiftKey ? -1 : 1;
      stops[(at + step + stops.length) % stops.length].focus();
    }
  }

  // Starts a walk through some parts of the app, one step each. Unknown
  // names are dropped, so a stale button cannot break the walk.
  function start(keys) {
    keys = (keys || []).filter(function (key) {
      return Object.prototype.hasOwnProperty.call(parts(), key);
    });
    if (!keys.length) return;
    stop();
    walk = { keys: keys, index: 0, timers: [], ticket: 0, element: null,
             view: build() };
    // The pointer begins low in the middle of the window.
    moveHand(window.innerWidth / 2, window.innerHeight * 0.75);
    document.addEventListener("keydown", onKey, true);
    window.addEventListener("resize", follow);
    window.addEventListener("scroll", follow, true);
    walk.follow = window.setInterval(follow, 250);
    go(0);
  }

  // Ends the walk, with Done or Escape, and hands focus back to the Help
  // link, the place the walk was started from.
  function stop() {
    if (!walk) return;
    clearTimers();
    window.clearInterval(walk.follow);
    document.removeEventListener("keydown", onKey, true);
    window.removeEventListener("resize", follow);
    window.removeEventListener("scroll", follow, true);
    walk.view.layer.remove();
    walk = null;
    var help = document.getElementById("open_help");
    if (help) help.focus({ preventScroll: true });
  }

  // A Show me button inside Help closes Help first, so the walk has the
  // window to itself, and starts once the dialog has finished closing.
  document.addEventListener("click", function (event) {
    var button = event.target && event.target.closest ?
      event.target.closest("[data-show-me]") : null;
    if (!button) return;
    event.preventDefault();
    var keys = button.getAttribute("data-show-me").split(/\s+/);
    var modal = button.closest(".modal");
    if (!modal) {
      start(keys);
      return;
    }
    var begun = false;
    var begin = function () {
      if (begun) return;
      begun = true;
      start(keys);
    };
    if (window.jQuery) window.jQuery(modal).one("hidden.bs.modal", begin);
    window.setTimeout(begin, 600);
    var close = modal.querySelector(
      "[data-bs-dismiss='modal'], [data-dismiss='modal']");
    if (close) close.click();
  });

  window.causalityShowMe = { start: start, stop: stop,
                           active: function () { return !!walk; } };
})();
