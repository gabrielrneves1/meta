// Ponderis home: the scenes that play the steps of each tool when they come into view.
// Inside a [data-play="<ms>"] scene:
//   [data-t="<ms>"]        appears at its time (hidden until then while the scene plays)
//   [data-add="ms:cls;ms:-cls"]  adds or removes a class at each time (a badge turning green, an old tool struck out)
//   [data-type-at="<ms>"]  its text is typed from that time, letter by letter
//   data-cursor='[[ms,"selector"],...]' on the scene: the pointer (.cur) moves to that element and clicks it
// At rest, under reduced motion and while paused every scene shows its finished picture.
// [data-flip]: the six tools and the one project; switches every few seconds, or by its two buttons.
(function () {
  "use strict";
  var reduce = window.matchMedia && matchMedia("(prefers-reduced-motion: reduce)").matches;
  var IO = window.IntersectionObserver;

  function pauseButton(btn, paused) {
    if (!btn) return;
    btn.setAttribute("aria-pressed", paused ? "true" : "false");
    btn.setAttribute("aria-label", paused ? "Play the animation" : "Pause the animation");
    btn.classList.toggle("is-paused", paused);
  }
  function adds(el) {
    return el.getAttribute("data-add").split(";").map(function (p) {
      var i = p.indexOf(":"), c = p.slice(i + 1).trim();
      return { t: +p.slice(0, i), cls: c.replace(/^-/, ""), off: c.charAt(0) === "-" };
    }).sort(function (a, b) { return a.t - b.t; });
  }

  function player(el) {
    var shows = [].slice.call(el.querySelectorAll("[data-t]"));
    var addEls = [].slice.call(el.querySelectorAll("[data-add]")).map(function (e) { return { el: e, steps: adds(e) }; });
    var typers = [].slice.call(el.querySelectorAll("[data-type-at]")).map(function (e) { return { el: e, text: e.textContent }; });
    var path = []; try { path = JSON.parse(el.getAttribute("data-cursor") || "[]"); } catch (e) {}
    var cur = el.querySelector(".cur");
    var dur = +el.getAttribute("data-play") || 5000, hold = +el.getAttribute("data-hold") || 3200;
    // data-speed plays the whole scene faster (0.6 = in 60% of the time) without rewriting its timings
    var K = +el.getAttribute("data-speed") || 1;
    if (K !== 1) { dur *= K; addEls.forEach(function (a) { a.steps.forEach(function (s) { s.t *= K; }); }); path.forEach(function (p) { p[0] *= K; }); }
    var timers = [], on = false, paused = false, btn = el.querySelector(".pj-pause");
    function later(ms, f) { timers.push(setTimeout(f, ms)); }
    function finished() {
      shows.forEach(function (i) { i.classList.add("on"); });
      addEls.forEach(function (a) { a.steps.forEach(function (s) { a.el.classList.toggle(s.cls, !s.off); }); });
      typers.forEach(function (ty) { ty.el.textContent = ty.text; ty.el.classList.remove("typing"); });
      if (cur) cur.classList.remove("show");
    }
    function moveTo(sel) {
      var t = el.querySelector(sel); if (!t || !cur) return;
      var a = (cur.offsetParent || el).getBoundingClientRect(), b = t.getBoundingClientRect();
      // a faster scene moves and clicks faster too, so each click still lands when its effect shows
      if (K !== 1) cur.style.transition = "transform " + (0.6 * K).toFixed(2) + "s cubic-bezier(.45,0,.2,1), opacity .3s";
      cur.style.transform = "translate(" + (b.left - a.left + b.width * 0.55) + "px," + (b.top - a.top + b.height * 0.55) + "px)";
      setTimeout(function () { cur.classList.add("click"); t.classList.add("pressed");
        setTimeout(function () { cur.classList.remove("click"); t.classList.remove("pressed"); }, 380 * Math.max(K, 0.7)); }, 640 * K);
    }
    // put the cursor a little below and right of a target, with no travel, before it fades in
    function place(sel) {
      var t = el.querySelector(sel); if (!t || !cur) return;
      var a = (cur.offsetParent || el).getBoundingClientRect(), b = t.getBoundingClientRect();
      cur.style.transition = "opacity .3s";
      cur.style.transform = "translate(" + (b.left - a.left + b.width * 0.55 + 46) + "px," + (b.top - a.top + b.height * 0.55 + 64) + "px)";
      void cur.offsetWidth; setTimeout(function () { cur.style.transition = ""; }, 40);
    }
    // the first frame of the scene: nothing has happened yet
    function prime() {
      timers.forEach(clearTimeout); timers = [];
      el.classList.add("is-playing");
      shows.forEach(function (i) { i.classList.remove("on"); });
      addEls.forEach(function (a) { var seen = {}; a.steps.forEach(function (s) { if (!seen[s.cls]) { seen[s.cls] = 1; a.el.classList.toggle(s.cls, s.off); } }); });
      typers.forEach(function (ty) { ty.el.textContent = ""; ty.el.classList.remove("typing"); });
      if (cur) cur.classList.remove("show");
    }
    function run() {
      prime();
      shows.forEach(function (i) { later(K * i.getAttribute("data-t"), function () { i.classList.add("on"); }); });
      addEls.forEach(function (a) { a.steps.forEach(function (s) { later(s.t, function () { a.el.classList.toggle(s.cls, !s.off); }); }); });
      typers.forEach(function (ty) {
        later(K * ty.el.getAttribute("data-type-at"), function () {
          var n = 0; ty.el.classList.add("typing");
          (function step() { n++; ty.el.textContent = ty.text.slice(0, n);
            if (n < ty.text.length) later(Math.max(18, 38 * K), step); else ty.el.classList.remove("typing"); })();
        });
      });
      // the cursor appears only just before it is used, beside its first target, and leaves after its last click
      if (cur && path.length) {
        path.forEach(function (p, i) {
          var prev = path[i - 1], next = path[i + 1];
          if (!prev || p[0] - prev[0] > 2500 * K) later(Math.max(0, p[0] - 700), function () { place(p[1]); cur.classList.add("show"); });
          later(p[0], function () { moveTo(p[1]); });
          if (!next || next[0] - p[0] > 2500 * K) later(p[0] + 1300, function () { cur.classList.remove("show"); });
        });
      }
      if (sw) later(dur + 600, settle); else later(dur + hold, function () { if (on && !paused) run(); });
    }
    // a scene with a Before / With Ponderis switch plays once, then rests on its last frame; the switch then shows
    // the end of either side, with no animation
    var sw = el.querySelector(".wsw"), once = false;
    function settle() {
      once = true; on = false; timers.forEach(clearTimeout); timers = [];
      finished(); el.classList.remove("is-playing", "show-before"); el.classList.add("is-final");
      if (sw) sw.classList.add("new"); if (btn) btn.hidden = true;
    }
    function side(before) {
      if (!once) settle();
      el.classList.toggle("show-before", before); sw.classList.toggle("new", !before);
      sw.querySelectorAll("button").forEach(function (b, i) { b.setAttribute("aria-pressed", (i === 0) === before ? "true" : "false"); });
    }
    if (sw) sw.querySelectorAll("button").forEach(function (b, i) { b.addEventListener("click", function () { side(i === 0); }); });
    // a scene waits on its first frame and plays from the start each time it comes into view
    // the hero starts at once; every other scene waits two seconds on its first frame, so its title is read first
    var wait = el.closest(".hero") ? 300 : (K < 1 ? 250 : 2000);
    function start() { if (on || paused || held || once) return; on = true; prime(); later(wait, run); }
    function stop() { on = false; if (paused || once) return; prime(); }
    finished();
    if (btn) btn.addEventListener("click", function () {
      paused = !paused; pauseButton(btn, paused);
      if (paused) { on = false; timers.forEach(clearTimeout); timers = []; finished(); el.classList.remove("is-playing"); } else { on = false; start(); }
    });
    if (reduce || !IO) { if (btn) btn.hidden = true; return; }
    prime();
    new IO(function (es) { es.forEach(function (e) { if (e.isIntersecting) start(); else stop(); }); }, { threshold: 0.45 }).observe(el);
    // a scene already on screen when the page opens (the hero) starts without waiting for a scroll; inside the
    // Ponderis app it waits until the loader has gone, then 1.5 s more, so the first check is seen
    function whenLoaderGone(f) {
      var pd = null; try { if (window.parent !== window) pd = window.parent.document; } catch (e) {}
      if (!pd) { setTimeout(f, 300); return; }
      var t0 = Date.now();
      (function check() {
        if (!pd.getElementById("ponderis-loader") || Date.now() - t0 > 20000) setTimeout(f, 400);
        else setTimeout(check, 150);
      })();
    }
    var held = true;
    whenLoaderGone(function () { held = false; var r = el.getBoundingClientRect(); if (r.top < innerHeight * 0.6 && r.bottom > innerHeight * 0.4) start(); });
  }

  function flip(el) {
    var btns = [].slice.call(el.querySelectorAll("[data-flip-to]")), pause = el.querySelector(".pj-pause");
    var tools = [].slice.call(el.querySelectorAll(".tool, .link"));
    var timers = [], on = false, paused = false;
    function later(ms, f) { timers.push(setTimeout(f, ms)); }
    function clear() { timers.forEach(clearTimeout); timers = []; }
    function set(v) {
      el.classList.toggle("is-after", v === 1);
      btns.forEach(function (b) { b.setAttribute("aria-pressed", +b.getAttribute("data-flip-to") === v ? "true" : "false"); });
    }
    function all(v) { tools.forEach(function (t) { t.classList.toggle("in", v); }); }
    // the six old tools come one by one, apart; then they close up into the one project; then again
    function round() {
      clear(); set(0); all(false); el.classList.add("is-dealing");
      // a tool, then the hand-off to the next, every 0.8 s: a new tool every 1.6 s
      tools.forEach(function (t, i) { later(600 + i * 800, function () { t.classList.add("in"); }); });
      var dealt = 600 + tools.length * 800;
      later(dealt + 3200, function () { set(1); });
      later(dealt + 3200 + 8000, function () { if (on && !paused) round(); });
    }
    function start() { if (on || paused) return; on = true; round(); }
    function stop() { on = false; clear(); if (!paused) { set(0); all(false); } }
    set(1);
    btns.forEach(function (b) { b.addEventListener("click", function () {
      paused = true; pauseButton(pause, true); clear(); on = false; all(true); set(+b.getAttribute("data-flip-to"));
    }); });
    if (pause) pause.addEventListener("click", function () {
      paused = !paused; pauseButton(pause, paused);
      if (paused) { clear(); on = false; all(true); } else start();
    });
    if (reduce || !IO) { if (pause) pause.hidden = true; return; }
    set(0); el.classList.add("is-dealing");
    new IO(function (es) { es.forEach(function (e) { if (e.isIntersecting) start(); else if (!paused) stop(); }); }, { threshold: 0.45 }).observe(el);
  }



  // one swipe, one page (the client's ask): a wheel or trackpad gesture, an arrow key or Page Down moves exactly one
  // page, so each page's scene starts from its first frame. The gesture's inertia is ignored until it stops.
  // Only on a screen of 1024 x 640 or more, where every page is exactly one screen tall.
  (function pager() {
    var busy = false, last = 0;
    // a page marked data-free-scroll (a long page, such as the plans) scrolls normally
    function on() { return innerWidth >= 1024 && innerHeight >= 640 && !document.documentElement.hasAttribute("data-free-scroll"); }
    function pages() { return [].slice.call(document.querySelectorAll("main > section, footer.closing")); }
    function current() {
      var y = scrollY, best = 0, d = Infinity;
      pages().forEach(function (p, i) { var dd = Math.abs(p.offsetTop - y); if (dd < d) { d = dd; best = i; } });
      return best;
    }
    function go(dir) {
      var ps = pages(), i = Math.max(0, Math.min(ps.length - 1, current() + dir)), top = ps[i].offsetTop;
      busy = true;
      scrollTo({ top: top, behavior: reduce ? "auto" : "smooth" });
      (function wait() { if (Date.now() - last > 180 && Math.abs(scrollY - top) < 2) busy = false; else setTimeout(wait, 80); })();
      setTimeout(function () { busy = false; }, 1800);
    }
    addEventListener("wheel", function (e) {
      if (!on() || e.ctrlKey || Math.abs(e.deltaX) > Math.abs(e.deltaY)) return;
      e.preventDefault(); last = Date.now();
      if (busy || Math.abs(e.deltaY) < 4) return;
      go(e.deltaY > 0 ? 1 : -1);
    }, { passive: false });
    addEventListener("keydown", function (e) {
      if (!on()) return;
      var t = e.target, tag = t && t.tagName;
      if (tag === "INPUT" || tag === "TEXTAREA" || tag === "SELECT" || (t && t.isContentEditable)) return;
      var d = { ArrowDown: 1, PageDown: 1, " ": e.shiftKey ? -1 : 1, ArrowUp: -1, PageUp: -1 }[e.key];
      if (e.key === "Home") { e.preventDefault(); if (!busy) go(-99); return; }
      if (e.key === "End") { e.preventDefault(); if (!busy) go(99); return; }
      if (d) { e.preventDefault(); if (!busy) go(d); }
    });
  })();


  // a scaled stage keeps its design size W x H; it takes the full width, unless the screen is too short for its
  // section, then it shrinks to the height left and sits centred
  // start a page's animation only once the page itself is on screen, not while it slides in
  function onPage(el, onIn, onOut) {
    var sec = el.closest("section") || el;
    new IO(function (es) { es.forEach(function (e) { if (e.intersectionRatio >= 0.8) onIn(); else if (onOut && e.intersectionRatio < 0.5) onOut(); }); }, { threshold: [0, 0.5, 0.8] }).observe(sec);
  }

  function fitStage(el, fit, W, H, prop) {
    if (!fit) return;
    fit.style.aspectRatio = ""; fit.style.height = "";
    var w = fit.clientWidth, s = w / W, sec = el.closest("section"), wrap = fit.closest(".wrap");
    if (sec && wrap && innerWidth >= 1024) {
      // the section is one screen tall, so measure its content, not its box
      var r = sec.getBoundingClientRect(), f = fit.getBoundingClientRect(), end = f.bottom;
      [].forEach.call(wrap.children, function (c) { var cr = c.getBoundingClientRect(); if (cr.height) end = Math.max(end, cr.bottom); });
      var used = (f.top - r.top) + (end - f.bottom) + parseFloat(getComputedStyle(sec).paddingBottom || 0);
      var room = innerHeight - used;
      if (room < H * s) s = Math.max(.45, room / H);
    }
    fit.style.aspectRatio = "auto"; fit.style.height = Math.round(H * s) + "px";
    el.style.setProperty(prop, s); el.style.setProperty(prop + "x", Math.round((w - W * s) / 2) + "px");
    if (wrap) wrap.style.setProperty(prop + "w", Math.round(W * s) + "px");
  }

  // page 2: the eight tools are dealt one by one (a tool every 0.95 s, its hand-off half a second after it); with all eight on
  // screen, 2 s to take them in; then the hand-offs drop, the tools fold to the centre on a navy ground and the
  // Ponderis logo builds itself as on the loading screen. It plays once; a button plays it again.
  function old2(el) {
    // the stage is 540 tall; its width grows with the screen, so the eight tools spread across the whole page
    var W = 1344, X0 = [0, 349, 699, 1048], Y0 = [8, 328], CW = 296, R = [-1.4, 1.1, -0.8, 1.3, -1.1, 0.9, -1.2, 1.0];
    var cards = [].slice.call(el.querySelectorAll(".o2-card")), hos = [].slice.call(el.querySelectorAll(".o2-ho"));
    var fit = el.querySelector(".o2-fit"), tiles = document.querySelector(".o2-tiles"), replay = document.querySelector("[data-o2-replay]");
    var timers = [], state = "idle";
    function later(ms, f) { timers.push(setTimeout(f, ms)); }
    function clear() { timers.forEach(clearTimeout); timers = []; }
    function place() {
      cards.forEach(function (c, i) {
        c.style.transitionDelay = ""; c.style.left = X0[i % 4] + "px"; c.style.top = Y0[Math.floor(i / 4)] + "px";
        c.style.transform = "rotate(" + R[i] + "deg)";
      });
    }
    var HI = {
      out: '<path d="M8 4H4v12h12v-4"/><path d="M11 3h6v6M17 3l-8 8"/>',
      copy: '<rect x="7" y="7" width="10" height="10" rx="2"/><path d="M13 7V5a2 2 0 0 0-2-2H5a2 2 0 0 0-2 2v6a2 2 0 0 0 2 2h2"/>',
      key: '<rect x="2" y="5" width="16" height="10" rx="2"/><path d="M5 8.5h1M8 8.5h1M11 8.5h1M14 8.5h1M6 11.5h8"/>',
      up: '<path d="M10 14V3M5.5 7.5L10 3l4.5 4.5M3 17h14"/>',
      paste: '<rect x="4" y="4" width="12" height="14" rx="2"/><rect x="7" y="2" width="6" height="4" rx="1"/>'
    };
    var HK = ["out", "copy", "out", "key", "copy", "up", "paste"];
    hos.forEach(function (h, i) { if (!h.querySelector("svg")) h.insertAdjacentHTML("afterbegin", '<svg viewBox="0 0 20 20" aria-hidden="true" fill="none" stroke="currentColor" stroke-width="1.8" stroke-linecap="round" stroke-linejoin="round">' + HI[HK[i] || "copy"] + "</svg>"); });
    var NS = "http://www.w3.org/2000/svg", wires = [], wsvg = document.createElementNS(NS, "svg");
    wsvg.setAttribute("class", "o2-wires"); wsvg.setAttribute("aria-hidden", "true");
    wsvg.innerHTML = '<defs><marker id="o2-arrow" viewBox="0 0 12 12" refX="10" refY="6" markerWidth="5" markerHeight="5" markerUnits="strokeWidth" orient="auto"><path d="M1 1L11 6L1 11z" fill="#e5566b"/></marker></defs>';
    for (var wi = 0; wi < hos.length; wi++) { var pth = document.createElementNS(NS, "path"); pth.setAttribute("class", "o2-wire"); pth.setAttribute("marker-end", "url(#o2-arrow)"); wsvg.appendChild(pth); wires.push(pth); }
    el.querySelector(".o2-stage").insertBefore(wsvg, el.querySelector(".o2-card"));
    function all(v) { cards.concat(hos, wires).forEach(function (x) { x.classList.toggle("in", v); }); }
    function reset() { count(8); clear(); el.classList.remove("fold", "logo", "logo-t", "logo-go"); if (tiles) tiles.classList.remove("w"); place(); all(false); el.classList.add("dealing"); }
    function fold() {
      el.classList.add("fold");
      // the counter goes down as the cards leave, outer ones first
      for (var k = 1; k <= 7; k++) (function (k) { later(150 + k * 160, function () { count(8 - k); }); })(k);
      foldMove();
    }
    function foldMove() {
      cards.forEach(function (c, i) {
        var cx = X0[i % 4] + CW / 2, cy = Y0[Math.floor(i / 4)] + 102, dx = W / 2 - cx, dy = 120 - cy, d = Math.hypot(dx, dy);
        c.style.transitionDelay = Math.round(Math.max(0, 700 - d) * .3) + "ms";
        c.style.transform = "translate(" + dx + "px," + dy + "px) rotate(0deg) scale(.06)";
      });
    }
    var cnt = document.querySelector("[data-o2-count]"), unit = document.querySelector("[data-o2-unit]");
    var tallies = [].slice.call(document.querySelectorAll(".o2-ledger [data-from]"));
    function tally(k) { tallies.forEach(function (b) { b.textContent = Math.max(+b.dataset.to, +b.dataset.from - k); }); }
    function count(n) { tally(8 - n); if (!cnt) return; cnt.textContent = n; unit.textContent = n === 1 ? "program" : "programs"; cnt.parentNode.classList.toggle("one", n === 1); }
    function logo() { el.classList.add("logo"); if (tiles) tiles.classList.add("w"); }
    function end() { clear(); all(true); fold(); count(1); logo(); el.classList.add("logo-t", "logo-go"); state = "done"; if (replay) replay.classList.add("is-on"); }
    function round() {
      reset(); state = "playing"; if (replay) replay.classList.remove("is-on");
      cards.forEach(function (c, i) {
        later(900 + i * 950, function () { c.classList.add("in"); });
        if (hos[i]) later(900 + i * 950 + 480, function () { hos[i].classList.add("in"); wires[i].classList.add("in"); });
      });
      var dealt = 900 + cards.length * 950 + 2000;
      later(dealt, fold);
      later(dealt + 750, logo);
      later(dealt + 3250, function () { el.classList.add("logo-t"); });
      later(dealt + 3750, function () { el.classList.add("logo-go"); state = "done"; if (replay) replay.classList.add("is-on"); });
    }
    function spread() {   // card columns and hand-offs for the current stage width
      var gap = (W - 4 * CW) / 3;
      X0 = [0, 1, 2, 3].map(function (c) { return Math.round(c * (CW + gap)); });
      var mids = [0, 1, 2].map(function (c) { return Math.round(X0[c] + CW + gap / 2); });
      var spots = [[mids[0], 110], [mids[1], 110], [mids[2], 110], [W / 2, 270], [mids[0], 430], [mids[1], 430], [mids[2], 430]];
      hos.forEach(function (h, i) { if (spots[i]) { h.style.left = spots[i][0] + "px"; h.style.top = spots[i][1] + "px"; } });
      // the connectors: across each gap in a row, and a curve from the end of the first row to the start of the second
      var ax = X0[3] + CW / 2, ay = Y0[0] + 204 + 8, bx = X0[0] + CW / 2, by = Y0[1] - 14, my = 270, rr = 18;
      var d = ["", "", "", "M" + ax + " " + ay + "V" + (my - rr) + "Q" + ax + " " + my + " " + (ax - rr) + " " + my + "H" + (bx + rr) + "Q" + bx + " " + my + " " + bx + " " + (my + rr) + "V" + by, "", "", ""];
      wsvg.setAttribute("viewBox", "0 0 " + W + " 540"); wsvg.setAttribute("width", W); wsvg.setAttribute("height", 540);
      wires.forEach(function (w, i) { w.setAttribute("d", d[i] || "M0 0"); w.style.display = d[i] ? "" : "none"; });
    }
    function scale() {
      fitStage(el, fit, 1344, 540, "--o2s");
      var s = parseFloat(el.style.getPropertyValue("--o2s")) || 1, w = fit.clientWidth;
      W = Math.max(1344, Math.round(w / s));
      el.style.setProperty("--o2W", W + "px"); el.style.setProperty("--o2sx", Math.round((w - W * s) / 2) + "px");
      var wrap = fit.closest(".wrap"); if (wrap) wrap.style.setProperty("--o2sw", Math.round(W * s) + "px");
      spread();
      if (state !== "playing" && !el.classList.contains("fold")) place();
      else if (el.classList.contains("fold")) foldMove();
    }
    scale(); addEventListener("resize", scale); if (window.ResizeObserver && fit) new ResizeObserver(scale).observe(fit);
    place();
    if (replay) replay.addEventListener("click", round);
    // on a phone the stage is hidden: the numbers below show their end state
    if (reduce || !IO || !el.offsetWidth) { end(); return; }
    reset();
    onPage(el, function () { if (state === "idle") round(); }, function () { if (state === "playing") { reset(); state = "idle"; } });
  }

  // page 3: what a review weighs. A balance like the logo: each license and each lost hour drops onto today's pan,
  // which sinks; then one Ponderis project drops onto the other. It ends with the way to the costs page.
  var KEY = '<svg viewBox="0 0 16 16"><circle cx="5" cy="8" r="3" fill="none" stroke="currentColor" stroke-width="1.7"/><path d="M8 8h6.5M12.5 8v2.6M14.5 8v2" stroke="currentColor" stroke-width="1.7" fill="none"/></svg>';
  var CLOCK = '<svg viewBox="0 0 16 16"><circle cx="8" cy="8" r="6" fill="none" stroke="currentColor" stroke-width="1.7"/><path d="M8 4.6V8l2.4 1.5" stroke="currentColor" stroke-width="1.7" fill="none" stroke-linecap="round"/></svg>';
  var TODAY = [["Screening software", "m", "license"], ["Learning R", "t", "weeks"], ["Retyping each table", "t", "hours"], ["Plot digitizer", "m", "license"],
               ["Exports and pastes", "t", "hours"], ["Evidence summaries", "m", "license"], ["Rechecking numbers", "t", "hours"]];
  function balance(el) {
    var fit = el.querySelector(".sc-fit"), L = el.querySelector('[data-side="L"]'), Rp = el.querySelector('[data-side="R"]');
    var beam = el.querySelector(".sc-beam"), plumb = el.querySelector(".sc-plumb"), btns = [].slice.call(document.querySelectorAll("[data-sc]"));
    var again = document.querySelector("[data-sc-replay]");
    var timers = [], th = 0, v = 0, target = 0, raf = 0, state = "idle";
    function later(ms, f) { timers.push(setTimeout(f, ms)); }
    function phase(p) { btns.forEach(function (b) { b.setAttribute("aria-pressed", +b.getAttribute("data-sc") === p ? "true" : "false"); }); }
    function draw() {
      var a = th * Math.PI / 180, ex = 330 * Math.cos(a), ey = 330 * Math.sin(a);
      beam.setAttribute("transform", "rotate(" + th + " 600 150)");
      plumb.setAttribute("transform", "rotate(" + (-v * 6) + " 600 160)");
      L.style.left = (600 - ex - 150) + "px"; L.style.top = (150 - ey) + "px";
      Rp.style.left = (600 + ex - 150) + "px"; Rp.style.top = (150 + ey) + "px";
    }
    function step() {
      v += (target - th) * .04; v *= .87; th += v; draw();
      if (Math.abs(v) > .002 || Math.abs(target - th) > .01) raf = requestAnimationFrame(step); else raf = 0;
    }
    function kick() { if (!raf) raf = requestAnimationFrame(step); }
    function add(side, html, cls) {
      var w = document.createElement("div"); w.className = "sc-w" + (cls ? " " + cls : ""); w.innerHTML = html;
      (side === "L" ? L : Rp).querySelector(".sc-stack").appendChild(w);
    }
    function thud(p) { p.classList.remove("thud"); void p.offsetWidth; p.classList.add("thud"); }
    function item(it) { return "<i class='ic ic--" + it[1] + "'>" + (it[1] === "m" ? KEY : CLOCK) + "</i><span class='tx'>" + it[0] + "</span><span class='chip chip--" + it[1] + "'>" + it[2] + "</span>"; }
    var ONE = "<img src='symbol-light.svg' alt=''><span>One Ponderis project</span><span class='chip'>all included</span>";
    function play(fast) {
      timers.forEach(clearTimeout); timers = []; el.classList.remove("done"); phase(0); state = "playing"; if (again) again.classList.remove("is-on");
      el.querySelectorAll(".sc-stack").forEach(function (s) { s.innerHTML = ""; });
      th = 0; v = 0; target = 0; draw();
      var n = 0, t0 = fast ? 0 : 600, gap = fast ? 0 : 800;
      TODAY.forEach(function (it, i) {
        later(t0 + i * gap, function () {
          add("L", item(it));
          later(400, function () { n++; target = -Math.min(9.5, n * 1.4); v -= .35; thud(L); kick(); });
        });
      });
      var t1 = t0 + TODAY.length * gap + (fast ? 400 : 1400);
      later(t1, function () { phase(1); add("R", ONE, "big"); later(400, function () { target = -Math.min(9.5, n * 1.4) + 1.2; v += .5; thud(Rp); kick(); }); });
      later(t1 + 1500, function () { el.classList.add("done"); state = "done"; if (again) again.classList.add("is-on"); });
    }
    function still() {
      el.querySelectorAll(".sc-stack").forEach(function (s) { s.innerHTML = ""; });
      TODAY.forEach(function (it) { add("L", item(it)); }); add("R", ONE, "big");
      th = target = -9.5 + 1.2; v = 0; draw(); phase(1); el.classList.add("done"); state = "done"; if (again) again.classList.add("is-on");
    }
    function scale() { fitStage(el, fit, 1200, 520, "--scs"); }
    scale(); addEventListener("resize", scale); if (window.ResizeObserver && fit) new ResizeObserver(scale).observe(fit);
    draw();
    btns.forEach(function (b) { b.addEventListener("click", function () { if (reduce) return still(); play(+b.getAttribute("data-sc") === 1); }); });
    if (reduce || !IO) { still(); return; }
    if (again) again.addEventListener("click", function () { if (reduce) return still(); play(false); });
    onPage(el, function () { if (state === "idle") play(false); });
  }


  // page 4: the same forest plot two ways. Left, the R script typed by someone learning it, on a time-lapse clock;
  // right, five choices in Ponderis on a real clock. It ends on the time each took and the way to the trust page.
  function trustDemo(el) {
    var SCRIPT = [
      { t: '<span class="f">library</span>(meta)', min: 10 },
      { t: 'dat &lt;- <span class="f">read.csv</span>(<span class="k">"review.csv"</span>)', min: 15 },
      { t: 'm &lt;- <span class="f">metabin</span>(events_tx, n_tx, events_ctrl, sm = RR)', min: 20 },
      { t: '<span class="err">Error: object \'RR\' not found</span>', min: 35, ev: 0, err: true },
      { t: '<span class="c">?metabin</span>', min: 40, ev: 1 },
      { t: '<span class="err">Error: argument "n.c" is missing, with no default</span>', min: 30, ev: 2, err: true },
      { t: 'm &lt;- <span class="f">metabin</span>(events_tx, n_tx, events_ctrl, n_ctrl,', min: 20 },
      { t: '  data = dat, sm = <span class="k">"RR"</span>, method.tau = <span class="k">"REML"</span>,', min: 15 },
      { t: '  method.random.ci = <span class="k">"HK"</span>)', min: 10 },
      { t: '<span class="f">forest</span>(m, layout = <span class="k">"RevMan5"</span>)', min: 25 }
    ];
    var st = el.querySelector(".tr-stage"), L = el.querySelector('[data-win="L"]'), R = el.querySelector('[data-win="R"]');
    var code = L.querySelector("[data-code]"), gut = L.querySelector("[data-gut]"), lc = L.querySelector("[data-clock]"), rc = R.querySelector("[data-clock]");
    var cur = R.querySelector(".cursor");
    var timers = [], rafs = [], again = document.querySelector("[data-tr-replay]");
    function later(ms, f) { timers.push(setTimeout(f, ms)); }
    function hm(m) { return Math.floor(m / 60) + " h " + String(Math.round(m % 60)).padStart(2, "0"); }
    function lines(n) { var s = ""; for (var i = 1; i <= n; i++) s += i + (i < n ? "\n" : ""); return s; }
    function cut(markup, c) {
      var out = "", seen = 0, i = 0;
      while (i < markup.length && seen < c) {
        if (markup[i] === "<") { var j = markup.indexOf(">", i); out += markup.slice(i, j + 1); i = j + 1; continue; }
        if (markup[i] === "&") { var k = markup.indexOf(";", i); out += markup.slice(i, k + 1); i = k + 1; seen++; continue; }
        out += markup[i]; i++; seen++;
      }
      var open = (out.match(/<span/g) || []).length - (out.match(/<\/span>/g) || []).length;
      for (; open > 0; open--) out += "</span>";
      return out;
    }
    function point(t) {   // move the cursor onto an element of the right window
      var w = R.querySelector(".work").getBoundingClientRect(), r = t.getBoundingClientRect(), k = w.width / R.querySelector(".work").offsetWidth;
      cur.style.left = ((r.left - w.left) / k + Math.min(60, r.width / k / 2)) + "px"; cur.style.top = ((r.top - w.top) / k + 14) + "px";
    }

    function play() {
      timers.forEach(clearTimeout); timers = []; rafs.forEach(cancelAnimationFrame); rafs = [];
      st.classList.remove("done"); el.classList.remove("done"); if (again) again.classList.remove("is-on"); L.classList.remove("won", "same"); R.classList.remove("won");
      L.querySelectorAll(".ev span").forEach(function (e) { e.classList.remove("on"); });
      st.querySelectorAll(".out").forEach(function (p) { p.classList.remove("on"); });
      var flds = R.querySelectorAll(".trfld"), go = R.querySelector(".go");
      flds.forEach(function (f) { f.classList.remove("on", "done"); f.querySelector(".trsel").textContent = f.querySelector(".trlab").textContent === "Data" ? "Choose a table" : "Choose"; });
      code.innerHTML = '<span class="caret"></span>'; gut.textContent = "1";
      lc.textContent = hm(0); rc.textContent = "0:00"; cur.style.left = "520px"; cur.style.top = "190px"; cur.style.opacity = 1;

      // right: four choices and one click, about a second each; each writes its line
      var t0 = performance.now(), stopR = false;
      (function tick(now) { if (stopR) return; rc.textContent = "0:" + String(Math.floor((now - t0) / 1000)).padStart(2, "0"); rafs.push(requestAnimationFrame(tick)); })(t0);
      var steps = [].slice.call(flds).concat([go]);
      steps.forEach(function (sx, i) {
        later(700 + i * 1150, function () { point(sx); });
        later(700 + i * 1150 + 500, function () {
          flds.forEach(function (f) { f.classList.remove("on"); });
          if (sx === go) { go.classList.add("press"); later(180, function () { go.classList.remove("press"); }); later(420, function () { cur.style.opacity = 0; }); }
          else { sx.classList.add("on", "done"); sx.querySelector(".trsel").textContent = sx.dataset.v; }
        });
      });
      later(700 + 6 * 1150 + 300, function () { stopR = true; flds.forEach(function (f) { f.classList.remove("on"); }); R.querySelector(".out").classList.add("on"); R.classList.add("won"); });

      // left: typed character by character; each stuck moment adds time on the time-lapse clock
      var mins = 0, typed = [], at = 600;
      SCRIPT.forEach(function (step, li) {
        var tmp = document.createElement("div"); tmp.innerHTML = step.t; var n = tmp.textContent.length, speed = step.err ? 10 : 30;
        for (var c = 1; c <= n; c++) (function (c) {
          later(at + c * speed, function () { code.innerHTML = typed.concat([cut(step.t, c)]).join("\n") + '<span class="caret"></span>'; gut.textContent = lines(typed.length + 1); });
        })(c);
        at += n * speed;
        later(at, (function (step) { return function () {
          typed.push(step.t);
          var from = mins; mins += step.min; var to = mins, a0 = performance.now();
          (function run(now) { var p = Math.min(1, (now - a0) / 500); lc.textContent = hm(from + (to - from) * p); if (p < 1) rafs.push(requestAnimationFrame(run)); })(a0);
          if (step.ev !== undefined) L.querySelectorAll(".ev span")[step.ev].classList.add("on");
        }; })(step));
        at += step.err ? 900 : 220;
      });
      later(at + 300, function () { L.querySelector(".out").classList.add("on"); L.classList.add("same"); });
      later(at + 1500, function () { st.classList.add("done"); el.classList.add("done"); if (again) again.classList.add("is-on"); });
    }

    function still() {   // the end state at once, for reduced motion
      code.innerHTML = SCRIPT.map(function (x) { return x.t; }).join("\n"); gut.textContent = lines(SCRIPT.length);
      lc.textContent = hm(SCRIPT.reduce(function (a, x) { return a + x.min; }, 0)); rc.textContent = "0:08";
      R.querySelectorAll(".trfld").forEach(function (f) { f.classList.add("done"); f.querySelector(".trsel").textContent = f.dataset.v; });
      cur.style.opacity = 0;
      st.querySelectorAll(".out").forEach(function (p) { p.classList.add("on"); }); L.classList.add("same"); R.classList.add("won"); st.classList.add("done"); el.classList.add("done"); if (again) again.classList.add("is-on");
    }
    var fit = el.querySelector(".tr-fit"), state = "idle";
    function scale() { fitStage(el, fit, 1312, 516, "--trs"); }
    scale(); addEventListener("resize", scale); if (window.ResizeObserver && fit) new ResizeObserver(scale).observe(fit);
    if (reduce || !IO || !el.offsetWidth) { still(); return; }
    if (again) again.addEventListener("click", function () { if (reduce) return still(); play(); });
    onPage(el, function () { if (state === "idle") { state = "done"; play(); } });
  }


  document.querySelectorAll("[data-play]").forEach(player);
  document.querySelectorAll("[data-o2-scene]").forEach(old2);
  document.querySelectorAll("[data-scale]").forEach(balance);
  document.querySelectorAll("[data-trust]").forEach(trustDemo);
  // page 5: one answer open at a time
  document.querySelectorAll(".faq2__acc").forEach(function (box) {
    box.addEventListener("toggle", function (e) { if (e.target.open) box.querySelectorAll("details[open]").forEach(function (d) { if (d !== e.target) d.open = false; }); }, true);
  });
  document.querySelectorAll("[data-flip]").forEach(flip);

  // inside the Ponderis app (an iframe on the home screen) the two app actions open the example or the login screen of the parent page
  document.addEventListener("click", function (e) {
    var a = e.target.closest && e.target.closest("a[data-act]");
    if (!a) return;
    try { if (window.parent !== window && window.parent.ponderisHomeAct) { e.preventDefault(); window.parent.ponderisHomeAct(a.getAttribute("data-act")); } } catch (err) {}
  });
})();
