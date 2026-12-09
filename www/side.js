// The dark side menu: go to a stage, mark the active one, fold to icons, show the done marks sent by the server.
(function () {
  var KEY = "ponderis_side_min";
  function shell() { return document.querySelector(".app-shell"); }
  function setMin(on) { var s = shell(); if (s) s.classList.toggle("side-min", !!on); try { localStorage.setItem(KEY, on ? "1" : "0"); } catch (e) {} }
  function init() { var s = shell(); if (!s || s.dataset.sideInit) return; s.dataset.sideInit = "1"; try { if (localStorage.getItem(KEY) === "1") s.classList.add("side-min"); } catch (e) {} }
  function setMode(m) { var r = document.querySelector('input[name="mode"][value="' + m + '"]'); if (r) { r.click(); window.scrollTo(0, 0); } }
  var ACT = { forest: "forest", dig: "forest", km: "forest", conv: "collect" };
  var LAB = { overview: "Overview", protocol: "Protocol", search: "Search strategy", screen: "Screening", collect: "Data collection", conv: "Data collection", review: "Risk of bias", grade: "GRADE", forest: "Analysis", dig: "Analysis", km: "Analysis", evidence: "Evidence", write: "Writing", code: "Audit trail", hub: "Projects", home: "Home" };
  var lastSurv = "dig";   // the part of Survival curves the person was in last
  function active(m) {
    if (m === "dig" || m === "km") lastSurv = m;
    var a = ACT[m] || m;
    document.querySelectorAll(".side-item").forEach(function (el) { el.classList.toggle("on", el.getAttribute("data-mode") === a); });
    document.documentElement.setAttribute("data-mode", m);
    var c = document.getElementById("crumb_sec"); if (c) c.textContent = LAB[m] || "";
  }
  document.addEventListener("click", function (e) {
    var g = e.target.closest && e.target.closest(".an-go");   // Analysis: Forest plot | Survival curves, and the two steps of the latter
    if (g) { e.preventDefault(); var gm = g.getAttribute("data-go-mode"); setMode(gm === "surv" ? lastSurv : gm); return; }
    var t = e.target.closest && e.target.closest(".side-item");
    if (t) { e.preventDefault(); setMode(t.getAttribute("data-mode")); return; }
    if (e.target.closest && e.target.closest(".side-tog")) { setMin(true); return; }
    if (e.target.closest && e.target.closest(".side-open")) { setMin(false); return; }
    if (e.target.closest && e.target.closest(".side-logout")) { e.preventDefault(); if (window.Shiny) Shiny.setInputValue("logout", Math.random(), { priority: "event" }); return; }
    if (e.target.closest && e.target.closest("#side_proj")) { e.preventDefault(); if (window.Shiny) Shiny.setInputValue("to_hub", Math.random(), { priority: "event" }); }
  });
  document.addEventListener("change", function (e) { if (e.target && e.target.name === "mode") active(e.target.value); });
  var lastMode = null;
  setInterval(function () { var c = document.querySelector('input[name="mode"]:checked'); if (c && c.value !== lastMode) { lastMode = c.value; active(c.value); } }, 250);
  function register() {
    if (!window.Shiny || register.done) return; register.done = true;
    Shiny.addCustomMessageHandler("side_state", function (m) {
      init();
      var pn = document.getElementById("side_projname"); if (pn) pn.textContent = m.project || "";
      var av = document.getElementById("side_av"); if (av) av.textContent = (m.user || "").slice(0, 1).toUpperCase();
      var un = document.getElementById("side_un"); if (un) un.textContent = m.user || "";
      Object.keys(m.items || {}).forEach(function (k) {
        var it = m.items[k];
        document.querySelectorAll('.side-badge[data-for="' + k + '"]').forEach(function (b) { b.textContent = it.badge || ""; });
        document.querySelectorAll('.side-st[data-for="' + k + '"]').forEach(function (s) { s.setAttribute("data-st", it.st || ""); });
      });
      var cur = document.querySelector('input[name="mode"]:checked'); if (cur) active(cur.value);
    });
  }
  document.addEventListener("shiny:connected", register); register(); setInterval(register, 400);
  document.addEventListener("DOMContentLoaded", init); setInterval(init, 500);
})();

// Analysis page: fit the page to the window, keep one step open at a time, "Review columns" opens the right step
(function () {
  function fit() {
    document.querySelectorAll(".workspace.an-ws").forEach(function (w) {
      if (!w.offsetParent) return;
      if (window.innerWidth <= 1100) { w.style.height = ""; return; }
      var top = w.getBoundingClientRect().top + window.scrollY;
      w.style.height = Math.max(420, window.innerHeight - top) + "px";
    });
  }
  window.addEventListener("resize", fit);
  setInterval(fit, 400);
  document.addEventListener("click", function (e) {
    var h = e.target.closest && e.target.closest(".an-ws .step-head");
    if (h) {
      var st = h.closest(".step");
      setTimeout(function () {
        if (st.classList.contains("collapsed")) return;
        st.parentElement.querySelectorAll(".step:not(.collapsed)").forEach(function (o) {
          if (o !== st) { var oh = o.querySelector(".step-head"); if (oh) oh.click(); }
        });
      }, 0);
      return;
    }
    if (e.target.closest && e.target.closest("#an_review_cols")) {
      var s = document.querySelector('.an-ws .step[data-step="data"]');
      if (s) {
        if (s.classList.contains("collapsed")) { var sh = s.querySelector(".step-head"); if (sh) sh.click(); }
        var d = s.querySelector("details.mapping"); if (d) d.open = true;
        s.scrollIntoView({ block: "start", behavior: "smooth" });
      }
    }
  });
})();

// Analysis pages open on the step that matters most (as in the design): Forest plot > Analysis, Digitize > Import, Pooled analysis > Upload your files
(function () {
  var FIRST = { forest: 2, dig: 1, km: 2 };
  function openFirst() {
    var mode = document.documentElement.getAttribute("data-mode"), n = FIRST[mode]; if (!n) return;
    if (mode === "forest") { var ds = document.getElementById("data_sum"); n = ds && ds.textContent.trim() ? 2 : 1; }   // no data yet: start with the Data step
    var ws = Array.prototype.filter.call(document.querySelectorAll(".workspace.an-ws"), function (w) { return w.offsetParent; })[0]; if (!ws) return;
    var steps = ws.querySelectorAll(".controls > .step"); if (!steps.length || ws.querySelector(".controls > .step:not(.collapsed)")) return;
    var st = steps[Math.min(n, steps.length) - 1], h = st && st.querySelector(".step-head"); if (h && st.classList.contains("collapsed")) h.click();
  }
  new MutationObserver(function () { setTimeout(openFirst, 120); }).observe(document.documentElement, { attributes: true, attributeFilter: ["data-mode"] });
})();

// Forest plot side panel (design A): the three tabs mirror the three steps. Only one step is open at a time (handled above).
(function () {
  function sync() {
    document.querySelectorAll(".ctl-a").forEach(function (c) {
      // a panel that is on screen always shows one tab (opening an area from the top bar folds every step)
      if (c.offsetParent !== null && !c.querySelector(".step:not(.collapsed)")) { var f0 = c.querySelector(".step .step-head"); if (f0) f0.click(); }
      c.querySelectorAll(".ctl-tab").forEach(function (t) {
        var st = c.querySelector('.step[data-step="' + t.getAttribute("data-step") + '"]');
        var on = !!st && !st.classList.contains("collapsed");
        if (t.getAttribute("aria-selected") !== String(on)) t.setAttribute("aria-selected", on ? "true" : "false");
      });
    });
  }
  document.addEventListener("click", function (e) {
    var t = e.target.closest && e.target.closest(".ctl-tab"); if (!t) return;
    var c = t.closest(".ctl-a"), st = c && c.querySelector('.step[data-step="' + t.getAttribute("data-step") + '"]');
    var h = st && st.querySelector(".step-head");
    if (h && st.classList.contains("collapsed")) h.click();
    if (c) c.querySelectorAll(".step:not(.collapsed)").forEach(function (o) { if (o !== st) { var oh = o.querySelector(".step-head"); if (oh) oh.click(); } });   // one tab at a time
    setTimeout(sync, 30);
  });
  setInterval(sync, 300);
})();

// 19: a notice that names "Ask the AI assistant" opens the AI panel when clicked
(function () {
  document.addEventListener("click", function (e) {
    var t = e.target; if (!t || !t.closest || t.closest(".app-side, button, a, input, select, textarea")) return;
    var box = t.closest(".notice, .aside, .shiny-notification-content, .ai-why, span, div"); if (!box) return;
    var tx = box.textContent || ""; if (tx.length > 600 || tx.indexOf("Ask the AI assistant") < 0) return;
    var b = document.getElementById("ai_open"); if (b) b.click();
  });
  // show those notices as clickable
  var mark = function () { document.querySelectorAll(".notice, .aside, .shiny-notification-content").forEach(function (n) { if ((n.textContent || "").indexOf("Ask the AI assistant") >= 0 && !n.closest(".app-side")) n.classList.add("ai-hint-link"); }); };
  new MutationObserver(function () { clearTimeout(mark.t); mark.t = setTimeout(mark, 200); }).observe(document.documentElement, { childList: true, subtree: true });
})();

// 21: whether any curve is saved (the check on "Digitize curves")
(function () { var done = false; function on() { if (done || !window.Shiny || !Shiny.addCustomMessageHandler) return; done = true;
  Shiny.addCustomMessageHandler("dig_curves", function (m) { document.documentElement.setAttribute("data-curves", m && m.n > 0 ? "1" : "0"); }); }
  on(); document.addEventListener("DOMContentLoaded", on); $(document).on("shiny:connected", on); })();

// 6: on a phone the side menu opens from the ☰ bar and closes after a choice
(function () {
  var html = document.documentElement;
  document.addEventListener("click", function (e) {
    if (!e.target.closest) return;
    if (e.target.closest(".m-burger")) { html.classList.toggle("m-side-open"); return; }
    if (e.target.closest(".m-scrim")) { html.classList.remove("m-side-open"); return; }
    if (html.classList.contains("m-side-open") && e.target.closest(".app-side .side-item, .app-side .side-proj, .app-side .ai-btn")) setTimeout(function () { html.classList.remove("m-side-open"); }, 80);
  });
  setInterval(function () { var s = document.getElementById("m_sec"), c = document.getElementById("crumb_sec"); if (s && c && s.textContent !== c.textContent) s.textContent = c.textContent; }, 500);
})();


// "Send to Writing": next to the download of each figure (Analysis, Risk of bias, Screening), a button puts it in the manuscript
(function () {
  var MAP = { dl_png: 'forest', dl_loo_png: 'loo', dl_funnel_png: 'funnel', dl_sg_png: 'sg', dl_mr_png: 'mr', dl_baujat: 'baujat', dl_radial: 'radial', dl_infl_png: 'infl', dl_rob_png: 'rob', dl_pr_png: 'prisma' };
  function add() {
    Object.keys(MAP).forEach(function (id) {
      document.querySelectorAll('#' + id).forEach(function (dl) {
        if (dl.parentElement.querySelector('.wr-send[data-k="' + MAP[id] + '"]')) return;
        var b = document.createElement('button'); b.type = 'button'; b.className = 'btn btn-sm wr-send'; b.setAttribute('data-k', MAP[id]); b.innerHTML = '&#8594; Send to Writing';
        dl.parentElement.insertBefore(b, dl);
      });
    });
  }
  document.addEventListener('click', function (e) { var b = e.target.closest && e.target.closest('.wr-send'); if (!b || !window.Shiny) return; Shiny.setInputValue('wr_send', { k: b.getAttribute('data-k'), r: Math.random() }, { priority: 'event' }); b.classList.add('sent'); setTimeout(function () { b.classList.remove('sent'); }, 1500); });
  new MutationObserver(function () { clearTimeout(add.t); add.t = setTimeout(add, 300); }).observe(document.documentElement, { childList: true, subtree: true });
  setTimeout(add, 1500);
})();
