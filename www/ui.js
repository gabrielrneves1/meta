// Interface behaviour: folding steps in the left rail, one-line summaries of what was chosen, workflow bar of Survival curves.
(function () {
  function short(t) {
    t = (t || "").replace(/\s+/g, " ").trim();
    var m = t.match(/\(([^)]{1,6})\)\s*$/);             // keep a short abbreviation such as (RR)
    if (m && /[A-Za-z]/.test(m[1])) return m[1];
    t = t.replace(/\s*\([^)]*\)\s*/g, " ").trim();
    return t.length > 34 ? t.slice(0, 32) + "…" : t;
  }
  function summarize(step) {
    var out = [], body = step.querySelector(".step-body");
    if (!body) return "";
    if (step.getAttribute("data-step") === "data") {           // file, number of studies, kind of data (written by the app)
      var ds = body.querySelector("#data_sum"), t0 = ds ? ds.textContent.replace(/\s+/g, " ").trim() : "";
      return t0.length > 80 ? t0.slice(0, 78) + "…" : t0;
    }
    body.querySelectorAll("select").forEach(function (s) {
      if (out.length >= 3 || s.closest(".adv, .mapping, .shiny-panel-conditional[style*='display: none']")) return;
      var o = s.options[s.selectedIndex];
      if (o && o.text) out.push(short(o.text));
    });
    body.querySelectorAll(".input-group input[type=text][readonly]").forEach(function (f) {
      if (out.length < 3 && f.value) out.push(f.value.length > 28 ? f.value.slice(0, 26) + "…" : f.value);
    });
    var note = body.querySelector("#detect_note .aside, #detect_note .notice");
    if (note && note.textContent.trim() && out.length < 3) { var t = note.textContent.replace(/\s+/g, " ").trim(); out.push(t.length > 70 ? t.slice(0, 68) + "…" : t); }
    return out.join(" · ");
  }
  function setOpen(step, open) {
    step.classList.toggle("collapsed", !open);
    var h = step.querySelector(".step-head"); if (h) h.setAttribute("aria-expanded", open ? "true" : "false");
    var s = step.querySelector(".step-sum"); if (s) s.textContent = open ? "" : summarize(step);
    if (open) setTimeout(function () { window.dispatchEvent(new Event("resize")); }, 50);
  }
  function toggle(e) {
    var h = e.target.closest(".step-head");
    if (!h || e.target.closest(".info-btn")) return;
    if (e.type === "keydown" && e.key !== "Enter" && e.key !== " ") return;
    e.preventDefault();
    var st = h.parentNode; setOpen(st, st.classList.contains("collapsed"));
  }
  document.addEventListener("click", toggle);
  document.addEventListener("keydown", toggle);

  // A step is closed when it is done (data loaded): the server says which ones
  function register() {
    if (!window.Shiny || register.done) return; register.done = true;
    Shiny.addCustomMessageHandler("steps_done", function (ids) {
      [].concat(ids).forEach(function (id) {
        document.querySelectorAll('.step[data-step="' + id + '"]').forEach(function (st) { st.classList.add("done"); setOpen(st, false);
          // the data are in: the next step (the analysis) is the one to look at
          var nx = id === "data" ? st.nextElementSibling : null;
          while (nx && !nx.classList.contains("step")) nx = nx.nextElementSibling;
          if (nx && nx.classList.contains("collapsed")) setOpen(nx, true); });
      });
    });
    Shiny.addCustomMessageHandler("steps_open", function (ids) {
      [].concat(ids).forEach(function (id) {
        document.querySelectorAll('.step[data-step="' + id + '"]').forEach(function (st) { st.classList.remove("done"); setOpen(st, true); });
      });
    });
  }
  document.addEventListener("shiny:connected", register);
  if (window.Shiny && Shiny.addCustomMessageHandler) register();

  // initial summaries of the steps that start folded
  function init() { document.querySelectorAll(".step.collapsed").forEach(function (s) { var e = s.querySelector(".step-sum"); if (e) e.textContent = summarize(s); }); }
  if (document.readyState !== "loading") init(); else document.addEventListener("DOMContentLoaded", init);
  document.addEventListener("shiny:connected", function () { setTimeout(init, 800); });
  // a folded step keeps its summary current when its outputs change (for example the note about where the data came from)
  var rt; if (window.jQuery) jQuery(document).on("shiny:value", function () { clearTimeout(rt); rt = setTimeout(init, 200); });

  // (the Survival curves workflow bar now has two steps; the data-tab hook stays for any step that names a tab)
  document.addEventListener("click", function (e) {
    var b = e.target.closest(".subnav-btn[data-tab]");
    if (!b) return;
    var tab = b.getAttribute("data-tab"), tries = 0;
    (function go() {
      var a = document.querySelector('#km_tabs a[data-value="' + tab + '"]');
      if (a) a.click(); else if (++tries < 15) setTimeout(go, 150);
    })();
  });
})();

// Home: navigation by data-go, the saved-project button and the gradual reveal (Home only).
(function () {
  function goto(mode) {
    var r = document.querySelector('input[name="mode"][value="' + mode + '"]');
    if (r) { r.click(); window.scrollTo(0, 0); }
  }
  document.addEventListener("click", function (e) {
    var g = e.target.closest("[data-go]");
    if (g) { e.preventDefault(); goto(g.getAttribute("data-go")); return; }
    if (e.target.closest("#home_open")) { goto("dig"); var f = document.getElementById("proj_open"); if (f) f.click(); }
  });
  var io = null;
  function countUp(el) {
    var to = parseFloat(el.getAttribute("data-count")); if (isNaN(to)) return;
    var t0 = null, dur = 1100;
    (function step(t) {
      if (t0 === null) t0 = t;
      var p = Math.min((t - t0) / dur, 1), e = 1 - Math.pow(1 - p, 3);
      el.textContent = String(Math.round(to * e));
      if (p < 1) requestAnimationFrame(step);
    })(performance.now());
  }
  function show(el) {
    el.classList.add("in");
    if (el.classList.contains("stat")) { var b = el.querySelector("[data-count]"); if (b) countUp(b); }
  }
  function reveal(reset) {
    var els = document.querySelectorAll(".home [data-rv]");
    var still = window.matchMedia && matchMedia("(prefers-reduced-motion: reduce)").matches;
    if (!("IntersectionObserver" in window) || still) { els.forEach(function (e) { e.classList.add("in"); }); return; }
    if (io) io.disconnect();
    if (reset) els.forEach(function (e) { e.classList.remove("in"); var b = e.querySelector && e.querySelector("[data-count]"); if (b) b.textContent = "0"; });
    io = new IntersectionObserver(function (es) {
      es.forEach(function (en) { if (en.isIntersecting) { show(en.target); io.unobserve(en.target); } });
    }, { threshold: 0.12 });
    els.forEach(function (e) { io.observe(e); });
  }
  // coming back to Home replays the entrance
  document.addEventListener("change", function (e) {
    var r = e.target;
    if (r && r.name === "mode" && r.value === "home") setTimeout(function () { reveal(true); }, 60);
  });
  // the example plot drifts a little slower than the page
  (function () {
    var tick = false;
    window.addEventListener("scroll", function () {
      if (tick) return; tick = true;
      requestAnimationFrame(function () {
        tick = false;
        var s = document.querySelector(".h-sheet"); if (!s) return;
        var y = Math.min(window.scrollY, 600) * 0.08;
        s.style.translate = "0 " + y.toFixed(1) + "px";
      });
    }, { passive: true });
  })();
  if (document.readyState !== "loading") reveal(); else document.addEventListener("DOMContentLoaded", reveal);
})();


// Opening an area from the top bar starts with every step closed.
document.addEventListener("change", function (e) {
  var r = e.target;
  if (!r || r.name !== "mode" || !r.closest(".mode-bar")) return;
  document.querySelectorAll(".step:not(.collapsed)").forEach(function (st) { st.classList.add("collapsed"); var h = st.querySelector(".step-head"); if (h) h.setAttribute("aria-expanded", "false"); var s = st.querySelector(".step-sum"); if (s) s.textContent = ""; });
  setTimeout(function () { document.querySelectorAll(".step.collapsed").forEach(function (st) { var e2 = st.querySelector(".step-sum"); if (e2) e2.dispatchEvent(new Event("x")); }); }, 0);
});


// Risk of bias: the two big buttons in the side menu switch between Risk of bias and GRADE
document.addEventListener("click", function (e) {
  var b = e.target.closest(".rs-btn[data-rev]"); if (!b) return;
  var a = document.querySelector('#rev_tabs a[data-value="' + b.getAttribute("data-rev") + '"]'); if (a) a.click();
});
// keep the active button of each switch in step with the page that is showing
(function () {
  function sync() {
    var mode = (document.querySelector("input[name=mode]:checked") || {}).value;
    var act = document.querySelector("#rev_tabs a.active"), rev = act ? act.getAttribute("data-value") : "rob";
    document.querySelectorAll(".rs-btn").forEach(function (b) {
      var on = b.hasAttribute("data-mode") ? b.getAttribute("data-mode") === mode : b.getAttribute("data-rev") === rev;
      b.classList.toggle("on", on);
    });
  }
  document.addEventListener("click", function () { setTimeout(sync, 60); });
  document.addEventListener("shown.bs.tab", sync);
  if (window.jQuery) jQuery(document).on("shiny:value shiny:connected", function () { setTimeout(sync, 80); });
  setInterval(sync, 700);
})();

// the screening bar can be collapsed to leave more room; the choice is remembered
(function () {
  function ws() { var all = document.querySelectorAll(".scr-ws"); for (var i = 0; i < all.length; i++) if (all[i].offsetParent !== null) return all[i]; return all[0] || null; }
  function apply(on) { var w = ws(); if (w) w.classList.toggle("rail-min", on); }
  function saved() { try { return localStorage.getItem("ponderis_rail_min") === "1"; } catch (e) { return false; } }
  document.addEventListener("click", function (e) {
    var b = e.target.closest && e.target.closest(".rail-toggle"); if (!b) return;
    var w = ws(); if (!w) return; var on = !w.classList.contains("rail-min"); apply(on);
    try { localStorage.setItem("ponderis_rail_min", on ? "1" : "0"); } catch (e2) {}
  });
  new MutationObserver(function () { var w = ws(); if (w && !w.dataset.railInit) { w.dataset.railInit = "1"; apply(saved()); } }).observe(document.documentElement, { childList: true, subtree: true });
})();

// ---- entrance, login (demo), Basecamp and the logged-in stage ----
(function () {
  document.documentElement.dataset.stage = "site"; // body is not there yet at this point
  function stage() { return document.documentElement.dataset.stage || "site"; }
  function register() {
    if (!window.Shiny || register.done) return; register.done = true;
    Shiny.addCustomMessageHandler("stage", function (m) {
      document.documentElement.dataset.stage = m.stage;
      var n = document.getElementById("who_n"), a = document.getElementById("who_av"), p = document.getElementById("crumb_proj");
      if (n) n.textContent = m.user || ""; if (a) a.textContent = (m.user || "").slice(0, 2).toUpperCase(); if (p) { p.textContent = m.project || ""; p.title = m.project || ""; }
      closeLogin(); window.scrollTo(0, 0);
    });
  }
  document.addEventListener("shiny:connected", register); register();
  setInterval(register, 400);

  function focusLogin() {
    document.documentElement.classList.add("login-open");
    var c = document.getElementById("login_card"); if (!c) return;
    var i = c.querySelector("[data-lcp]:not([style*=none]) input"); if (i) setTimeout(function () { i.focus(); }, 80);
  }
  function closeLogin() { document.documentElement.classList.remove("login-open"); }
  window.ponderisOpenLogin = focusLogin;
  document.addEventListener("keydown", function (e) { if (e.key === "Escape") closeLogin(); });
  function submitLogin(kind) {
    var email = document.getElementById(kind === "up" ? "su_email" : "lg_email").value.trim();
    var pass = document.getElementById(kind === "up" ? "su_pass" : "lg_pass").value;
    var name = kind === "up" ? document.getElementById("su_name").value.trim() : "";
    if (!email || !pass) { if (window.Shiny) Shiny.notifications && Shiny.notifications.show({ html: "Enter your email and password.", type: "warning" }); return; }
    var err = document.getElementById("lc_err"); if (err) err.textContent = "";
    // the password goes to the server once, to be checked against its hash (R/auth.R), and the field is emptied
    Shiny.setInputValue("login_go", { kind: kind === "up" ? "up" : "in", email: email, name: name, pass: pass, r: Math.random() }, { priority: "event" });
    document.getElementById(kind === "up" ? "su_pass" : "lg_pass").value = "";
  }
  function onLoginFail(m) {
    if (window.ponderisHideLoader) window.ponderisHideLoader();
    var err = document.getElementById("lc_err"); if (err) err.textContent = (m && m.msg) || "";
    focusLogin();
  }
  if (window.Shiny && Shiny.addCustomMessageHandler) Shiny.addCustomMessageHandler("login_fail", onLoginFail);
  else document.addEventListener("shiny:connected", function () { Shiny.addCustomMessageHandler("login_fail", onLoginFail); });
  document.addEventListener("click", function (e) {
    var t = e.target.closest && e.target.closest("*"); if (!t) return;
    var tab = e.target.closest(".lc-tab");
    if (tab) { var k = tab.getAttribute("data-lc"); document.querySelectorAll(".lc-tab").forEach(function (x) { x.classList.toggle("on", x === tab); });
      document.querySelectorAll("[data-lcp]").forEach(function (p) { p.style.display = p.getAttribute("data-lcp") === k ? "" : "none"; }); return; }
    var go = e.target.closest("[data-lcgo]"); if (go) { submitLogin(go.getAttribute("data-lcgo")); return; }
    if (e.target.closest("[data-login],[data-login-focus]")) { e.preventDefault(); focusLogin(); return; }
    if (e.target.closest("#login-back")) { closeLogin(); return; }
    if (e.target.closest("#btn_logout")) { Shiny.setInputValue("logout", Math.random(), { priority: "event" }); return; }
    if (e.target.closest("#crumb_hub")) { Shiny.setInputValue("to_hub", Math.random(), { priority: "event" }); return; }
    if (e.target.closest("#hub_create_btn")) {
      var n = document.getElementById("hub_new_name"), d = document.getElementById("hub_new_desc");
      var q = {}; ["p", "i", "c", "o", "t"].forEach(function (k) { var f = document.getElementById("hub_q_" + k); if (f) { q[k] = f.value; f.value = ""; } });
      Shiny.setInputValue("hub_create", { name: n.value, desc: d.value, q: q, r: Math.random() }, { priority: "event" }); n.value = ""; d.value = ""; return; }
    // the brand: back to the site when logged out, to Basecamp otherwise
    var b = e.target.closest(".topbar .brand");
    if (b) { e.preventDefault(); e.stopPropagation(); if (stage() === "project") Shiny.setInputValue("to_hub", Math.random(), { priority: "event" }); else if (stage() === "site") { var r = document.querySelector('input[name="mode"][value="home"]'); if (r) r.click(); window.scrollTo(0, 0); } }
  }, true);
  document.addEventListener("keydown", function (e) {
    if (e.key !== "Enter") return; var i = e.target; if (!i || !i.closest) return;
    var pane = i.closest("[data-lcp]"); if (pane) { e.preventDefault(); submitLogin(pane.getAttribute("data-lcp")); }
    if (i.id === "hub_new_name" || i.id === "hub_new_desc" || /^hub_q_/.test(i.id)) { e.preventDefault(); document.getElementById("hub_create_btn").click(); }
  });
})();

// Overview: move to a mode, a tab inside it, an Overview tab, a list filter and a record, waiting for each to be on screen.
window.ovGo = function (mode, tab, ovtab, filter, id) {
  function tryClick(sel, n, done) {
    var el = $(sel + ':visible').first();
    if (el.length) { el[0].click(); if (done) setTimeout(done, 150); }
    else if (n > 0) setTimeout(function () { tryClick(sel, n - 1, done); }, 150);
  }
  if (mode) { var r = document.querySelector('input[name="mode"][value="' + mode + '"]'); if (r && !r.checked) r.click(); window.scrollTo(0, 0); }
  if (ovtab) tryClick('#ov_tabs a[data-value="' + ovtab + '"]', 20);
  if (mode === 'screen' && tab) {
    // the Screening steps are switched from the server (scr_goto); the list filter and the record follow once the step is on screen
    setTimeout(function () {
      Shiny.setInputValue('scr_goto', tab, { priority: 'event' });
      if (filter) setTimeout(function () { Shiny.setInputValue(tab === 'ft' ? 'ft_filter' : 'scr_filter', filter, { priority: 'event' }); }, 400);
      if (id !== null && id !== undefined) setTimeout(function () { Shiny.setInputValue('scr_pick', id, { priority: 'event' }); }, 800);
    }, 250);
  } else if (mode === 'forest' && tab) tryClick('#tabs a[data-value="' + tab + '"]', 25);
};

/* Drop-down lists: a click on an open list closes it (the hidden search box used to swallow the click).
   After closing, the list cannot reopen for a moment, so no browser reopens it with the focus that follows the click. */
(function () {
  function guard(s) {
    if (s._pGuard) return; s._pGuard = true;
    var o = s.open;
    s.open = function () { if (s._pClosedAt && Date.now() - s._pClosedAt < 400) return; return o.apply(s, arguments); };
  }
  function ctl(e) {
    var inp = e.target.closest && e.target.closest(".selectize-control.single .selectize-input");
    if (!inp) return null;
    var sel = inp.closest(".selectize-control").parentNode.querySelector("select");
    return sel && sel.selectize;
  }
  function shut(e) {
    var s = ctl(e); if (!s) return;
    guard(s);
    if (!s.isOpen) return;
    var t = e.target;
    if (t.tagName === "INPUT" && t.value) return;       /* the person is typing a search: keep it open */
    e.preventDefault(); e.stopPropagation();
    s._pClosedAt = Date.now();
    s.close();
  }
  document.addEventListener("pointerdown", shut, true);
  document.addEventListener("mousedown", shut, true);
  document.addEventListener("touchstart", shut, true);
  document.addEventListener("click", function (e) {
    var s = ctl(e); if (!s) return;
    if (s._pClosedAt && Date.now() - s._pClosedAt < 400) { e.preventDefault(); e.stopPropagation(); if (s.isOpen) s.close(); }
  }, true);
})();

/* From the Analysis tabs to the variables table of Data collection */
window.ponderisGoVars = function () {
  var it = document.querySelector('.side-item[data-mode="collect"]'); if (it) it.click();
  setTimeout(function () { if (window.Shiny) Shiny.setInputValue("dc_view", "mod", { priority: "event" }); }, 300);
  return false;
};

// Basecamp (R/basecamp.R): the side menu, the plan tabs, the set-up of a new review and the jump into a task's step
(function () {
  function $$(sel, root) { return [].slice.call((root || document).querySelectorAll(sel)); }
  function drop(el) { if (el && el.parentNode) el.parentNode.removeChild(el); }
  function show(v) {
    $$(".bc-nav").forEach(function (b) { b.classList.toggle("on", b.getAttribute("data-bc") === v); });
    $$(".bc-view").forEach(function (x) { x.classList.toggle("on", x.getAttribute("data-bcv") === v); });
    window.scrollTo(0, 0); if (v === "new") ready();
  }
  function val(id) { var e = document.getElementById(id); return e ? e.value.trim() : ""; }
  function chips(g) { return $$('.bc-chips[data-group="' + g + '"] .bc-ch.on').map(function (b) { return b.getAttribute("data-v"); }); }
  function rows(sel, keys) { return $$(sel).map(function (r) { var f = $$(".bc-in", r), o = {}; keys.forEach(function (k, i) { o[k] = f[i] ? f[i].value.trim() : ""; }); return o; }); }
  function gather() {
    return {
      name: val("bcq_name"), question: val("bcq_question"), prospero: val("bcq_prospero"), goal: val("bcq_goal"),
      q: { p: val("bcq_p"), i: val("bcq_i"), c: val("bcq_c"), x: val("bcq_x"), k: val("bcq_k") },
      setup: { type: chips("type").join(""), time: val("bcq_time"), outcomes: rows(".bc-outcomes .bc-orow", ["name", "role", "type"]),
        designs: chips("designs"), lang: val("bcq_lang"), years: val("bcq_years"), minn: val("bcq_minn"), setting: val("bcq_setting"),
        ma: chips("ma"), measure: chips("measure").join(""), model: chips("model").join(""), subgroups: val("bcq_sub"), sens: chips("sens"), rob: chips("rob"),
        pull: chips("pull"), timepoint: chips("timepoint").join(""), defs: val("bcq_defs"), unsure: chips("unsure").join(""),
        team: rows(".bc-team .bc-trow", ["email", "role"]),
        d_screen: val("bcq_d_screen"), d_data: val("bcq_d_data"), d_analysis: val("bcq_d_analysis"), d_write: val("bcq_d_write") }
    };
  }
  // how ready the AI brief is: the parts the AI uses most
  function ready() {
    var x = gather(), s = x.setup, oc = s.outcomes.filter(function (o) { return o.name; }).length;
    var items = [["q", "Name and question", !!(x.name && x.question)], ["q", "Type of review", !!s.type],
      ["p", "Population, intervention, comparator", !!(x.q.p && x.q.i && x.q.c)], ["p", "Outcomes with their type", oc > 0],
      ["s", "Study designs", s.designs.length > 0], ["a", "Meta-analysis and effect measure", s.ma.length > 0 && !!s.measure],
      ["ai", "Values to pull from each study", s.pull.length > 0]];
    var ok = items.filter(function (i) { return i[2]; }).length, pct = Math.floor(100 * ok / items.length);
    var r = document.getElementById("bc_ready"); if (!r) return;
    r.textContent = "Brief " + pct + "% ready"; document.getElementById("bc_meter").style.width = pct + "%";
    document.getElementById("bc_checks").innerHTML = items.map(function (i) { return '<div class="' + (i[2] ? "ok" : "no") + '"><span>' + (i[2] ? "✓" : "!") + "</span><span>" + i[1] + (i[2] ? "" : " · missing") + "</span></div>"; }).join("");
    ["q", "p", "s", "a", "ai"].forEach(function (k) {
      var mine = items.filter(function (i) { return i[0] === k; }), m = document.querySelector('.bc-toc-a[data-sec="' + k + '"] .bc-mark');
      if (m) { var all = mine.every(function (i) { return i[2]; }); m.textContent = all ? "✓" : "!"; m.className = "bc-mark " + (all ? "ok" : "todo"); }
    });
  }
  function reset() {
    $$(".bc-form input, .bc-form textarea").forEach(function (f) { f.value = ""; });
    [".bc-outcomes .bc-orow", ".bc-team .bc-trow"].forEach(function (sel) { $$(sel).slice(1).forEach(drop); });
    $$(".bc-chips .bc-ch").forEach(function (b) { b.classList.toggle("on", b.hasAttribute("data-default")); });
  }
  function marks() { $$(".bc-ch.on").forEach(function (b) { if (!b.closest(".bc-chips").hasAttribute("data-seen")) b.setAttribute("data-default", ""); }); $$(".bc-chips").forEach(function (g) { g.setAttribute("data-seen", ""); }); }
  document.addEventListener("DOMContentLoaded", marks);
  document.addEventListener("click", function (e) {
    var t = e.target; if (!t.closest) return;
    var nav = t.closest("[data-bc]"); if (nav && nav.closest(".bc")) { e.preventDefault(); marks(); show(nav.getAttribute("data-bc")); return; }
    var pt = t.closest("[data-pt]"); if (pt && pt.closest(".bc")) { var v = pt.getAttribute("data-pt");
      $$("[data-pt]").forEach(function (b) { b.classList.toggle("on", b === pt); }); $$("[data-psub]").forEach(function (p) { p.classList.toggle("on", p.getAttribute("data-psub") === v); }); return; }
    var ch = t.closest(".bc-ch"); if (ch) { var g = ch.parentNode;
      if (g.getAttribute("data-multi") === "1") ch.classList.toggle("on");
      else { var was = ch.classList.contains("on"); $$(".bc-ch", g).forEach(function (b) { b.classList.remove("on"); }); if (!was) ch.classList.add("on"); }
      ready(); return; }
    var add = t.closest(".bc-add"); if (add) { var box = add.previousElementSibling, row = box && box.firstElementChild;
      if (row) { var c = row.cloneNode(true); $$("input", c).forEach(function (f) { f.value = ""; }); box.appendChild(c); } return; }
    var x = t.closest(".bc-x"); if (x) { var r = x.parentNode; if (r.parentNode.children.length > 1) drop(r); else $$("input", r).forEach(function (f) { f.value = ""; }); ready(); return; }
    var toc = t.closest(".bc-toc-a"); if (toc) { var s = document.getElementById("bcs-" + toc.getAttribute("data-sec"));
      $$(".bc-toc-a").forEach(function (b) { b.classList.toggle("on", b === toc); }); if (s) window.scrollTo({ top: s.getBoundingClientRect().top + window.scrollY - 90, behavior: "smooth" }); return; }
    if (t.closest("#bc_create_btn")) { Shiny.setInputValue("bc_create", Object.assign(gather(), { r: Math.random() }), { priority: "event" }); reset(); show("home"); }
  });
  document.addEventListener("input", function (e) { if (e.target.closest && e.target.closest(".bc-form")) ready(); });
  document.addEventListener("change", function (e) { if (e.target.closest && e.target.closest(".bc-form")) ready(); });
  // the menu of the set-up follows the scroll
  window.addEventListener("scroll", function () {
    var v = document.querySelector('.bc-view.on[data-bcv="new"]'); if (!v) return; var cur = null;
    $$(".bc-sec", v).forEach(function (s) { if (s.getBoundingClientRect().top < 160) cur = s.id.slice(4); });
    if (cur) $$(".bc-toc-a").forEach(function (b) { b.classList.toggle("on", b.getAttribute("data-sec") === cur); });
  }, { passive: true });
  // a task's Go: once the review is open, its step and tab
  function onGo(m) { setTimeout(function () { if (window.ovGo) window.ovGo(m.mode, m.tab || null); }, 700); }
  if (window.Shiny && Shiny.addCustomMessageHandler) Shiny.addCustomMessageHandler("bc_go", onGo);
  else document.addEventListener("shiny:connected", function () { Shiny.addCustomMessageHandler("bc_go", onGo); });
})();

// ---- the one Save of the app, in the head line of every step: saves the project now; Ctrl or Cmd + S does the same
(function () {
  var T = null;
  window.phSave = function () {
    if (document.documentElement.getAttribute('data-mode') === 'write' && window.wrSave) { window.wrSave(); return; }
    if (window.Shiny && Shiny.setInputValue) Shiny.setInputValue('ph_save', Math.random(), { priority: 'event' });
  };
  window.phSaved = function (m) {
    clearTimeout(T);
    document.querySelectorAll('.page-head').forEach(function (h) {
      var b = h.querySelector('.ph-save'), l = b && b.querySelector('.lbl'), w = h.querySelector('.ph-when'); if (!b || !l) return;
      b.classList.toggle('done', !!m.ok); b.classList.toggle('err', !m.ok); l.textContent = m.ok ? 'Saved' : 'Not saved';
      if (m.ok && w) w.textContent = 'Saved at ' + m.t;
    });
    T = setTimeout(function () { document.querySelectorAll('.page-head .ph-save').forEach(function (b) { b.classList.remove('done', 'err'); b.querySelector('.lbl').textContent = 'Save'; }); }, 2500);
  };
  if (window.Shiny && Shiny.addCustomMessageHandler) Shiny.addCustomMessageHandler('ph_saved', window.phSaved);
  else document.addEventListener('DOMContentLoaded', function () { if (window.Shiny) Shiny.addCustomMessageHandler('ph_saved', window.phSaved); });
  document.addEventListener('keydown', function (e) {
    if (!(e.metaKey || e.ctrlKey) || (e.key !== 's' && e.key !== 'S')) return;
    if (document.documentElement.getAttribute('data-mode') === 'write') return;   // Writing has its own, which saves the text first
    if (!document.querySelector('.page-head .ph-save')) return;
    e.preventDefault(); window.phSave();
  });
})();
