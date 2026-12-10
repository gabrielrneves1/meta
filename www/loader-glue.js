// When the Ponderis loader (www/ponderis-loader.js) shows in the app:
//  1. when the app opens: from the first paint until the server is connected and the home page in its frame has loaded;
//  2. after logging in or opening the example: until the server has moved to Basecamp (the stage changes) and is idle.
// The loader runs in manual mode; this file moves its bar and calls done(). ponderis-loader.js removes itself
// when done, so window.ponderisShowLoader() runs it again for the second case.
(function () {
  "use strict";
  var SAFETY = 15000;

  function loader() { return window.PonderisLoader; }
  function set(v) { var l = loader(); if (l) l.set(v); }
  function done() { var l = loader(); if (l) l.done(); }

  // ---- 1. opening the app ----
  var shinyUp = false, homeUp = false, openDone = false;
  function maybeFinishOpen() {
    if (openDone) return;
    var stage = document.documentElement.dataset.stage || "site";
    if (shinyUp && (homeUp || stage !== "site")) { openDone = true; set(100); done(); }
  }
  set(15);
  document.addEventListener("DOMContentLoaded", function () {
    set(35);
    var f = document.querySelector(".home-frame");
    if (f) {
      f.addEventListener("load", function () { homeUp = true; set(80); maybeFinishOpen(); });
      try { if (f.contentDocument && f.contentDocument.readyState === "complete" && f.contentDocument.body && f.contentDocument.body.childElementCount) homeUp = true; } catch (e) {}
    } else homeUp = true;
  });
  // Shiny sends its events through jQuery, so they are heard there; a check every half second covers a missed one
  function onShiny(name, f) { if (window.jQuery) jQuery(document).on(name, f); }
  onShiny("shiny:connected", function () { shinyUp = true; set(65); maybeFinishOpen(); });
  var poll = setInterval(function () {
    if (window.Shiny && Shiny.shinyapp && Shiny.shinyapp.isConnected && Shiny.shinyapp.isConnected()) { shinyUp = true; maybeFinishOpen(); }
    if (openDone) clearInterval(poll);
  }, 500);
  setTimeout(function () { openDone = true; done(); }, SAFETY);

  // ---- 2. after logging in or opening the example ----
  var waiting = false, waitTimer = null;
  window.ponderisShowLoader = function () {
    if (waiting) return;
    waiting = true;
    delete window.PonderisLoader;
    window.PONDERIS_LOADER_MANUAL = true;
    window.PONDERIS_LOADER_THEME = "dark";
    var s = document.createElement("script");
    s.src = "ponderis-loader.js?r=" + Date.now();
    s.onload = function () { set(30); };
    document.body.appendChild(s);
    clearTimeout(waitTimer);
    waitTimer = setTimeout(finishLogin, SAFETY);
  };
  function finishLogin() {
    if (!waiting) return;
    waiting = false; clearTimeout(waitTimer); set(100); done();
  }
  // a refused login: the stage stays on the site, so the loader is closed at once (R/screen_module.R sends login_fail)
  window.ponderisHideLoader = finishLogin;
  // the stage moves from the site to Basecamp or a project: wait for the server to settle, then finish
  new MutationObserver(function () {
    if (!waiting) return;
    var stage = document.documentElement.dataset.stage;
    if (stage && stage !== "site") {
      set(75);
      var settled = function () { if (window.jQuery) jQuery(document).off("shiny:idle", settled); setTimeout(finishLogin, 100); };
      onShiny("shiny:idle", settled);
      setTimeout(finishLogin, 2500);
    }
  }).observe(document.documentElement, { attributes: true, attributeFilter: ["data-stage"] });

  // a login that is sent: both fields filled, by the button or by Enter
  function loginReady(kind) {
    var e = document.getElementById(kind === "up" ? "su_email" : "lg_email"), p = document.getElementById(kind === "up" ? "su_pass" : "lg_pass");
    return e && p && e.value.trim() && p.value;
  }
  document.addEventListener("click", function (e) {
    var go = e.target.closest && e.target.closest("[data-lcgo]");
    if (go && loginReady(go.getAttribute("data-lcgo"))) window.ponderisShowLoader();
    if (e.target.closest && e.target.closest("#home_example2, #home_example")) window.ponderisShowLoader();
  }, true);
  document.addEventListener("keydown", function (e) {
    if (e.key !== "Enter" || !e.target.closest) return;
    var pane = e.target.closest("[data-lcp]");
    if (pane && loginReady(pane.getAttribute("data-lcp"))) window.ponderisShowLoader();
  }, true);
  // "Explore without an account" on the login card and the home's example button go through the hidden button
  var origAct = null;
  function wrapHomeAct() {
    if (!window.ponderisHomeAct || window.ponderisHomeAct._wrapped) return;
    origAct = window.ponderisHomeAct;
    window.ponderisHomeAct = function (act) { if (act === "example") window.ponderisShowLoader(); return origAct(act); };
    window.ponderisHomeAct._wrapped = true;
  }
  wrapHomeAct(); document.addEventListener("DOMContentLoaded", wrapHomeAct); setTimeout(wrapHomeAct, 500);
})();
