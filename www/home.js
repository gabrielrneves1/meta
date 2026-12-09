// Ponderis home: ten full-screen pages (the approved design), each drawn inside its own shadow root.
(function () {
  "use strict";
  var W = 1440, H = 900;
  function DCLogic() {}
  DCLogic.prototype.setState = function (p) {
    this.state = Object.assign({}, this.state, typeof p === "function" ? p(this.state) : p);
    if (this._draw) this._draw();
  };
  window.DCLogic = DCLogic;

  var VOID = { img: 1, br: 1, hr: 1, input: 1, meta: 1, link: 1, source: 1 };
  function esc(s) { return String(s).replace(/&/g, "&amp;").replace(/</g, "&lt;").replace(/>/g, "&gt;"); }
  function escA(s) { return esc(s).replace(/"/g, "&quot;"); }
  function get(scope, path) {
    var v = scope, parts = path.trim().split(".");
    for (var i = 0; i < parts.length; i++) { if (v == null) return undefined; v = v[parts[i]]; }
    return v;
  }
  var RE = /\{\{\s*([^}]+?)\s*\}\}/g, ONE = /^\{\{\s*([^}]+?)\s*\}\}$/;
  function sub(str, scope) { return str.replace(RE, function (_, p) { var v = get(scope, p); return v == null ? "" : String(v); }); }

  function render(node, scope, ctx, out) {
    if (node.nodeType === 3) { out.push(esc(sub(node.data, scope))); return; }
    if (node.nodeType !== 1) return;
    var tag = node.localName;
    if (tag === "sc-for") {
      var m = ONE.exec(node.getAttribute("list") || ""), list = (m && get(scope, m[1])) || [], as = node.getAttribute("as");
      list.forEach(function (item, i) {
        var s = Object.create(scope); s[as] = item; s.index = i;
        node.childNodes.forEach(function (c) { render(c, s, ctx, out); });
      });
      return;
    }
    if (tag === "sc-if") {
      var q = ONE.exec(node.getAttribute("value") || ""), val = q ? get(scope, q[1]) : node.getAttribute("value");
      if (val) node.childNodes.forEach(function (c) { render(c, scope, ctx, out); });
      return;
    }
    var a = "";
    Array.prototype.forEach.call(node.attributes, function (at) {
      var n = at.name, v = at.value;
      if (n.indexOf("hint-") === 0) return;
      if (/^on[a-z]+$/i.test(n)) {
        var o = ONE.exec(v), fn = o && get(scope, o[1]);
        if (typeof fn === "function") { ctx.fns.push(fn); a += " data-ev-" + n.slice(2).toLowerCase() + '="' + (ctx.fns.length - 1) + '"'; }
        return;
      }
      a += " " + n + '="' + escA(sub(v, scope)) + '"';
    });
    out.push("<" + tag + a + ">");
    if (!VOID[tag]) { node.childNodes.forEach(function (c) { render(c, scope, ctx, out); }); out.push("</" + tag + ">"); }
  }

  function syncAttrs(x, y) {
    Array.prototype.forEach.call(y.attributes, function (at) { if (x.getAttribute(at.name) !== at.value) x.setAttribute(at.name, at.value); });
    for (var i = x.attributes.length - 1; i >= 0; i--) { var n = x.attributes[i].name; if (!y.hasAttribute(n)) x.removeAttribute(n); }
  }
  function morph(a, b) {
    var bn = b.childNodes, i;
    for (i = 0; i < bn.length; i++) {
      var x = a.childNodes[i], y = bn[i];
      if (!x) { a.appendChild(document.importNode(y, true)); continue; }
      if (x.nodeType !== y.nodeType || (x.nodeType === 1 && x.nodeName !== y.nodeName)) { a.replaceChild(document.importNode(y, true), x); continue; }
      if (x.nodeType === 3) { if (x.data !== y.data) x.data = y.data; continue; }
      if (x.nodeType === 1) { syncAttrs(x, y); morph(x, y); }
    }
    while (a.childNodes.length > bn.length) a.removeChild(a.lastChild);
  }

  function mount(def, section, stage) {
    var host = document.createElement("div"); host.className = "hs-host"; stage.appendChild(host);
    var root = host.attachShadow({ mode: "open" });
    var st = document.createElement("style");
    st.textContent = ":host{all:initial;display:block;width:calc(var(--hw,1440) * 1px);height:calc(var(--hh,900) * 1px)}.hs-root>div:first-child{width:calc(var(--hw,1440) * 1px) !important;height:calc(var(--hh,900) * 1px) !important}" + def.css + "a{cursor:pointer}";
    root.appendChild(st);
    var box = document.createElement("div"); box.className = "hs-root"; root.appendChild(box);
    var tpl = new DOMParser().parseFromString("<body>" + def.tpl + "</body>", "text/html").body;
    var comp = new def.Comp(); comp._init = JSON.stringify(comp.state || {});
    var ctx = { fns: [] }, first = true;
    comp._draw = function () {
      ctx.fns = [];
      var out = [], vals = comp.renderVals();
      tpl.childNodes.forEach(function (c) { render(c, vals, ctx, out); });
      var nb = new DOMParser().parseFromString("<body>" + out.join("") + "</body>", "text/html").body;
      if (first) { box.innerHTML = out.join(""); first = false; } else morph(box, nb);
    };
    comp._draw();
    var rootEl = box.firstElementChild;
    if (rootEl) section.style.background = getComputedStyle(rootEl).backgroundColor;

    function fire(type, e) {
      var el = e.target.closest && e.target.closest("[data-ev-" + type + "]");
      return el ? ctx.fns[+el.getAttribute("data-ev-" + type)] : null;
    }
    root.addEventListener("click", function (e) {
      var act = e.target.closest && e.target.closest("[data-act]");
      if (act) { e.preventDefault(); window.ponderisHomeAct(act.getAttribute("data-act")); return; }
      var f = fire("click", e); if (f) f(e);
    });

    var on = false;
    function start() {
      if (on) return; on = true;
      comp.state = JSON.parse(comp._init); comp._draw();
      if (comp.componentDidMount) comp.componentDidMount();
    }
    function stop() { if (!on) return; on = false; if (comp.componentWillUnmount) comp.componentWillUnmount(); }
    return { start: start, stop: stop };
  }

  function fit() {
    var a = window.innerWidth / window.innerHeight, w, h;
    if (a >= W / H) { h = H; w = H * a; } else { w = W; h = W / a; }
    var d = document.documentElement.style;
    d.setProperty("--hw", w); d.setProperty("--hh", h); d.setProperty("--hs", window.innerWidth / w);
  }

  window.ponderisHomeAct = function (act) {
    if (act === "login") window.ponderisOpenLogin && window.ponderisOpenLogin();
    else if (act === "example") { var b = document.getElementById("home_example2"); if (b) b.click(); }
  };

  function init() {
    var host = document.getElementById("home-root");
    if (!host || host.dataset.ready || !window.HOME_BOARDS) return;
    host.dataset.ready = "1"; fit(); window.addEventListener("resize", fit);
    var io = new IntersectionObserver(function (es) {
      es.forEach(function (e) { var b = e.target._board; if (!b) return; if (e.isIntersecting) b.start(); else b.stop(); });
    }, { threshold: 0.55 });
    HOME_BOARDS.forEach(function (def) {
      var sec = document.createElement("section"); sec.className = "hs"; sec.id = "home-p" + def.id;
      var stg = document.createElement("div"); stg.className = "hs-stage"; sec.appendChild(stg); host.appendChild(sec);
      sec._board = mount(def, sec, stg); io.observe(sec);
    });
  }

  // one wheel flick or arrow key moves a whole page, never half of two
  function pager() {
    var busy = false, lastWheel = 0;
    function active() { var d = document.documentElement; return d.dataset.stage === "site" && !d.classList.contains("login-open") && document.getElementById("home-root") && document.getElementById("home-root").offsetHeight > 0; }
    function cur() { return Math.round(window.scrollY / window.innerHeight); }
    function go(dir) {
      var n = document.querySelectorAll(".hs").length, i = Math.max(0, Math.min(n - 1, cur() + dir));
      busy = true; window.scrollTo({ top: i * window.innerHeight, behavior: "smooth" });
      (function wait() { if (Date.now() - lastWheel > 140 && Math.abs(window.scrollY - i * window.innerHeight) < 2) busy = false; else setTimeout(wait, 80); })();
      setTimeout(function () { busy = false; }, 1600);
    }
    window.addEventListener("wheel", function (e) {
      if (!active() || e.ctrlKey) return; e.preventDefault(); lastWheel = Date.now();
      if (busy || Math.abs(e.deltaY) < 4) return; go(e.deltaY > 0 ? 1 : -1);
    }, { passive: false });
    window.addEventListener("keydown", function (e) {
      if (!active()) return; var t = e.target, tag = t && t.tagName;
      if (tag === "INPUT" || tag === "TEXTAREA" || tag === "SELECT") return;
      var d = { ArrowDown: 1, PageDown: 1, " ": e.shiftKey ? -1 : 1, ArrowUp: -1, PageUp: -1 }[e.key];
      if (e.key === "Home") { e.preventDefault(); if (!busy) go(-99); return; }
      if (e.key === "End") { e.preventDefault(); if (!busy) go(99); return; }
      if (d) { e.preventDefault(); if (!busy) go(d); }
    });
  }
  pager();
  document.addEventListener("DOMContentLoaded", init);
  document.addEventListener("shiny:connected", init);
  setTimeout(init, 300);
})();
