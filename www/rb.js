// Risk of bias: the active question, "Mark in PDF" (select the passage and it is saved for that question), marks drawn on the PDF,
// and the scroll position of the questions kept when an answer redraws them.
(function () {
  window.rbActive = '';
  window.rbMarking = '';
  function paint() {
    document.querySelectorAll('.rb-q').forEach(function (c) { c.classList.toggle('act', c.getAttribute('data-q') === window.rbActive); c.classList.toggle('marking', c.getAttribute('data-q') === window.rbMarking); });
    var ban = document.getElementById('sq_markban');
    if (ban) { ban.hidden = !window.rbMarking; var q = document.getElementById('sq_mq'); if (q) q.textContent = window.rbMarking; }
    var pn = document.querySelector('.sq-pdfpanel'); if (pn) pn.classList.toggle('sq-marking', !!window.rbMarking);
  }
  function curPage() {
    var root = document.querySelector('.rb-pdfbox .ponderis-pdf');
    if (root && root.__pv && root.__pv.pIn) { var n = parseInt(root.__pv.pIn.value, 10); if (isFinite(n)) return n; }
    return null;
  }
  function selInPdf() {
    var s = window.getSelection(); if (!s || !s.rangeCount || !s.toString().trim()) return null;
    var el = s.anchorNode && (s.anchorNode.nodeType === 1 ? s.anchorNode : s.anchorNode.parentElement);
    return el && el.closest && el.closest('.rb-pdfbox') ? s : null;
  }
  window.rbActivate = function (q) { window.rbActive = q; paint(); if (window.Shiny && Shiny.setInputValue) Shiny.setInputValue('rb_focus', q, { priority: 'event' }); };
  window.rbSetPage = function (q) {
    var p = curPage(); if (p == null) return;
    Shiny.setInputValue('rb_pagenow', { q: q, p: p, n: Date.now() }, { priority: 'event' });
  };
  window.rbMark = function () {
    var s = window.getSelection(), t = s ? s.toString().replace(/\s+/g, ' ').trim() : '', pg = null;
    if (s && s.anchorNode) {
      var el = s.anchorNode.nodeType === 1 ? s.anchorNode : s.anchorNode.parentElement;
      var pd = el && el.closest ? el.closest('[data-p]') : null; if (pd) pg = parseInt(pd.getAttribute('data-p'), 10);
    }
    if (pg == null) pg = curPage();
    Shiny.setInputValue('rb_mark', { q: window.rbActive, text: t, page: pg, n: Date.now() }, { priority: 'event' });
  };
  window.rbMarkStart = function (q) {
    window.rbActive = q; window.rbMarking = q; paint();
    if (window.Shiny && Shiny.setInputValue) Shiny.setInputValue('rb_focus', q, { priority: 'event' });
    if (selInPdf()) { window.rbMark(); window.rbMarkStop(); }   // a passage is already selected: mark it at once
  };
  window.rbMarkStop = function () { window.rbMarking = ''; paint(); };
  window.rbShowMark = function (q, pg) {
    var root = document.querySelector('.rb-pdfbox .ponderis-pdf');
    if (window.pvFocus) window.pvFocus('.rb-pdfbox', q, pg); else if (window.pvGoto) window.pvGoto('.rb-pdfbox', pg);
    window.rbActive = q; paint();
  };
  // letting go of the mouse over a selected passage while a question is waiting for its mark
  document.addEventListener('mouseup', function () {
    if (!window.rbMarking) return;
    setTimeout(function () { if (window.rbMarking && selInPdf()) { window.rbMark(); window.rbMarkStop(); } }, 30);
  });
  document.addEventListener('keydown', function (e) {
    if (e.key === 'Escape' && window.rbMarking) window.rbMarkStop();
    if ((e.key === 'Enter' || e.key === ' ') && e.target.matches && e.target.matches('.rb-a, .sq-dom, .rb-seg span')) { e.preventDefault(); e.target.click(); }
  });
  // the marks of the open study, painted in purple on its PDF (the reader keeps them when pages are redrawn)
  var marks = { eid: null, json: '[]' };
  function applyMarks() {
    var root = document.querySelector('.rb-pdfbox .ponderis-pdf'); if (!root) return;
    var key = marks.eid + '|' + marks.json; if (root.getAttribute('data-rbm') === key) return;
    root.setAttribute('data-rbm', key);
    if (window.pvMarks) window.pvMarks('.rb-pdfbox', JSON.parse(marks.json), null, null);
  }
  function register() {
    if (!window.Shiny || register.done) return; register.done = true;
    Shiny.addCustomMessageHandler('rb_marks', function (m) { marks.eid = m.eid; marks.json = JSON.stringify(m.marks || []); applyMarks(); });
  }
  document.addEventListener('shiny:connected', register); register(); setInterval(function () { register(); applyMarks(); paint(); }, 500);
  // keep the scroll of the questions when an answer redraws them, but start at the top for another question or domain
  // the questions use all the height left under the header of the page
  function fit() {
    var g = document.querySelector('.sq-grid'); if (!g || !g.offsetParent) return;
    if (window.innerWidth <= 1100) { g.style.height = ''; return; }
    var top = g.getBoundingClientRect().top; g.style.height = Math.max(480, Math.round(window.innerHeight - top - 14)) + 'px';
  }
  window.addEventListener('resize', fit); setInterval(fit, 400);
  var saved = { key: null, top: 0 };
  function formBox() { return document.getElementById('rb_form'); }
  if (window.jQuery) {
    jQuery(document).on('shiny:outputinvalidated', function (e) { if (e.name !== 'rb_form') return; var sc = document.querySelector('.sq-scroll'), fb = formBox(); if (sc && fb) saved = { key: sc.getAttribute('data-key'), top: fb.scrollTop }; });
    jQuery(document).on('shiny:value', function (e) {
      if (/^rb_/.test(e.name)) setTimeout(paint, 60);
      if (e.name === 'rb_form') setTimeout(function () { var sc = document.querySelector('.sq-scroll'), fb = formBox(); if (sc && fb && saved.key && sc.getAttribute('data-key') === saved.key) fb.scrollTop = saved.top; }, 30);
    });
    jQuery(document).on('shiny:value', function (e) { if (e.name === 'rb_pdf') { window.rbMarking = ''; var root = null; setTimeout(function () { var r = document.querySelector('.rb-pdfbox .ponderis-pdf'); if (r) r.removeAttribute('data-rbm'); applyMarks(); }, 200); } });
  }
})();
