/* Ponderis PDF reader: zoom, page jump and highlights that are saved with the project.
   Any <div class="ponderis-pdf" data-url data-id data-hl> is turned into a reader. */
(function () {
  'use strict';
  var COLORS = { yellow: '#FFE45C', green: '#8FE388', pink: '#FF9EC4', blue: '#8CCBFF' };
  var ZMIN = 0.5, ZMAX = 4, ZSTEP = 0.15;
  var viewers = [];

  function el(tag, cls, html) { var e = document.createElement(tag); if (cls) e.className = cls; if (html != null) e.innerHTML = html; return e; }
  function store(get, k, v) { try { if (v === undefined) return localStorage.getItem(k); localStorage.setItem(k, v); } catch (e) { return null; } }
  function clamp(x, a, b) { return Math.max(a, Math.min(b, x)); }

  function Viewer(root) {
    var self = this; this.root = root; this.url = root.getAttribute('data-url'); this.id = root.getAttribute('data-id');
    var zs = parseFloat(store(true, 'ponderis.pdf.zoom') || '1'); this.zoom = isFinite(zs) ? clamp(zs, ZMIN, ZMAX) : 1;
    this.color = 'yellow'; this.pen = false; this.pages = []; this.fit = 1; this.doc = null; this.hl = [];
    try { this.hl = JSON.parse(root.getAttribute('data-hl') || '[]') || []; } catch (e) { this.hl = []; }
    if (!Array.isArray(this.hl)) this.hl = [];
    this.marks = []; this.focusKey = null; try { this.marks = JSON.parse(root.getAttribute('data-marks') || '[]') || []; } catch (e) { this.marks = []; }
    this.build(); this.load();
    viewers.push(this);
    if (this.marking && window.__dcMk && String(window.__dcMk.id) === String(this.id)) this.applyMk(window.__dcMk);
  }

  Viewer.prototype.build = function () {
    var self = this, r = this.root;
    r.innerHTML = '';
    var bar = el('div', 'pv-bar');
    var zg = el('div', 'pv-grp');
    this.bMinus = el('button', 'pv-btn', '−'); this.bMinus.type = 'button'; this.bMinus.title = 'Zoom out'; this.bMinus.setAttribute('aria-label', 'Zoom out');
    this.zLab = el('span', 'pv-zoom', '100%');
    this.bPlus = el('button', 'pv-btn', '+'); this.bPlus.type = 'button'; this.bPlus.title = 'Zoom in'; this.bPlus.setAttribute('aria-label', 'Zoom in');
    this.bFit = el('button', 'pv-btn pv-txt pv-fit', 'Fit'); this.bFit.type = 'button'; this.bFit.title = 'Fit to width';
    zg.append(this.bMinus, this.zLab, this.bPlus, this.bFit);
    var pg = el('div', 'pv-grp');
    this.pIn = el('input', 'pv-page-in'); this.pIn.type = 'text'; this.pIn.value = '1'; this.pIn.setAttribute('aria-label', 'Page');
    this.pTot = el('span', 'pv-ptot', '/ –');
    pg.append(this.pIn, this.pTot);
    var hg = el('div', 'pv-grp pv-hlgrp');
    hg.append(el('span', 'pv-lab', 'Highlight'));
    this.sw = {};
    Object.keys(COLORS).forEach(function (c) {
      var b = el('button', 'pv-sw'); b.type = 'button'; b.style.background = COLORS[c]; b.title = 'Highlight in ' + c + ' (select text first, or click to switch the pen on)';
      b.setAttribute('aria-label', 'Highlight in ' + c); b.setAttribute('data-c', c); self.sw[c] = b; hg.append(b);
    });
    this.bList = el('button', 'pv-btn pv-txt pv-list', 'Highlights (0)'); this.bList.type = 'button';
    bar.append(zg, pg, hg, this.bList);
    this.scroll = el('div', 'pv-scroll'); this.holder = el('div', 'pv-pages'); this.scroll.append(this.holder);
    this.msg = el('div', 'pv-msg', 'Opening the PDF…'); this.holder.append(this.msg);
    this.panel = el('div', 'pv-panel'); this.panel.hidden = true;
    r.append(bar, this.scroll, this.panel);
    this.findBuild();
    if (r.getAttribute('data-marking')) this.mkBuild(bar);
    this.bar = bar; this.updateZoomLabel(); this.updateCount();

    // keep the text selection when the toolbar is pressed
    bar.addEventListener('mousedown', function (e) { if (e.target.tagName !== 'INPUT') e.preventDefault(); });
    this.bMinus.onclick = function () { self.setZoom(self.zoom - ZSTEP); };
    this.bPlus.onclick = function () { self.setZoom(self.zoom + ZSTEP); };
    this.bFit.onclick = function () { self.setZoom(1); };
    this.zLab.onclick = function () { self.setZoom(1); }; this.zLab.title = 'Zoom (click to fit the width)'; this.zLab.style.cursor = 'pointer';
    this.pIn.addEventListener('keydown', function (e) { if (e.key === 'Enter') { self.goto(parseInt(self.pIn.value, 10)); self.pIn.blur(); } });
    this.bList.onclick = function () { self.panel.hidden = !self.panel.hidden; self.renderPanel(); };
    Object.keys(this.sw).forEach(function (c) { self.sw[c].onclick = function () { self.onSwatch(c); }; });
    this.scroll.addEventListener('scroll', function () { self.updatePageNo(); });
    this.scroll.addEventListener('wheel', function (e) {
      if (!(e.ctrlKey || e.metaKey)) return; e.preventDefault();
      self.setZoom(self.zoom + (e.deltaY < 0 ? ZSTEP : -ZSTEP));
    }, { passive: false });
    this.scroll.addEventListener('mouseup', function () { if (self.pen) setTimeout(function () { self.highlightSelection(self.color, true); }, 0); });
    if (window.ResizeObserver) {
      var last = 0;
      this.ro = new ResizeObserver(function () { var w = self.scroll.clientWidth; if (Math.abs(w - last) > 2) { last = w; if (self.doc) self.layout(true); } });
      this.ro.observe(this.scroll);
    }
  };

  Viewer.prototype.fail = function (t) { this.msg.textContent = t; this.msg.className = 'pv-msg err'; if (!this.msg.parentNode) this.holder.append(this.msg); };

  Viewer.prototype.load = function () {
    var self = this;
    if (!window.pdfjsLib) return this.fail('The PDF reader could not be loaded.');
    pdfjsLib.GlobalWorkerOptions.workerSrc = 'pdfjs/pdf.worker.min.js';
    pdfjsLib.getDocument({ url: this.url }).promise.then(function (doc) {
      if (!self.root.isConnected) { doc.destroy(); return; }
      self.doc = doc; self.pTot.textContent = '/ ' + doc.numPages;
      var ps = []; for (var i = 1; i <= doc.numPages; i++) ps.push(doc.getPage(i));
      return Promise.all(ps).then(function (pages) {
        self.holder.innerHTML = '';
        self.pages = pages.map(function (p, i) {
          var v = p.getViewport({ scale: 1 });
          var d = el('div', 'pv-pg'); d.setAttribute('data-p', i + 1);
          var hl = el('div', 'pv-hl'); d.append(hl);
          self.holder.append(d);
          return { n: i + 1, page: p, w: v.width, h: v.height, div: d, hlDiv: hl, canvas: null, text: null, state: 0 };
        });
        self.io = new IntersectionObserver(function (es) {
          es.forEach(function (e) { var pg = self.pages[+e.target.getAttribute('data-p') - 1]; if (e.isIntersecting) self.render(pg); });
        }, { root: self.scroll, rootMargin: '700px 0px' });
        self.layout(false); self.paintAll(); self.paintMkAll(); self.mkTryShow(); if (self._pend) { var pd = self._pend; self._pend = null; self.focusMark(pd[0], pd[1]); }
      });
    }).catch(function (e) {
      self.fail('This PDF could not be shown here. ' + (e && e.message ? e.message : ''));
      var a = el('a', 'scr-link', ' Open it in a new tab ↗'); a.href = self.url; a.target = '_blank'; a.rel = 'noopener'; self.msg.append(a);
    });
  };

  Viewer.prototype.layout = function (keepScroll) {
    var self = this; if (!this.pages.length) return;
    var ratio = keepScroll || this._zooming ? (this.scroll.scrollTop / Math.max(1, this.scroll.scrollHeight)) : 0;
    var avail = Math.max(240, this.scroll.clientWidth - 28);
    this.fit = avail / this.pages[0].w; var s = this.fit * this.zoom; this.scale = s;
    this.pages.forEach(function (pg) {
      pg.div.style.width = Math.floor(pg.w * s) + 'px'; pg.div.style.height = Math.floor(pg.h * s) + 'px';
      pg.div.style.setProperty('--scale-factor', s);
      if (pg.canvas) { pg.canvas.remove(); pg.canvas = null; } if (pg.text) { pg.text.remove(); pg.text = null; }
      pg.state = 0; if (pg.task) { try { pg.task.cancel(); } catch (e) {} pg.task = null; }
      self.io.unobserve(pg.div); self.io.observe(pg.div);
    });
    if (ratio) this.scroll.scrollTop = ratio * this.scroll.scrollHeight;
    this.updatePageNo();
  };

  Viewer.prototype.render = function (pg) {
    var self = this; if (pg.state) return; pg.state = 1;
    var s = this.scale, vp = pg.page.getViewport({ scale: s }), dpr = window.devicePixelRatio || 1;
    var c = el('canvas', 'pv-canvas'); c.width = Math.floor(vp.width * dpr); c.height = Math.floor(vp.height * dpr);
    c.style.width = Math.floor(vp.width) + 'px'; c.style.height = Math.floor(vp.height) + 'px';
    var ctx = c.getContext('2d');
    var t = el('div', 'textLayer'); t.style.width = Math.floor(vp.width) + 'px'; t.style.height = Math.floor(vp.height) + 'px';
    pg.div.insertBefore(c, pg.hlDiv); pg.div.append(t); pg.canvas = c; pg.text = t;
    var task = pg.page.render({ canvasContext: ctx, viewport: vp, transform: dpr !== 1 ? [dpr, 0, 0, dpr, 0, 0] : null });
    pg.task = task;
    task.promise.then(function () { pg.state = 2; }, function () {});
    try {
      pdfjsLib.renderTextLayer({ textContentSource: pg.page.streamTextContent(), container: t, viewport: vp, textDivs: [] }).promise.then(function () { if (self.marks && self.marks.length) self.paintMarks(pg); if (self.fq) self.findPaint(pg); }, function () {});
    } catch (e) {}
  };

  Viewer.prototype.setZoom = function (z) {
    z = Math.round(clamp(z, ZMIN, ZMAX) * 100) / 100; if (z === this.zoom) return;
    this.zoom = z; store(true, 'ponderis.pdf.zoom', String(z)); this.updateZoomLabel();
    this._zooming = true; this.layout(true); this._zooming = false;
  };
  Viewer.prototype.updateZoomLabel = function () { this.zLab.textContent = Math.round(this.zoom * 100) + '%'; };

  Viewer.prototype.goto = function (n) {
    if (!this.pages.length || !isFinite(n)) return; n = clamp(n, 1, this.pages.length);
    this.scroll.scrollTop = this.pages[n - 1].div.offsetTop - 10;
  };
  Viewer.prototype.updatePageNo = function () {
    if (!this.pages.length) return; var y = this.scroll.scrollTop + this.scroll.clientHeight / 3, cur = 1;
    for (var i = 0; i < this.pages.length; i++) { if (this.pages[i].div.offsetTop <= y) cur = i + 1; else break; }
    if (document.activeElement !== this.pIn) this.pIn.value = cur;
    this.root.dispatchEvent(new CustomEvent('pvpage', { bubbles: true, detail: { n: cur, total: this.pages.length } }));
  };

  // ---- search in the PDF: a magnifier in the corner opens a box (also Cmd/Ctrl+F with the pointer over the PDF).
  // Every hit is outlined, the current one in orange; Enter or the arrows go to the next one. Spaces are ignored when comparing,
  // so a phrase is found even when the PDF splits its words into separate pieces.
  Viewer.prototype.findBuild = function () {
    var self = this, r = this.root; this.fq = ''; this.fhits = []; this.fcur = -1; this.ftext = {};
    var w = el('div', 'pv-find');
    this.fBtn = el('button', 'pv-find-open', '<svg width="16" height="16" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="2.2" stroke-linecap="round" aria-hidden="true"><circle cx="11" cy="11" r="7"/><path d="M20 20l-3.5-3.5"/></svg>');
    this.fBtn.type = 'button'; this.fBtn.title = 'Search in the PDF (Ctrl or Cmd + F)'; this.fBtn.setAttribute('aria-label', 'Search in the PDF');
    var box = el('div', 'pv-find-box'); box.hidden = true;
    this.fIn = el('input', 'pv-find-in'); this.fIn.type = 'search'; this.fIn.placeholder = 'Search in the PDF'; this.fIn.setAttribute('aria-label', 'Search in the PDF');
    this.fCnt = el('span', 'pv-find-n', '');
    var prev = el('button', 'pv-find-nav', '&#9650;'); prev.type = 'button'; prev.title = 'Previous (Shift + Enter)'; prev.setAttribute('aria-label', 'Previous match');
    var next = el('button', 'pv-find-nav', '&#9660;'); next.type = 'button'; next.title = 'Next (Enter)'; next.setAttribute('aria-label', 'Next match');
    var close = el('button', 'pv-find-x', '&times;'); close.type = 'button'; close.title = 'Close (Esc)'; close.setAttribute('aria-label', 'Close the search');
    box.append(this.fIn, this.fCnt, prev, next, close); w.append(this.fBtn, box); r.append(w);
    this.fBox = box; this.fWrap = w;
    var t = null;
    this.fBtn.onclick = function () { self.findOpen(); };
    this.fIn.addEventListener('input', function () { clearTimeout(t); t = setTimeout(function () { self.findRun(self.fIn.value); }, 250); });
    this.fIn.addEventListener('keydown', function (e) {
      e.stopPropagation();   // the screening shortcuts (I, M, E...) must not fire while typing here
      if (e.key === 'Enter') { e.preventDefault(); clearTimeout(t); if (self.fIn.value !== self.fqRaw) self.findRun(self.fIn.value); else self.findStep(e.shiftKey ? -1 : 1); }
      else if (e.key === 'Escape') { e.preventDefault(); self.findClose(); }
    });
    prev.onclick = function () { self.findStep(-1); }; next.onclick = function () { self.findStep(1); }; close.onclick = function () { self.findClose(); };
    r.addEventListener('mouseenter', function () { Viewer.hover = self; }); r.addEventListener('mouseleave', function () { if (Viewer.hover === self) Viewer.hover = null; });
  };
  Viewer.prototype.findOpen = function () {
    this.fWrap.style.top = ((this.bar && this.bar.offsetParent ? this.bar.offsetHeight : 0) + 8) + 'px';
    this.fBox.hidden = false; this.fBtn.hidden = true; this.fIn.focus(); this.fIn.select();
  };
  Viewer.prototype.findClose = function () { this.fBox.hidden = true; this.fBtn.hidden = false; this.fIn.value = ''; this.findRun(''); };
  function fnorm(x) { return String(x || '').toLowerCase().replace(/[\u2010-\u2015]/g, '-').replace(/\s+/g, ''); }
  // the text of one page as pdf.js gives it: pieces joined without the spaces (the same pieces the text layer shows)
  Viewer.prototype.findPageText = function (pg) {
    var self = this; if (this.ftext[pg.n]) return Promise.resolve(this.ftext[pg.n]);
    return pg.page.getTextContent().then(function (tc) { var s = fnorm(tc.items.map(function (it) { return it.str || ''; }).join('')); self.ftext[pg.n] = s; return s; });
  };
  Viewer.prototype.findRun = function (q) {
    var self = this; this.fqRaw = q; var nq = fnorm(q); this.fq = nq.length >= 2 ? nq : '';
    this.fhits = []; this.fcur = -1;
    if (!this.fq || !this.pages.length) { this.fCnt.textContent = q && nq.length < 2 ? 'type 2+ letters' : ''; this.pages.forEach(function (pg) { self.findPaint(pg); }); return; }
    var token = {}; this.ftok = token; this.fCnt.textContent = '…';
    Promise.all(this.pages.map(function (pg) { return self.findPageText(pg); })).then(function (texts) {
      if (self.ftok !== token) return;
      texts.forEach(function (s, i) { var k = s.indexOf(self.fq), j = 0; while (k >= 0) { self.fhits.push({ p: i + 1, j: j }); j++; k = s.indexOf(self.fq, k + self.fq.length); } });
      self.pages.forEach(function (pg) { self.findPaint(pg); });
      if (self.fhits.length) self.findGo(0); else self.fCnt.textContent = 'No match';
    });
  };
  Viewer.prototype.findStep = function (d) { if (!this.fhits.length) return; this.findGo((this.fcur + d + this.fhits.length) % this.fhits.length); };
  Viewer.prototype.findGo = function (i) {
    var self = this; this.fcur = i; var h = this.fhits[i]; this.fCnt.textContent = (i + 1) + ' / ' + this.fhits.length;
    var pg = this.pages[h.p - 1]; this.pages.forEach(function (x) { if (x.findDiv) self.findPaint(x); });
    this.goto(h.p); this.render(pg);
    var tries = 0; (function wait() {   // the page is drawn lazily: wait for its text layer, then bring the hit into view
      var on = pg.findDiv && pg.findDiv.querySelector('.pv-fhit.on');
      if (on) { self.scroll.scrollTop = pg.div.offsetTop + parseFloat(on.style.top) - self.scroll.clientHeight / 3; return; }
      if (tries++ < 40) setTimeout(wait, 100);
    })();
  };
  Viewer.prototype.findPaint = function (pg) {
    if (!pg.findDiv) { pg.findDiv = el('div', 'pv-fl'); pg.div.append(pg.findDiv); }
    pg.findDiv.innerHTML = ''; if (!this.fq || !pg.text) return;
    var spans = pg.text.querySelectorAll('span'), chars = [], refs = [];
    spans.forEach(function (sp) { var n = sp.firstChild; if (!n || n.nodeType !== 3) return; var t = n.nodeValue;
      for (var k = 0; k < t.length; k++) { var c = fnorm(t[k]); if (c) { chars.push(c); refs.push([n, k]); } } });
    var s = chars.join(''), q = this.fq, base = pg.div.getBoundingClientRect(), z = 0, cur = this.fhits[this.fcur], self = this;
    var k = s.indexOf(q);
    while (k >= 0) {
      var a = refs[k], b = refs[k + q.length - 1], on = cur && cur.p === pg.n && cur.j === z;
      // one rectangle per text piece the hit crosses
      var i0 = k; while (i0 <= k + q.length - 1) {
        var node = refs[i0][0], st = refs[i0][1], i1 = i0; while (i1 + 1 <= k + q.length - 1 && refs[i1 + 1][0] === node) i1++;
        var rg = document.createRange(); rg.setStart(node, st); rg.setEnd(node, refs[i1][1] + 1);
        Array.prototype.forEach.call(rg.getClientRects(), function (rc) {
          var d = el('div', 'pv-fhit' + (on ? ' on' : '')); d.style.left = (rc.left - base.left) + 'px'; d.style.top = (rc.top - base.top) + 'px'; d.style.width = rc.width + 'px'; d.style.height = rc.height + 'px'; pg.findDiv.append(d); });
        i0 = i1 + 1;
      }
      z++; k = s.indexOf(q, k + q.length);
    }
  };
  document.addEventListener('keydown', function (e) {
    if ((e.metaKey || e.ctrlKey) && (e.key === 'f' || e.key === 'F') && Viewer.hover && Viewer.hover.root.isConnected) { e.preventDefault(); Viewer.hover.findOpen(); }
  });

  // ---- highlights
  Viewer.prototype.paintAll = function () { var self = this; this.pages.forEach(function (pg) { self.paintPage(pg); }); this.updateCount(); this.renderPanel(); };
  Viewer.prototype.paintPage = function (pg) {
    pg.hlDiv.innerHTML = '';
    this.hl.forEach(function (h) {
      if (h.p !== pg.n) return;
      h.r.forEach(function (q) {
        var d = el('div', 'pmark'); d.style.cssText = 'left:' + (q[0] * 100) + '%;top:' + (q[1] * 100) + '%;width:' + (q[2] * 100) + '%;height:' + (q[3] * 100) + '%;background:' + (COLORS[h.c] || h.c);
        d.setAttribute('data-i', h.i); pg.hlDiv.append(d);
      });
    });
  };
  Viewer.prototype.updateCount = function () { this.bList.textContent = 'Highlights (' + this.hl.length + ')'; };
  Viewer.prototype.save = function () {
    var json = JSON.stringify(this.hl), id = this.id;
    viewers.forEach(function (v) { if (v !== this && v.id === id) v.setHL(JSON.parse(json)); }, this);
    if (window.Shiny && Shiny.setInputValue) Shiny.setInputValue('pdf_hl', { id: +id, hl: json }, { priority: 'event' });
    window.__pvHL = window.__pvHL || {}; window.__pvHL[id] = json;
  };
  Viewer.prototype.setHL = function (list) { this.hl = list; this.paintAll(); };

  Viewer.prototype.onSwatch = function (c) {
    var sel = window.getSelection();
    var has = sel && !sel.isCollapsed && this.scroll.contains(sel.anchorNode);
    if (has) { this.highlightSelection(c, false); return; }
    // nothing selected: switch the pen on, or off when the same colour is pressed again
    if (this.pen && this.color === c) this.pen = false; else { this.pen = true; this.color = c; }
    this.refreshPen();
  };
  Viewer.prototype.refreshPen = function () {
    var self = this; this.root.classList.toggle('pen', this.pen);
    Object.keys(this.sw).forEach(function (k) { self.sw[k].classList.toggle('on', self.pen && self.color === k); });
  };

  Viewer.prototype.highlightSelection = function (c, fromPen) {
    var sel = window.getSelection(); if (!sel || sel.isCollapsed || !sel.rangeCount) return;
    if (!this.scroll.contains(sel.anchorNode)) return;
    var range = sel.getRangeAt(0), text = sel.toString().replace(/\s+/g, ' ').trim();
    var rects = Array.prototype.slice.call(range.getClientRects());
    var byPage = {}, self = this;
    rects.forEach(function (r) {
      if (r.width < 1 || r.height < 1) return;
      var cx = r.left + r.width / 2, cy = r.top + r.height / 2;
      for (var i = 0; i < self.pages.length; i++) {
        var b = self.pages[i].div.getBoundingClientRect();
        if (cx >= b.left && cx <= b.right && cy >= b.top && cy <= b.bottom) {
          if (r.height > b.height * 0.08) return;               // boxes around whole blocks, not lines
          var q = [(r.left - b.left) / b.width, (r.top - b.top) / b.height, r.width / b.width, r.height / b.height];
          var arr = byPage[i + 1] = byPage[i + 1] || [];
          if (!arr.some(function (o) { return Math.abs(o[0] - q[0]) < 0.001 && Math.abs(o[1] - q[1]) < 0.001 && Math.abs(o[2] - q[2]) < 0.002; })) arr.push(q);
          return;
        }
      }
    });
    var pgs = Object.keys(byPage); if (!pgs.length) return;
    pgs.forEach(function (p) {   // drop boxes that sit inside another box
      var a = byPage[p]; byPage[p] = a.filter(function (q, i) {
        return !a.some(function (o, j) { return j !== i && o[0] <= q[0] + 0.0005 && o[1] <= q[1] + 0.0005 && o[0] + o[2] >= q[0] + q[2] - 0.0005 && o[1] + o[3] >= q[1] + q[3] - 0.0005 && (o[2] * o[3] > q[2] * q[3] || j < i); });
      });
    });
    pgs.forEach(function (p) {
      self.hl.push({ i: Date.now().toString(36) + Math.random().toString(36).slice(2, 5), p: +p, c: c, r: byPage[p].map(function (q) { return q.map(function (x) { return Math.round(x * 1e5) / 1e5; }); }), t: text.slice(0, 220) });
    });
    sel.removeAllRanges(); this.paintAll(); this.save();
  };

  Viewer.prototype.remove = function (i) { this.hl = this.hl.filter(function (h) { return h.i !== i; }); this.paintAll(); this.save(); };

  Viewer.prototype.renderPanel = function () {
    var self = this; if (this.marking && this.mkPanel) this.renderMkPanel(); if (this.panel.hidden) return;
    this.panel.innerHTML = '';
    if (!this.hl.length) { this.panel.append(el('div', 'pv-empty', 'No highlights yet. Select text in the article and press a color.')); return; }
    var list = this.hl.slice().sort(function (a, b) { return a.p - b.p || a.r[0][1] - b.r[0][1]; });
    list.forEach(function (h) {
      var row = el('div', 'pv-item'); var dot = el('span', 'pv-dot'); dot.style.background = COLORS[h.c] || h.c;
      var tx = el('button', 'pv-itxt'); tx.type = 'button'; tx.textContent = h.t || '(no text)'; tx.title = 'Go to this highlight';
      var pn = el('span', 'pv-ip', 'p. ' + h.p);
      var del = el('button', 'pv-del', '×'); del.type = 'button'; del.title = 'Remove this highlight'; del.setAttribute('aria-label', 'Remove this highlight');
      tx.onclick = function () { var pg = self.pages[h.p - 1]; if (pg) self.scroll.scrollTop = pg.div.offsetTop + h.r[0][1] * pg.div.offsetHeight - 80; };
      del.onclick = function () { self.remove(h.i); };
      row.append(dot, tx, pn, del); self.panel.append(row);
    });
  };


  // ---- AI marks: passages the AI quoted (colour by PICOT part or data field), and one passage outlined for the reviewer to check
  function nrm(t) { return (t || '').toLowerCase().replace(/[‐-―−]/g, '-').replace(/\s+/g, ' ').trim(); }
  Viewer.prototype.setMarks = function (marks, focus) { this.marks = marks || []; this.focusKey = focus || null; this.paintMarksAll(); };
  Viewer.prototype.paintMarksAll = function () { var self = this; this.pages.forEach(function (pg) { self.paintMarks(pg); }); };
  Viewer.prototype.paintMarks = function (pg) {
    var self = this; if (!pg || !pg.marksDiv && !pg.div) return;
    if (!pg.marksDiv) { pg.marksDiv = el('div', 'pv-ai'); pg.div.append(pg.marksDiv); }
    pg.marksDiv.innerHTML = '';
    if (!pg.text || !this.marks || !this.marks.length) return;
    var spans = Array.prototype.slice.call(pg.text.querySelectorAll('span')).filter(function (s) { return s.firstChild && s.firstChild.nodeType === 3; });
    if (!spans.length) return;
    var full = '', map = [];
    spans.forEach(function (s) { var t = nrm(s.textContent); if (!t) return; if (full) full += ' '; map.push([full.length, full.length + t.length, s]); full += t; });
    var b = pg.div.getBoundingClientRect();
    this.marks.forEach(function (m) {
      if (m.p && m.p !== pg.n) return;
      var q = nrm(m.q); if (!q) return;
      var at = full.indexOf(q);
      if (at < 0 && q.length > 60) at = full.indexOf(q.slice(0, 60));
      var len = at >= 0 ? Math.min(q.length, 400) : 0;
      if (at < 0) { var sq = q.replace(/ /g, ''), sf = full.replace(/ /g, ''); var k = sf.indexOf(sq.slice(0, 40)); if (k < 0) return; var cnt = 0, pos = 0; for (pos = 0; pos < full.length && cnt < k; pos++) if (full[pos] !== ' ') cnt++; at = pos; len = Math.min(q.length, 400); }
      var end = at + len, on = self.focusKey && self.focusKey === m.k;
      map.forEach(function (it) {
        if (it[1] <= at || it[0] >= end) return;
        var sp = it[2], r = sp.getBoundingClientRect(); if (r.width < 1) return;
        var d = el('div', 'pv-aim pv-' + (m.c || 'x') + (on ? ' on' : (self.focusKey ? ' dim' : '')));
        d.style.cssText = 'left:' + ((r.left - b.left) / b.width * 100) + '%;top:' + ((r.top - b.top) / b.height * 100) + '%;width:' + (r.width / b.width * 100) + '%;height:' + (r.height / b.height * 100) + '%';
        if (m.t) { d.setAttribute('data-t', m.t); }
        pg.marksDiv.append(d);
      });
    });
  };
  Viewer.prototype.focusMark = function (k, page) {
    if (!this.pages.length) { this._pend = [k, page]; return; }
    this.focusKey = k || null; this.paintMarksAll();
    if (page) this.goto(page);
    var self = this; setTimeout(function () { var o = self.scroll.querySelector('.pv-aim.on'); if (o) { var r = o.getBoundingClientRect(), s = self.scroll.getBoundingClientRect(); if (r.top < s.top + 20 || r.bottom > s.bottom - 20) self.scroll.scrollTop += r.top - s.top - s.height / 3; } }, 350);
  };


  // ---- Data collection: marks that say where in the paper the result of an outcome was found.
  // The marks belong to the app (they are saved with the project); this reader draws them, lets the person add or remove them
  // and tells the app (dc_mk_set). The app sends the colours of the outcomes and the marks back (dc_mk).
  var PIN = '<svg width="16" height="16" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round" stroke-linejoin="round" aria-hidden="true"><path d="M12 21s-6-5.6-6-10a6 6 0 1 1 12 0c0 4.4-6 10-6 10z"></path><circle cx="12" cy="11" r="2"></circle></svg>';
  function r5(x) { return Math.round(x * 1e5) / 1e5; }
  Viewer.prototype.mkBuild = function (bar) {
    var self = this, r = this.root;
    this.marking = true; this.mkOn = false; this.mk = []; this.mkOuts = {}; this.mkCur = 0; this.studyName = r.getAttribute('data-study') || 'this study';
    var g = el('div', 'pv-mkgrp');
    this.bMark = el('button', 'pv-mkbtn', PIN + '<span>Mark source</span>'); this.bMark.type = 'button';
    this.bMarks = el('button', 'pv-btn pv-txt pv-mkcount', 'Marks (0)'); this.bMarks.type = 'button';
    g.append(this.bMark, this.bMarks); bar.append(g);
    this.ban = el('div', 'pv-mkban'); this.ban.hidden = true; r.insertBefore(this.ban, this.scroll);
    this.mkPanel = el('div', 'pv-mkpanel'); this.mkPanel.hidden = true; r.append(this.mkPanel);
    this.mkToastEl = el('div', 'pv-mktoast'); this.mkToastEl.hidden = true; r.append(this.mkToastEl);
    this.bMark.onclick = function () { self.onMarkBtn(); };
    this.bMarks.onclick = function () { self.mkPanel.hidden = !self.mkPanel.hidden; self.renderMkPanel(); };
    this._esc = function (e) { if (e.key === 'Escape') { if (self.capOn) self.setCapMode(false); else if (self.mkOn) self.setMkMode(false); } };
    document.addEventListener('keydown', this._esc);
    if (window.__dcMkOn) { window.__dcMkOn = false; if (window.Shiny && Shiny.setInputValue) Shiny.setInputValue('dc_mkmode', { id: +this.id, on: false, r: Math.random() }, { priority: 'event' }); }
    this.updateMkUi();
  };
  Viewer.prototype.applyMk = function (m) {
    this.mkOuts = {}; (m.outs || []).forEach(function (o) { this.mkOuts[o.oid] = o; }, this);
    this.mkCur = m.cur || 0; this.mk = m.marks || [];
    this.paintMkAll(); this.updateMkUi(); this.mkTryShow();
  };
  Viewer.prototype.curOut = function () { return this.mkOuts[this.mkCur] || null; };
  Viewer.prototype.updateMkUi = function () {
    var o = this.curOut();
    this.bMarks.textContent = 'Marks (' + this.mk.length + ')';
    this.bMark.disabled = !o; this.bMark.title = o ? '' : 'Add an outcome first';
    this.bMark.style.background = this.mkOn && o ? o.c : ''; this.bMark.style.borderColor = this.mkOn && o ? o.c : '';
    this.bMark.lastChild.textContent = this.mkOn && o ? 'Marking · ' + o.name : 'Mark source';
    this.root.classList.toggle('mk-on', this.mkOn);
    this.ban.hidden = !((this.mkOn && o) || this.capOn);
    if (this.capOn) {
      this.ban.style.background = '#E6EDF5'; this.ban.style.borderBottomColor = '#1E3A5F'; this.ban.innerHTML = '';
      var ct = el('div', 'pv-mkban-t'), c1 = el('div'); c1.append('Capturing a figure from '); var cb = el('strong'); cb.textContent = this.studyName; c1.append(cb, '.');
      ct.append(c1, el('div', 'pv-mkban-s', 'Drag a box around the whole figure: the curves and the axes, and the numbers at risk if they are right under it.'));
      var cd = el('button', 'pv-mkban-done', 'Cancel'); cd.type = 'button'; var cs = this; cd.onclick = function () { cs.setCapMode(false); };
      this.ban.append(ct, cd);
    } else if (this.mkOn && o) {
      this.ban.style.background = o.s; this.ban.style.borderBottomColor = o.c; this.ban.innerHTML = '';
      this.ban.insertAdjacentHTML('beforeend', PIN.replace('width="16" height="16"', 'width="20" height="20"'));
      var tx = el('div', 'pv-mkban-t'); var l1 = el('div'); l1.append('Marking the source for ');
      var b1 = el('strong'); b1.textContent = o.name; l1.append(b1, ' in '); var b2 = el('strong'); b2.textContent = this.studyName; l1.append(b2, '.');
      var l2 = el('div', 'pv-mkban-s', 'Drag a box over the numbers, or select the text first and press Mark source. Click a mark of this outcome to remove it.');
      tx.append(l1, l2); var done = el('button', 'pv-mkban-done', 'Done'); done.type = 'button'; var self = this; done.onclick = function () { self.setMkMode(false); };
      this.ban.append(tx, done);
    }
    if (!this.mkPanel.hidden) this.renderMkPanel();
  };
  Viewer.prototype.setMkMode = function (on) {
    if (on && !this.curOut()) return;
    this.mkOn = !!on; this.updateMkUi(); window.__dcMkOn = this.mkOn;
    if (window.Shiny && Shiny.setInputValue) Shiny.setInputValue('dc_mkmode', { id: +this.id, on: this.mkOn, r: Math.random() }, { priority: 'event' });
  };
  Viewer.prototype.onMarkBtn = function () {
    var sel = window.getSelection(), has = sel && !sel.isCollapsed && this.scroll.contains(sel.anchorNode);
    if (has && this.curOut()) { this.markSelection(); return; }
    this.setMkMode(!this.mkOn);
  };
  Viewer.prototype.paintMkAll = function () { var self = this; if (!this.marking) return; this.pages.forEach(function (pg) { self.paintMk(pg); }); };
  Viewer.prototype.paintMk = function (pg) {
    var self = this; if (!this.marking) return;
    if (!pg.mkDiv) { pg.mkDiv = el('div', 'pv-mks'); pg.div.append(pg.mkDiv); pg.dragDiv = el('div', 'pv-mkdrag'); pg.div.append(pg.dragDiv); this.mkBindDrag(pg); }
    pg.mkDiv.innerHTML = '';
    this.mk.forEach(function (m) {
      if (m.p !== pg.n) return; var o = self.mkOuts[m.o]; if (!o) return; var q = m.r;
      var w = el('div', 'pv-mkw' + (m.o === self.mkCur ? ' mine' : '')); w.setAttribute('data-i', m.i);
      w.style.cssText = 'left:' + (q[0] * 100) + '%;top:' + (q[1] * 100) + '%;width:' + (q[2] * 100) + '%;height:' + (q[3] * 100) + '%;--mkc:' + o.c;
      var bx = el('div', 'pv-mkbox');
      var tg = el('span', 'pv-mktag'); tg.textContent = o.name; tg.style.background = o.c;
      w.append(bx, tg); pg.mkDiv.append(w);
    });
  };
  Viewer.prototype.mkBindDrag = function (pg) {
    var self = this, d = pg.dragDiv;
    d.addEventListener('mousedown', function (e) {
      if (e.button !== 0 || !(self.mkOn || self.capOn)) return; e.preventDefault();
      var rc = pg.div.getBoundingClientRect(), x0 = clamp(e.clientX - rc.left, 0, rc.width), y0 = clamp(e.clientY - rc.top, 0, rc.height), o = self.capOn ? null : self.curOut();
      var band = el('div', 'pv-mkband'); if (o) band.style.borderColor = o.c; d.append(band);
      function box(ev) { var x = clamp(ev.clientX - rc.left, 0, rc.width), y = clamp(ev.clientY - rc.top, 0, rc.height); return [Math.min(x, x0), Math.min(y, y0), Math.abs(x - x0), Math.abs(y - y0)]; }
      function mv(ev) { var b = box(ev); band.style.cssText = 'left:' + b[0] + 'px;top:' + b[1] + 'px;width:' + b[2] + 'px;height:' + b[3] + 'px;' + (o ? 'border-color:' + o.c : ''); }
      function up(ev) {
        document.removeEventListener('mousemove', mv); document.removeEventListener('mouseup', up); var b = box(ev); band.remove();
        if (self.capOn) { if (b[2] > 30 && b[3] > 30) self.capAt(pg, [b[0] / rc.width, b[1] / rc.height, b[2] / rc.width, b[3] / rc.height]); return; }
        if (b[2] > 6 && b[3] > 6) self.mkAddAt(pg, [b[0] / rc.width, b[1] / rc.height, b[2] / rc.width, b[3] / rc.height]);
        else self.mkClickAt(pg, x0 / rc.width, y0 / rc.height);
      }
      document.addEventListener('mousemove', mv); document.addEventListener('mouseup', up);
    });
  };
  // Capture a figure: the box is cut out of the page at high resolution and handed to figs.js (it stays in the browser)
  Viewer.prototype.setCapMode = function (on, ctx) {
    if (on && this.mkOn) this.setMkMode(false);
    this.capOn = !!on; if (on) this.capCtx = ctx || this.capCtx; this.root.classList.toggle('cap-on', this.capOn); this.updateMkUi();
  };
  Viewer.prototype.capAt = function (pg, q) {
    var self = this, ctx = this.capCtx; this.setCapMode(false); if (!ctx || !window.cfStore) return;
    var v1 = pg.page.getViewport({ scale: 1 }), want = Math.min(2600, Math.max(1400, q[2] * v1.width * 4)), sc = want / (q[2] * v1.width);
    var vp = pg.page.getViewport({ scale: sc, offsetX: -q[0] * v1.width * sc, offsetY: -q[1] * v1.height * sc });
    var c = document.createElement('canvas'); c.width = Math.max(10, Math.round(q[2] * v1.width * sc)); c.height = Math.max(10, Math.round(q[3] * v1.height * sc));
    var g = c.getContext('2d'); g.fillStyle = '#fff'; g.fillRect(0, 0, c.width, c.height);
    pg.page.render({ canvasContext: g, viewport: vp }).promise.then(function () {
      c.toBlob(function (b) { if (b) cfStore(b, ctx, 'pdf', pg.n); }, 'image/png');
    }, function () {});
  };
  Viewer.prototype.mkTextIn = function (pg, q) {
    if (!pg.text) return ''; var b = pg.div.getBoundingClientRect(), X0 = b.left + q[0] * b.width, Y0 = b.top + q[1] * b.height, X1 = X0 + q[2] * b.width, Y1 = Y0 + q[3] * b.height, out = [];
    Array.prototype.forEach.call(pg.text.querySelectorAll('span'), function (s) {
      if (!s.firstChild || s.firstChild.nodeType !== 3) return; var r = s.getBoundingClientRect(); if (r.width < 1) return;
      var ix = Math.min(r.right, X1) - Math.max(r.left, X0), iy = Math.min(r.bottom, Y1) - Math.max(r.top, Y0);
      if (ix > r.width * 0.4 && iy > r.height * 0.4) out.push(s.textContent.trim());
    });
    return out.join(' ').replace(/\s+/g, ' ').trim().slice(0, 160);
  };
  Viewer.prototype.mkAddAt = function (pg, q) { this.mkAdd({ p: pg.n, r: q.map(r5), t: this.mkTextIn(pg, q) }); };
  Viewer.prototype.mkClickAt = function (pg, x, y) {
    var hit = null, self = this;
    this.mk.forEach(function (m) { if (m.p !== pg.n || m.o !== self.mkCur) return; var q = m.r; if (x >= q[0] && x <= q[0] + q[2] && y >= q[1] && y <= q[1] + q[3] && (!hit || q[2] * q[3] < hit.r[2] * hit.r[3])) hit = m; });
    if (hit) this.mkRemove(hit.i);
  };
  Viewer.prototype.mkSend = function (op, m) { if (window.Shiny && Shiny.setInputValue) Shiny.setInputValue('dc_mk_set', { id: +this.id, op: op, mark: op === 'add' ? m : null, mid: m.i, r: Math.random() }, { priority: 'event' }); };
  Viewer.prototype.mkAdd = function (m, quiet) {
    var o = this.mkOuts[m.o || this.mkCur], self = this; if (!o) return;
    if (!m.i) { m.i = 'm' + Date.now().toString(36) + Math.random().toString(36).slice(2, 5); m.o = this.mkCur; }
    this.mk.push(m); this.paintMkAll(); this.updateMkUi(); this.mkSend('add', m);
    if (!quiet) this.mkToast('Saved for ' + o.name + ' · page ' + m.p, o.c, function () { self.mkRemove(m.i, true); });
  };
  Viewer.prototype.mkRemove = function (i, quiet) {
    var m = this.mk.filter(function (x) { return x.i === i; })[0], self = this; if (!m) return;
    this.mk = this.mk.filter(function (x) { return x.i !== i; }); this.paintMkAll(); this.updateMkUi(); this.mkSend('rm', m);
    var o = this.mkOuts[m.o];
    if (!quiet) this.mkToast('Removed the mark for ' + (o ? o.name : 'this outcome'), '#9FB2C5', function () { self.mkAdd(m, true); });
  };
  Viewer.prototype.mkToast = function (text, color, undo) {
    var t = this.mkToastEl, self = this; t.innerHTML = ''; t.hidden = false;
    var dot = el('span', 'pv-mktoast-dot'); dot.style.background = color; var tx = el('span'); tx.textContent = text;
    var u = el('button', 'pv-mktoast-undo', 'Undo'); u.type = 'button'; u.onclick = function () { t.hidden = true; undo(); };
    t.append(dot, tx, u); clearTimeout(this._tt); this._tt = setTimeout(function () { t.hidden = true; }, 7000);
  };
  Viewer.prototype.markSelection = function () {
    var sel = window.getSelection(); if (!sel || sel.isCollapsed || !sel.rangeCount || !this.curOut()) return;
    var range = sel.getRangeAt(0), rects = Array.prototype.slice.call(range.getClientRects()), by = {}, self = this;
    rects.forEach(function (r) {
      if (r.width < 1 || r.height < 1) return; var cx = r.left + r.width / 2, cy = r.top + r.height / 2;
      for (var i = 0; i < self.pages.length; i++) {
        var b = self.pages[i].div.getBoundingClientRect();
        if (cx >= b.left && cx <= b.right && cy >= b.top && cy <= b.bottom) {
          if (r.height > b.height * 0.08) return;
          var u = by[i + 1] = by[i + 1] || [1, 1, 0, 0];   // x0, y0, x1, y1 as shares of the page
          u[0] = Math.min(u[0], (r.left - b.left) / b.width); u[1] = Math.min(u[1], (r.top - b.top) / b.height);
          u[2] = Math.max(u[2], (r.right - b.left) / b.width); u[3] = Math.max(u[3], (r.bottom - b.top) / b.height); return;
        }
      }
    });
    var text = sel.toString().replace(/\s+/g, ' ').trim().slice(0, 160), any = false;
    Object.keys(by).forEach(function (p) { var u = by[p]; any = true; self.mkAdd({ p: +p, r: [r5(u[0]), r5(u[1]), r5(u[2] - u[0]), r5(u[3] - u[1])], t: text }); });
    if (any) sel.removeAllRanges(); else this.setMkMode(true);
  };
  Viewer.prototype.mkShow = function (i) {
    var m = this.mk.filter(function (x) { return x.i === i; })[0], pg = m && this.pages[m.p - 1]; if (!pg) return;
    this.scroll.scrollTop = Math.max(0, pg.div.offsetTop + m.r[1] * pg.div.offsetHeight - this.scroll.clientHeight / 3);
    var self = this; setTimeout(function () { var e = self.scroll.querySelector('.pv-mkw[data-i="' + i + '"]'); if (e) { e.classList.add('flash'); setTimeout(function () { e.classList.remove('flash'); }, 2000); } }, 120);
  };
  Viewer.prototype.mkTryShow = function () {
    var w = window.__dcShow; if (!this.marking || !w || String(w.id) !== String(this.id) || !this.pages.length || !this.mk.length) return;
    var l = this.mk.filter(function (m) { return m.o === w.oid; }).sort(function (a, b) { return a.p - b.p || a.r[1] - b.r[1]; });
    if (!l.length) return; window.__dcShow = null; this.mkShow(l[0].i);
  };
  Viewer.prototype.renderMkPanel = function () {
    var self = this, p = this.mkPanel; if (p.hidden) return; p.innerHTML = '';
    var h = el('div', 'pv-mkp-h'); h.append(el('strong', '', 'Marks in this PDF')); var x = el('button', 'pv-mkp-x', '×'); x.type = 'button'; x.setAttribute('aria-label', 'Close'); x.onclick = function () { p.hidden = true; }; h.append(x); p.append(h);
    var groups = {}; this.mk.forEach(function (m) { (groups[m.o] = groups[m.o] || []).push(m); });
    var ids = Object.keys(groups);
    if (!ids.length) p.append(el('div', 'pv-mkp-e', 'No marks yet. Press Mark source, then drag a box over the numbers.'));
    ids.forEach(function (oid) {
      var o = self.mkOuts[oid]; if (!o) return; var l = groups[oid], pgs = []; l.forEach(function (m) { if (pgs.indexOf(m.p) < 0) pgs.push(m.p); }); pgs.sort(function (a, b) { return a - b; });
      var row = el('div', 'pv-mkp-r'); var dot = el('span', 'pv-mkp-dot'); dot.style.background = o.c;
      var tx = el('div', 'pv-mkp-t'); var n = el('div', 'pv-mkp-n'); n.textContent = o.name; tx.append(n, el('div', 'pv-mkp-w', l.length + (l.length === 1 ? ' mark' : ' marks') + ' · page ' + pgs.join(', ')));
      var go = el('button', 'pv-mkp-go', 'Go to'); go.type = 'button';
      go.onclick = function () { p.hidden = true; if (+oid !== self.mkCur && window.Shiny && Shiny.setInputValue) Shiny.setInputValue('dc_pick_o', +oid, { priority: 'event' }); var f = l.slice().sort(function (a, b) { return a.p - b.p || a.r[1] - b.r[1]; })[0]; self.mkShow(f.i); };
      row.append(dot, tx, go); p.append(row);
    });
    p.append(el('div', 'pv-mkp-f', 'Marks are saved with the project, so they are still here next time.'));
    var hh = el('div', 'pv-mkp-h pv-mkp-hl'); hh.append(el('strong', '', 'Highlights (' + this.hl.length + ')')); p.append(hh);
    if (!this.hl.length) p.append(el('div', 'pv-mkp-e', 'No highlights yet. Select text in the article and press a color.'));
    this.hl.slice().sort(function (a, b) { return a.p - b.p || a.r[0][1] - b.r[0][1]; }).forEach(function (h) {
      var row = el('div', 'pv-item'); var dot = el('span', 'pv-dot'); dot.style.background = COLORS[h.c] || h.c;
      var tx = el('button', 'pv-itxt'); tx.type = 'button'; tx.textContent = h.t || '(no text)'; tx.title = 'Go to this highlight';
      var pn = el('span', 'pv-ip', 'p. ' + h.p); var del = el('button', 'pv-del', '×'); del.type = 'button'; del.title = 'Remove this highlight'; del.setAttribute('aria-label', 'Remove this highlight');
      tx.onclick = function () { var pg = self.pages[h.p - 1]; if (pg) { p.hidden = true; self.scroll.scrollTop = pg.div.offsetTop + h.r[0][1] * pg.div.offsetHeight - 80; } };
      del.onclick = function () { self.remove(h.i); };
      row.append(dot, tx, pn, del); p.append(row);
    });
  };

  Viewer.prototype.destroy = function () { try { if (this._esc) document.removeEventListener('keydown', this._esc); if (this.ro) this.ro.disconnect(); if (this.io) this.io.disconnect(); if (this.doc) this.doc.destroy(); } catch (e) {} };

  // ---- mounting
  function mount(root) {
    if (root.__pv) return; root.setAttribute('data-mounted', '1');
    var id = root.getAttribute('data-id');
    if (window.__pvHL && window.__pvHL[id] != null) root.setAttribute('data-hl', window.__pvHL[id]);
    root.__pv = new Viewer(root);
  }
  function scan() {
    document.querySelectorAll('.ponderis-pdf:not([data-mounted])').forEach(mount);
    viewers = viewers.filter(function (v) { if (v.root.isConnected) return true; v.destroy(); return false; });
  }
  new MutationObserver(scan).observe(document.documentElement, { childList: true, subtree: true });
  document.addEventListener('DOMContentLoaded', scan);
  scan();
  // jump to a page of the reader inside `scope` (used by the source chips of the Evidence cards)
  window.pvGoto = function (scope, page) {
    var root = document.querySelector(scope + ' .ponderis-pdf'); if (!root || !root.__pv) return;
    var pg = root.__pv.pages[page - 1]; if (pg) root.__pv.scroll.scrollTop = pg.div.offsetTop - 8;
  };
  // the AI reader: set the coloured passages and the one to check; page buttons of the Full text toolbar
  window.pvMarks = function (scope, marks, focus, page) {
    var root = document.querySelector(scope + ' .ponderis-pdf'); if (!root) return; root.setAttribute('data-marks', JSON.stringify(marks || []));
    if (!root.__pv) return; root.__pv.setMarks(marks, focus); if (page) root.__pv.goto(page);
  };
  window.pvFocus = function (scope, key, page) { var root = document.querySelector(scope + ' .ponderis-pdf'); if (root && root.__pv) root.__pv.focusMark(key, page); };
  window.pvPage = function (scope, d) { var root = document.querySelector(scope + ' .ponderis-pdf'); if (!root || !root.__pv) return; var v = root.__pv, n = parseInt(v.pIn.value, 10) || 1; v.goto(n + d); };
  function reg() { if (reg.done || !window.Shiny) return; reg.done = true; Shiny.addCustomMessageHandler('pv_reset', function (m) { window.__pvHL = {}; });
    Shiny.addCustomMessageHandler('dc_mk', function (m) { window.__dcMk = m; viewers.forEach(function (v) { if (v.marking && String(v.id) === String(m.id)) v.applyMk(m); }); });
    Shiny.addCustomMessageHandler('dc_mk_show', function (m) { window.__dcShow = m; viewers.forEach(function (v) { v.mkTryShow && v.mkTryShow(); }); }); }
  window.pvMkMode = function (scope, on) { var root = document.querySelector(scope + ' .ponderis-pdf'); if (root && root.__pv && root.__pv.marking) root.__pv.setMkMode(on); };
  window.pvCapture = function (scope, on, ctx) { var root = document.querySelector(scope + ' .ponderis-pdf'); if (root && root.__pv && root.__pv.marking) root.__pv.setCapMode(on, ctx); };
  window.pvMkShow = function (scope, id) { var root = document.querySelector(scope + ' .ponderis-pdf'); if (root && root.__pv && root.__pv.marking) root.__pv.mkShow(id); };
  if (window.jQuery) jQuery(document).on('shiny:connected', reg);
  reg();
})();
