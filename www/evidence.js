// Evidence: switching tabs from the server, dragging the table sideways, choosing the columns.
(function () {
  function reg() {
    if (reg.done || !window.Shiny) return; reg.done = true;
    Shiny.addCustomMessageHandler('ev_tab', function (v) {
      var a = document.querySelector('#ev_tabs a[data-value="' + v + '"]'); if (a) a.click();
    });
  }
  if (window.jQuery) jQuery(document).on('shiny:connected', reg); reg();

  // drag the table: press on it and move; a click without moving still opens the row
  var drag = null;
  document.addEventListener('mousedown', function (e) {
    var sc = e.target.closest && e.target.closest('.ev-scroll'); if (!sc || e.button !== 0) return;
    if (e.target.closest('button, a, input, select, textarea')) return;
    drag = { sc: sc, x: e.clientX, left: sc.scrollLeft, moved: false }; sc.classList.add('grab');
  });
  document.addEventListener('mousemove', function (e) {
    if (!drag) return; var dx = e.clientX - drag.x;
    if (Math.abs(dx) > 4) drag.moved = true;
    if (drag.moved) { drag.sc.scrollLeft = drag.left - dx; e.preventDefault(); }
  });
  document.addEventListener('mouseup', function () { if (drag) { drag.sc.classList.remove('grab'); if (drag.moved) { var s = drag.sc; s.__noclick = true; setTimeout(function () { s.__noclick = false; }, 0); } drag = null; } });
  document.addEventListener('click', function (e) { var sc = e.target.closest && e.target.closest('.ev-scroll'); if (sc && sc.__noclick) { e.stopPropagation(); e.preventDefault(); } }, true);

  // columns the person hides (remembered in this browser)
  var KEY = 'ponderis_ev_cols';
  function hidden() { try { return JSON.parse(localStorage.getItem(KEY) || '[]'); } catch (e) { return []; } }
  function save(a) { try { localStorage.setItem(KEY, JSON.stringify(a)); } catch (e) {} }
  function apply() {
    var h = hidden(), st = document.getElementById('ev-colstyle');
    if (!st) { st = document.createElement('style'); st.id = 'ev-colstyle'; document.head.appendChild(st); }
    st.textContent = h.map(function (k) { return '.ev-tbl .k-' + k + '{display:none}'; }).join('');
    document.querySelectorAll('.ev-colchk').forEach(function (c) { c.checked = h.indexOf(c.getAttribute('data-col')) < 0; });
  }
  document.addEventListener('change', function (e) {
    var c = e.target.closest && e.target.closest('.ev-colchk'); if (!c) return;
    var k = c.getAttribute('data-col'), h = hidden().filter(function (x) { return x !== k; }); if (!c.checked) h.push(k); save(h); apply();
  });
  if (window.jQuery) jQuery(document).on('shiny:value', function () { setTimeout(apply, 30); });
  apply();
})();

// Evidence: the tabs at the top drive the (hidden) tab bar; the chat opens as a drawer from the right, in any step
(function () {
  function root() { return document.querySelector('.review.ev'); }
  document.addEventListener('click', function (e) {
    var t = e.target.closest && e.target.closest('.ev-nav .ev-tb'); if (t) {
      var a = document.querySelector('#ev_tabs a[data-value="' + t.getAttribute('data-tab') + '"]'); if (a) a.click(); return;
    }
    var c = e.target.closest && e.target.closest('[data-evchat]'); if (c) {
      var r = root(); if (r) r.classList.toggle('ev-chat-open', c.getAttribute('data-evchat') === '1');
    }
  });
  document.addEventListener('keydown', function (e) { if (e.key === 'Escape') { var r = root(); if (r) r.classList.remove('ev-chat-open'); } });
})();

// Study card: the passages the AI quoted are drawn on the PDF; a chip jumps to its passage
(function () {
  var cur = { marks: [], eid: 0 }, hidden = false, timer = null;
  function viewer() { var r = document.querySelector('.ev-left .ponderis-pdf'); return r && r.__pv ? r.__pv : null; }
  function apply() {
    var v = viewer(); if (!v) return false;
    v.setMarks(hidden ? [] : cur.marks, null); v.__evEid = cur.eid; v.__evSig = JSON.stringify(cur.marks) + hidden; return true;
  }
  function wait() { if (timer) clearInterval(timer); var n = 0; timer = setInterval(function () { var v = viewer(); n++;
    if (v && v.pages && v.pages.length && v.__evSig !== JSON.stringify(cur.marks) + hidden) apply(); if (n > 40) { clearInterval(timer); timer = null; } }, 400); }
  function reg() {
    if (reg.done || !window.Shiny) return; reg.done = true;
    Shiny.addCustomMessageHandler('ev_marks', function (m) { cur = { marks: m.marks || [], eid: m.eid }; apply(); wait(); });
  }
  if (window.jQuery) jQuery(document).on('shiny:connected', reg); reg();
  window.evFocus = function (key, page) {
    var v = viewer(); if (!v) return; if (hidden) { hidden = false; apply(); var b = document.getElementById('ev_mk_tgl'); if (b) b.textContent = 'Hide marks'; }
    v.focusMark(key, page);
  };
  window.evToggleMarks = function () { hidden = !hidden; apply(); var b = document.getElementById('ev_mk_tgl'); if (b) b.textContent = hidden ? 'Show marks' : 'Hide marks'; };
})();

// Studies table: colour a cell and leave a post-it on it. The page updates at once; the app stores it (ev_cell).
(function () {
  var COLORS = ['yellow', 'green', 'pink', 'blue', 'orange'], tb = null, pal = null, pit = null, hoverTd = null;
  function mk(tag, cls, html) { var e = document.createElement(tag); if (cls) e.className = cls; if (html != null) e.innerHTML = html; return e; }
  function esc(t) { return String(t || '').replace(/[&<>"]/g, function (c) { return { '&': '&amp;', '<': '&lt;', '>': '&gt;', '"': '&quot;' }[c]; }); }
  function cellOf(el) { return el && el.closest ? el.closest('td.ev-cell') : null; }
  function find(eid, col) { return document.querySelector('td.ev-cell[data-eid="' + eid + '"][data-col="' + col + '"]'); }
  function state(td) { return { eid: +td.getAttribute('data-eid'), col: td.getAttribute('data-col'), color: td.getAttribute('data-color') || '', note: td.getAttribute('data-note') || '', by: td.getAttribute('data-by') || '', time: td.getAttribute('data-time') || '' }; }
  function apply(eid, col, color, note, send) {
    var td = find(eid, col);
    if (td) {
      COLORS.forEach(function (c) { td.classList.remove('hl-' + c); }); if (color) td.classList.add('hl-' + color);
      td.setAttribute('data-color', color || ''); var old = td.getAttribute('data-note') || '';
      td.setAttribute('data-note', note || ''); if (note !== old) { td.setAttribute('data-by', note ? 'You' : ''); td.setAttribute('data-time', note ? 'just now' : ''); }
      var pi = td.querySelector('.ev-pi'); if (note && !pi) { pi = mk('i', 'ev-pi'); td.appendChild(pi); } if (pi) { if (note) pi.title = note; else pi.remove(); }
    }
    if (send !== false && window.Shiny) Shiny.setInputValue('ev_cell', { eid: eid, col: col, color: color || '', note: note || '', r: Math.random() }, { priority: 'event' });
  }
  function closeAll(save) { if (pal) { pal.remove(); pal = null; } if (pit) { if (save !== false) savePit(); pit.el.remove(); pit = null; } }
  function place(box, td, w, h) {
    var r = td.getBoundingClientRect(), x = Math.min(window.innerWidth - w - 12, Math.max(8, r.left + 8)), y = r.bottom + 6; if (y + h > window.innerHeight - 8) y = Math.max(8, r.top - h - 6);
    box.style.left = x + 'px'; box.style.top = y + 'px';
  }
  function tools(td) {
    if (!tb) { tb = mk('div', 'ev-ct'); tb.innerHTML = '<button type="button" data-a="color" title="Color this cell">&#127912;</button><button type="button" data-a="note" title="Leave a note on this cell">&#128221;</button>'; document.body.appendChild(tb); }
    var r = td.getBoundingClientRect(); tb.style.left = Math.max(4, r.right - 62) + 'px'; tb.style.top = (r.bottom - 30) + 'px'; tb.style.display = 'flex'; tb.__td = td;
  }
  function hideTools() { if (tb) tb.style.display = 'none'; }
  function palette(td) {
    closeAll(); var s = state(td); pal = mk('div', 'ev-pal');
    COLORS.forEach(function (c) { var b = mk('button', 'ev-sw sw-' + c + (s.color === c ? ' on' : '')); b.type = 'button'; b.setAttribute('data-c', c); b.title = c; pal.appendChild(b); });
    var x = mk('button', 'ev-sw sw-none', '&times;'); x.type = 'button'; x.setAttribute('data-c', ''); x.title = 'Remove the color'; pal.appendChild(x);
    pal.__td = td; document.body.appendChild(pal); place(pal, td, 190, 44);
  }
  function openPit(td) {
    closeAll(); var s = state(td), el = mk('div', 'ev-postit');
    var label = td.getAttribute('data-label') || '', row = td.closest('tr'), nm = row ? (row.querySelector('.ev-name b') || {}).textContent || '' : '';
    el.innerHTML = '<div class="pt-h"><span><b>' + esc(nm) + '</b> · ' + esc(label) + '</span><button type="button" class="pt-x" title="Close">&times;</button></div>' +
      '<textarea class="pt-t" rows="5" placeholder="Your insight about this cell…">' + esc(s.note) + '</textarea>' +
      '<div class="pt-f"><span class="pt-by">' + (s.note ? esc(s.by) + (s.time ? ' · ' + esc(s.time) : '') : '') + '</span><span><button type="button" class="pt-del"' + (s.note ? '' : ' hidden') + '>Delete</button><button type="button" class="pt-ok">Save</button></span></div>';
    document.body.appendChild(el); place(el, td, 280, 210); pit = { el: el, eid: s.eid, col: s.col, orig: s.note };
    var t = el.querySelector('.pt-t'); t.focus(); t.setSelectionRange(t.value.length, t.value.length);
  }
  function savePit() { if (!pit) return; var v = pit.el.querySelector('.pt-t').value.trim(); if (v === pit.orig) return; var td = find(pit.eid, pit.col); apply(pit.eid, pit.col, td ? td.getAttribute('data-color') || '' : '', v); }

  document.addEventListener('mouseover', function (e) {
    if (e.target.closest && e.target.closest('.ev-ct')) return;
    var td = cellOf(e.target); if (td && td !== hoverTd) { hoverTd = td; tools(td); } else if (!td) { hoverTd = null; hideTools(); }
  });
  var mx = 0, my = 0, st = null;
  document.addEventListener('mousemove', function (e) { mx = e.clientX; my = e.clientY; }, true);
  var sc = function () { hideTools(); hoverTd = null; if (pal) { pal.remove(); pal = null; }
    clearTimeout(st); st = setTimeout(function () { var td = cellOf(document.elementFromPoint(mx, my)); if (td && !pit) { hoverTd = td; tools(td); } }, 160); };
  window.addEventListener('scroll', sc, true);
  document.addEventListener('click', function (e) {
    var t = e.target;
    var b = t.closest && t.closest('.ev-ct button'); if (b && tb && tb.__td) { e.stopPropagation(); e.preventDefault(); var td = tb.__td; if (b.getAttribute('data-a') === 'color') palette(td); else openPit(td); return; }
    var sw = t.closest && t.closest('.ev-pal .ev-sw'); if (sw) { e.stopPropagation(); var td2 = pal.__td, s = state(td2); apply(s.eid, s.col, sw.getAttribute('data-c'), s.note); closeAll(); return; }
    var pi = t.closest && t.closest('.ev-pi'); if (pi) { e.stopPropagation(); e.preventDefault(); openPit(cellOf(pi)); return; }
    if (t.closest && t.closest('.ev-postit')) {
      if (t.closest('.pt-x') || t.closest('.pt-ok')) { closeAll(); }
      else if (t.closest('.pt-del')) { var p = pit; pit.el.querySelector('.pt-t').value = ''; closeAll(); apply(p.eid, p.col, (find(p.eid, p.col) || { getAttribute: function () { return ''; } }).getAttribute('data-color') || '', ''); }
      return;
    }
    if (pit || pal) { closeAll(); }
  }, true);
  document.addEventListener('keydown', function (e) { if (e.key === 'Escape' && (pit || pal)) closeAll(); });
})();
