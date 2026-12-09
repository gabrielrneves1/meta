/* Figures of survival curves collected in Data collection.
   The image stays in this browser (IndexedDB). Only its details and, later, the digitized points are saved in the project.
   Data collection captures or receives the image; Analysis > Digitize opens it from here. */
(function () {
  'use strict';
  var DB = 'ponderis_figs', ST = 'img', db = null, cache = {};

  function open() {
    return new Promise(function (ok, no) {
      if (db) return ok(db);
      if (!window.indexedDB) return no(new Error('no indexedDB'));
      var rq = indexedDB.open(DB, 1);
      rq.onupgradeneeded = function () { rq.result.createObjectStore(ST, { keyPath: 'key' }); };
      rq.onsuccess = function () { db = rq.result; ok(db); };
      rq.onerror = function () { no(rq.error); };
    });
  }
  function tx(mode, fn) {
    return open().then(function (d) {
      return new Promise(function (ok, no) {
        var t = d.transaction(ST, mode), r = fn(t.objectStore(ST));
        t.oncomplete = function () { ok(r && r.result); }; t.onerror = function () { no(t.error); };
      });
    });
  }
  var F = window.PFigs = {
    put: function (key, blob) { cache[key] = { blob: blob, url: URL.createObjectURL(blob) }; return tx('readwrite', function (s) { return s.put({ key: key, blob: blob }); }).catch(function () {}); },
    get: function (key) {
      if (cache[key]) return Promise.resolve(cache[key].blob);
      return tx('readonly', function (s) { return s.get(key); }).then(function (r) {
        if (r && r.blob) { cache[key] = { blob: r.blob, url: URL.createObjectURL(r.blob) }; return r.blob; } return null;
      }).catch(function () { return null; });
    },
    url: function (key) { return F.get(key).then(function (b) { return b ? cache[key].url : null; }); },
    del: function (key) { if (cache[key]) { try { URL.revokeObjectURL(cache[key].url); } catch (e) {} delete cache[key]; } return tx('readwrite', function (s) { return s.delete(key); }).catch(function () {}); }
  };
  function newKey() { return 'f' + Date.now().toString(36) + Math.random().toString(36).slice(2, 6); }
  function send(name, v) { if (window.Shiny && Shiny.setInputValue) Shiny.setInputValue(name, v, { priority: 'event' }); }

  // thumbnails: every <img data-fkey> gets its picture; a missing picture marks the card
  function paint(root) {
    (root || document).querySelectorAll('img[data-fkey]:not([data-done])').forEach(function (im) {
      im.setAttribute('data-done', '1');
      var key = im.getAttribute('data-fkey'), card = im.closest('[data-fcard]');
      F.url(key).then(function (u) {
        if (u) { im.src = u; im.style.visibility = 'visible'; if (card) card.classList.remove('noimg'); }
        else if (card) card.classList.add('noimg');
      });
    });
  }
  new MutationObserver(function () { paint(); }).observe(document.documentElement, { childList: true, subtree: true });
  document.addEventListener('DOMContentLoaded', function () { paint(); });

  // a captured, pasted or uploaded image: keep it here and tell the app
  window.cfStore = function (blob, ctx, src, page) {
    var key = newKey(), im = new Image(), u = URL.createObjectURL(blob);
    im.onload = function () {
      URL.revokeObjectURL(u);
      F.put(key, blob).then(function () { send('cf_add', { co: ctx.co, sid: ctx.sid, fk: ctx.fk || '', nw: !!ctx.nw, key: key, src: src, pg: page || 0, w: im.width, h: im.height, r: Math.random() }); });
    };
    im.onerror = function () { URL.revokeObjectURL(u); toast('That file could not be read as an image. Use PNG, JPG or a screenshot.'); };
    im.src = u;
  };
  function slot() { return document.querySelector('.cf-slot[data-co]'); }
  function ctxOf(s) { return { co: s.getAttribute('data-co'), sid: parseInt(s.getAttribute('data-sid'), 10), fk: s.getAttribute('data-fk') || '', nw: s.getAttribute('data-nw') === '1' }; }
  function toast(t) { if (window.Shiny) Shiny.setInputValue('cf_msg', { t: t, r: Math.random() }, { priority: 'event' }); }

  // paste (Ctrl/Cmd + V) while a figure slot is on the page
  document.addEventListener('paste', function (e) {
    var s = slot(); if (!s) return;
    var tg = e.target, tag = tg && tg.tagName; if (tag === 'INPUT' || tag === 'TEXTAREA') return;
    var items = (e.clipboardData || {}).items || [];
    for (var i = 0; i < items.length; i++) if (items[i].type.indexOf('image') === 0) {
      var f = items[i].getAsFile(); if (f) { cfStore(f, ctxOf(s), 'paste', 0); e.preventDefault(); e.stopImmediatePropagation(); } return;
    }
  }, true);
  // a file chosen with the button: the input is made here (outside the page) so that Shiny never uploads the image
  window.cfPick = function () {
    var s = slot(); if (!s) return; var c = ctxOf(s), i = document.createElement('input'); i.type = 'file'; i.accept = 'image/*';
    i.onchange = function () { var f = i.files && i.files[0]; if (f) cfStore(f, c, 'upload', 0); };
    i.click();
  };
  ['dragover', 'drop'].forEach(function (ev) {
    document.addEventListener(ev, function (e) {
      var z = e.target.closest && e.target.closest('.cf-slot'); if (!z) return; e.preventDefault();
      if (ev === 'drop' && e.dataTransfer.files.length) cfStore(e.dataTransfer.files[0], ctxOf(slot()), 'upload', 0);
    });
  });

  // look at the picture, large
  window.cfLook = function (key) {
    F.url(key).then(function (u) {
      if (!u) return;
      var o = document.createElement('div'); o.className = 'cf-look'; o.tabIndex = -1;
      o.innerHTML = '<div class="cf-look-in"><button type="button" class="cf-look-x" aria-label="Close">×</button><img alt="Captured figure"></div>';
      o.querySelector('img').src = u;
      o.addEventListener('click', function (e) { if (e.target === o || e.target.className === 'cf-look-x') o.remove(); });
      document.addEventListener('keydown', function esc(e) { if (e.key === 'Escape') { o.remove(); document.removeEventListener('keydown', esc); } });
      document.body.append(o); o.focus();
    });
  };

  // Analysis > Digitize: open a collected figure in the digitizer
  window.cfOpenInDigitizer = function (key, label) {
    return F.get(key).then(function (b) { if (b && window.KMDigitizer && KMDigitizer.loadBlob) { KMDigitizer.loadBlob(b, label || 'figure'); return true; } return false; });
  };

  function reg() {
    if (reg.done || !window.Shiny || !Shiny.addCustomMessageHandler) return; reg.done = true;
    Shiny.addCustomMessageHandler('cf_img_del', function (m) { (m.keys || []).forEach(function (k) { F.del(k); }); });
    // fill the fields of the digitizer for one arm of a collected figure
    Shiny.addCustomMessageHandler('cf_open', function (m) {
      var set = function (id, v) { var e = document.getElementById(id); if (e) { e.value = v == null ? '' : v; e.dispatchEvent(new Event('input', { bubbles: true })); } };
      var go = function (ok) {
        if (window.digSetStudy) digSetStudy(m.study); if (window.digSetOutcome) digSetOutcome(m.outcome); if (window.digSetRole) digSetRole(m.role); set('dig_arm', m.arm); set('dig_n', m.n); set('dig_ev', m.ev); set('dig_tt', m.tt); set('dig_nr', m.nr);
        set('dig_hr', m.hr); set('dig_hrlo', m.lo); set('dig_hrhi', m.hi);
        var st = document.getElementById('dig_status');
        if (st) { st.className = 'dig-status' + (ok ? ' ok' : ''); st.textContent = ok ? 'Figure loaded from Data collection (' + (m.label || '') + '). Next: calibrate the axes, then trace ' + m.arm + '.' : 'The image of this figure is not in this browser. Choose the image file in Figure (Another figure), or capture it again in Data collection.'; }
      };
      if (m.load === false || !m.key) { go(true); return; }
      cfOpenInDigitizer(m.key, m.label).then(function (ok) { go(ok); });
    });
  }
  if (window.jQuery) jQuery(document).on('shiny:connected', reg);
  reg();
})();
