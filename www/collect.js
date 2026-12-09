/* Data collection: one-click conversion. The person picks how the paper reports a group
   (median and IQR, median and range...) and types the numbers; R converts and the table is filled. */
(function () {
  var timers = {};
  function block(el) { return el.closest ? el.closest('.dc-gblock') : null; }
  function collect(b) {
    var v = {};
    b.querySelectorAll('.dc-raw input[data-r]').forEach(function (i) { v[i.getAttribute('data-r')] = i.value.trim(); });
    var n = b.querySelector('.dc-n'); v.n = n ? n.value.trim() : '';
    return v;
  }
  function send(b) {
    if (!window.Shiny || !Shiny.setInputValue) return;
    Shiny.setInputValue('dc_raw', {
      id: +b.getAttribute('data-id'), oid: +b.getAttribute('data-oid'), g: +b.getAttribute('data-g'),
      kind: b.getAttribute('data-kind'), v: collect(b), t: Date.now()
    }, { priority: 'event' });
  }
  function later(b) {
    var key = b.getAttribute('data-g');
    clearTimeout(timers[key]);
    timers[key] = setTimeout(function () { send(b); }, 450);
  }
  function setKind(b, k) {
    b.setAttribute('data-kind', k);
    b.querySelectorAll('.dc-kind').forEach(function (x) { x.classList.toggle('on', x.getAttribute('data-k') === k); });
    b.querySelectorAll('.dc-res').forEach(function (i) { if (k === 'meansd') i.removeAttribute('readonly'); else i.setAttribute('readonly', ''); });
  }
  document.addEventListener('click', function (e) {
    var btn = e.target.closest && e.target.closest('.dc-kind'); if (!btn) return;
    var b = block(btn); if (!b) return;
    setKind(b, btn.getAttribute('data-k'));
    var note = b.querySelector('.dc-cvnote'); if (note) note.textContent = '';
    send(b);
  });
  document.addEventListener('input', function (e) {
    var t = e.target, b = block(t); if (!b) return;
    if (t.matches('.dc-raw input') || (t.matches('.dc-n') && b.getAttribute('data-kind') !== 'meansd')) later(b);
  });
  function onConv(m) {
    var b = document.querySelector('.dc-gblock[data-g="' + m.g + '"][data-id="' + m.id + '"][data-oid="' + m.oid + '"]');
    if (!b) return;
    var r = b.querySelectorAll('.dc-res');
    if (r.length > 1) { r[0].value = m.ok ? m.mean : ''; r[1].value = m.ok ? m.sd : ''; }
    var note = b.querySelector('.dc-cvnote');
    if (note) { note.textContent = m.note || ''; note.className = 'dc-cvnote' + (m.ok ? ' ok' : ''); }
  }
  // Choosing another study (chip or table row) or another outcome is sent on mouse-down, not on mouse-up.
  // Typing a number and then clicking one of them makes the field lose focus, the number is saved, and that save
  // redraws the chips and the table between mouse-down and mouse-up. The redraw swallowed the click, so the form
  // stayed on the old study with its numbers. The form is also dimmed at once, so numbers of the old study can never
  // be edited while the form of the new one is on its way.
  var picked = null;
  document.addEventListener('mousedown', function (e) {
    if (e.button !== 0 || e.ctrlKey || e.metaKey || e.shiftKey || e.altKey) return;
    var t = e.target; if (!t || !t.closest) return;
    var btn = t.closest('button'), el = null;
    if (btn) { if (btn.classList.contains('dc-sc') || btn.classList.contains('dc-oc')) el = btn; }
    else el = t.closest('.dc-tbl tbody tr');
    if (!el || typeof el.onclick !== 'function') return;
    el.onclick.call(el, e);
    picked = el; setTimeout(function () { picked = null; }, 1200);
    if (!(el.classList.contains('on') || el.classList.contains('cur') || el.classList.contains('add'))) {
      var f = document.querySelector('.dc-form');
      if (f) { f.classList.add('dc-switching'); setTimeout(function () { f.classList.remove('dc-switching'); }, 4000); }
    }
  }, true);
  document.addEventListener('click', function (e) {
    if (!picked) return;
    var el = picked; picked = null;
    if (el.contains(e.target)) { e.stopImmediatePropagation(); e.preventDefault(); }
  }, true);
  function register() { if (register.done) return; register.done = true; Shiny.addCustomMessageHandler('dc_conv', onConv); }
  $(document).on('shiny:connected', register);
  if (window.Shiny && Shiny.addCustomMessageHandler) register();
})();
