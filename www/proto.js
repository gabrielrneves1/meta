// Protocol (step 1): draws the form from the spec sent by the server (R/proto_helpers.R) and sends each change back.
// The PICOT fields are the PICOT of Screening: typing here changes it there.
(function () {
  var P = { spec: null, item: null, q: {}, sug: {}, timers: {} };
  function esc(s) { return String(s == null ? '' : s).replace(/[&<>"']/g, function (c) { return { '&': '&amp;', '<': '&lt;', '>': '&gt;', '"': '&quot;', "'": '&#39;' }[c]; }); }
  function send(k, v, now) {
    clearTimeout(P.timers[k]);
    var go = function () { Shiny.setInputValue('proto_set', { k: k, v: v, r: Math.random() }, { priority: 'event' }); };
    if (now) go(); else P.timers[k] = setTimeout(go, 600);
  }
  function val(k) {
    if (k.indexOf('q.') === 0) return P.q[k.slice(2)] || '';
    if (k.indexOf('rows.') === 0) return (P.item.rows || {})[k.slice(5)] || [];
    return (P.item.f || {})[k.slice(2)];
  }
  function setLocal(k, v) {
    if (k.indexOf('q.') === 0) P.q[k.slice(2)] = v;
    else if (k.indexOf('rows.') === 0) { P.item.rows = P.item.rows || {}; P.item.rows[k.slice(5)] = v; }
    else { P.item.f = P.item.f || {}; P.item.f[k.slice(2)] = v; }
  }
  function keyOf(f) { return (f.type === 'picot' ? 'q.' : f.type === 'rows' ? 'rows.' : 'f.') + f.k; }
  function filled(f) {
    var v = val(keyOf(f));
    if (f.type === 'rows') return (v || []).some(function (r) { return Object.keys(r).some(function (c) { return String(r[c] || '').trim(); }); });
    if (f.type === 'stage') return v && Object.keys(v).length > 0;
    if (f.type === 'checks') return (v || []).length > 0;
    if (f.type === 'yesno') return v === true || v === false;
    return String(v == null ? '' : v).trim().length > 0;
  }
  function arr(v) { return Array.isArray(v) ? v : (v == null || v === '' ? [] : [v]); }

  function fieldHtml(f) {
    var k = keyOf(f), v = val(k), id = 'pr_' + f.k, h = '';
    var tag = (f.pros ? '<span class="pr-pros" title="Field ' + f.pros + ' of the PROSPERO form">PROSPERO ' + f.pros + (f.req ? ' *' : '') + '</span>' : (f.req ? '<span class="pr-pros">required</span>' : '')) +
      (f.type === 'picot' ? '<span class="pr-shared" title="The same field as the PICOT of Screening">Shared with Screening</span>' : '');
    var lab = '<label class="pr-lab" for="' + id + '">' + esc(f.label) + tag + '</label>';
    var help = f.help ? '<div class="pr-help">' + esc(f.help) + '</div>' : '';
    if (f.type === 'text' || f.type === 'picot') h = lab + '<input type="text" id="' + id + '" data-k="' + k + '" value="' + esc(v) + '" placeholder="' + esc(f.ph || '') + '">';
    else if (f.type === 'date') h = lab + '<input type="date" id="' + id + '" data-k="' + k + '" value="' + esc(v) + '">';
    else if (f.type === 'area') h = lab + '<textarea id="' + id + '" rows="3" data-k="' + k + '">' + esc(v) + '</textarea>';
    else if (f.type === 'select') h = lab + '<select id="' + id + '" data-k="' + k + '"><option value=""></option>' + f.opts.map(function (o) { return '<option value="' + esc(o.v) + '"' + (o.v === v ? ' selected' : '') + '>' + esc(o.l) + '</option>'; }).join('') + '</select>';
    else if (f.type === 'yesno') h = '<label class="pr-yn"><input type="checkbox" data-k="' + k + '"' + (v === true ? ' checked' : '') + '> <b>' + esc(f.label) + '</b>' + tag + '</label>';
    else if (f.type === 'checks') { var cur = arr(v); h = '<div class="pr-lab">' + esc(f.label) + tag + '</div><div class="pr-checks" data-k="' + k + '">' + f.opts.map(function (o) { return '<label><input type="checkbox" value="' + esc(o.v) + '"' + (cur.indexOf(o.v) >= 0 ? ' checked' : '') + '> ' + esc(o.l) + '</label>'; }).join('') + '</div>'; }
    else if (f.type === 'rows') {
      var rows = arr(v);
      h = '<div class="pr-lab">' + esc(f.label) + tag + '</div><table class="pr-rows" data-k="' + k + '"><thead><tr>' + f.cols.map(function (c) { return '<th>' + esc(c.label) + '</th>'; }).join('') + '<th></th></tr></thead><tbody>' +
        rows.map(function (r) { return rowHtml(f, r); }).join('') + '</tbody></table><button type="button" class="pr-add" data-addrow="' + k + '">+ Add a row</button>';
    } else if (f.type === 'stage') {
      var st = v || {};
      h = '<div class="pr-lab">' + esc(f.label) + tag + '</div><table class="pr-stage" data-k="' + k + '"><thead><tr><th>Stage</th><th>Started</th><th>Completed</th></tr></thead><tbody>' +
        P.spec.stages.map(function (s, i) { var z = st[String(i + 1)] || {}; return '<tr><td>' + esc(s) + '</td><td><input type="checkbox" data-st="' + (i + 1) + '" data-w="s"' + (z.s ? ' checked' : '') + ' aria-label="' + esc(s) + ', started"></td><td><input type="checkbox" data-st="' + (i + 1) + '" data-w="c"' + (z.c ? ' checked' : '') + ' aria-label="' + esc(s) + ', completed"></td></tr>'; }).join('') + '</tbody></table>';
    }
    var show = f.show ? ' data-show="' + esc(f.show) + '"' : '';
    return '<div class="pr-f pr-' + f.type + '" data-field="' + k + '"' + show + '>' + h + help + sugHtml(k, f) + '</div>';
  }
  function rowHtml(f, r) {
    return '<tr>' + f.cols.map(function (c) { return '<td><input type="text" data-col="' + c.k + '" value="' + esc((r || {})[c.k]) + '" aria-label="' + esc(c.label) + '"></td>'; }).join('') + '<td><button type="button" class="pr-x" title="Remove this row" aria-label="Remove this row">&times;</button></td></tr>';
  }
  function sugHtml(k, f) {
    var s = P.sug[k]; if (s == null) return '';
    var body = Array.isArray(s) ? '<ul>' + s.map(function (r) { return '<li>' + esc(Object.keys(r).map(function (c) { return r[c]; }).filter(Boolean).join(' · ')) + '</li>'; }).join('') + '</ul>' : '<p>' + esc(s) + '</p>';
    return '<div class="pr-sug" data-sug="' + k + '"><div class="pr-sug-h">✦ Draft from the AI' + (Array.isArray(s) ? ' (' + s.length + (s.length === 1 ? ' row' : ' rows') + ', added after yours)' : '') + '</div>' + body +
      '<div class="pr-sug-b"><button type="button" class="sq-ghost" data-sugdo="accept">Accept</button><button type="button" class="sq-ghost" data-sugdo="edit">Edit</button><button type="button" class="sr-lnk" data-sugdo="drop">Discard</button></div></div>';
  }
  function secCount(s) { var req = s.fields.filter(function (f) { return f.req; }); return { req: req.length, ok: req.filter(filled).length }; }
  function renderNav() {
    var nav = document.getElementById('proto_nav'); if (!nav) return;
    var tot = 0, ok = 0;
    nav.innerHTML = P.spec.sections.map(function (s) { var c = secCount(s); tot += c.req; ok += c.ok;
      return '<a href="#prs_' + s.id + '" data-sec="' + s.id + '" class="' + (c.req && c.ok === c.req ? 'ok' : '') + '"><span class="n">' + s.n + '</span><span class="l">' + esc(s.label) + '</span>' + (c.req ? '<span class="c">' + c.ok + '/' + c.req + '</span>' : '') + '</a>'; }).join('') +
      '<div class="pr-navsum">' + ok + ' of ' + tot + ' required fields filled in</div>';
  }
  function render() {
    var root = document.getElementById('proto_root'); if (!root || !P.spec) return;
    root.innerHTML = P.spec.sections.map(function (s) {
      return '<section class="pr-sec" id="prs_' + s.id + '"><div class="pr-sec-h"><span class="n">' + s.n + '</span><h2>' + esc(s.label) + '</h2><button type="button" class="sr-lnk" data-copysec="' + s.id + '">Copy this section</button></div>' +
        s.fields.map(fieldHtml).join('') + '</section>';
    }).join('');
    shows(); renderNav();
  }
  function shows() { document.querySelectorAll('#proto_root [data-show]').forEach(function (el) { var p = el.getAttribute('data-show').split('='); el.style.display = (val('f.' + p[0]) === p[1]) ? '' : 'none'; }); }
  function readRows(tbl) { return Array.prototype.map.call(tbl.querySelectorAll('tbody tr'), function (tr) { var r = {}; tr.querySelectorAll('input[data-col]').forEach(function (i) { r[i.getAttribute('data-col')] = i.value; }); return r; }); }
  function fieldSpec(k) { var out = null; P.spec.sections.forEach(function (s) { s.fields.forEach(function (f) { if (keyOf(f) === k) out = f; }); }); return out; }
  function secText(id) {
    var s = P.spec.sections.filter(function (z) { return z.id === id; })[0]; if (!s) return '';
    return s.n + '. ' + s.label + '\n\n' + s.fields.map(function (f) { var v = val(keyOf(f)), t = '';
      if (f.type === 'rows') t = arr(v).map(function (r) { return '- ' + f.cols.map(function (c) { return r[c.k]; }).filter(function (x) { return String(x || '').trim(); }).join('; '); }).join('\n');
      else if (f.type === 'checks') t = arr(v).map(function (x) { var o = (f.opts || []).filter(function (z) { return z.v === x; })[0]; return o ? o.l : x; }).join(', ');
      else if (f.type === 'yesno') t = v === true ? 'Yes' : v === false ? 'No' : '';
      else if (f.type === 'stage') t = P.spec.stages.map(function (st, i) { var z = (v || {})[String(i + 1)] || {}; return st + ': started ' + (z.s ? 'yes' : 'no') + ', completed ' + (z.c ? 'yes' : 'no'); }).join('\n');
      else t = String(v == null ? '' : v);
      return f.label + (f.pros ? ' (PROSPERO ' + f.pros + ')' : '') + ':\n' + (t.trim() ? t : '[To complete]'); }).join('\n\n');
  }
  function copy(txt, btn) {
    var done = function () { if (btn) { var o = btn.textContent; btn.textContent = 'Copied'; setTimeout(function () { btn.textContent = o; }, 1400); } };
    if (navigator.clipboard && navigator.clipboard.writeText) navigator.clipboard.writeText(txt).then(done, function () { fallback(); });
    else fallback();
    function fallback() { var t = document.createElement('textarea'); t.value = txt; document.body.appendChild(t); t.select(); try { document.execCommand('copy'); done(); } catch (e) {} t.remove(); }
  }
  window.srCopy = copy;

  $(document).on('input change', '#proto_root input[data-k], #proto_root textarea[data-k], #proto_root select[data-k]', function (e) {
    var k = this.getAttribute('data-k'), v = this.type === 'checkbox' ? this.checked : this.value;
    setLocal(k, v); send(k, v, e.type === 'change'); if (this.tagName === 'SELECT') shows(); renderNav();
  });
  $(document).on('change', '#proto_root .pr-checks input', function () {
    var box = this.closest('.pr-checks'), k = box.getAttribute('data-k'), v = Array.prototype.map.call(box.querySelectorAll('input:checked'), function (i) { return i.value; });
    setLocal(k, v); send(k, v, true); renderNav();
  });
  $(document).on('input change', '#proto_root table.pr-rows input', function (e) { var t = this.closest('table'), k = t.getAttribute('data-k'), v = readRows(t); setLocal(k, v); send(k, v, e.type === 'change'); renderNav(); });
  $(document).on('click', '#proto_root .pr-x', function () { var t = this.closest('table'), k = t.getAttribute('data-k'); this.closest('tr').remove(); var v = readRows(t); setLocal(k, v); send(k, v, true); renderNav(); });
  $(document).on('click', '#proto_root [data-addrow]', function () { var k = this.getAttribute('data-addrow'), f = fieldSpec(k), t = this.previousElementSibling; t.querySelector('tbody').insertAdjacentHTML('beforeend', rowHtml(f, {})); var i = t.querySelector('tbody tr:last-child input'); if (i) i.focus(); });
  $(document).on('change', '#proto_root table.pr-stage input', function () { var t = this.closest('table'), k = t.getAttribute('data-k'), v = {};
    t.querySelectorAll('input').forEach(function (i) { var n = i.getAttribute('data-st'); v[n] = v[n] || { s: false, c: false }; v[n][i.getAttribute('data-w')] = i.checked; }); setLocal(k, v); send(k, v, true); renderNav(); });
  $(document).on('click', '#proto_root [data-copysec]', function () { copy(secText(this.getAttribute('data-copysec')), this); });
  $(document).on('click', '#proto_nav a', function (e) { e.preventDefault(); var el = document.getElementById('prs_' + this.getAttribute('data-sec')); if (el) el.scrollIntoView({ behavior: 'smooth', block: 'start' }); });
  $(document).on('click', '#proto_root [data-sugdo]', function () {
    var box = this.closest('[data-sug]'), k = box.getAttribute('data-sug'), what = this.getAttribute('data-sugdo'), s = P.sug[k];
    if (what !== 'drop') {
      var v = Array.isArray(s) ? arr(val(k)).filter(function (r) { return Object.keys(r).some(function (c) { return String(r[c] || '').trim(); }); }).concat(s) : s;
      setLocal(k, v); send(k, v, true);
    }
    delete P.sug[k]; Shiny.setInputValue('proto_sug_drop', { k: k, r: Math.random() }, { priority: 'event' });
    var y = window.scrollY; render(); window.scrollTo(0, y);
    if (what === 'edit') { var el = document.querySelector('#proto_root [data-field="' + k + '"] textarea, #proto_root [data-field="' + k + '"] input'); if (el) { el.focus(); el.scrollIntoView({ block: 'center' }); } }
  });
  $(document).on('dblclick', '.pr-pick', function () { var v = prompt('Name of this protocol', this.options[this.selectedIndex].text); if (v) Shiny.setInputValue('proto_rename', { v: v, r: Math.random() }, { priority: 'event' }); });

  $(document).on('shiny:connected', function () {
    Shiny.addCustomMessageHandler('proto_load', function (m) { P.spec = m.spec; P.item = m.item || { f: {}, rows: {} }; P.item.f = P.item.f || {}; P.item.rows = P.item.rows || {}; P.q = m.q || {}; P.sug = m.sug || {}; var y = window.scrollY; render(); window.scrollTo(0, y); });
    Shiny.addCustomMessageHandler('proto_picot', function (q) {
      ['p', 'i', 'c', 'o', 't'].forEach(function (k) { P.q[k] = q[k] || ''; var el = document.querySelector('#proto_root [data-k="q.' + k + '"]'); if (el && el !== document.activeElement) el.value = P.q[k]; }); renderNav();
    });
    Shiny.addCustomMessageHandler('proto_meta', function (m) { var w = document.getElementById('proto_when'); if (w) w.textContent = 'Last edited on ' + m.at + ' at ' + m.time + ' by ' + m.by; });
  });
})();
