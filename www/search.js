// Search strategy (step 2): the concept blocks. Each block is a list of terms joined with OR; the blocks are joined with AND.
// The server writes the strings and the checks (R/search_helpers.R) and sends them back; a heading is only ever suggested here.
(function () {
  var S = { v: null, blocks: [], fields: {}, kinds: {}, locked: false, latest: true, sug: {}, mesh: {}, notes: [], assoc: [], timer: null, tab: 'build' };
  function esc(s) { return String(s == null ? '' : s).replace(/[&<>"']/g, function (c) { return { '&': '&amp;', '<': '&lt;', '>': '&gt;', '"': '&quot;', "'": '&#39;' }[c]; }); }
  function ro() { return S.locked || !S.latest; }
  function terms(b) { return b === 'not' ? (S.v.not = S.v.not || []) : ((S.v.blocks[b] = S.v.blocks[b] || { terms: [] }).terms = S.v.blocks[b].terms || []); }
  function syn(t) { return (Array.isArray(t.syn) ? t.syn : (t.syn ? [t.syn] : [])).join(', '); }
  function opts(map, cur) { return Object.keys(map).map(function (k) { return '<option value="' + k + '"' + (k === cur ? ' selected' : '') + '>' + esc(map[k]) + '</option>'; }).join(''); }
  function termHtml(b, t, j) {
    var dis = ro() ? ' disabled' : '', key = (t.text || '').trim().toLowerCase(), m = S.mesh[key], kind = t.kind || 'free';
    var heads = '';
    if (t.mesh) heads = '<div class="sr-heads"><span class="sr-chip on" title="Confirmed by you">MeSH: ' + esc(t.mesh) + (ro() ? '' : ' <button type="button" class="x" data-hdrop="mesh" aria-label="Remove the MeSH heading">&times;</button>') + '</span>' +
      (t.emtree ? '<span class="sr-chip on">Emtree: ' + esc(t.emtree) + (ro() ? '' : ' <button type="button" class="x" data-hdrop="emtree" aria-label="Remove the Emtree heading">&times;</button>') + '</span>' : (ro() ? '' : '<button type="button" class="sr-chip ask" data-hset="emtree" title="Embase uses Emtree. Often the same name, but check it in Embase.">Use "' + esc(t.mesh.toLowerCase()) + '" as the Emtree heading?</button>')) +
      (t.decs ? '<span class="sr-chip on">DeCS: ' + esc(t.decs) + (ro() ? '' : ' <button type="button" class="x" data-hdrop="decs" aria-label="Remove the DeCS heading">&times;</button>') + '</span>' : (ro() ? '' : '<button type="button" class="sr-chip ask" data-hset="decs" title="LILACS uses DeCS, which includes MeSH in English, Portuguese and Spanish.">Use "' + esc(t.mesh) + '" as the DeCS heading?</button>')) + '</div>';
    else if (m && !ro()) heads = '<div class="sr-heads"><span class="sr-chip sug" title="' + esc('Entry terms: ' + [].concat(m.terms || []).join('; ')) + '">MeSH suggestion: <b>' + esc(m.heading) + '</b></span><button type="button" class="sr-chip ask" data-meshok="' + esc(m.heading) + '">Use it</button><button type="button" class="sr-lnk" data-meshno="1">Not this</button></div>';
    return '<div class="sr-term" data-b="' + b + '" data-j="' + j + '">' +
      '<input type="text" class="t" value="' + esc(t.text) + '" placeholder="Term" aria-label="Term"' + dis + '>' +
      '<select class="k" aria-label="Kind of term"' + dis + '>' + opts(S.kinds, kind) + '</select>' +
      '<select class="f" aria-label="Field"' + dis + '>' + opts(S.fields, t.field || 'tiab') + '</select>' +
      (ro() ? '' : '<button type="button" class="x" data-del="1" title="Remove this term" aria-label="Remove this term">&times;</button>') +
      '<textarea class="s" rows="' + Math.min(4, Math.max(1, Math.ceil(syn(t).length / 90))) + '" placeholder="Synonyms and variants, separated by commas (exercis*, physical activity)" aria-label="Synonyms"' + dis + '>' + esc(syn(t)) + '</textarea>' + heads + '</div>';
  }
  function sugHtml(b) {
    var L = S.sug[b] || []; if (!L.length || ro()) return '';
    return '<div class="sr-sugs"><div class="sr-sug-h">✦ Suggested by the AI</div>' + L.map(function (t, j) {
      return '<div class="sr-sug" data-b="' + b + '" data-j="' + (j + 1) + '"><div><b>' + esc(t.text) + '</b>' + ((t.syn || []).length ? '<small>' + esc((t.syn || []).join(', ')) + '</small>' : '') + (t.mesh ? '<small class="m">MeSH: ' + esc(t.mesh) + ' (check it)</small>' : '') + '</div>' +
        '<button type="button" class="sq-ghost" data-sg="accept">Accept</button><button type="button" class="sq-ghost" data-sg="edit">Edit</button><button type="button" class="sr-lnk" data-sg="drop">Discard</button></div>'; }).join('') + '</div>';
  }
  function blockHtml(bk) {
    var L = terms(bk.id);
    return '<section class="sr-block b-' + bk.id + '" data-b="' + bk.id + '"><div class="sr-block-h"><span class="sr-dot"></span><h3>' + esc(bk.label) + '</h3><span class="sr-req">' + (bk.req ? 'required' : 'optional') + '</span><span class="sr-cnt" data-cnt="' + bk.id + '"></span></div>' +
      '<div class="sr-help">' + esc(bk.help) + '</div>' + (L.length ? '<div class="sr-or">Terms joined with OR</div>' : '') +
      L.map(function (t, j) { return termHtml(bk.id, t, j); }).join('') + (ro() ? '' : '<button type="button" class="pr-add" data-addterm="' + bk.id + '">+ Add a term</button>') + sugHtml(bk.id) + '</section>';
  }
  function render() {
    var root = document.getElementById('sr_root'); if (!root || !S.v) return;
    var notes = (S.notes || []).length && !ro() ? '<details class="sr-built" open><summary>How this strategy was built</summary><ul>' + S.notes.map(function (n) { return '<li>' + esc(n) + '</li>'; }).join('') +
      '<li>Every term searches its words in title and abstract; a term with a MeSH heading also searches the heading, with its narrower headings. Truncated forms (*) find plurals and other endings.</li></ul></details>' : '';
    root.innerHTML = notes + (ro() ? '<div class="sr-lockbar">This version is read-only. ' + (S.locked ? 'It was used in a search.' : 'It is an earlier draft.') + '</div>' : '') +
      S.blocks.map(function (bk, i) { return (i ? '<div class="sr-and">AND</div>' : '') + blockHtml(bk); }).join('') +
      '<section class="sr-block b-not" data-b="not"><div class="sr-block-h"><span class="sr-dot"></span><h3>NOT (leave out)</h3><span class="sr-req">optional</span></div>' +
      '<div class="sr-help sr-warn">Every record with these words is removed, even a relevant study that only mentions them. Use NOT only for what can never be eligible (for example, animal-only studies), or leave it empty.</div>' +
      terms('not').map(function (t, j) { return termHtml('not', t, j); }).join('') + (ro() ? '' : '<button type="button" class="pr-add" data-addterm="not">+ Add a term to leave out</button>') + '</section>';
  }
  function renderAssoc() {
    var box = document.getElementById('sr_assoc'), card = document.getElementById('sr_assoc_card'); if (!box) return;
    var L = S.assoc || []; card.style.display = L.length && !ro() ? '' : 'none'; if (!L.length || ro()) { box.innerHTML = ''; return; }
    var lab = { p: 'Population', s: 'Condition', i: 'Intervention', c: 'Comparator', o: 'Outcome', d: 'Design' };
    box.innerHTML = '<div class="sr-note">The MeSH headings used most in the ' + L[0].of + ' most relevant PubMed records this strategy finds, and not in it yet. Add each one to the block it belongs to, or leave it out.</div>' +
      L.map(function (z, j) { return '<div class="sr-as" data-j="' + j + '"><div class="h"><b>' + esc(z.heading) + '</b><small>' + z.n + ' of ' + z.of + ' records</small><button type="button" class="x" data-asdrop="1" title="Leave it out" aria-label="Leave it out">&times;</button></div>' +
        '<div class="b">' + S.blocks.map(function (bk) { return '<button type="button" class="sr-chip ask" data-asadd="' + bk.id + '">+ ' + (lab[bk.id] || bk.label) + '</button>'; }).join('') + '</div></div>'; }).join('');
  }
  function readTerm(el) {
    var b = el.getAttribute('data-b'), j = +el.getAttribute('data-j'), t = terms(b)[j]; if (!t) return;
    t.text = el.querySelector('.t').value; t.kind = el.querySelector('.k').value; t.field = el.querySelector('.f').value;
    t.syn = el.querySelector('.s').value.split(',').map(function (x) { return x.trim(); }).filter(Boolean);
  }
  function push(now) {
    clearTimeout(S.timer);
    var go = function () { var blocks = {}; S.blocks.forEach(function (bk) { blocks[bk.id] = { terms: terms(bk.id) }; }); Shiny.setInputValue('sr_set', { blocks: blocks, not: terms('not'), r: Math.random() }, { priority: 'event' }); };
    if (now) go(); else S.timer = setTimeout(go, 700);
  }
  function view(m) {
    var pv = document.getElementById('sr_preview'), ck = document.getElementById('sr_checks'), cn = document.getElementById('sr_counts');
    if (pv) pv.innerHTML = m.edited ? '<div class="sr-note">Edited by hand in Databases:</div>' + esc(m.str) : (m.segs || []).map(function (z, i) {
      return (i ? '<span class="sr-op">' + (z.b === 'not' ? ' NOT ' : (z.b === 'lim' && z.t.indexOf('NOT ') === 0 ? ' ' : ' AND ')) + '</span>' : '') + '<span class="sr-seg b-' + z.b + '">' + esc(z.t) + '</span>'; }).join('') || '<span class="sr-note">The string appears here as you add terms.</span>';
    if (cn) cn.innerHTML = (m.counts || []).map(function (c) { return '<span class="b-' + c.b + '"><i></i>' + esc(c.label) + ': ' + c.n + '</span>'; }).join('');
    (m.counts || []).forEach(function (c) { var el = document.querySelector('[data-cnt="' + c.b + '"]'); if (el) el.textContent = c.n ? c.n + (c.n === 1 ? ' term' : ' terms') : ''; });
    if (ck) ck.innerHTML = (m.checks || []).length ? m.checks.map(function (z) { return '<div class="sr-ck ' + z.level + '">' + esc(z.msg) + '</div>'; }).join('') : '<div class="sr-ck ok">No problems found in the PubMed string.</div>';
  }
  function setTab(id) { S.tab = id; document.querySelectorAll('.sr-tab').forEach(function (b) { b.classList.toggle('on', b.getAttribute('data-srtab') === id); b.setAttribute('aria-selected', b.getAttribute('data-srtab') === id); });
    document.querySelectorAll('.sr-pane').forEach(function (p) { p.style.display = p.getAttribute('data-srpane') === id ? '' : 'none'; }); try { localStorage.setItem('ponderis_sr_tab', id); } catch (e) {} }

  $(document).on('click', '.sr-tab', function () { setTab(this.getAttribute('data-srtab')); });
  $(document).on('input', '#sr_root .sr-term input, #sr_root .sr-term textarea', function () { readTerm(this.closest('.sr-term')); push(false); });
  $(document).on('change', '#sr_root .sr-term select, #sr_root .sr-term input, #sr_root .sr-term textarea', function () { readTerm(this.closest('.sr-term')); push(true); });
  // a MeSH suggestion that came while the person was typing in the term shows once they leave it
  $(document).on('focusout', '#sr_root .sr-term', function () { var el = this; setTimeout(function () {
    if (!el.isConnected || el.contains(document.activeElement)) return; var b = el.getAttribute('data-b'), j = +el.getAttribute('data-j'), t = terms(b)[j];
    if (t && !t.mesh && S.mesh[(t.text || '').trim().toLowerCase()] && !el.querySelector('[data-meshok]') && !ro()) el.outerHTML = termHtml(b, t, j); }, 120); });
  $(document).on('click', '#sr_root [data-addterm]', function () { var b = this.getAttribute('data-addterm'); terms(b).push({ text: '', kind: 'free', field: 'tiab', syn: [], mesh: '', emtree: '', decs: '' }); render(); var el = document.querySelector('#sr_root .sr-term[data-b="' + b + '"]:last-of-type .t'); var all = document.querySelectorAll('#sr_root .sr-term[data-b="' + b + '"] .t'); if (all.length) all[all.length - 1].focus(); });
  $(document).on('click', '#sr_root [data-del]', function () { var el = this.closest('.sr-term'); terms(el.getAttribute('data-b')).splice(+el.getAttribute('data-j'), 1); render(); push(true); });
  $(document).on('click', '#sr_root [data-meshok]', function () { var el = this.closest('.sr-term'), t = terms(el.getAttribute('data-b'))[+el.getAttribute('data-j')]; t.mesh = this.getAttribute('data-meshok'); if (t.kind === 'free') t.kind = 'both'; render(); push(true); });
  $(document).on('click', '#sr_root [data-meshno]', function () { var el = this.closest('.sr-term'), t = terms(el.getAttribute('data-b'))[+el.getAttribute('data-j')]; delete S.mesh[(t.text || '').trim().toLowerCase()]; render(); });
  $(document).on('click', '#sr_root [data-hset]', function () { var el = this.closest('.sr-term'), t = terms(el.getAttribute('data-b'))[+el.getAttribute('data-j')], w = this.getAttribute('data-hset'); t[w] = w === 'emtree' ? t.mesh.toLowerCase() : t.mesh; render(); push(true); });
  $(document).on('click', '#sr_root [data-hdrop]', function () { var el = this.closest('.sr-term'), t = terms(el.getAttribute('data-b'))[+el.getAttribute('data-j')], w = this.getAttribute('data-hdrop'); t[w] = ''; if (w === 'mesh') { t.emtree = ''; t.decs = ''; if (t.kind === 'ctrl') t.kind = 'free'; } render(); push(true); });
  $(document).on('click', '#sr_assoc [data-asadd], #sr_assoc [data-asdrop]', function () {
    var el = this.closest('.sr-as'), z = S.assoc[+el.getAttribute('data-j')], b = this.getAttribute('data-asadd'); if (!z) return;
    if (b) { terms(b).push({ text: z.heading.toLowerCase(), kind: 'ctrl', field: 'tiab', syn: [], mesh: z.heading, emtree: '', decs: '' }); render(); push(true); }
    S.assoc = S.assoc.filter(function (x) { return x !== z; }); Shiny.setInputValue('sr_assoc_drop', { h: z.heading, r: Math.random() }, { priority: 'event' }); renderAssoc();
  });
  $(document).on('click', '#sr_root [data-sg]', function () {
    var el = this.closest('.sr-sug'), b = el.getAttribute('data-b'), j = +el.getAttribute('data-j'), what = this.getAttribute('data-sg'), t = (S.sug[b] || [])[j - 1]; if (!t) return;
    if (what !== 'drop') terms(b).push({ text: t.text, kind: t.mesh ? 'both' : 'free', field: t.field || 'tiab', syn: t.syn || [], mesh: t.mesh || '', emtree: '', decs: '' });
    S.sug[b].splice(j - 1, 1); Shiny.setInputValue('sr_sug_drop', { b: b, j: j, r: Math.random() }, { priority: 'event' });
    render(); if (what !== 'drop') push(true);
    if (what === 'edit') { var all = document.querySelectorAll('#sr_root .sr-term[data-b="' + b + '"] .t'); if (all.length) all[all.length - 1].focus(); }
  });

  $(document).on('shiny:connected', function () {
    Shiny.addCustomMessageHandler('sr_load', function (m) {
      S.v = m.v; S.blocks = m.blocks; S.fields = m.fields; S.kinds = m.kinds; S.locked = !!m.locked; S.latest = !!m.latest; S.sug = m.sug || {};
      S.notes = [].concat(m.notes || []); S.assoc = [].concat(m.assoc || []);
      S.v.blocks = S.v.blocks || {}; S.v.not = S.v.not || [];
      var y = window.scrollY; render(); view(m.view); renderAssoc(); window.scrollTo(0, y);
      var t = 'build'; try { t = localStorage.getItem('ponderis_sr_tab') || 'build'; } catch (e) {} setTab(S.tab && S.tab !== 'build' ? S.tab : t);
    });
    Shiny.addCustomMessageHandler('sr_view', view);
    Shiny.addCustomMessageHandler('sr_mesh', function (m) {
      var key = (m.text || '').trim().toLowerCase(); if (S.mesh[key]) return; S.mesh[key] = { heading: m.heading, terms: m.terms };
      var t = terms(m.b)[m.j - 1]; if (!t || t.mesh) return;
      var el = document.querySelector('#sr_root .sr-term[data-b="' + m.b + '"][data-j="' + (m.j - 1) + '"]'); if (!el || el.contains(document.activeElement)) return;
      el.outerHTML = termHtml(m.b, t, m.j - 1);
    });
  });
})();
