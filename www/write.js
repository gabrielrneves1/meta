// Writing mode, five steps: journal format, outline, the page, the supplement, the check.
// The page is edited here; the server builds the linked parts from the project and keeps the outline, the supplement and the templates.
(function () {
  var W = { cfg: null, fmt: null, secOn: {}, loaded: false, blocks: {}, bl: [], sendT: null, infoT: null, last: '', range: null, updated: {}, tab: 'plan', busy: {}, moves: [], supp: [], absHeads: null, curSec: 'methods', armed: null, removed: null };
  var NUMSEC = { intro: 1, methods: 1, results: 1, discussion: 1, conclusions: 1 };
  var MAIN = ['intro', 'methods', 'results', 'discussion', 'conclusions'];
  var OLD_TITLES = ['Protocol and eligibility', 'Search and selection', 'Data collection and risk of bias', 'Outcomes and synthesis', 'Characteristics and risk of bias', 'Subgroups and meta-regression', 'Sensitivity and publication bias', 'Strengths and limitations', 'Implications', 'What the problem is', 'Certainty of the evidence'];
  var SECN = { title: 'Title page', abstract: 'Abstract', intro: 'Introduction', methods: 'Methods', results: 'Results', discussion: 'Discussion', conclusions: 'Conclusions', refs: 'References' };
  function $(s, r) { return (r || document).querySelector(s); }
  function $$(s, r) { return Array.prototype.slice.call((r || document).querySelectorAll(s)); }
  function page() { return document.getElementById('wr_page'); }
  function send(id, v) { if (window.Shiny && Shiny.setInputValue) Shiny.setInputValue(id, v, { priority: 'event' }); }
  function esc(s) { return String(s == null ? '' : s).replace(/[&<>"]/g, function (c) { return { '&': '&amp;', '<': '&lt;', '>': '&gt;', '"': '&quot;' }[c]; }); }
  function nfmt(n) { return Number(n || 0).toLocaleString('en-US'); }
  function toast(msg, act, fn) {
    var t = document.createElement('div'); t.className = 'wr-toast'; t.innerHTML = esc(msg) + (act ? ' <button type="button">' + esc(act) + '</button>' : ''); document.body.appendChild(t);
    if (act) t.querySelector('button').onclick = function () { fn(); t.remove(); };
    setTimeout(function () { t.classList.add('out'); setTimeout(function () { t.remove(); }, 400); }, act ? 6000 : 3200);
  }

  // ---------------------------------------------------------------- format
  var NUMF = { size: 1, margin: 1, lh: 1, indent: 1, pspace: 1, abs_words: 1, main_words: 1, kw: 1, dec: 1, etal: 1, max_figs: 1, max_tabs: 1, max_refs: 1 };
  var BOOLF = { lead0: 1 };
  function presetOf(k) { var p = (W.cfg && W.cfg.presets && W.cfg.presets[k]) || null; return p ? JSON.parse(JSON.stringify(p)) : null; }
  function withDefaults(f) { var d = (W.cfg && W.cfg.defaults) || {}; var o = {}; Object.keys(d).forEach(function (k) { o[k] = d[k]; }); Object.keys(f || {}).forEach(function (k) { o[k] = f[k]; }); return o; }
  function fmtToForm() {
    if (!W.fmt) return;
    $$('.wr-fmtbox [data-f]').forEach(function (el) {
      var f = el.getAttribute('data-f'), v = W.fmt[f]; if (v === undefined) return;
      if (el.classList.contains('wr-segf')) $$('button', el).forEach(function (b) { b.classList.toggle('on', String(b.getAttribute('data-v')) === String(v)); });
      else if (el.type === 'checkbox') el.checked = !!v; else if (document.activeElement !== el) el.value = String(v);
    });
    $$('.wr-fmtbox [data-sec]').forEach(function (el) { el.checked = !!W.secOn[el.getAttribute('data-sec')]; });
    $$('.wr-fmtbox [data-ttl]').forEach(function (el) { var k = el.getAttribute('data-ttl'); if (document.activeElement !== el) el.value = (W.fmt.titles && W.fmt.titles[k]) || SECN[k]; });
    $$('.wr2-tpl .t[data-tpl]').forEach(function (b) { b.classList.toggle('on', b.getAttribute('data-tpl') === W.fmt.preset); });
    renderRules(); var sub = document.getElementById('wr_sub_journal'); if (sub) { var p = presetOf(W.fmt.preset); sub.textContent = ((p && p.label) || 'Your rules'); }
    preview();
  }
  function fmtNum(x, d) { var s = Number(x).toFixed(d == null ? (W.fmt.dec || 2) : d); if (W.fmt.lead0 === false || W.fmt.lead0 === 'false') s = s.replace(/^(-?)0\./, '$1.'); return s; }
  function ciTxt(a, b) { var A = fmtNum(a), B = fmtNum(b); return W.fmt.ci === 'dash' ? A + '–' + B : W.fmt.ci === 'comma' ? A + ', ' + B : W.fmt.ci === 'bracket' ? '[' + A + '; ' + B + ']' : A + ' to ' + B; }
  function pTxt(p) { var st = W.fmt.pstyle || 'p = 0.03', L = /^P/.test(st) ? 'P' : 'p', nol = /\.03$/.test(st) && !/0\.03/.test(st), three = /0\.030$/.test(st); var x = Number(p).toFixed(three ? 3 : 2); if (nol) x = x.replace(/^0\./, '.'); return L + ' = ' + x; }
  function thou(n) { var s = nfmt(n); return W.fmt.thou === 'none' ? s.replace(/,/g, '') : W.fmt.thou === 'space' ? s.replace(/,/g, ' ') : s; }
  function preview() {
    var pv = document.getElementById('wr_fmt_prev'), t = document.getElementById('wr_fmt_prev_t'), f = W.fmt; if (!pv || !f) return;
    pv.style.fontFamily = /Arial|Calibri|Helvetica/.test(f.font) ? f.font + ', sans-serif' : f.font + ', serif'; pv.style.fontSize = f.size + 'pt'; pv.style.lineHeight = f.lh; pv.style.textAlign = f.align;
    if (t) { t.style.textIndent = (Number(f.indent) || 0) + 'in'; t.textContent = 'The risk ratio was ' + fmtNum(0.97) + ' (95% CI ' + ciTxt(0.78, 1.20) + '; ' + pTxt(0.74) + '), with substantial heterogeneity (I² = 78%' + (f.het === 'i2' ? '' : '; τ² = ' + fmtNum(0.065, 3)) + '). Ten trials with ' + thou(1736) + ' patients contributed.'; }
  }
  function fam(f) { return f + (/Arial|Calibri|Helvetica/.test(f) ? ', sans-serif' : ', serif'); }
  function applyFmt() {
    var p = page(), f = W.fmt; if (!p || !f) return;
    var st = p.style; st.setProperty('--wr-font', fam(f.font)); st.setProperty('--wr-size', f.size + 'pt'); st.setProperty('--wr-lh', f.lh); st.setProperty('--wr-margin', f.margin + 'in'); st.setProperty('--wr-align', f.align);
    st.setProperty('--wr-indent', (Number(f.indent) || 0) + 'in'); st.setProperty('--wr-pspace', (Number(f.pspace) || 0) + 'pt'); st.setProperty('--wr-pagew', f.paper === 'a4' ? '8.27in' : '8.5in');
    ['vancouver', 'ama', 'apa', 'harvard', 'nature', 'chicago', 'ieee', 'abnt'].forEach(function (k) { p.classList.remove('ref-' + k); }); p.classList.add('ref-' + f.ref);
    ['h1', 'h2', 'h3'].forEach(function (h) { p.setAttribute('data-' + h, f[h] || ''); });
    p.classList.toggle('numbered', !!f.numbered);
    MAIN.forEach(function (k) { var e = sectionEl(k); if (e) { var h = $('.wr-h', e); if (h) h.textContent = (f.titles && f.titles[k]) || SECN[k]; } });
    $$('#wr_supp_page').forEach(function (s) { s.style.setProperty('--wr-font', fam(f.font)); s.style.setProperty('--wr-size', f.size + 'pt'); s.style.setProperty('--wr-lh', Math.min(f.lh, 1.15)); });
    var st2 = document.getElementById('wr_page_style'); if (!st2) { st2 = document.createElement('style'); st2.id = 'wr_page_style'; document.head.appendChild(st2); }
    st2.textContent = '@page{size:' + (f.paper === 'a4' ? 'A4' : 'letter') + ';margin:' + f.margin + 'in}';
    // the space after a paragraph, as in the .docx: the rule when set, otherwise 6 pt for single or 1.15 spacing
    st.setProperty('--wr-pafter', (Number(f.pspace) > 0 ? Number(f.pspace) : (Number(f.lh) >= 1.5 ? 0 : 6)) + 'pt');
    fitPage(); renderRefs(); updateCounts();
  }
  // the real page is shown smaller, as a whole, when the column is narrower than the paper
  // zoom: "fit" follows the column; a number (50% to 200%) is kept for next time; only the screen changes, never the paper
  var ZOOMS = [0.5, 0.6, 0.7, 0.8, 0.9, 1, 1.1, 1.25, 1.5, 1.75, 2];
  function zoomPref() { try { var z = localStorage.getItem('ponderis_wr_zoom'); return z && z !== 'fit' ? parseFloat(z) || 'fit' : 'fit'; } catch (e) { return 'fit'; } }
  function fitPage() {
    var p = page(); if (!p || !p.parentElement) return;
    var pw = (W.fmt && W.fmt.paper === 'a4' ? 8.27 : 8.5) * 96, avail = p.parentElement.clientWidth - 2, pref = zoomPref();
    var fit = avail > 0 ? Math.min(1, avail / pw) : 1, z = pref === 'fit' ? fit : pref;
    p.style.setProperty('--wr-zoom', z.toFixed(4)); W.zoomNow = z;
    p.parentElement.classList.toggle('wr2-zoomed', z > fit + 0.001);
    var l = document.getElementById('wr_zoomlbl'); if (l) { l.textContent = Math.round(z * 100) + '%'; l.classList.toggle('fit', pref === 'fit'); l.title = pref === 'fit' ? 'The page fits the column' : 'Fit the page to the column'; }
  }
  window.wrZoom = function (d) {
    var cur = W.zoomNow || 1, next;
    if (!d) next = 'fit';
    else if (d > 0) next = ZOOMS.filter(function (z) { return z > cur + 0.001; })[0] || ZOOMS[ZOOMS.length - 1];
    else next = ZOOMS.filter(function (z) { return z < cur - 0.001; }).pop() || ZOOMS[0];
    try { localStorage.setItem('ponderis_wr_zoom', String(next)); } catch (e) {}
    fitPage();
  };
  window.addEventListener('resize', function () { fitPage(); });
  (function () { if (!window.ResizeObserver) return; var ro = new ResizeObserver(function () { fitPage(); }), hook = function () { var p = page(); if (p && p.parentElement && !p.parentElement._ro2) { p.parentElement._ro2 = 1; ro.observe(p.parentElement); } else setTimeout(hook, 1000); }; hook(); })();
  function setF(f, raw) { W.fmt[f] = BOOLF[f] ? (raw === true || raw === 'true') : (NUMF[f] ? (parseFloat(raw) || 0) : raw); if (f === 'ref') refDefaults(W.fmt.ref); if (f === 'cite' && raw === 'authoryear' && W.fmt.ref_order !== 'alpha') W.fmt.ref_order = 'alpha'; if (f === 'abs' || f === 'abs_heads') structureAbstract(true); fmtToForm(); applyFmt(); changed(); }
  function onFmt(e) {
    var el = e.target.closest && e.target.closest('[data-f]'); if (!el || !W.fmt || el.classList.contains('wr-segf')) return;
    setF(el.getAttribute('data-f'), el.type === 'checkbox' ? el.checked : el.value);
  }
  function onSec(e) { var el = e.target.closest && e.target.closest('[data-sec]'); if (!el) return; W.secOn[el.getAttribute('data-sec')] = el.checked; syncSections(); changed(); }
  window.wrTpl = function (k) { var p = presetOf(k); if (!p) return; delete p.label; delete p.mine; W.fmt = withDefaults(Object.assign({}, W.fmt, p, { preset: k })); structureAbstract(true); fmtToForm(); applyFmt(); changed(); };
  window.wrTplSave = function () { var n = window.prompt('Name of the template (for example: JAHA, my lab)'); if (!n || !n.trim()) return; var f = JSON.parse(JSON.stringify(W.fmt)); delete f.preset; send('wr_tpl_save', { name: n.trim(), fmt: f, r: Math.random() }); };

  // ---------------------------------------------------------------- sections
  function secInfo(id) { return (W.cfg.sections || []).filter(function (s) { return s.id === id; })[0]; }
  function absHeads() { var h = (W.fmt && W.fmt.abs_heads) || 'Background; Methods; Results; Conclusions'; return h.split(/\s*;\s*/).filter(function (x) { return x; }); }
  function absHtml() { return W.fmt.abs === 'structured' ? absHeads().map(function (h) { return '<p><span class="wr-abl" contenteditable="false">' + esc(h) + ':</span> <br></p>'; }).join('') : '<p><br></p>'; }
  function secBodyHtml(id) {
    if (id === 'title') return '<p class="wr-ttl"><span class="wr-ph">[Title of the manuscript]</span></p><p class="wr-c"><span class="wr-ph">[Authors, with their affiliations]</span></p><p class="wr-c"><span class="wr-ph">[Corresponding author: name, address, email]</span></p><p>Running title: <span class="wr-ph">[short title]</span></p><p>Keywords: <span class="wr-ph">[keyword; keyword; keyword]</span></p>';
    if (id === 'abstract') return absHtml();
    if (id === 'refs') return '<ol class="wr-refs"><li><br></li></ol>';
    return '<p><br></p>';
  }
  function mkSection(id) {
    var s = secInfo(id), el = document.createElement('section'); el.className = 'wr-sec' + (NUMSEC[id] ? ' num' : ''); el.setAttribute('data-sec', id);
    el.innerHTML = (id === 'title' ? '' : '<h2 class="wr-h">' + esc((W.fmt.titles && W.fmt.titles[id]) || s.title) + '</h2>') + '<div class="wr-body">' + secBodyHtml(id) + '</div>';
    return el;
  }
  function sectionEl(id) { return page() ? $('.wr-sec[data-sec="' + id + '"]', page()) : null; }
  function bodyText(el) { var c = el.cloneNode(true); $$('.wr-lbtag, .wr-gone, .wr-lb.wr-miss', c).forEach(function (x) { x.remove(); }); return (c.textContent || '').replace(/\s+/g, ' ').trim(); }
  function syncSections() {
    var p = page(); if (!p || !W.cfg) return; var order = W.cfg.sections.map(function (s) { return s.id; }), kept = [];
    order.forEach(function (id, i) {
      var el = sectionEl(id), on = !!W.secOn[id];
      if (on && !el) { var n = mkSection(id), after = null; for (var j = i + 1; j < order.length && !after; j++) after = sectionEl(order[j]); if (after) p.insertBefore(n, after); else p.appendChild(n); }
      else if (!on && el) {
        var b = $('.wr-body', el), txt = bodyText(b).replace(/\[[^\]]*\]/g, '').replace(/^[A-Za-z ]+:/gm, '').trim();
        if (!txt && !$('.wr-lb,img,table', b)) el.remove(); else { kept.push(secInfo(id).title); W.secOn[id] = true; }
      }
    });
    fmtToForm(); if (kept.length) toast('Kept ' + kept.join(', ') + ': it already has text. Delete it yourself if you do not need it.');
    renumber(); changed();
  }
  function structureAbstract(force) {
    var el = sectionEl('abstract'); if (!el) return; var b = $('.wr-body', el), t = bodyText(b).replace(/[A-Za-z ]+:/g, '').trim();
    if (!t || force && !t) b.innerHTML = absHtml();
  }
  // older pages: the abstract headings were bold text the cursor went into; they become fixed labels
  function migrate(p) {
    $$('.wr-lb', p).forEach(function (el) { if (isText(el)) { el.removeAttribute('contenteditable'); var t = $('.wr-lbtag', el), b = W.blocks[el.getAttribute('data-lb')] || { title: ((t && t.textContent) || '').replace(/^[^:]*:\s*/, '').replace(/(Edit as my text|Remove|Restore the draft).*$/, '').trim() || 'this part', kind: 'text' }; if (t) t.outerHTML = tagHtml(b, el.hasAttribute('data-edited')); } });
    var ab = $('.wr-sec[data-sec="abstract"] .wr-body', p);
    if (ab) $$('p > b:first-child', ab).forEach(function (b) {
      var m = (b.textContent || '').match(/^([A-Za-z][A-Za-z ]{1,30}):\s*(.*)$/); if (!m) return;
      var lab = document.createElement('span'); lab.className = 'wr-abl'; lab.contentEditable = 'false'; lab.textContent = m[1] + ':';
      var rest = document.createTextNode(' ' + m[2]); b.parentNode.insertBefore(lab, b); b.parentNode.insertBefore(rest, b); b.remove();
    });
    $$('.wr-lb-f img', p).forEach(function (im) { if (!im.getAttribute('src')) { var lb = im.closest('.wr-lb'); if (lb) lb.setAttribute('data-sig', ''); } im.draggable = false; });
    $$('.wr-capt', p).forEach(function (c) { if (/PRISMA 2020 flow diagram/.test(c.textContent) && !c.closest('[data-capuser]')) c.textContent = c.textContent.replace('PRISMA 2020 flow diagram', 'PRISMA flow chart'); });
  }
  // start the page again: only the sections, the title page and the abstract; Undo brings the page back
  window.wrClear = function () {
    if (!window.confirm('Start the page again? It keeps only the sections, the title page and the abstract headings. You can undo it right after.')) return;
    var p = page(), before = p.innerHTML; defaultDoc(); W.out = {}; W.outLb = {}; renumber(); changed(); updateCounts(); renderSide();
    toast('The page starts again from the sections. Use the Guide on the right to add each part.', 'Undo', function () { p.innerHTML = before; renumber(); changed(); updateCounts(); renderSide(); });
  };
  function defaultDoc() { var p = page(); p.innerHTML = ''; W.cfg.sections.forEach(function (s) { if (W.secOn[s.id]) p.appendChild(mkSection(s.id)); }); }

  // ---------------------------------------------------------------- load and save (the figures are not saved inside the text: they are drawn again from the project)
  function load(stateStr) {
    var st = null; try { st = stateStr ? JSON.parse(stateStr) : null; } catch (e) { st = null; }
    var base = presetOf('standard') || {}; delete base.label; base.preset = 'standard';
    W.fmt = withDefaults(Object.assign(base, (st && st.fmt) || {}));
    W.secOn = {}; W.cfg.sections.forEach(function (s) { W.secOn[s.id] = s.on; });
    if (st && st.sec) Object.keys(st.sec).forEach(function (k) { W.secOn[k] = !!st.sec[k]; });
    W.skip = (st && st.skip) || {}; W.refOver = (st && st.refOver) || {};
    var p = page(); if (!p) return;
    if (st && st.doc) { p.innerHTML = st.doc; migrate(p); } else defaultDoc();
    W.loaded = true; W.last = stateStr || ''; fmtToForm(); applyFmt(); renumber(); renderSide(); updateCounts(); sendInfo();
    if (W.bl.length) applyBlocks(W.bl, true);
  }
  function stateStr() {
    var c = page().cloneNode(true);
    $$('.wr-lb-f img', c).forEach(function (im) { im.setAttribute('src', ''); });
    $$('.wr-armed', c).forEach(function (x) { x.classList.remove('wr-armed'); });
    return JSON.stringify({ doc: c.innerHTML, fmt: W.fmt, sec: W.secOn, skip: W.skip || {}, refOver: W.refOver || {} });
  }
  function changed() {
    setSaved('Saving…'); clearTimeout(W.sendT);
    W.sendT = setTimeout(function () { if (!W.loaded) return; var s = stateStr(); if (s !== W.last) { W.last = s; send('wr_state', s); } setSaved('✓ Saved'); }, 1500);
    clearTimeout(W.infoT); W.infoT = setTimeout(sendInfo, 900); updateCounts();
  }
  // Save: the page goes to the server and the project file is written now, not only by the autosave
  window.wrSave = function () { if (!W.loaded || !page()) return; clearTimeout(W.sendT); var st = stateStr(); W.last = st; setSaved('Saving…'); send('wr_save_now', { state: st, r: Math.random() }); };
  document.addEventListener('keydown', function (e) { if ((e.metaKey || e.ctrlKey) && (e.key === 's' || e.key === 'S') && document.documentElement.getAttribute('data-mode') === 'write') { e.preventDefault(); window.wrSave(); } });
  function setSaved(t) { var e = document.getElementById('wr_saved'); if (e) { e.textContent = t; e.classList.toggle('ok', /^✓/.test(t)); } }

  // ---------------------------------------------------------------- numbering, citations and counts
  function renumber() {
    var p = page(); if (!p) return; var n = { Figure: 0, Table: 0 }, num = {};
    $$('.wr-cap', p).forEach(function (c) { var k = c.getAttribute('data-kind'); if (!(k in n)) return; n[k]++; var b = $('.wr-cn', c); if (b) b.textContent = k + ' ' + n[k] + '.'; var lb = c.closest('.wr-lb'); if (lb) num[lb.getAttribute('data-lb')] = k + ' ' + n[k]; });
    W.supp.forEach(function (s) { num[s.id] = s.short; });
    $$('.wr-xref', p).forEach(function (x) { var r = x.getAttribute('data-ref'); x.textContent = num[r] || '[not in the paper]'; x.classList.toggle('bad', !num[r]); });
    W.num = num;
  }
  function unitCount(t) {
    t = (t || '').replace(/\[[^\]]*\]/g, ' ');
    var u = W.fmt && W.fmt.count;
    if (u === 'chars') return t.replace(/\s+/g, '').length;
    if (u === 'chars_sp') return t.replace(/\s+/g, ' ').trim().length;
    var m = t.match(/[A-Za-z0-9À-ɏ][A-Za-z0-9À-ɏ'’\-.,%]*/g); return m ? m.length : 0;
  }
  function secCount(id) { var e = sectionEl(id); return e ? unitCount(bodyText($('.wr-body', e))) : 0; }
  function counts() { return { abstract: secCount('abstract'), main: MAIN.reduce(function (s, k) { return s + secCount(k); }, 0) }; }
  function nRefs() { var r = sectionEl('refs'); return r ? $$('li, .wr-reflist p', r).filter(function (li) { return (li.textContent || '').trim(); }).length : 0; }
  function moveState(m) {
    // done: the paragraph has text of yours or a linked draft; to do: nothing yet
    var p = page(), h = p && $('[data-mv="' + m.id + '"]', p), blocks = (m.block || '').split(',').filter(function (x) { return x; });
    var present = blocks.some(function (b) { var el = $('.wr-lb[data-lb="' + b + '"]', p); return el && !el.classList.contains('wr-miss'); });
    var mine = blocks.some(function (b) { var el = $('.wr-lb[data-lb="' + b + '"]', p); return el && el.hasAttribute('data-edited'); });
    if (h) { var e = h.nextElementSibling; while (e && !e.matches('h3,[data-mv]')) { if (!e.classList.contains('wr-lb') && unitCount(bodyText(e)) > 3) mine = true; e = e.nextElementSibling; } }
    return { heading: !!h, present: present, mine: mine, done: present || mine };
  }
  function updateCounts() {
    if (!W.fmt) return; var c = counts(), unit = W.fmt.count === 'words' || !W.fmt.count ? 'words' : 'characters';
    var lim = document.getElementById('wr_limits');
    var nf = page() ? $$('.wr-cap[data-kind=Figure]', page()).length : 0, nt = page() ? $$('.wr-cap[data-kind=Table]', page()).length : 0, nr = nRefs();
    function row(lab, v, max) { var over = max > 0 && v > max, pc = max > 0 ? Math.min(100, Math.round(100 * v / max)) : 0;
      var vd = max > 0 ? (over ? '<em class="vd over">' + nfmt(v - max) + ' over</em>' : '<em class="vd ok">fits</em>') : '<em class="vd">no limit</em>';
      return '<div class="wr2-lim' + (over ? ' over' : '') + '"><div class="h"><span>' + lab + '</span><b>' + nfmt(v) + (max > 0 ? ' of ' + nfmt(max) : '') + '</b>' + vd + '</div>' + (max > 0 ? '<div class="bar"><i style="width:' + pc + '%"></i></div>' : '') + '</div>'; }
    var lh = row('Abstract, ' + unit, c.abstract, +W.fmt.abs_words) + row('Main text, ' + unit, c.main, +W.fmt.main_words) + row('Figures', nf, +W.fmt.max_figs) + row('Tables', nt, +W.fmt.max_tabs) + (+W.fmt.max_refs > 0 || nr ? row('References', nr, +W.fmt.max_refs) : '') +
      '<div class="wr2-limnote">Limits come from the journal. <a href="#" onclick="wrLayout(\'lim\');return false;">Change them</a></div>';
    if (lim) lim.innerHTML = lh; var lim2 = document.getElementById('wr_limits2'); if (lim2) lim2.innerHTML = lh;
    var fl = document.getElementById('wr_figlim'); if (fl) { var mf = +W.fmt.max_figs, mt = +W.fmt.max_tabs; fl.textContent = 'Figures ' + nf + (mf > 0 ? ' of ' + mf : '') + ' · Tables ' + nt + (mt > 0 ? ' of ' + mt : '') + (mf > 0 || mt > 0 ? ' allowed by the journal' : ''); fl.classList.toggle('over', (mf > 0 && nf > mf) || (mt > 0 && nt > mt)); }
    renderPaper();
  }
  function renderPaper() {
    var host = document.getElementById('wr_paper'), p = page(); if (!host || !p || !W.cfg) return;
    var h = '';
    W.cfg.sections.forEach(function (s) {
      if (!W.secOn[s.id] || ['tables', 'figures', 'ack', 'funding', 'coi', 'data'].indexOf(s.id) >= 0) return;
      var mv = W.moves.filter(function (m) { return m.sec === s.id; }), lab = '', st = 'e';
      if (s.id === 'title') { var ph = $$('.wr-ph', sectionEl('title') || document.createElement('div')).length; lab = ph ? ph + ' to fill' : 'done'; st = ph ? 'a' : 'g'; }
      else if (s.id === 'refs') { var n = nRefs(); lab = String(n); st = n ? 'g' : 'e'; }
      else if ((mv = mv.filter(function (m) { return !(W.skip && W.skip[m.id]); })).length) { var d = mv.filter(function (m) { return moveState(m).done; }).length; lab = d + ' of ' + mv.length; st = d === 0 ? (secCount(s.id) > 0 ? 'a' : 'e') : d >= mv.length ? 'g' : 'a'; }
      else { var w = secCount(s.id); lab = w ? nfmt(w) : 'empty'; st = w ? 'g' : 'e'; }
      h += '<button type="button" class="wr2-o' + (W.curSec === s.id ? ' on' : '') + '" data-jump="' + s.id + '"><span class="dot ' + st + '"></span>' + esc((W.fmt.titles && W.fmt.titles[s.id]) || s.title) + '<em>' + esc(lab) + '</em></button>';
    });
    host.innerHTML = h + '<div class="wr2-olegend"><span><i class="dot g"></i>done</span><span><i class="dot a"></i>started</span><span><i class="dot e"></i>to write</span></div>';
    // the strip: how much of the outline is on the page
    var mv2 = W.moves.filter(function (m) { return !(W.skip && W.skip[m.id]); }), dn = mv2.filter(function (m) { return moveState(m).done; }).length, t = document.getElementById('wr_wstrip_t');
    if (t) t.innerHTML = mv2.length ? '<b>' + dn + ' of ' + mv2.length + ' parts written</b> · drafts come from your project and change when the analysis changes; a note says what changed.' : '<b>Set up the Plan</b> · the main message and the order of the outcomes shape the whole paper.';
    var sw2 = document.getElementById('wr_sub_write'); if (sw2 && mv2.length) sw2.textContent = dn + ' of ' + mv2.length + ' parts · ' + nfmt(counts().main) + ' ' + (W.fmt.count === 'words' || !W.fmt.count ? 'words' : 'characters');
  }
  function info() {
    var p = page(), figs = [], tabs = [], present = [];
    $$('.wr-lb', p).forEach(function (b) { present.push(b.getAttribute('data-lb')); });
    var fi = 0, ti = 0;
    $$('.wr-cap', p).forEach(function (c) { var k = c.getAttribute('data-kind'), lb = c.closest('.wr-lb'), id = lb ? lb.getAttribute('data-lb') : '';
      if (k === 'Figure') { fi++; if (id) figs.push({ key: id.replace(/^f_/, ''), n: fi }); } else if (k === 'Table') { ti++; if (id) tabs.push({ key: id.replace(/^t_/, ''), n: ti }); } });
    return { figs: figs, tabs: tabs, present: present, words: counts(), fmt: W.fmt };
  }
  function sendInfo() { if (W.loaded) { renderRefs(); send('wr_info', info()); renderSide(); } }

  // ---------------------------------------------------------------- linked parts
  function tagHtml(b, edited) {
    if (edited) return '<div class="wr-lbtag" contenteditable="false"><span>Edited by you: ' + esc(b.title) + ' no longer changes with the project</span><button type="button" data-act="restore">Restore the draft</button><button type="button" data-act="remove" class="rm">Remove</button></div>';
    return '<div class="wr-lbtag" contenteditable="false"><span>' + (b.kind === 'text' ? 'Drafted from your project: ' : 'From your project: ') + esc(b.title) + (b.kind === 'text' ? ' · click to edit' : '') + '</span><button type="button" data-act="remove" class="rm">Remove</button></div>';
  }
  function isText(el) { return el && el.classList.contains('wr-lb') && !el.classList.contains('wr-lb-f') && !el.classList.contains('wr-lb-t'); }
  function markEdited(el) {
    if (!isText(el) || el.hasAttribute('data-edited')) return;
    el.setAttribute('data-edited', '1'); el.classList.remove('wr-upd');
    var b = W.blocks[el.getAttribute('data-lb')] || { title: 'this part', kind: 'text' }, t = $('.wr-lbtag', el); if (t) t.outerHTML = tagHtml(b, true);
  }
  function mkBlock(b) {
    var d = document.createElement('div'); d.className = 'wr-lb' + (b.kind === 'table' ? ' wr-lb-t' : ''); d.setAttribute('data-lb', b.id); d.setAttribute('data-h', b.hash); if (b.kind === 'table') d.contentEditable = 'false';
    d.innerHTML = '<div class="wr-lbt">' + b.html + '</div>' + tagHtml(b); return d;
  }
  function mkFig(b, r) {
    var d = document.createElement('div'); d.className = 'wr-lb wr-lb-f'; d.setAttribute('data-lb', b.id); d.setAttribute('data-sig', r.sig || ''); d.contentEditable = 'false';
    d.innerHTML = '<figure class="wr-fig"><img src="' + r.src + '" data-w="' + Math.round(r.w) + '" data-h="' + Math.round(r.h) + '" alt="' + esc(b.title) + '" draggable="false"><figcaption class="wr-cap" data-kind="Figure"><b class="wr-cn" contenteditable="false">Figure</b> <span class="wr-capt" contenteditable="true">' + esc(r.caption || '') + '</span></figcaption></figure>' + tagHtml(b);
    return d;
  }
  function cursorTarget() {
    var s = window.getSelection(), p = page(); if (!s || !s.rangeCount || !p) return null;
    var n = s.getRangeAt(0).startContainer; if (!p.contains(n)) return null;
    var el = n.nodeType === 1 ? n : n.parentElement, body = el && el.closest ? el.closest('.wr-body') : null; if (!body) return null;
    while (el && el.parentElement !== body) el = el.parentElement; return el ? { body: body, el: el } : { body: body, el: null };
  }
  function emptyP(e) { return e && e.tagName === 'P' && !(e.textContent || '').trim() && !$('img,.wr-lb,.wr-abl,.wr-xref', e); }
  function place(node, sec, atCursor, afterEl) {
    var secEl = sectionEl(sec); if (!secEl && !afterEl) { W.secOn[sec] = true; syncSections(); secEl = sectionEl(sec); }
    var t = !afterEl && atCursor ? cursorTarget() : null, body = afterEl ? afterEl.parentElement : (t ? t.body : $('.wr-body', secEl));
    if (afterEl) {
      // under a subheading: after what is already there, using the first empty line if there is one
      var last = afterEl, e = afterEl.nextElementSibling, empty = null;
      while (e && !e.matches('h3,[data-mv]')) { if (!empty && emptyP(e)) empty = e; last = e; e = e.nextElementSibling; }
      if (empty) body.replaceChild(node, empty); else if (last.nextSibling) body.insertBefore(node, last.nextSibling); else body.appendChild(node);
    } else if (t && t.el && t.el.parentElement === body) {
      if (emptyP(t.el)) body.replaceChild(node, t.el); else if (t.el.nextSibling) body.insertBefore(node, t.el.nextSibling); else body.appendChild(node);
    } else {
      var kids = Array.prototype.slice.call(body.children);
      if (kids.length === 1 && emptyP(kids[0])) body.replaceChild(node, kids[0]); else body.appendChild(node);
    }
    var nx = node.nextElementSibling; if (!nx || nx.classList.contains('wr-lb')) { var after = document.createElement('p'); after.innerHTML = '<br>'; node.parentNode.insertBefore(after, node.nextSibling); }
    if (!W.building) node.scrollIntoView({ block: 'center', behavior: 'smooth' }); renumber(); changed();
  }
  function present(id) { return !!$('.wr-lb[data-lb="' + id + '"]', page()); }
  window.wrInsert = function (id, afterMv) {
    var b = W.blocks[id]; if (!b) return; if (W.outLb) delete W.outLb[id];
    if (id === 't_auth') { if (!b.ok) { toast(b.why); return; } if (present(id)) { toast('The authors are on the title page. They change here when you change the list.'); return; }
      if (!W.secOn.title) { W.secOn.title = true; syncSections(); }
      var tb = $('.wr-body', sectionEl('title')), nb = mkBlock(b), old = $$('p', tb).filter(function (q) { return /\[(Authors|Corresponding author)/.test(q.textContent || ''); });
      if (old.length) { tb.replaceChild(nb, old[0]); old.slice(1).forEach(function (q) { q.remove(); }); } else { var t1 = $('.wr-ttl', tb); if (t1 && t1.nextSibling) tb.insertBefore(nb, t1.nextSibling); else tb.appendChild(nb); }
      renumber(); changed(); nb.scrollIntoView({ block: 'center', behavior: 'smooth' }); toast('The authors are on the title page.'); return; }
    if (!b.ok) { toast(b.why || 'Not ready yet.'); return; }
    if (present(id)) { var ex = $('.wr-lb[data-lb="' + id + '"]', page()); ex.scrollIntoView({ block: 'center', behavior: 'smooth' }); ex.classList.add('wr-flash'); setTimeout(function () { ex.classList.remove('wr-flash'); }, 1400); return; }
    if (b.kind === 'fig') { send('wr_fig_req', { id: id, mode: 'insert' }); return; }
    var h = afterMv ? $('[data-mv="' + afterMv + '"]', page()) : null;
    if (h) { place(mkBlock(b), b.sec, false, h); return; }
    var atCursor = !(b.kind === 'table' && W.fmt.figs === 'end');
    place(mkBlock(b), b.kind === 'table' && W.fmt.figs === 'end' ? 'tables' : b.sec, atCursor);
  };
  // build the page from the outline: subheadings in the order of the story, drafts under them; nothing of yours is removed
  function addMove(m) {
    var sec = m.sec, mv = W.moves.filter(function (z) { return z.sec === sec; }), i = mv.indexOf(m), added = 0;
    if (!W.secOn[sec]) { W.secOn[sec] = true; syncSections(); }
    var body = $('.wr-body', sectionEl(sec)); if (!body) return 0;
    var heads = sec === 'methods' || sec === 'results' || sec === 'discussion';
    var h = $('[data-mv="' + m.id + '"]', body);
    if (!h) {
      h = document.createElement(heads ? 'h3' : 'div'); h.setAttribute('data-mv', m.id); if (heads) h.textContent = m.title; else { h.className = 'wr-mvmark'; h.contentEditable = 'false'; }
      var next = null; for (var j = i + 1; j < mv.length && !next; j++) next = $('[data-mv="' + mv[j].id + '"]', body);
      if (next) body.insertBefore(h, next); else { var kids = Array.prototype.slice.call(body.children); if (kids.length === 1 && emptyP(kids[0])) body.replaceChild(h, kids[0]); else body.appendChild(h); }
      added++;
    } else if (heads && h.tagName === 'H3' && ((h.textContent.indexOf(':') < 0 && m.title.indexOf(':') > 0) || OLD_TITLES.indexOf(h.textContent.trim()) >= 0)) h.textContent = m.title;
    var blocks = (m.block || '').split(',').filter(function (x) { return x; }), any = false;
    blocks.forEach(function (bid) { var b = W.blocks[bid]; if (!b) return; var ex = $('.wr-lb[data-lb="' + bid + '"]', page());
      if (ex) { any = true;
        // a linked draft of this section that sits outside its subheading moves under it (your own text never moves)
        if (ex.parentElement === body && !underHead(ex, h)) { var old = ex.nextElementSibling; place(ex, sec, false, h); if (old && emptyP(old) && old.parentNode) old.remove(); added++; }
        return; }
      if (b.ok) { place(mkBlock(b), sec, false, h); any = true; added++; } });
    var st = moveState(m);
    if (!any && !st.mine) { var nx = h.nextElementSibling; if (!nx || nx.matches('h3,[data-mv]')) { var pp = document.createElement('p'); pp.innerHTML = '<span class="wr-ph">[' + esc(m.title + ': ' + m.say.replace(/\.$/, '')) + ']</span>'; h.parentNode.insertBefore(pp, h.nextSibling); added++; } }
    return added;
  }
  // build the page from the outline: subheadings in the order of the story, drafts under them; nothing of yours is removed
  window.wrBuild = function (go) {
    if (!W.moves.length) { toast('Set up the Plan first.'); return; }
    var added = 0; W.building = true;
    ['methods', 'results', 'discussion', 'intro', 'conclusions'].forEach(function (sec) { W.moves.filter(function (m) { return m.sec === sec; }).forEach(function (m) { added += addMove(m); }); });
    W.building = false; renumber(); changed(); updateCounts(); renderSide();
    if (go) wrGo('write');
    toast(added ? 'Every part of the Plan is in the page. Nothing of yours was removed.' : 'Every part of the Plan is already in the page.');
  };
  // put back one part only (the Plan buttons)
  window.wrAddMove = function (id) {
    var m = W.moves.filter(function (z) { return z.id === id; })[0]; if (!m) return;
    W.building = true; addMove(m); W.building = false; renumber(); changed(); updateCounts(); renderSide();
    var h = $('[data-mv="' + id + '"]', page()); if (h) { h.scrollIntoView({ block: 'center', behavior: 'smooth' }); h.classList.add('wr-flash'); setTimeout(function () { h.classList.remove('wr-flash'); }, 1400); }
  };
  function underHead(el, h) { var e = h.nextElementSibling; while (e && !e.matches('h3,[data-mv]')) { if (e === el) return true; e = e.nextElementSibling; } return false; }
  // figures sent from Analysis, Risk of bias or Screening: they go at the end of the figures (or of the Results)
  function takeQueue(ids) {
    if (!W.loaded) { setTimeout(function () { takeQueue(ids); }, 500); return; }
    var done = [];
    ids.forEach(function (id) { var b = W.blocks[id]; if (!b) return; done.push(id); if (present(id) || !b.ok) return; send('wr_fig_req', { id: id, mode: 'queue' }); });
    if (done.length) { send('wr_queue_done', { ids: done, r: Math.random() }); toast(done.length === 1 ? 'A figure you sent is now in the manuscript.' : done.length + ' figures you sent are now in the manuscript.'); }
  }
  function figArrive(m) {
    var b = W.blocks[m.id] || { id: m.id, title: m.id, sec: 'figures', kind: 'fig' };
    if (m.mode === 'update') {
      var el = $('.wr-lb[data-lb="' + m.id + '"]', page()); if (!el) return; var im = $('img', el), was = !!im.getAttribute('src');
      im.src = m.src; im.setAttribute('data-w', Math.round(m.w)); im.setAttribute('data-h', Math.round(m.h)); el.setAttribute('data-sig', m.sig);
      var ct = $('.wr-capt', el); if (ct && !el.hasAttribute('data-capuser') && m.caption) ct.textContent = m.caption;
      if (was) markUpdated(m.id, b.title, el); delete W.busy[m.id]; return;
    }
    if (present(m.id)) return;
    place(mkFig(b, m), W.fmt.figs === 'end' ? 'figures' : b.sec === 'figures' ? 'results' : b.sec, W.fmt.figs !== 'end' && m.mode !== 'queue');
  }
  function markUpdated(id, title, el) { el.classList.add('wr-upd'); W.updated[id] = title; banner(); }
  function banner() {
    var b = document.getElementById('wr_banner'), ks = Object.keys(W.updated); if (!b) return;
    if (!ks.length) { b.style.display = 'none'; return; }
    b.style.display = ''; b.innerHTML = '<b>' + ks.length + (ks.length === 1 ? ' part was' : ' parts were') + ' updated</b> because your analysis or data changed: ' + ks.map(function (k) { return esc(W.updated[k]); }).join(', ') + '. <button type="button" data-act="seen">Got it</button>';
  }
  function goneHtml(b) { return '<div class="wr-gone" contenteditable="false"><span><b>' + esc(b.title) + '</b> · ' + esc(b.why || 'not available now') + ' It is left out of the .docx file and the counts.</span><button type="button" data-act="remove">Remove</button></div>'; }
  function applyBlocks(list, quiet) {
    W.bl = list; W.blocks = {}; list.forEach(function (b) { W.blocks[b.id] = b; });
    if (!W.loaded) return; var mod = false;
    $$('.wr-lb', page()).forEach(function (el) {
      var id = el.getAttribute('data-lb'), b = W.blocks[id]; if (!b) return;
      if (el.hasAttribute('data-edited')) { el.classList.remove('wr-miss'); var g0 = $('.wr-gone', el); if (g0) g0.remove(); var tge = $('.wr-lbtag', el), wte = tagHtml(b, true); if (tge && tge.outerHTML !== wte) tge.outerHTML = wte; return; }
      var miss = !b.ok; el.classList.toggle('wr-miss', miss);
      var g = $('.wr-gone', el); if (miss && !g) el.insertAdjacentHTML('afterbegin', goneHtml(b)); else if (!miss && g) g.remove(); else if (miss && g) g.outerHTML = goneHtml(b);
      if (b.kind === 'fig') {
        var im = $('img', el), empty = im && !im.getAttribute('src');
        if (b.ok && (empty || (b.sig && el.getAttribute('data-sig') !== b.sig)) && !W.busy[id]) { W.busy[id] = 1; send('wr_fig_req', { id: id, mode: 'update' }); }
      } else if (b.ok && el.getAttribute('data-h') !== b.hash) {
        var t = $('.wr-lbt', el); if (t) { t.innerHTML = b.html; el.setAttribute('data-h', b.hash); mod = true; if (!quiet) markUpdated(id, b.title, el); }
      }
      if (isText(el)) { var tg = $('.wr-lbtag', el), want = tagHtml(b, el.hasAttribute('data-edited')); if (!tg) el.insertAdjacentHTML('beforeend', want); else if (tg.outerHTML !== want) tg.outerHTML = want; }
    });
    renumber(); renderSide(); updateCounts(); if (mod) changed();
  }
  function detach(el) {
    var t = $('.wr-lbt', el) || $('.wr-fig', el), frag = document.createDocumentFragment();
    if (el.classList.contains('wr-lb-f')) { var f = $('.wr-fig', el); f.setAttribute('contenteditable', 'true'); $$('[contenteditable]', f).forEach(function (x) { x.removeAttribute('contenteditable'); }); frag.appendChild(f); }
    else Array.prototype.slice.call(t.childNodes).forEach(function (c) { frag.appendChild(c); });
    el.parentNode.replaceChild(frag, el); renumber(); changed(); toast('This text is yours now. It will not change with your project any more.');
  }
  // take a whole part of the outline out of the text: its drafts, its subheading and the placeholders under it; your own text stays
  function takeOut(mvid) {
    var p = page(), m = W.moves.filter(function (z) { return z.id === mvid; })[0]; if (!m) return;
    var sec = sectionEl(m.sec); if (!sec) return; var body = $('.wr-body', sec), before = body.innerHTML, kept = 0; W.out = W.out || {}; W.out[mvid] = 1;
    (m.block || '').split(',').forEach(function (bid) { if (!bid) return; var el = $('.wr-lb[data-lb="' + bid + '"]', p); if (el) { var nx = el.nextElementSibling; el.remove(); if (nx && emptyP(nx) && (!nx.previousElementSibling || emptyP(nx.previousElementSibling) || nx.previousElementSibling.matches('h3,[data-mv]'))) nx.remove(); } });
    var h = $('[data-mv="' + mvid + '"]', p);
    if (h) {
      var e = h.nextElementSibling;
      while (e && !e.matches('h3,[data-mv]')) { var nx2 = e.nextElementSibling; var onlyPh = e.tagName === 'P' && $('.wr-ph', e) && !(e.textContent || '').replace(/\[[^\]]*\]/g, '').trim(); if (emptyP(e) || onlyPh) e.remove(); else kept++; e = nx2; }
      h.remove();
    }
    if (!body.children.length) body.innerHTML = '<p><br></p>';
    renumber(); changed(); updateCounts(); renderSide();
    toast('“' + m.title + '” was taken out of the text. It is in Still missing: “Add back” puts it back.' + (kept ? ' Your own text under it was kept.' : ''), 'Undo', function () { body.innerHTML = before; delete W.out[mvid]; renumber(); changed(); updateCounts(); renderSide(); });
  }
  function removeBlock(el) {
    var parent = el.parentNode, next = el.nextSibling, title = (W.blocks[el.getAttribute('data-lb')] || {}).title || 'this part';
    W.removed = { el: el, parent: parent, next: next }; el.classList.remove('wr-armed'); parent.removeChild(el); W.outLb = W.outLb || {}; W.outLb[el.getAttribute('data-lb')] = 1; renumber(); changed(); renderSide();
    toast('Removed “' + title + '”.', 'Undo', function () { var r = W.removed; if (!r) return; r.parent.insertBefore(r.el, r.next && r.next.parentNode === r.parent ? r.next : null); W.removed = null; renumber(); changed(); });
  }

  // ---------------------------------------------------------------- the right panel: the plan of the section, figures, tables
  function sectionOfCursor() { var s = window.getSelection(), p = page(); if (!s || !s.anchorNode || !p || !p.contains(s.anchorNode)) return null; var e = s.anchorNode.nodeType === 1 ? s.anchorNode : s.anchorNode.parentElement, sec = e && e.closest('.wr-sec'); return sec ? sec.getAttribute('data-sec') : null; }
  // where a missing part can be made: the step to open
  var NEED = { r_subg: ['forest', 'subgroups', 'Open Analysis'], m_sub: ['forest', 'subgroups', 'Open Analysis'], r_cert: ['grade', null, 'Open GRADE'], m_grade: ['grade', null, 'Open GRADE'],
    r_sens: ['forest', 'loo', 'Open Analysis'], r_prim: ['forest', null, 'Open Analysis'], r_sec: ['collect', null, 'Open Data collection'], r_sel: ['screen', 'ta', 'Open Screening'], r_char: ['collect', null, 'Open Data collection'],
    m_data: ['review', null, 'Open Risk of bias'], m_srch: ['screen', 'import', 'Open Screening'], m_proto: ['overview', null, 'Open Overview'], i_obj: ['screen', 'import', 'Open the question'],
    d_comp: ['evidence', null, 'Open Evidence'], d_expl: ['evidence', null, 'Open Evidence'], d_main: ['forest', null, 'Open Analysis'], c_main: ['outline', null, 'Open the Plan'] };
  var SECS = ['intro', 'methods', 'results', 'discussion', 'conclusions'];
  var SEC_GUIDE = { intro: 'Why the question matters, what earlier studies left open, and the objective of this review. Short: three or four paragraphs.',
    methods: 'Enough for someone to repeat the review: the protocol, the eligibility criteria, the search, the selection, the data collection, the risk of bias and the analysis. Past tense, no results.',
    results: 'What was found, in the order of the Methods: the selection, the studies, their risk of bias, then each outcome with its number, interval and heterogeneity. No interpretation here.',
    discussion: 'What the results mean: the main finding, how it compares with other studies, why they may differ, the limitations, and what it changes for practice and research.',
    conclusions: 'The main message in two or three sentences, no stronger than the evidence allows.' };
  function secTitle(k) { return (W.fmt && W.fmt.titles && W.fmt.titles[k]) || SECN[k]; }
  function moveInfo(m) {
    var st = moveState(m), bl = (m.block || '').split(',').filter(function (x) { return x; }).map(function (x) { return W.blocks[x]; }).filter(function (x) { return x; });
    var ready = bl.some(function (x) { return x.ok; }), miss = bl.filter(function (x) { return !x.ok; })[0];
    var edited = (m.block || '').split(',').some(function (x) { var el = x && $('.wr-lb[data-lb="' + x + '"]', page()); return el && el.hasAttribute('data-edited'); });
    var src = st.present ? (edited ? 'Edited by you' : 'Draft from your project') : st.mine ? 'Your text' : null;
    var need = m.src === 'project' ? (ready ? 'Ready to draft from your project' : (miss ? miss.why : 'Needs data')) : m.src === 'evidence' ? 'You write it; the Evidence arguments can help' : 'You write it';
    return { st: st, ready: ready, edited: edited, src: src, need: need, inText: st.heading || st.present || st.mine, done: st.done, skip: !!(W.skip && W.skip[m.id]) };
  }
  function menu(id, items) {
    return '<div class="wr3-menu" data-menu="' + id + '"' + (W.openMenu === id ? '' : ' hidden') + '>' + items.map(function (x) { return '<button type="button" ' + x[1] + (x[2] ? ' class="red"' : '') + '>' + esc(x[0]) + '</button>'; }).join('') + '</div>';
  }
  function renderPlan() {
    var sec = SECS.indexOf(W.curSec) >= 0 ? W.curSec : 'methods', si = SECS.indexOf(sec), mv = W.moves.filter(function (m) { return m.sec === sec; });
    var info = mv.map(moveInfo), act = mv.filter(function (m, i) { return !info[i].skip; }), done = act.filter(function (m) { return moveInfo(m).done; }).length;
    // the name of the section is itself the menu of the sections; the arrows go to the previous and the next one
    var h = '<div class="wr3-head"><div class="nav"><button type="button" class="ar" data-plstep="-1"' + (si <= 0 ? ' disabled' : '') + ' aria-label="Previous section">‹</button>' +
      '<label class="ttl"><select data-plpick aria-label="Choose the section">' + SECS.map(function (k) { return '<option value="' + k + '"' + (k === sec ? ' selected' : '') + '>' + esc(secTitle(k)) + '</option>'; }).join('') + '</select><span class="cv" aria-hidden="true">▾</span></label>' +
      '<button type="button" class="ar" data-plstep="1"' + (si >= SECS.length - 1 ? ' disabled' : '') + ' aria-label="Next section">›</button></div>' +
      '<div class="prog"><span class="sn">Section ' + (si + 1) + ' of ' + SECS.length + '</span>' + (act.length ? '<div class="bar"><i style="width:' + Math.floor(100 * done / act.length) + '%"></i></div>' + done + ' of ' + act.length + ' written' : '') + '</div></div><div class="wr3-body">';
    if (!W.moves.length) return h + '<div class="wr2-empty">Set up the Plan first: the parts of each section come from it.</div><button type="button" class="wr2-pill pri wide" onclick="wrGo(\'outline\')">Open the Plan</button></div>';
    h += '<div class="wr3-must"><b>What this section must say</b>' + esc(SEC_GUIDE[sec] || '') + '</div>';
    if (!mv.length) return h + '<div class="wr2-empty">Nothing is planned for this section.</div></div>';
    // the next part to do: the first one not written, in the order of the outline
    // a part put back in the page by any way (Add back, its subheading written again) is no longer taken out
    mv.forEach(function (m, i) { if (W.out && W.out[m.id] && (info[i].st.heading || info[i].st.present)) delete W.out[m.id]; });
    var ni = -1; mv.forEach(function (m, i) { if (ni < 0 && !info[i].done && !info[i].skip && !(W.out && W.out[m.id])) ni = i; });
    if (ni >= 0) {
      var m = mv[ni], f = info[ni], nd = NEED[m.id];
      var btns = f.ready ? '<button type="button" class="wr2-pill pri" data-draft="' + m.id + '">' + (f.st.heading ? 'Draft it' : 'Add with a draft') + '</button>' :
        (m.src === 'project' && nd ? '<button type="button" class="wr2-pill pri" data-open="' + nd[0] + '|' + (nd[1] || '') + '">' + esc(nd[2]) + '</button>' : '');
      btns += f.st.heading ? '' : '<button type="button" class="wr2-pill' + (btns ? '' : ' pri') + '" data-write="' + m.id + '">Write it myself</button>';
      btns += '<button type="button" class="wr2-pill" data-skip="' + m.id + '">Not in this paper</button>';
      h += '<div class="wr3-grp">Next to do</div><div class="wr3-next"><div class="k">' + (ni + 1) + ' · ' + esc(m.title.toUpperCase()) + (m.prisma ? '<span class="pr">PRISMA ' + esc(m.prisma) + '</span>' : '') + '</div><b>' + esc(m.say.replace(/\.$/, '')) + '</b>' +
        '<div class="need' + (f.ready ? ' ok' : '') + '">' + esc(f.need) + '</div><div class="btns">' + btns + '</div></div>';
    }
    var inT = [], miss = [], skipped = [];
    mv.forEach(function (m, i) { if (info[i].skip) skipped.push(i); else if (W.out && W.out[m.id]) miss.push(i); else if (info[i].done || info[i].inText) inT.push(i); else if (i !== ni) miss.push(i); });
    if (inT.length) {
      h += '<div class="wr3-grp">In the text <small>' + inT.length + '</small></div>';
      inT.forEach(function (i) { var m = mv[i], f = info[i], ic = !f.done ? 'part' : f.edited || f.src === 'Your text' ? 'me' : 'ok';
        var sub = f.done ? f.src : (f.ready ? 'Subheading only · the draft is ready' : 'Subheading only · ' + f.need);
        var its = [['Go to it in the page', 'data-mvgo="' + m.id + '"']];
        if (!f.done && f.ready) its.push(['Add the draft', 'data-draft="' + m.id + '"']);
        if (f.edited) its.push(['Restore the draft', 'data-restore-mv="' + m.id + '"']);
        h += '<div class="wr3-it"><span class="ic ' + ic + '">' + (ic === 'part' ? '' : '✓') + '</span><span class="t" data-mvgo="' + m.id + '"><b>' + esc(m.title) + '</b><small>' + esc(sub) + '</small></span><button type="button" class="more" data-menu-open="mv_' + m.id + '" aria-label="More">⋯</button><button type="button" class="more x" data-unmv="' + m.id + '" title="Take out of the text (it goes to Still missing)" aria-label="Take out of the text">×</button></div>' + menu('mv_' + m.id, its); });
    }
    if (miss.length) {
      h += '<div class="wr3-grp">Still missing <small>' + miss.length + '</small></div>';
      miss.forEach(function (i) { var m = mv[i], f = info[i];
        h += '<div class="wr3-it wait"><span class="ic wait"></span><span class="t"><b>' + esc(m.title) + '</b><small>' + esc(W.out && W.out[m.id] ? 'Taken out · ' + f.need : f.need) + '</small></span><button type="button" class="add" data-draft="' + m.id + '">' + (W.out && W.out[m.id] ? 'Add back' : 'Add') + '</button></div>'; });
    }
    if (skipped.length) {
      h += '<div class="wr3-grp">Not in this paper <small>' + skipped.length + '</small></div>';
      skipped.forEach(function (i) { var m = mv[i]; h += '<div class="wr3-it skip"><span class="ic wait"></span><span class="t"><b>' + esc(m.title) + '</b></span><button type="button" class="add" data-unskip="' + m.id + '">Put back</button></div>'; });
    }
    var ch = (W.chips || []).map(function (c, i) { return [c, i]; }).filter(function (x) { return x[0].sec === sec; });
    if (ch.length) h += '<div class="wr3-grp">Numbers from your project <small>click to insert</small></div><div class="wr3-chips">' + ch.map(function (x) { return '<button type="button" data-chip="' + x[1] + '" title="' + esc(x[0].text) + '"><small>' + esc(x[0].label) + '</small>' + esc(x[0].text) + '</button>'; }).join('') + '</div>';
    var anyMiss = miss.length + (ni >= 0 ? 1 : 0);
    return h + '</div><div class="wr3-foot">' + (anyMiss ? '<a href="#" onclick="wrBuild();return false;">Add every missing part</a>' : '<span>Every part of this section is in the text</span>') + '<a href="#" onclick="wrGo(\'outline\');return false;">Back to the Plan</a></div>';
  }
  // figures and tables: one place, grouped by outcome
  function renderFigs() {
    var p = page(), nf = $$('.wr-cap[data-kind=Figure]', p).length, nt = $$('.wr-cap[data-kind=Table]', p).length;
    var groups = [], byName = {}, order = [];
    function grp(key, title, sub, color) { if (!byName[key]) { byName[key] = { title: title, sub: sub, color: color, rows: [] }; order.push(key); } return byName[key]; }
    W.bl.filter(function (b) { return b.kind === 'fig' || b.kind === 'table'; }).forEach(function (b) {
      var m = /^(Forest plot|Leave-one-out|Funnel plot): (.+)$/.exec(b.title || '');
      if (b.sent) grp('sent', 'Sent from other steps', 'Copies of the figure when you sent it').rows.push(b);
      else if (m) grp('o:' + m[2], m[2], b.id === 'f_forest' || b.id === 'f_loo' || b.id === 'f_funnel' ? 'primary outcome' : '').rows.push(b);
      else if (b.id === 't_main') { var pm = W.bl.filter(function (z) { return z.id === 'f_forest'; })[0], pn = pm && /: (.+)$/.exec(pm.title); if (pn) grp('o:' + pn[1], pn[1], 'primary outcome').rows.push(b); else grp('review', 'The review', 'Screening, Data collection, Risk of bias').rows.push(b); }
      else grp('review', 'The review', 'Screening, Data collection, Risk of bias').rows.push(b);
    });
    var outs = order.filter(function (k) { return k.indexOf('o:') === 0; }), rest = order.filter(function (k) { return k.indexOf('o:') !== 0; });
    var h = '<div class="wr3-body"><div class="wr3-grp">In the manuscript <small>Figures ' + nf + ' · Tables ' + nt + '</small></div>';
    outs.concat(rest).forEach(function (k) { var g = byName[k];
      h += '<div class="wr3-og"><div class="oh">' + (k.indexOf('o:') === 0 ? '<i></i>' : '') + esc(g.title) + (g.sub ? '<small>' + esc(g.sub) + '</small>' : '') + '</div>';
      g.rows.forEach(function (b) { var inn = present(b.id), name = b.title.replace(/: .+$/, ''); if (k === 'review' || k === 'sent' || b.id === 't_main') name = b.title;
        if (inn) h += '<div class="wr3-it"><span class="thumb ' + (b.kind === 'table' ? 'tb' : '') + '"></span><span class="t" data-lbgo="' + b.id + '"><b>' + esc(name) + '</b><small>' + esc((W.num && W.num[b.id]) || 'In the text') + '</small></span><button type="button" class="more" data-menu-open="lb_' + b.id + '" aria-label="More">⋯</button></div>' +
          menu('lb_' + b.id, [['Go to it in the page', 'data-lbgo="' + b.id + '"'], ['Take out of the text', 'data-unlb="' + b.id + '"', true]]);
        else if (b.ok) h += '<div class="wr3-it"><span class="ic todo"></span><span class="t"><b>' + esc(name) + '</b><small>' + (W.outLb && W.outLb[b.id] ? 'Taken out' : 'Not in the text') + '</small></span><button type="button" class="add" onclick="wrInsert(\'' + b.id + '\')">' + (W.outLb && W.outLb[b.id] ? 'Add back' : 'Insert') + '</button></div>';
        else h += '<div class="wr3-it wait"><span class="ic wait"></span><span class="t"><b>' + esc(name) + '</b><small>' + esc(b.why || 'Not ready yet') + '</small></span></div>'; });
      h += '</div>'; });
    if (W.supp.length) h += '<div class="wr3-grp">In the supplement, to cite</div>' + W.supp.map(function (s) { return '<div class="wr3-it"><span class="ic sup">S</span><span class="t"><b>' + esc(s.short) + '</b><small>' + esc(s.title) + '</small></span><button type="button" class="add" data-cite="' + s.id + '">Cite</button></div>'; }).join('');
    return h + '</div>';
  }
  function renderSide() {
    var host = document.getElementById('wr_side_body'), ah = document.getElementById('wr_auth_host'); if (!host) return;
    if (W.tab === 'tab') W.tab = 'fig';
    if (ah) { ah.style.display = W.tab === 'auth' ? '' : 'none'; host.style.display = W.tab === 'auth' ? 'none' : ''; }
    $$('.wr2-tabs3 button').forEach(function (b) { b.classList.toggle('on', b.getAttribute('data-st') === W.tab); });
    if (W.tab === 'auth') return;
    if (W.tab === 'ref') { var qf = document.activeElement && document.activeElement.id === 'wr_refq', cp = qf ? document.activeElement.selectionStart : 0; if (!document.getElementById('wr_refbox')) host.innerHTML = renderRefsTab(); renderRefList(); if (qf) { var qi = document.getElementById('wr_refq'); qi.focus(); qi.setSelectionRange(cp, cp); } }
    else host.innerHTML = W.tab === 'plan' ? renderPlan() : renderFigs();
    var fm = document.getElementById('wr_figs_main'); if (fm && W.tab !== 'fig') fm.innerHTML = renderFigs(); else if (fm) fm.innerHTML = host.innerHTML;
  }
  window.wrLayout = function (tab) { wrGo('journal'); setTimeout(function () { openRule(tab || 'page', true); }, 60); };
  // step 1: the rules in six boxes; a click opens that rule to change it, "Back" returns to the boxes
  // a rule opens alone, in its own line; a second click, Done or another rule closes it
  function openRule(tab, keep) {
    var row = tab && $('.wr2-rrow[data-rule="' + tab + '"]'), was = row && row.classList.contains('open');
    $$('.wr2-rrow.open').forEach(function (r) { r.classList.remove('open'); });
    W.openRule = row && (!was || keep) ? tab : ''; var smp = document.getElementById('wr_sample'); if (smp) smp.setAttribute('data-hl', W.openRule);
    if (row && (!was || keep)) { row.classList.add('open'); preview(); renderRefs(); setTimeout(function () { row.scrollIntoView({ block: 'nearest', behavior: 'smooth' }); }, 30); }
  }
  window.wrRule = function (tab) { openRule(tab, false); };
  // back to what the chosen journal says, for this rule only
  window.wrRuleReset = function (tab) {
    var row = $('.wr2-rrow[data-rule="' + tab + '"]'), pr = presetOf(W.fmt.preset) || presetOf('standard') || {}, d = (W.cfg && W.cfg.defaults) || {}; if (!row) return;
    $$('[data-f]', row).forEach(function (el) { var f = el.getAttribute('data-f'); W.fmt[f] = pr[f] != null ? pr[f] : d[f]; });
    if (tab === 'head') delete W.fmt.titles;
    if (tab === 'abs') structureAbstract(true);
    if (tab === 'ref' && pr.cite == null) refDefaults(W.fmt.ref);
    fmtToForm(); applyFmt(); changed(); toast('This rule is back to what the journal asks.');
  };
  window.wrToCard = function (id) { var e = document.getElementById(id); if (e) e.scrollIntoView({ block: 'start', behavior: 'smooth' }); };
  window.wrAllParts = function () { var d = document.getElementById('wr_allparts'); if (!d) return; d.open = true; d.classList.add('show'); setTimeout(function () { d.scrollIntoView({ block: 'start', behavior: 'smooth' }); }, 30); };
  function renderRules() {
    var f = W.fmt; if (!f) return;
    var lh = { 1: 'Single spacing', 1.5: '1.5 spacing', 2: 'Double spacing' }[+f.lh] || f.lh + ' spacing', mg = { 0.8: '2 cm', 1: '2.54 cm', 1.2: '3 cm' }[+f.margin] || f.margin + ' in';
    var STY = { vancouver: 'Vancouver', ama: 'AMA', apa: 'APA', harvard: 'Harvard', chicago: 'Chicago', ieee: 'IEEE', nature: 'Nature', abnt: 'ABNT' }, CI = { to: '0.78 to 1.20', dash: '0.78–1.20', comma: '0.78, 1.20', bracket: '[0.78; 1.20]' };
    var CT = { brackets: '[1]', paren: '(1)', super: 'superscript', authoryear: '(Author, year)' }, H = { bold: 'Bold', 'bold-caps': 'Bold capitals', caps: 'Capitals' }, HET = { i2tau: 'I² and τ²', i2: 'I² only', q: 'with Q' };
    var R = { page: [f.font + ' ' + f.size, lh + ' · ' + mg + ' margins'], ref: [(STY[f.ref] || f.ref) + ' · ' + (CT[f.cite] || f.cite), f.ref_order === 'alpha' ? 'Alphabetical list' : 'In the order cited'],
      abs: [f.abs === 'structured' ? 'Structured' : 'One paragraph', f.abs === 'structured' ? absHeads().join(' · ') : ''], num: [CI[f.ci] || f.ci, (f.pstyle || '') + ' · ' + (HET[f.het] || '')],
      head: [H[f.h1] || f.h1, f.numbered ? 'Numbered' : 'Not numbered'], fig: [f.figs === 'inline' ? 'In the text' : 'At the end', f.legends === 'page' ? 'Legends on a separate page' : 'Legends under each figure'] };
    var TP = [f.tp_authors && 'authors', f.tp_affil && 'affiliations', f.tp_corr && 'corresponding author', f.tp_running && 'running title', f.tp_kw && 'keywords'].filter(function (x) { return x; });
    R.tp = [TP.length ? TP[0].charAt(0).toUpperCase() + TP.slice(0, 3).join(', ').slice(1) : 'Title only', TP.length > 3 ? 'and ' + TP.slice(3).join(', ') : ''];
    var cnt = f.count === 'chars' ? 'characters' : f.count === 'chars_sp' ? 'characters with spaces' : 'words';
    R.lim = ['Abstract ' + (+f.abs_words ? nfmt(f.abs_words) : 'no limit') + ' · main text ' + (+f.main_words ? nfmt(f.main_words) : 'no limit'), 'Counted in ' + cnt];
    if (f.abs === 'structured' || f.abs === 'unstructured') R.abs[1] = (R.abs[1] ? R.abs[1] + ' · ' : '') + (+f.abs_words ? 'at most ' + nfmt(f.abs_words) + ' words' : 'no limit');
    $$('.wr2-rrow').forEach(function (b) { var r = R[b.getAttribute('data-rule')]; if (!r) return; $('.vb', b).textContent = r[0]; $('.vs', b).textContent = r[1] ? ' · ' + r[1] : ''; });
    renderSample();
  }
  // the page beside The rules: a real page width at the real font size, scaled to fit, written again on every change
  function renderSample() {
    var host = document.getElementById('wr_sample'), f = W.fmt; if (!host || !f) return;
    var T = function (k) { return (f.titles && f.titles[k]) || SECN[k]; }, num = { methods: 2, results: 3, discussion: 4 };
    var h1 = function (k) { var t = (f.numbered ? (k === 'abstract' ? '' : (num[k] || 1) + '. ') : '') + (k === 'abstract' ? 'Abstract' : k === 'refs' ? 'References' : T(k)); return '<div class="sh1" data-part="head">' + esc(t) + '</div>'; };
    var h2 = '<div class="sh2" data-part="head">' + (f.numbered ? '2.1 ' : '') + 'Statistical analysis</div>';
    var abs = f.abs === 'structured' ? absHeads().map(function (h, i) { return '<p class="ab"><b>' + esc(h) + ':</b> ' + ['Example text of the background.', 'Example text of the methods.', 'Example text of the results.', 'Example text of the conclusions.'][Math.min(i, 3)] + '</p>'; }).join('') : '<p class="ab">One paragraph with the background, the methods, the results and the conclusions of the review.</p>';
    var ex = W.lib[citedOrder()[0]] || W.libList.filter(function (r) { return r.g === 'inc'; })[0], numeric = f.cite !== 'authoryear';
    var cite = !ex ? '' : numeric ? (f.cite === 'super' ? '<sup>1</sup>' : f.cite === 'paren' ? ' (1)' : ' [1]') : ' (' + auYear(ex) + ')';
    var res = 'The pooled risk ratio was ' + fmtNum(0.97) + ' (95% CI ' + ciTxt(0.78, 1.20) + '; ' + pTxt(0.74) + '), with I² = 78%' + (f.het === 'i2' ? '' : '; τ² = ' + fmtNum(0.065, 3)) + (f.het === 'q' ? '; Q ' + pTxt(0.01) : '') + ', in ' + thou(1736) + ' patients' + cite + '.';
    var tp = '<div class="tp" data-part="tp"><p class="c b">[Title of the manuscript]</p>' + (f.tp_authors ? '<p class="c">[Authors' + (f.tp_affil ? ', with their affiliations' : '') + ']</p>' : '') + (f.tp_corr ? '<p class="c">[Corresponding author]</p>' : '') + (f.tp_running ? '<p>Running title: [short title]</p>' : '') + (f.tp_kw ? '<p>Keywords: [up to ' + (f.kw || 5) + ']</p>' : '') + '</div>';
    var ref = ex ? '<div data-part="ref">' + h1('refs') + '<p class="' + (numeric ? 'rn' : 'rh') + '">' + (numeric ? '1. ' : '') + refEntry(ex) + '</p></div>' : '';
    var fig = '<p class="fg" data-part="fig">' + (f.figs === 'inline' ? '[Figure 1 sits here, in the text' : '[Figure 1 goes at the end of the paper') + (f.legends === 'page' ? ', its legend on a separate page]' : ', with its legend under it]') + '</p>';
    var html = tp + '<div data-part="abs">' + h1('abstract') + abs + '</div>' + h1('methods') + h2 + '<p class="tx" data-part="page">The studies were pooled with a random-effects model. Heterogeneity was measured with I²; a funnel plot looked for small-study effects.</p>' +
      h1('results') + '<p class="tx" data-part="num">' + res + '</p>' + fig + ref;
    var wIn = f.paper === 'a4' ? 8.27 : 8.5, pg = '<div class="pg h1-' + (f.h1 || 'bold') + ' h2-' + (f.h2 || 'bold-italic') + (f.lines ? ' lines' : '') + '" style="width:' + wIn + 'in;padding:' + (+f.margin || 1) + 'in;font-family:' + fam(f.font) + ';font-size:' + f.size + 'pt;line-height:' + f.lh + ';text-align:' + (f.align || 'left') + ';--ind:' + (Number(f.indent) || 0) + 'in;--psp:' + (Number(f.pspace) || 0) + 'pt">' + html + (f.pages ? '<div class="pn">1</div>' : '') + '</div>';
    host.innerHTML = pg;
    var page = host.firstChild, sc = Math.min(1, host.clientWidth / page.offsetWidth); page.style.transform = 'scale(' + sc + ')'; host.style.height = Math.ceil(page.offsetHeight * sc) + 'px';
    host.setAttribute('data-hl', W.openRule || '');
  }
  window.addEventListener('resize', function () { renderSample(); });
  // the page is scaled to its box: redo it whenever the box changes size (a rule opens, the side bar closes, the card stacks)
  (function () { if (!window.ResizeObserver) return; var w0 = 0, ro = new ResizeObserver(function (en) { var w = Math.round(en[0].contentRect.width); if (w && w !== w0) { w0 = w; renderSample(); } });
    var hook = function () { var h = document.getElementById('wr_sample'); if (h && !h._ro) { h._ro = 1; ro.observe(h); } else if (!h) setTimeout(hook, 800); }; hook(); })();
  // a click on the page opens it at full size, readable; a second click or Esc closes it
  window.wrSampleBig = function (on) { var w = $('.wr2-sample'); if (!w) return; w.classList.toggle('big', on == null ? !w.classList.contains('big') : !!on); renderSample(); };
  document.addEventListener('keydown', function (e) { if (e.key === 'Escape') { var w = $('.wr2-sample.big'); if (w) window.wrSampleBig(false); } });
  // the two halves of Plan, and of Figures and supplement
  window.wrSub = function (pane, sub) { var el = $('.wr-pane[data-pane="' + pane + '"]'); if (!el) return; el.setAttribute('data-sub', sub); try { localStorage.setItem('ponderis_wr_sub_' + pane, sub); } catch (e) {} window.scrollTo(0, 0); };
  function initSubs() { [['outline', 'story'], ['supp', 'fig']].forEach(function (x) { var el = $('.wr-pane[data-pane="' + x[0] + '"]'); if (!el || el.getAttribute('data-sub')) return; var v = x[1]; try { v = localStorage.getItem('ponderis_wr_sub_' + x[0]) || x[1]; } catch (e) {} el.setAttribute('data-sub', v); }); }
  function insertChip(i) {
    var c = (W.chips || [])[i]; if (!c) return; var p = page(); p.focus();
    if (W.range && p.contains(W.range.startContainer)) { var s = window.getSelection(); s.removeAllRanges(); s.addRange(W.range); }
    else { var se = sectionEl(W.curSec), b = se && $('.wr-body', se); if (!b) return; var last = b.lastElementChild; if (!last || last.tagName !== 'P' || last.closest('.wr-lb')) { last = document.createElement('p'); last.innerHTML = '<br>'; b.appendChild(last); }
      var r = document.createRange(); r.selectNodeContents(last); r.collapse(false); var s2 = window.getSelection(); s2.removeAllRanges(); s2.addRange(r); }
    var t = cursorTarget(); if (t && t.el && isText(t.el)) { toast('Put the cursor in your own text first: this paragraph is a draft from the project.'); return; }
    document.execCommand('insertText', false, c.text); saveRange(); changed();
  }
  // ---------------------------------------------------------------- references: cite in the text, the list built in the chosen style
  // W.lib: the library from the server (records of the review, your own references). A citation in the text is
  // <span class="wr-cite" data-refs="r12,u3">; its text and the list at the end are written again from W.lib and W.fmt.
  W.lib = {}; W.libList = []; W.refq = ''; W.refNeed = {};
  var NUMERIC = { vancouver: 1, ama: 1, ieee: 1, nature: 1 };
  function refById(id) { return W.lib[id]; }
  function fold(s) { return String(s || '').normalize('NFD').replace(/[̀-ͯ]/g, '').toLowerCase(); }
  function ini(i, dots, sp) { var a = String(i || '').split(''); return a.map(function (c) { return c + (dots ? '.' : ''); }).join(sp ? ' ' : ''); }
  function auList(r, fmtOne, sep, last, max) {
    var A = r.a || []; if (!A.length) return '';
    var lim = (+W.fmt.etal || 6) >= 99 ? 999 : (+W.fmt.etal || 6), cut = A.length > lim ? A.slice(0, max != null ? max : lim) : A, etal = A.length > cut.length;
    var parts = cut.map(fmtOne);
    if (etal) return parts.join(sep) + (sep === '; ' ? '; ' : ', ') + 'et al.';
    if (parts.length > 1 && last) return parts.slice(0, -1).join(sep) + last + parts[parts.length - 1];
    return parts.join(sep);
  }
  function jn(r) { return W.fmt.ref === 'vancouver' || W.fmt.ref === 'ama' || W.fmt.ref === 'nature' || W.fmt.ref === 'ieee' ? (r.ja || r.j || '') : (r.j || r.ja || ''); }
  function doiTxt(r, pre) { if (!W.fmt.doi && W.fmt.doi !== undefined) return ''; return r.doi ? pre + esc(r.doi) : (r.url ? ' ' + esc(r.url) : ''); }
  function vip(r, style) {
    var v = r.v || '', n = r.n || '', p = (r.p || '').replace(/-/g, '–');
    if (style === 'vancouver') return (r.y || '') + (v ? ';' + v : '') + (n ? '(' + n + ')' : '') + (p ? ':' + p : '');
    if (style === 'ama') return (r.y || '') + (v ? ';' + v : '') + (n ? '(' + n + ')' : '') + (p ? ':' + p : '');
    return '';
  }
  // one entry of the list, as HTML
  function refEntry(r) {
    var s = W.fmt.ref || 'vancouver', t = esc(r.t || ''), j = esc(jn(r)), y = esc(r.y || 'n.d.'), v = esc(r.v || ''), n = esc(r.n || ''), p = esc((r.p || '').replace(/-/g, '–'));
    var A = r.a || [];
    var dot = function (x) { return x ? (/\.$/.test(x) ? x + ' ' : x + '. ') : ''; };
    if (s === 'vancouver') return dot(auList(r, function (a) { return esc(a.f) + (a.i ? ' ' + esc(a.i) : ''); }, ', ')) + t + '. ' + (j ? j + '. ' : '') + esc(vip(r, s)) + '.' + doiTxt(r, ' doi:');
    if (s === 'ama') return dot(auList(r, function (a) { return esc(a.f) + (a.i ? ' ' + esc(a.i) : ''); }, ', ', null, (r.a || []).length > (+W.fmt.etal || 6) ? 3 : null)) + t + '. ' + (j ? '<i>' + j + '</i>. ' : '') + esc(vip(r, s)) + '.' + doiTxt(r, ' doi:');
    if (s === 'apa') return auList(r, function (a) { return esc(a.f) + (a.i ? ', ' + ini(a.i, true, true) : ''); }, ', ', ', &amp; ') + ' (' + y + '). ' + t + '. ' + (j ? '<i>' + j + '</i>' : '') + (v ? ', <i>' + v + '</i>' : '') + (n ? '(' + n + ')' : '') + (p ? ', ' + p : '') + '.' + doiTxt(r, ' https://doi.org/');
    if (s === 'harvard') return auList(r, function (a) { return esc(a.f) + (a.i ? ', ' + ini(a.i, true, false) : ''); }, ', ', ' and ') + ' (' + y + ') ‘' + t + '’, ' + (j ? '<i>' + j + '</i>' : '') + (v ? ', ' + v : '') + (n ? '(' + n + ')' : '') + (p ? ', pp. ' + p : '') + '.' + doiTxt(r, ' doi:');
    if (s === 'chicago') return auList(r, function (a, k) { return k === 0 ? esc(a.f) + (a.i ? ', ' + ini(a.i, true, true) : '') : (a.i ? ini(a.i, true, true) + ' ' : '') + esc(a.f); }, ', ', ', and ') + '. ' + y + '. “' + t + '.” ' + (j ? '<i>' + j + '</i>' : '') + (v ? ' ' + v : '') + (n ? ' (' + n + ')' : '') + (p ? ': ' + p : '') + '.' + doiTxt(r, ' https://doi.org/');
    if (s === 'ieee') return auList(r, function (a) { return (a.i ? ini(a.i, true, true) + ' ' : '') + esc(a.f); }, ', ', ', and ') + ', “' + t + ',” ' + (j ? '<i>' + j + '</i>, ' : '') + (v ? 'vol. ' + v + ', ' : '') + (n ? 'no. ' + n + ', ' : '') + (p ? 'pp. ' + p + ', ' : '') + y + '.' + doiTxt(r, ' doi: ');
    if (s === 'nature') return auList(r, function (a) { return esc(a.f) + (a.i ? ', ' + ini(a.i, true, true) : ''); }, ', ', ' &amp; ') + ' ' + t + '. ' + (j ? '<i>' + j + '</i> ' : '') + (v ? '<b>' + v + '</b>' + (p ? ', ' : ' ') : '') + (p ? p + ' ' : '') + '(' + y + ').' + doiTxt(r, ' https://doi.org/');
    if (s === 'abnt') {
      var lim = (+W.fmt.etal || 6) >= 99 ? 999 : 3, AA = A.length > lim ? A.slice(0, 1) : A;
      var au = AA.map(function (a) { return esc(String(a.f).toUpperCase()) + (a.i ? ', ' + ini(a.i, true, true) : ''); }).join('; ') + (A.length > AA.length ? ' et al' : '');
      return (au ? au + '. ' : '') + t + '. ' + (j ? '<b>' + j + '</b>, ' : '') + (v ? 'v. ' + v + ', ' : '') + (n ? 'n. ' + n + ', ' : '') + (p ? 'p. ' + p + ', ' : '') + y + '.' + doiTxt(r, ' DOI: ');
    }
    return t;
  }
  // in the text, author and year: (Silva et al., 2020), ABNT (SILVA et al., 2020)
  function auYear(r) {
    var A = r.a || [], s = W.fmt.ref, up = s === 'abnt', f = function (a) { return up ? String(a.f).toUpperCase() : a.f; };
    var who = !A.length ? (r.t || '').split(' ').slice(0, 3).join(' ') : A.length === 1 ? f(A[0]) : A.length === 2 ? f(A[0]) + (up ? '; ' : s === 'apa' ? ' & ' : ' and ') + f(A[1]) : f(A[0]) + ' et al.';
    return esc(who) + (s === 'chicago' ? ' ' : ', ') + esc(r.y || 'n.d.');
  }
  function citeNodes() { var p = page(); return p ? $$('.wr-cite', p) : []; }
  function citedOrder() {
    var seen = {}, ids = [];
    citeNodes().forEach(function (c) { (c.getAttribute('data-refs') || '').split(',').forEach(function (id) { if (id && !seen[id] && W.lib[id]) { seen[id] = 1; ids.push(id); } }); });
    if (W.fmt.ref_order === 'alpha') ids.sort(function (x, y) { var a = W.lib[x], b = W.lib[y], ka = fold(((a.a || [])[0] || {}).f || a.t) + ' ' + (a.y || '') + ' ' + fold(a.t), kb = fold(((b.a || [])[0] || {}).f || b.t) + ' ' + (b.y || '') + ' ' + fold(b.t); return ka < kb ? -1 : ka > kb ? 1 : 0; });
    return ids;
  }
  function compress(nums) { nums = nums.slice().sort(function (a, b) { return a - b; }); var out = [], i = 0;
    while (i < nums.length) { var j = i; while (j + 1 < nums.length && nums[j + 1] === nums[j] + 1) j++; out.push(j - i >= 2 ? nums[i] + '–' + nums[j] : j > i ? nums[i] + ',' + nums[j] : String(nums[i])); i = j + 1; }
    return out.join(','); }
  // merge citations that touch ("[1] [2]" becomes "[1,2]") so a second click on Cite adds to the same place
  function mergeCites() {
    citeNodes().forEach(function (c) {
      if (!c.parentNode) return; var prev = c.previousSibling, gap = [];
      while (prev && prev.nodeType === 3 && !prev.nodeValue.replace(/[\s ]/g, '')) { gap.push(prev); prev = prev.previousSibling; }
      if (prev && prev.nodeType === 1 && prev.classList.contains('wr-cite')) {
        var ids = (prev.getAttribute('data-refs') || '').split(',').concat((c.getAttribute('data-refs') || '').split(',')).filter(function (x, k, a) { return x && a.indexOf(x) === k; });
        prev.setAttribute('data-refs', ids.join(',')); gap.forEach(function (g) { g.remove(); }); c.remove();
      }
    });
  }
  function renderRefs() {
    var p = page(); if (!p || !W.fmt) return;
    mergeCites();
    var ids = citedOrder(), num = {}, numeric = W.fmt.cite !== 'authoryear';
    ids.forEach(function (id, k) { num[id] = k + 1; });
    citeNodes().forEach(function (c) {
      var rs = (c.getAttribute('data-refs') || '').split(',').filter(function (x) { return x; }), known = rs.filter(function (x) { return W.lib[x]; });
      var html;
      if (!known.length) html = W.libList.length ? '[reference removed]' : '[…]';
      else if (numeric) { var t = compress(known.map(function (x) { return num[x]; })); html = W.fmt.cite === 'super' ? '<sup>' + t + '</sup>' : W.fmt.cite === 'paren' ? '(' + t + ')' : '[' + t + ']'; }
      else { var ks = known.slice().sort(function (a, b) { return (num[a] || 0) - (num[b] || 0); }); html = '(' + ks.map(function (x) { return auYear(W.lib[x]); }).join('; ') + ')'; }
      if (c.innerHTML !== html) c.innerHTML = html;
      c.classList.toggle('bad', !known.length);
      c.title = known.map(function (x) { var r = W.lib[x]; return (((r.a || [])[0] || {}).f || '') + ' ' + (r.y || '') + ': ' + (r.t || ''); }).join('\n');
    });
    // the list at the end, built from the citations
    var sec = sectionEl('refs'), body = sec && $('.wr-body', sec);
    if (body) {
      var box = $('.wr-reflist', body), over = {}; W.refOver = {};
      if (!ids.length) { if (box) box.remove(); }
      else {
        if (!box) { box = document.createElement('div'); box.className = 'wr-reflist'; body.insertBefore(box, body.firstChild); }
        box.setAttribute('contenteditable', 'false');
        var sig = (numeric ? 'n' : 'a') + '|' + ids.join(',');
        var entry = function (id) { var tag = numeric ? 'li' : 'p', ed = over[id] != null; return '<' + tag + (numeric ? '' : ' class="wr-hang"') + ' data-ref="' + id + '"' + (ed ? ' data-edited="1"' : '') + '>' + (ed ? over[id] : refEntry(W.lib[id])) + '</' + tag + '>'; };
        if (box.getAttribute('data-sig') !== sig || !$('[data-ref]', box)) {
          box.innerHTML = numeric ? '<ol class="wr-refs wr-refs-auto">' + ids.map(entry).join('') + '</ol>' : ids.map(entry).join('');
          box.setAttribute('data-sig', sig);
        } else ids.forEach(function (id) { var el = $('[data-ref="' + id + '"]', box); if (!el) return; el.removeAttribute('data-edited'); var h1 = refEntry(W.lib[id]); if (el.innerHTML !== h1) el.innerHTML = h1; });
      }
      // your own typed list goes on after the built one
      $$('ol.wr-refs:not(.wr-refs-auto)', body).forEach(function (ol) { if (numeric && ids.length) ol.setAttribute('start', ids.length + 1); else ol.removeAttribute('start'); });
    }
    // details still missing for cited records: ask the server to read them by DOI, once
    var need = ids.filter(function (id) { var r = W.lib[id]; return r && r.g !== 'own' && !r.full && r.doi && !W.refNeed[id]; });
    if (need.length) { need.forEach(function (id) { W.refNeed[id] = 1; }); send('wr_ref_need', { ids: need, r: Math.random() }); }
    var pv = document.getElementById('wr_ref_prev');
    if (pv) { var ex = W.lib[ids[0]] || W.libList.filter(function (r) { return r.g === 'inc'; })[0];
      pv.innerHTML = ex ? '<div class="it">In the text: <b>' + (numeric ? (W.fmt.cite === 'super' ? 'text<sup>1</sup>' : W.fmt.cite === 'paren' ? 'text (1)' : 'text [1]') : 'text (' + auYear(ex) + ')') + '</b></div><div class="en">' + (numeric ? '1. ' : '') + refEntry(ex) + '</div>' : 'No reference yet.'; }
    if (W.tab === 'ref') renderRefList();
    renderSample();
  }
  // the default way of citing for each style: numbers for Vancouver, AMA, IEEE and Nature; author and year for the others
  function refDefaults(style) {
    var c = { vancouver: 'brackets', ama: 'super', ieee: 'brackets', nature: 'super', apa: 'authoryear', harvard: 'authoryear', chicago: 'authoryear', abnt: 'authoryear' }[style] || 'brackets';
    W.fmt.cite = c; W.fmt.ref_order = c === 'authoryear' ? 'alpha' : 'cite';
  }
  function insertRef(id) {
    var p = page(); if (!p || !W.lib[id]) return;
    p.focus(); if (W.range && p.contains(W.range.startContainer)) { var s = window.getSelection(); s.removeAllRanges(); s.addRange(W.range); }
    else { var se = sectionEl(W.curSec || 'discussion') || sectionEl('intro'), b = se && $('.wr-body', se); if (!b) return; var last = b.lastElementChild;
      if (!last || last.tagName !== 'P' || last.closest('.wr-lb')) { last = document.createElement('p'); last.innerHTML = '<br>'; b.appendChild(last); }
      var r = document.createRange(); r.selectNodeContents(last); r.collapse(false); var s2 = window.getSelection(); s2.removeAllRanges(); s2.addRange(r); }
    var t = cursorTarget(); if (t && t.el && isText(t.el)) { toast('Put the cursor in your own text first: this paragraph is a draft from the project.'); return; }
    // inserted as nodes, so the citation always lands inside the paragraph, right where the cursor is
    var sel = window.getSelection(), rg = sel.getRangeAt(0); rg.deleteContents();
    var sup = W.fmt.cite === 'super', span = document.createElement('span'); span.className = 'wr-cite'; span.setAttribute('contenteditable', 'false'); span.setAttribute('data-refs', id); span.textContent = '[…]';
    var pre = rg.startContainer.nodeType === 3 ? rg.startContainer.nodeValue.slice(0, rg.startOffset) : '', needSp = !sup && pre && !/[\s\u00a0]$/.test(pre);
    var post = rg.endContainer.nodeType === 3 ? rg.endContainer.nodeValue.slice(rg.endOffset, rg.endOffset + 1) : '', tail = !sup && !/^[.,;:)\]!?\u00a0\s]/.test(post);
    var after = document.createTextNode(tail ? '\u00a0' : '\u200b');
    rg.insertNode(after); rg.insertNode(span); if (needSp) rg.insertNode(document.createTextNode('\u00a0'));
    var r2 = document.createRange(); r2.setStartAfter(after); r2.collapse(true); sel.removeAllRanges(); sel.addRange(r2);
    saveRange(); renderRefs(); changed();
  }
  // take a reference out of one citation, or out of every citation in the text
  function uncite(span, id) {
    var ids = (span.getAttribute('data-refs') || '').split(',').filter(function (x) { return x && x !== id; });
    if (ids.length) { span.setAttribute('data-refs', ids.join(',')); return; }
    var nx = span.nextSibling; if (nx && nx.nodeType === 3 && /^[\u00a0\u200b]/.test(nx.nodeValue)) nx.nodeValue = nx.nodeValue.slice(1);
    var pv = span.previousSibling; if (pv && pv.nodeType === 3 && /\u00a0$/.test(pv.nodeValue)) pv.nodeValue = pv.nodeValue.slice(0, -1);
    span.remove();
  }
  function unciteAll(id) { var n = 0; citeNodes().forEach(function (c) { if ((c.getAttribute('data-refs') || '').split(',').indexOf(id) >= 0) { uncite(c, id); n++; } });
    if (W.refOver) delete W.refOver[id]; closeCitePop(); renderRefs(); changed(); return n; }
  function closeCitePop() { var p = document.getElementById('wr_citepop'); if (p) p.remove(); W.popCite = null; }
  function openCitePop(span) {
    closeCitePop(); W.popCite = span;
    var ids = (span.getAttribute('data-refs') || '').split(',').filter(function (x) { return x; }), box = document.createElement('div'); box.id = 'wr_citepop'; box.className = 'wr-citepop';
    box.innerHTML = '<div class="h">In this citation</div>' + ids.map(function (id) { var r = W.lib[id]; return '<div class="r"><span><b>' + esc(r ? refShort(r) : 'Removed reference') + '</b><small>' + esc(r ? r.t : '') + '</small></span><button type="button" data-uncite="' + id + '" title="Take this reference out of the citation">Remove</button></div>'; }).join('') +
      '<div class="f"><button type="button" data-uncite-all="1">Remove the whole citation</button><button type="button" data-addhere="1">+ Add a reference here</button></div>';
    document.body.appendChild(box); var rc = span.getBoundingClientRect();
    box.style.top = (window.scrollY + rc.bottom + 6) + 'px'; box.style.left = Math.max(8, Math.min(window.innerWidth - box.offsetWidth - 8, window.scrollX + rc.left)) + 'px';
  }
  function refShort(r) { var A = r.a || []; return (A.length ? A[0].f + (A.length > 1 ? ' et al.' : '') : '—') + (r.y ? ' ' + r.y : ''); }
  function refRow(r, cited) {
    var n = cited[r.id];
    return '<div class="wr3-it wr-refit"><span class="ic ' + (n ? 'ok' : 'todo') + '">' + (n ? esc(String(n.label)) : '') + '</span><span class="t" title="' + esc(r.t) + '"><b>' + esc(refShort(r)) + '</b><small>' + esc(r.t) + (r.j ? ' · ' + esc(r.ja || r.j) : '') + '</small></span>' +
      '<span class="acts">' + (n ? '<button type="button" class="more" data-uncite-ref="' + r.id + '" title="Remove it from the text" aria-label="Remove it from the text">×</button>' : '') + (r.g === 'own' ? '<button type="button" class="more" data-refedit="' + r.id + '" title="Edit" aria-label="Edit">✎</button>' + (n ? '' : '<button type="button" class="more" data-refdel="' + r.id + '" title="Delete" aria-label="Delete">×</button>') : '') +
      '<button type="button" class="add" data-refcite="' + r.id + '">Cite</button></span></div>';
  }
  function refForm(o) {
    o = o || {}; var A = (o.a || []).map(function (a) { return a.f + (a.i ? ' ' + a.i : ''); }).join('; ');
    var f = function (k, lab, v, ph) { return '<label class="wr2-fl"><span>' + lab + '</span><input type="text" data-rf="' + k + '" value="' + esc(v || '') + '" placeholder="' + esc(ph || '') + '"></label>'; };
    return '<div class="wr-refform" data-id="' + esc(o.id || '') + '"><b>' + (o.id ? 'Edit the reference' : 'Add a reference') + '</b>' +
      (o.id ? '' : '<div class="row"><input type="text" data-rf="doi1" placeholder="Paste a DOI, e.g. 10.1056/NEJMoa…"><button type="button" class="wr2-pill pri" data-refdoi="1">Find</button></div><div class="or">or type it</div>') +
      f('a', 'Authors', A, 'Silva JP; Souza MA') + f('t', 'Title', o.t) + f('j', 'Journal, book or site', o.j) +
      '<div class="g3">' + f('y', 'Year', o.y) + f('v', 'Volume', o.v) + f('n', 'Issue', o.n) + '</div><div class="g2">' + f('p', 'Pages', o.p, '120-8') + f('doi', 'DOI', o.doi) + '</div>' + f('url', 'Link (for a website)', o.url) +
      '<div class="btns"><button type="button" class="wr2-pill pri" data-refsave="1">' + (o.id ? 'Save' : 'Save and cite') + '</button><button type="button" class="wr2-pill" data-refcancel="1">Cancel</button></div></div>';
  }
  function renderRefList() {
    var box = document.getElementById('wr_refbox'); if (!box) return;
    var ids = citedOrder(), numeric = W.fmt.cite !== 'authoryear', cited = {};
    ids.forEach(function (id, k) { cited[id] = { label: numeric ? k + 1 : '✓' }; });
    var q = fold(W.refq), match = function (r) { return !q || fold(refShort(r) + ' ' + r.t + ' ' + (r.j || '') + ' ' + (r.doi || '') + ' ' + (r.pmid || '')).indexOf(q) >= 0; };
    var h = '';
    if (W.refForm) h += refForm(W.refForm === 'new' ? null : W.lib[W.refForm]);
    if (ids.length && !q) h += '<div class="wr3-grp">Cited in the text <small>' + ids.length + '</small></div>' + ids.map(function (id) { return refRow(W.lib[id], cited); }).join('');
    var own = W.libList.filter(function (r) { return r.g === 'own' && match(r) && (q || !cited[r.id]); }),
        inc = W.libList.filter(function (r) { return r.g === 'inc' && match(r) && (q || !cited[r.id]); }),
        rec = q ? W.libList.filter(function (r) { return r.g === 'rec' && match(r); }).slice(0, 40) : [];
    if (own.length) h += '<div class="wr3-grp">Added by you <small>' + own.length + '</small></div>' + own.map(function (r) { return refRow(r, cited); }).join('');
    if (inc.length) h += '<div class="wr3-grp">Studies included in the review <small>' + inc.length + '</small></div>' + inc.map(function (r) { return refRow(r, cited); }).join('');
    if (rec.length) h += '<div class="wr3-grp">Other records of the screening <small>' + rec.length + (rec.length === 40 ? '+' : '') + '</small></div>' + rec.map(function (r) { return refRow(r, cited); }).join('');
    if (q && !own.length && !inc.length && !rec.length) h += '<div class="wr2-empty">Nothing found. Add it as a new reference.</div>';
    if (!q && !W.libList.length) h += '<div class="wr2-empty">The references load when Writing opens.</div>';
    if (!q) h += '<div class="wr3-hint">Type to search every record of the screening, by author, title, journal, DOI or PMID.</div>';
    box.innerHTML = h;
  }
  function renderRefsTab() {
    return '<div class="wr3-body wr-refs-tab"><div class="wr-refsearch"><input type="search" id="wr_refq" placeholder="Search author, title, DOI…" value="' + esc(W.refq) + '"><button type="button" class="wr2-pill" data-refnew="1">+ New</button></div>' +
      '<div class="wr-refnote">Click <b>Cite</b> to put the reference where the cursor is. The list at the end of the paper is written for you, in the style chosen in <a href="#" onclick="wrLayout(\'ref\');return false;">Format and submit</a>.</div><div id="wr_refbox"></div></div>';
  }
  function refFormValues() { var f = $('.wr-refform'), v = {}; if (!f) return null; $$('[data-rf]', f).forEach(function (i) { v[i.getAttribute('data-rf')] = i.value; }); return { id: f.getAttribute('data-id') || '', v: v }; }

  // ---------------------------------------------------------------- editing helpers
  function saveRange() { var s = window.getSelection(), p = page(); if (s && s.rangeCount && p && p.contains(s.anchorNode)) W.range = s.getRangeAt(0).cloneRange(); }
  function caretAtStart(el) { var s = window.getSelection(); if (!s.rangeCount || !s.isCollapsed) return false; var r = s.getRangeAt(0).cloneRange(); var pre = document.createRange(); pre.selectNodeContents(el); pre.setEnd(r.startContainer, r.startOffset); return !pre.toString().length && !pre.cloneContents().querySelector('img,.wr-abl,.wr-xref'); }
  function caretAtEnd(el) { var s = window.getSelection(); if (!s.rangeCount || !s.isCollapsed) return false; var r = s.getRangeAt(0); var post = document.createRange(); post.selectNodeContents(el); post.setStart(r.endContainer, r.endOffset); return !post.toString().length; }
  function blockOfCaret() { var t = cursorTarget(); return t && t.el; }
  window.wrGo = function (pane) {
    $$('.wr-step').forEach(function (b) { b.classList.toggle('on', b.getAttribute('data-pane') === pane); });
    $$('.wr .wr-pane').forEach(function (b) { b.classList.toggle('on', b.getAttribute('data-pane') === pane); });
    var root = $('.wr2'); if (root) root.setAttribute('data-pane', pane);
    try { localStorage.setItem('ponderis_wr_pane', pane); } catch (e) {}
    window.scrollTo(0, 0); $$('.app-main, .wr2-body, .wr2').forEach(function (x) { x.scrollTop = 0; }); setTimeout(fitHeight, 0);
    initSubs(); if (pane === 'write') { sendInfo(); updateCounts(); } if (pane === 'journal') setTimeout(renderSample, 30);
  };
  window.wrFTab = function (id) { $$('.wr-ftab').forEach(function (b) { b.classList.toggle('on', b.getAttribute('data-ft') === id); }); $$('.wr-fpane').forEach(function (b) { b.classList.toggle('on', b.getAttribute('data-ft') === id); }); };
  window.wrJump = function (sec) { wrGo('write'); setTimeout(function () { var e = sectionEl(sec); if (e) { e.scrollIntoView({ block: 'start', behavior: 'smooth' }); e.classList.add('wr-flash'); setTimeout(function () { e.classList.remove('wr-flash'); }, 1600); W.curSec = sec; renderSide(); renderPaper(); } }, 80); };
  window.wrAuSave = function (id, add) {
    var f = document.querySelector('.wr2-auform[data-id="' + id + '"]'); if (!f) return; var v = {};
    $$('[data-auf]', f).forEach(function (i) { v[i.getAttribute('data-auf')] = i.value; });
    send('wr_au', { act: 'save', id: id, v: v, add: !!add, r: Math.random() });
  };
  window.wrSuppPick = function (id, on) { send('wr_supp_pick', { id: id, on: on, r: Math.random() }); };
  // your own supplement items: an image becomes a PNG in the browser so it goes into Word as it is
  window.wrSuppAdd = function (kind, id) {
    if (kind === 'table' || kind === 'text') { send('wr_supp_add', { kind: kind, r: Math.random() }); return; }
    var inp = document.getElementById('wr_supp_file'); inp.value = ''; inp.accept = kind === 'image' ? 'image/png,image/jpeg,image/webp,image/svg+xml,image/gif' : '';
    inp.onchange = function () {
      var f = inp.files && inp.files[0]; if (!f) return;
      if (f.size > 10 * 1024 * 1024) { toast('This file is too big for the supplement (at most 10 MB).'); return; }
      var rd = new FileReader();
      rd.onload = function () {
        if (kind !== 'image') { send('wr_supp_add', { kind: kind, id: id || '', name: f.name, size: f.size, mime: f.type, data: rd.result, r: Math.random() }); return; }
        var im = new Image(); im.onload = function () {
          var w = im.naturalWidth || 1200, h = im.naturalHeight || 800, sc = Math.min(1, 2400 / Math.max(w, h)), c = document.createElement('canvas'); c.width = Math.round(w * sc); c.height = Math.round(h * sc);
          var g = c.getContext('2d'); g.fillStyle = '#fff'; g.fillRect(0, 0, c.width, c.height); g.drawImage(im, 0, 0, c.width, c.height);
          var png = c.toDataURL('image/png'); send('wr_supp_add', { kind: 'image', id: id || '', name: f.name, size: f.size, mime: 'image/png', data: png, w: Math.round(c.width / 2), h: Math.round(c.height / 2), r: Math.random() });
        }; im.onerror = function () { toast('This image could not be read. Use PNG or JPG.'); }; im.src = rd.result;
      };
      rd.readAsDataURL(f);
    };
    inp.click();
  };
  // citations: figures, tables and supplement items, numbered on their own
  function citeMenu() {
    var m = document.getElementById('wr_citemenu'); if (!m) return; renumber();
    var items = [];
    $$('.wr-lb', page()).forEach(function (lb) { var id = lb.getAttribute('data-lb'); if (W.num[id] && /^[ft]_/.test(id)) items.push({ id: id, lab: W.num[id], t: (W.blocks[id] || {}).title || '' }); });
    W.supp.forEach(function (s) { items.push({ id: s.id, lab: s.short, t: s.title }); });
    m.innerHTML = items.length ? items.map(function (i) { return '<button type="button" data-cite="' + i.id + '"><b>' + esc(i.lab) + '</b> ' + esc(i.t) + '</button>'; }).join('') : '<div class="wr-citemp">Insert a figure, a table or a supplement item first.</div>';
    m.classList.toggle('on');
  }
  function insertCite(id) {
    var p = page(); p.focus(); if (W.range) { var s = window.getSelection(); s.removeAllRanges(); s.addRange(W.range); }
    var html = '<span class="wr-xref" contenteditable="false" data-ref="' + id + '">' + esc((W.num && W.num[id]) || '') + '</span>&nbsp;';
    document.execCommand('insertHTML', false, html); renumber(); changed(); var m = document.getElementById('wr_citemenu'); if (m) m.classList.remove('on');
  }

  // ---------------------------------------------------------------- the check
  function collect() {
    var p = page(), sec = {}, titles = {}, empty = [], blocks = [];
    $$('.wr-sec', p).forEach(function (s) { var id = s.getAttribute('data-sec'), b = $('.wr-body', s), t = bodyText(b); sec[id] = t; var i = secInfo(id); titles[id] = i ? i.title : id;
      var clean = t.replace(/\[[^\]]*\]/g, '').replace(/^[A-Za-z ]+:/gm, '').trim();
      if (!clean && !$('img,table', b) && ['intro', 'methods', 'results', 'discussion', 'conclusions', 'abstract', 'refs'].indexOf(id) >= 0) empty.push(id); });
    $$('.wr-lb:not(.wr-lb-f)', p).forEach(function (el) { var id = el.getAttribute('data-lb'), b = W.blocks[id], s = el.closest('.wr-sec'); blocks.push({ id: id, sec: s ? s.getAttribute('data-sec') : '', title: b ? b.title : id, stale: false }); });
    var ph = 0; $$('.wr-ph', p).forEach(function (x) { if (!x.closest('.wr-lbtag')) ph++; });
    return { sec: sec, titles: titles, empty: empty, blocks: blocks, words: counts(), placeholders: ph, n_fig: $$('.wr-cap[data-kind=Figure]', p).length, n_tab: $$('.wr-cap[data-kind=Table]', p).length, n_refs: nRefs(), has_prisma_fig: !!$('.wr-lb[data-lb="f_prisma"]', p), fmt: W.fmt };
  }
  window.wrCheck = function (ai) { if (W.bl.length) applyBlocks(W.bl, false); send('wr_check', { D: collect(), ai: !!ai, n: Date.now() }); };

  // ---------------------------------------------------------------- export
  function runs(node, st, out) {
    Array.prototype.forEach.call(node.childNodes, function (n) {
      if (n.nodeType === 3) { var t = n.nodeValue.replace(/\s+/g, ' '); if (t) out.push(Object.assign({ x: t }, st)); }
      else if (n.nodeType === 1) {
        if (n.classList.contains('wr-lbtag') || n.classList.contains('wr-gone') || n.tagName === 'SCRIPT' || n.tagName === 'STYLE') return;
        if (n.tagName === 'BR') { out.push({ br: true }); return; }
        if (n.tagName === 'INPUT') { var v = (n.value || '').trim(); if (v) out.push(Object.assign({ x: v }, st)); return; }
        var s = Object.assign({}, st), tg = n.tagName;
        if (tg === 'B' || tg === 'STRONG' || n.classList.contains('wr-abl')) s.b = true; if (tg === 'I' || tg === 'EM') s.i = true; if (tg === 'U') s.u = true; if (tg === 'SUP') s.sup = true; if (tg === 'SUB') s.sub = true;
        var fw = n.style && n.style.fontWeight; if (fw === 'bold' || parseInt(fw, 10) >= 600) s.b = true; if (n.style && n.style.fontStyle === 'italic') s.i = true;
        runs(n, s, out);
      }
    });
    return out;
  }
  function trimRuns(r) { while (r.length && r[0].x !== undefined && !r[0].x.trim()) r.shift(); if (r.length && r[0].x !== undefined) r[0].x = r[0].x.replace(/^\s+/, ''); while (r.length && r[r.length - 1].x !== undefined && !r[r.length - 1].x.trim()) r.pop(); if (r.length && r[r.length - 1].x !== undefined) r[r.length - 1].x = r[r.length - 1].x.replace(/\s+$/, ''); return r; }
  function serialize(root, secId, out) {
    out = out || [];
    Array.prototype.forEach.call(root.children, function (el) {
      var tg = el.tagName, cl = el.classList;
      if (cl.contains('wr-lbtag') || cl.contains('wr-gone') || cl.contains('wr-miss') || cl.contains('wr-mvmark')) return;
      if (tg === 'SECTION') {
        var id = el.getAttribute('data-sec'), bd = $('.wr-body', el);
        if (id !== 'title' && bd && !$('img, table', bd) && !(bd.textContent || '').replace(/\s+/g, '')) return;
        if (['refs', 'tables', 'figures'].indexOf(id) >= 0 && out.length) out.push({ t: 'pb' });
        serialize(el, id, out); if (id === 'title') out.push({ t: 'pb' }); return;
      }
      if (tg === 'H2' || tg === 'H3' || tg === 'H4' || tg === 'H1') { var l = tg === 'H2' ? 1 : tg === 'H3' ? 2 : tg === 'H4' ? 3 : 1; out.push({ t: 'h', l: l, runs: trimRuns(runs(el, {}, [])), nonum: !(secId && NUMSEC[secId]) }); return; }
      if (tg === 'HR') { out.push({ t: 'pb' }); return; }
      if (tg === 'P') { var r = trimRuns(runs(el, cl.contains('wr-ttl') ? { b: true } : {}, [])); while (r.length && r[r.length - 1].br) r.pop(); while (r.length && r[0].br) r.shift(); if (!r.length) return; out.push({ t: 'p', runs: r, align: cl.contains('wr-ttl') || cl.contains('wr-c') ? 'center' : '', hang: cl.contains('wr-hang'), big: cl.contains('wr-ttl') }); return; }
      if (tg === 'UL' || tg === 'OL') { var i = (parseInt(el.getAttribute('start'), 10) || 1) - 1; Array.prototype.forEach.call(el.children, function (li) { var rr = trimRuns(runs(li, {}, [])); if (!rr.length) return; i++; var apa = el.classList.contains('wr-refs') && (W.fmt.ref === 'apa' || W.fmt.ref === 'harvard'); out.push(apa ? { t: 'p', runs: rr, hang: true } : { t: 'li', ord: tg === 'OL', n: i, runs: rr }); }); return; }
      if (tg === 'TABLE') { var rows = []; $$('tr', el).forEach(function (tr) { rows.push(Array.prototype.map.call(tr.children, function (c) { return { runs: trimRuns(runs(c, {}, [])), head: c.tagName === 'TH' }; })); }); out.push({ t: 'tbl', rows: rows, runs: null }); return; }
      if (tg === 'FIGURE') {
        var im = $('img', el), cap = $('figcaption', el), w = im ? parseFloat(im.getAttribute('data-w')) || im.naturalWidth : 600, h = im ? parseFloat(im.getAttribute('data-h')) || im.naturalHeight : 400;
        if (secId === 'figures' && W.fmt.figs === 'end' && out.length && out[out.length - 1].t !== 'pb' && out[out.length - 1].t !== 'h') out.push({ t: 'pb' });
        out.push({ t: 'fig', src: im ? im.src : '', w: w, h: h, runs: cap ? trimRuns(runs(cap, {}, [])) : [] }); return;
      }
      if (tg === 'DIV' || tg === 'SECTION') { serialize(el, secId, out); return; }
    });
    return out;
  }
  function pageBlocks(root) {
    var out = serialize(root, null, []), res = [];
    for (var i = 0; i < out.length; i++) { var b = out[i], nx = out[i + 1]; if (b.t === 'p' && nx && nx.t === 'tbl' && b.runs && b.runs[0] && /^(Table|Supplementary Table)/.test(b.runs[0].x || '')) { nx.runs = b.runs; continue; } res.push(b); }
    return res;
  }
  window.wrExport = function (kind) {
    var root = kind === 'supp' ? document.getElementById('wr_supp_page') : page();
    if (!root) { toast(kind === 'supp' ? 'Add at least one item to the supplement first.' : 'Open the Write step first.'); return; }
    if (kind !== 'supp' && $('.wr-lb-f img[src=""]', root)) { toast('The figures are still being drawn. Try again in a moment.'); return; }
    var f = Object.assign({}, W.fmt); if (kind === 'supp') f.lh = Math.min(f.lh, 1.15);
    send('wr_export', { kind: kind, blocks: pageBlocks(root), fmt: f, title: document.title, n: Date.now() });
    toast('Preparing the .docx file…');
  };
  window.wrPrint = function (kind) {
    var root = kind === 'supp' ? document.getElementById('wr_supp_page') : page(); if (!root) { toast('Nothing to print yet.'); return; }
    var c = root.cloneNode(true); c.removeAttribute('id'); c.removeAttribute('contenteditable'); $$('.wr-lbtag, .wr-gone, .wr-lb.wr-miss, .wr-mvmark', c).forEach(function (x) { x.remove(); }); $$('[contenteditable]', c).forEach(function (x) { x.removeAttribute('contenteditable'); });
    var holder = document.createElement('div'); holder.id = 'wr_print_root'; holder.className = 'wr-print-root'; c.className += ' wr-print-page'; holder.appendChild(c); document.body.appendChild(holder); document.body.classList.add('wr-printing');
    var done = function () { document.body.classList.remove('wr-printing'); holder.remove(); window.removeEventListener('afterprint', done); };
    window.addEventListener('afterprint', done); setTimeout(function () { window.print(); }, 120);
  };

  // ---------------------------------------------------------------- wiring
  document.addEventListener('click', function (e) {
    if (!e.target.closest) return;
    var st = e.target.closest('.wr-step'); if (st) { wrGo(st.getAttribute('data-pane')); return; }
    var ft = e.target.closest('.wr-ftab'); if (ft) { wrFTab(ft.getAttribute('data-ft')); return; }
    var sg = e.target.closest('.wr-segf button'); if (sg) { var g = sg.parentElement; setF(g.getAttribute('data-f'), sg.getAttribute('data-v')); return; }
    var tb = e.target.closest('.wr2-tabs3 button'); if (tb) { W.tab = tb.getAttribute('data-st'); var hb = document.getElementById('wr_side_body'); if (hb && W.tab === 'ref') hb.innerHTML = ''; renderSide(); return; }
    var cs = e.target.closest('#wr_page .wr-cite'); if (cs) { openCitePop(cs); return; }
    var un = e.target.closest('[data-uncite]'); if (un && W.popCite) { var sp0 = W.popCite; uncite(sp0, un.getAttribute('data-uncite')); var still = document.body.contains(sp0); renderRefs(); changed(); if (still) openCitePop(sp0); else closeCitePop(); return; }
    if (e.target.closest('[data-uncite-all]') && W.popCite) { var sp1 = W.popCite; (sp1.getAttribute('data-refs') || '').split(',').forEach(function (x) { if (document.body.contains(sp1)) uncite(sp1, x); }); closeCitePop(); renderRefs(); changed(); return; }
    if (e.target.closest('[data-addhere]') && W.popCite) { var sp2 = W.popCite, rg0 = document.createRange(); rg0.setStartAfter(sp2); rg0.collapse(true); W.range = rg0; closeCitePop(); W.tab = 'ref'; var hb3 = document.getElementById('wr_side_body'); if (hb3) hb3.innerHTML = ''; renderSide(); setTimeout(function () { var qi = document.getElementById('wr_refq'); if (qi) qi.focus(); }, 30); return; }
    if (!e.target.closest('#wr_citepop')) closeCitePop();
    var ua = e.target.closest('[data-uncite-ref]'); if (ua) { var uid = ua.getAttribute('data-uncite-ref'), cnt = citeNodes().filter(function (c) { return (c.getAttribute('data-refs') || '').split(',').indexOf(uid) >= 0; }).length; if (cnt > 1 && !window.confirm('This reference is cited in ' + cnt + ' places. Take it out of all of them?')) return; unciteAll(uid); toast('The reference was taken out of the text and the list.'); return; }
    var rc = e.target.closest('[data-refcite]'); if (rc) { insertRef(rc.getAttribute('data-refcite')); return; }
    if (e.target.closest('[data-refrestore]')) { e.preventDefault(); W.refOver = {}; var bx = $('.wr-reflist'); if (bx) bx.removeAttribute('data-sig'); renderRefs(); changed(); return; }
    if (e.target.closest('[data-refnew]')) { W.refForm = 'new'; renderRefList(); return; }
    var re0 = e.target.closest('[data-refedit]'); if (re0) { W.refForm = re0.getAttribute('data-refedit'); renderRefList(); return; }
    var rd = e.target.closest('[data-refdel]'); if (rd) { if (window.confirm('Delete this reference? It is not cited in the text.')) send('wr_ref_del', { id: rd.getAttribute('data-refdel'), r: Math.random() }); return; }
    if (e.target.closest('[data-refcancel]')) { W.refForm = null; renderRefList(); return; }
    if (e.target.closest('[data-refdoi]')) { var fv = refFormValues(); if (!fv || !fv.v.doi1.trim()) { toast('Paste the DOI first.'); return; } send('wr_ref_add', { doi: fv.v.doi1.trim(), cite: true, r: Math.random() }); return; }
    if (e.target.closest('[data-refsave]')) { var fv2 = refFormValues(); if (!fv2) return; if (!fv2.v.t.trim()) { toast('Write the title first.'); return; } send('wr_ref_add', { id: fv2.id, fields: fv2.v, cite: !fv2.id, r: Math.random() }); return; }
    var ps = e.target.closest('[data-plsec]'); if (ps) { W.curSec = ps.getAttribute('data-plsec'); renderSide(); renderPaper(); return; }
    var pst = e.target.closest('[data-plstep]'); if (pst) { var ci = SECS.indexOf(W.curSec), ni2 = Math.max(0, Math.min(SECS.length - 1, (ci < 0 ? 1 : ci) + parseInt(pst.getAttribute('data-plstep'), 10))); W.curSec = SECS[ni2]; renderSide(); renderPaper(); return; }
    var mo = e.target.closest('[data-menu-open]'); if (mo) { var id0 = mo.getAttribute('data-menu-open'); W.openMenu = W.openMenu === id0 ? null : id0; renderSide(); return; }
    if (W.openMenu && !e.target.closest('.wr3-menu')) { W.openMenu = null; if (e.target.closest('#wr_side_body')) renderSide(); }
    var op = e.target.closest('[data-open]'); if (op) { var oo = op.getAttribute('data-open').split('|'); if (oo[0] === 'outline') wrGo('outline'); else if (window.ovGo) window.ovGo(oo[0], oo[1] || null); return; }
    var wm = e.target.closest('[data-write]'); if (wm) { var mid0 = wm.getAttribute('data-write'), mm = W.moves.filter(function (z) { return z.id === mid0; })[0]; if (mm) { W.building = true; var keep = mm.block; mm.block = ''; addMove(mm); mm.block = keep; W.building = false; renumber(); changed(); updateCounts(); renderSide(); var hh = $('[data-mv="' + mid0 + '"]', page()); if (hh) hh.scrollIntoView({ block: 'center', behavior: 'smooth' }); } return; }
    var sk = e.target.closest('[data-skip]'); if (sk) { W.skip = W.skip || {}; W.skip[sk.getAttribute('data-skip')] = 1; changed(); renderSide(); renderPaper(); return; }
    var us = e.target.closest('[data-unskip]'); if (us) { if (W.skip) delete W.skip[us.getAttribute('data-unskip')]; changed(); renderSide(); renderPaper(); return; }
    var rm = e.target.closest('[data-restore-mv]'); if (rm) { var mr = W.moves.filter(function (z) { return z.id === rm.getAttribute('data-restore-mv'); })[0]; if (mr) (mr.block || '').split(',').forEach(function (x) { var el = x && $('.wr-lb[data-lb="' + x + '"] [data-act=restore]', page()); if (el) el.click(); }); W.openMenu = null; renderSide(); return; }
    var lg = e.target.closest('[data-lbgo]'); if (lg) { W.openMenu = null; if (!document.querySelector('.wr-pane[data-pane=write].on')) wrGo('write'); var le = $('.wr-lb[data-lb="' + lg.getAttribute('data-lbgo') + '"]', page()); if (le) { le.scrollIntoView({ block: 'center', behavior: 'smooth' }); le.classList.add('wr-flash'); setTimeout(function () { le.classList.remove('wr-flash'); }, 1300); } renderSide(); return; }
    var jp = e.target.closest('[data-jump]'); if (jp) { wrJump(jp.getAttribute('data-jump')); return; }
    var dr = e.target.closest('[data-draft]'); if (dr) { e.stopPropagation(); var mid = dr.getAttribute('data-draft'); if (W.out) delete W.out[mid]; wrAddMove(mid); return; }
    var mg = e.target.closest('[data-mvgo]'); if (mg && (!e.target.closest('button') || e.target.closest('.wr3-menu'))) { W.openMenu = null; renderSide(); var h = $('[data-mv="' + mg.getAttribute('data-mvgo') + '"]', page()); if (h) { h.scrollIntoView({ block: 'center', behavior: 'smooth' }); h.classList.add('wr-flash'); setTimeout(function () { h.classList.remove('wr-flash'); }, 1200); } return; }
    var uo = e.target.closest('[data-unmv]'); if (uo) { e.stopPropagation(); takeOut(uo.getAttribute('data-unmv')); return; }
    var ul = e.target.closest('[data-unlb]'); if (ul) { var el0 = $('.wr-lb[data-lb="' + ul.getAttribute('data-unlb') + '"]', page()); if (el0) removeBlock(el0); renderSide(); return; }
    var chp = e.target.closest('[data-chip]'); if (chp) { insertChip(+chp.getAttribute('data-chip')); return; }
    var ci = e.target.closest('[data-cite]'); if (ci) { insertCite(ci.getAttribute('data-cite')); return; }
    if (!e.target.closest('#wr_citemenu') && !e.target.closest('.wr-tb[data-cmd=cite]')) { var cm = document.getElementById('wr_citemenu'); if (cm) cm.classList.remove('on'); }
    var a = e.target.closest('[data-act]'); if (!a) return;
    var act = a.getAttribute('data-act');
    if (act === 'detach') { var lb = a.closest('.wr-lb'); if (lb) detach(lb); }
    if (act === 'remove') { var lb2 = a.closest('.wr-lb'); if (lb2) removeBlock(lb2); }
    if (act === 'restore') { var lb3 = a.closest('.wr-lb'), b3 = lb3 && W.blocks[lb3.getAttribute('data-lb')]; if (lb3 && b3) { lb3.removeAttribute('data-edited'); var t3 = $('.wr-lbt', lb3); if (t3 && b3.ok) t3.innerHTML = b3.html; lb3.setAttribute('data-h', b3.hash); $('.wr-lbtag', lb3).outerHTML = tagHtml(b3, false); applyBlocks(W.bl, true); changed(); toast('The draft is back. It changes with the project again.'); } }
    if (act === 'seen') { Object.keys(W.updated).forEach(function (k) { $$('.wr-lb[data-lb="' + k + '"]').forEach(function (x) { x.classList.remove('wr-upd'); }); }); W.updated = {}; banner(); changed(); }
  });
  // a click on a placeholder selects it all, so the first key replaces it
  document.addEventListener('click', function (e) { var ph = e.target.closest && e.target.closest('#wr_page .wr-ph'); if (!ph || ph.closest('.wr-lb')) return; var r = document.createRange(); r.selectNodeContents(ph); var s = window.getSelection(); s.removeAllRanges(); s.addRange(r); });
  document.addEventListener('beforeinput', function (e) {
    var p = page(); if (!p || !p.contains(e.target)) return;
    var s = window.getSelection(); if (!s.rangeCount) return; var n = s.anchorNode, ph = n && (n.nodeType === 1 ? n : n.parentElement).closest('.wr-ph');
    if (ph && !ph.closest('.wr-lb') && (e.inputType === 'insertText' || e.inputType === 'insertReplacementText' || e.inputType.indexOf('delete') === 0)) {
      e.preventDefault(); var t = document.createTextNode(e.inputType.indexOf('delete') === 0 ? '' : (e.data || '')); ph.parentNode.replaceChild(t, ph);
      var r = document.createRange(); r.setStart(t, t.length); r.collapse(true); s.removeAllRanges(); s.addRange(r); changed(); return;
    }
  });
  document.addEventListener('mousedown', function (e) { if (W.armed) { W.armed.classList.remove('wr-armed'); W.armed = null; } if (e.target.closest && e.target.closest('.wr-tb')) e.preventDefault(); });
  document.addEventListener('click', function (e) {
    var b = e.target.closest && e.target.closest('.wr-tb'); if (!b) return; var cmd = b.getAttribute('data-cmd'), p = page();
    if (cmd === 'cite') { saveRange(); citeMenu(); return; }
    if (cmd === 'ref') { saveRange(); W.tab = 'ref'; var hb2 = document.getElementById('wr_side_body'); if (hb2) hb2.innerHTML = ''; renderSide(); setTimeout(function () { var qi = document.getElementById('wr_refq'); if (qi) qi.focus(); }, 30); return; }
    p.focus(); if (W.range) { var s = window.getSelection(); s.removeAllRanges(); s.addRange(W.range); }
    if (cmd === 'h3') document.execCommand('formatBlock', false, 'H3'); else if (cmd === 'p') document.execCommand('formatBlock', false, 'P'); else document.execCommand(cmd, false, null);
    saveRange(); changed();
  });
  document.addEventListener('input', function (e) {
    var p = page(); if (!p || !(e.target === p || p.contains(e.target))) return;
    var an = (window.getSelection().anchorNode || {}), ae = an.nodeType === 1 ? an : an.parentElement;
    var lbc = ae && ae.closest && ae.closest('.wr-lb-f'); if (lbc) lbc.setAttribute('data-capuser', '1');
    var lbt = ae && ae.closest && ae.closest('.wr-lb'); if (lbt && isText(lbt)) markEdited(lbt);
    changed();
  });
  document.addEventListener('selectionchange', function () { saveRange(); var s = sectionOfCursor(); if (s && s !== W.curSec && MAIN.indexOf(s) >= 0) { W.curSec = s; if (W.tab === 'plan') renderSide(); renderPaper(); } });
  document.addEventListener('change', function (e) {
    if (!e.target.closest) return;
    if (e.target.hasAttribute && e.target.hasAttribute('data-plpick')) { W.curSec = e.target.value; renderSide(); renderPaper(); var se = sectionEl(W.curSec); if (se) se.scrollIntoView({ block: 'start', behavior: 'smooth' }); return; }
    if (e.target.closest('.wr-fmtbox')) {
      var tt = e.target.getAttribute('data-ttl'); if (tt) { W.fmt.titles = W.fmt.titles || {}; W.fmt.titles[tt] = e.target.value.trim() || SECN[tt]; applyFmt(); changed(); return; }
      onFmt(e); onSec(e);
    }
  });
  document.addEventListener('input', function (e) {
    if (!e.target.classList || !e.target.classList.contains('wr3-ausearch')) return; var q = e.target.value.trim().toLowerCase();
    $$('#wr_authors_ui .wr2-au.saved').forEach(function (r) { r.style.display = !q || (r.textContent || '').toLowerCase().indexOf(q) >= 0 ? '' : 'none'; });
  });
  document.addEventListener('input', function (e) { if (e.target && e.target.id === 'wr_refq') { W.refq = e.target.value; renderRefList(); } });
  document.addEventListener('paste', function (e) {
    if (!page() || !page().contains(e.target)) return; e.preventDefault();
    var t = (e.clipboardData || window.clipboardData).getData('text/plain'); document.execCommand('insertText', false, t);
  });
  // Backspace or Delete next to a linked part first selects it; a second press removes it (and Undo brings it back)
  document.addEventListener('keydown', function (e) {
    var p = page(); if (!p || !p.contains(e.target)) return;
    if (e.key !== 'Backspace' && e.key !== 'Delete') { if (W.armed) { W.armed.classList.remove('wr-armed'); W.armed = null; } return; }
    var el = blockOfCaret(); if (!el) return;
    if (isText(el)) { var inner = $('.wr-lbt', el) || el; if ((e.key === 'Backspace' && caretAtStart(inner)) || (e.key === 'Delete' && caretAtEnd(inner))) e.preventDefault(); return; }
    var nb = e.key === 'Backspace' ? el.previousElementSibling : el.nextElementSibling;
    var edge = e.key === 'Backspace' ? caretAtStart(el) : caretAtEnd(el);
    if (!edge || !nb || !nb.classList.contains('wr-lb')) { if (W.armed) { W.armed.classList.remove('wr-armed'); W.armed = null; } return; }
    e.preventDefault();
    if (W.armed === nb && Date.now() - (W.armedAt || 0) < 8000) { W.armed = null; removeBlock(nb); return; }
    if (W.armed) W.armed.classList.remove('wr-armed');
    W.armed = nb; W.armedAt = Date.now(); nb.classList.add('wr-armed');
    toast('Press ' + (e.key === 'Backspace' ? 'Backspace' : 'Delete') + ' again to remove “' + ((W.blocks[nb.getAttribute('data-lb')] || {}).title || 'this part') + '”.');
  });

  function register() {
    if (register.done || !window.Shiny || !Shiny.addCustomMessageHandler) return; register.done = true;
    Shiny.addCustomMessageHandler('wr_cfg', function (m) { W.cfg = { sections: m.sections, presets: m.presets, defaults: m.defaults || {} }; });
    Shiny.addCustomMessageHandler('wr_presets', function (m) { if (!W.cfg) return; W.cfg.presets = Object.assign({ custom: W.cfg.presets.custom }, m.presets); if (m.pick) W.fmt.preset = m.pick; fmtToForm(); changed(); });
    Shiny.addCustomMessageHandler('wr_load', function (m) {
      var go = function () { if (!W.cfg) return setTimeout(go, 50); load(m.state || ''); var s = 'journal'; try { s = localStorage.getItem('ponderis_wr_pane') || (m.state ? 'write' : 'journal'); } catch (e) {} if (s === 'fmt') s = 'journal'; if (['journal', 'outline', 'write', 'supp', 'check'].indexOf(s) < 0) s = 'journal'; wrGo(s); };
      go();
    });
    Shiny.addCustomMessageHandler('wr_blocks', function (m) { var l = m.blocks || []; if (!Array.isArray(l)) l = [l]; applyBlocks(l, false); });
    Shiny.addCustomMessageHandler('wr_refs', function (m) { var l = Array.isArray(m.lib) ? m.lib : []; W.libList = l; W.lib = {}; l.forEach(function (r) { r.a = Array.isArray(r.a) ? r.a : (r.a ? [r.a] : []); W.lib[r.id] = r; }); renderRefs(); });
    Shiny.addCustomMessageHandler('wr_ref_added', function (m) { W.refForm = null; var go = function (k) { if (W.lib[m.id]) { if (m.cite) insertRef(m.id); else renderRefs(); } else if (k < 20) setTimeout(function () { go(k + 1); }, 150); }; go(0); });
    Shiny.addCustomMessageHandler('wr_moves', function (m) { var qq = Array.isArray(m.queue) ? m.queue : (m.queue ? [m.queue] : []); if (qq.length) setTimeout(function () { takeQueue(qq); }, 600);
      W.moves = Array.isArray(m.moves) ? m.moves : (m.moves ? [m.moves] : []); W.chips = Array.isArray(m.chips) ? m.chips : (m.chips ? [m.chips] : []); W.supp = Array.isArray(m.supp) ? m.supp : (m.supp ? [m.supp] : []); renumber(); renderSide(); updateCounts(); var ss = document.getElementById('wr_sub_supp'); if (ss) ss.textContent = W.supp.length ? W.supp.length + (W.supp.length === 1 ? ' item' : ' items') : 'Nothing yet'; });
    Shiny.addCustomMessageHandler('wr_saved', function (m) {
      // the button itself says it: "Saved" in green for a moment, then "Save" again; the time stays in its tooltip
      // the Save of the head line says it, as on every page
      if (window.phSaved) window.phSaved(m);
    });
    Shiny.addCustomMessageHandler('wr_checked', function (m) { var e = document.getElementById('wr_chk_when'); if (e) e.textContent = 'Checked at ' + m.t; var s = document.getElementById('wr_sub_check'); if (s) s.textContent = 'Checked at ' + m.t; });
    Shiny.addCustomMessageHandler('wr_fig', figArrive);
    Shiny.addCustomMessageHandler('wr_dl', function (m) { setTimeout(function () { var b = document.getElementById(m.id); if (b) b.click(); }, 150); });
  }
  // the editor fills the screen under the top bar: its height is measured, not guessed
  function fitHeight() { var r = document.querySelector('.wr2'); if (!r || !r.offsetParent) return; var top = r.getBoundingClientRect().top + window.scrollY; document.documentElement.style.setProperty('--wr2-top', Math.max(0, Math.round(top)) + 'px'); }
  window.addEventListener('resize', fitHeight); setInterval(fitHeight, 1000);
  if (window.jQuery) { jQuery(document).on('shiny:connected', register); jQuery(document).on('shiny:value', function (e) { if (e.name === 'wr_tpls') setTimeout(fmtToForm, 0); }); }
  register();
})();
