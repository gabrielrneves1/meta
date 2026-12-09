// Screening: keyboard shortcuts for the title and abstract stage and the reset of the file box after an import.
(function () {
  function tabVisible() {
    var ok = { import: 1, dups: 1, ta: 1, ft: 1, prisma: 1 }, found = null;
    document.querySelectorAll('.pm-screen .tab-pane.active[data-value]').forEach(function (a) { if (ok[a.getAttribute("data-value")] && a.offsetParent !== null) found = a.getAttribute("data-value"); });
    return found;
  }
  document.addEventListener("keydown", function (e) {
    if (e.ctrlKey || e.metaKey || e.altKey) return;
    var t = e.target; if (t && (/^(INPUT|TEXTAREA|SELECT)$/.test(t.tagName) || t.isContentEditable)) return;
    var tab = tabVisible();
    if (tab === "dups") {
      var kk = e.key.toLowerCase(), items = $('#dup_list .dup-item'), cur = items.index($('#dup_list .dup-item.on'));
      if (kk === "k") { $('.dup-merge').first().click(); }
      else if (kk === "n") { $('.dup-nd').first().click(); }
      else if ((kk === "arrowdown" || kk === "arrowright") && cur < items.length - 1) { e.preventDefault(); items.eq(cur + 1).click(); }
      else if ((kk === "arrowup" || kk === "arrowleft") && cur > 0) { e.preventDefault(); items.eq(cur - 1).click(); }
      return;
    }
    if (tab !== "ta" && tab !== "ft") return;
    var k = e.key.toLowerCase(), pre = tab === "ta" ? "scr" : "ft";
    var btn = tab === "ta" ? { i: "scr_inc", m: "scr_may", e: "scr_exc", d: "scr_discbtn", u: "scr_undobtn" }[k] : { i: "ft_inc", r: "ft_rev", e: "ft_exc" }[k];
    if (btn) { var b = document.getElementById(btn); if (b) { e.preventDefault(); b.click(); } return; }
    if (k === "arrowright" || k === "arrowleft") { e.preventDefault(); if (window.Shiny) Shiny.setInputValue(pre + "_step", { d: k === "arrowright" ? 1 : -1 }, { priority: "event" }); }
  });
  function dupScrollCmp() {
    var c = document.querySelector('.dup-cmp'); if (!c) return;
    var sc = (function f(e) { while (e) { var st = getComputedStyle(e); if (/(auto|scroll)/.test(st.overflowY) && e.scrollHeight > e.clientHeight) return e; e = e.parentElement; } return document.scrollingElement; })(c.parentElement);
    var top = c.getBoundingClientRect().top - (sc === document.scrollingElement ? 0 : sc.getBoundingClientRect().top) + sc.scrollTop - 12;
    if (c.getBoundingClientRect().top < 0 || c.getBoundingClientRect().top > 120) sc.scrollTo({ top: Math.max(0, top), behavior: 'smooth' });
  }
  if (window.jQuery) jQuery(document).on('shiny:value', function (e) {
    if (e.name === 'scr_dups_ui' && window.__dupScrollCmp && Date.now() - window.__dupScrollCmp < 5000) { window.__dupScrollCmp = 0; setTimeout(dupScrollCmp, 60); }
  });
  function register() {
    if (!window.Shiny || register.done) return; register.done = true;
    Shiny.addCustomMessageHandler("pm_scroll_top", function (m) { var e = document.getElementById(m && m.id ? m.id : "pm_scroll"); if (e) { e.scrollTop = 0; var a = e.querySelector("article"); if (a) a.scrollTop = 0; } });
    Shiny.addCustomMessageHandler("ft_reset_files", function (m) { var f = document.getElementById("ft_multi"); if (f) { f.value = ""; var p = f.closest(".input-group"); var t = p && p.querySelector("input[type=text]"); if (t) t.value = ""; } Shiny.setInputValue("ft_multi", null); });
    // Duplicates, side by side: a new group starts at the top of the comparison (its titles first). The server asks for it
    // (a group picked in the list, or the next one after a decision); the page moves once the new comparison is drawn.
    Shiny.addCustomMessageHandler("dup_scroll_cmp", function (m) { window.__dupScrollCmp = Date.now(); });
    // Duplicates: after a decision the next group opens; bring it into view once it is drawn
    Shiny.addCustomMessageHandler("dup_scroll", function (m) {
      var n = 0; setTimeout(function f() { var o = document.querySelector('.dup-srow.on'); if (o) o.scrollIntoView({ behavior: 'smooth', block: 'start' }); else if (n++ < 20) setTimeout(f, 150); }, 400);
    });
    Shiny.addCustomMessageHandler("scr_reset_files", function (msg) {
      var f = document.getElementById("scr_files"); if (f) { f.value = ""; var p = f.closest(".input-group"); var t = p && p.querySelector("input[type=text]"); if (t) t.value = ""; }
      Shiny.setInputValue("scr_files", null);
    });
  }
  $(document).on("shiny:connected", register);
  if (window.Shiny && Shiny.addCustomMessageHandler) register();
})();

// the dark side menu drives the (hidden) tab bar
$(document).on('click', '.scr-rail .navb', function () {
  var ws = $(this).closest('.scr-ws'), nav = ws.find('ul.nav[id$="_tabs"]').first();
  nav.find('a[data-value="' + $(this).data('tab') + '"]').trigger('click');
});
$(document).on('click', '.scr-rail .rail-link', function () {
  var t = $(this).data('go'); if (t) $('input[name=mode][value=' + t + ']').trigger('click');
});

// the page is one column of the app: clicking outside the settings closes it; dropping files on the Import box adds them
$(document).on('click', function (e) { if (!$(e.target).closest('#pm_pop, .pm-gear').length) $('#pm_pop').hide(); });
(function () {
  function prevent(e) { e.preventDefault(); }
  document.addEventListener('dragover', function (e) { if ($(e.target).closest('.pm-drop').length) { prevent(e); $('.pm-drop').addClass('over'); } });
  document.addEventListener('dragleave', function (e) { $('.pm-drop').removeClass('over'); });
  document.addEventListener('drop', function (e) {
    var z = $(e.target).closest('.pm-drop'); if (!z.length) return; prevent(e); $('.pm-drop').removeClass('over');
    var f = document.getElementById(z.attr('data-target') || 'scr_files'); if (!f || !e.dataTransfer || !e.dataTransfer.files.length) return;
    f.files = e.dataTransfer.files; $(f).trigger('change');
  });
})();

// Full text: click a PICOT row or a drafted value to see where it came from in the PDF
window.ftFocus = function (row) {
  var $r = $(row), k = $r.attr('data-fk'), p = parseInt($r.attr('data-fp'), 10) || null;
  $('.ft-row').removeClass('on'); $('.ft-row[data-fk="' + k + '"]').addClass('on');
  $('#ft_banner_txt').text($r.attr('data-flabel') || ''); $('#ft_banner').css('display', 'flex');
  if (window.pvFocus) pvFocus('#ft_pdfcol', k, p);
};
window.ftClear = function () { $('.ft-row').removeClass('on'); $('#ft_banner').hide(); if (window.pvFocus) pvFocus('#ft_pdfcol', null, null); };
document.addEventListener('pvpage', function (e) { if (e.target.closest && e.target.closest('#ft_pdfcol')) $('#ft_pgno').text(e.detail.n + ' / ' + e.detail.total); });
