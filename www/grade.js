// GRADE tab: one outcome at a time, the review-question card that opens and closes, and the buttons that jump to the tables or to Writing.
(function () {
  window.gdSel = 1;
  var lastN = 0;
  function apply() {
    var blocks = document.querySelectorAll('.gd-block'); if (!blocks.length) return;
    if (blocks.length > lastN && lastN > 0) window.gdSel = blocks.length;   // an outcome was just added: show it
    lastN = blocks.length; if (window.gdSel > blocks.length) window.gdSel = blocks.length;
    blocks.forEach(function (b) { var on = +b.getAttribute('data-i') === window.gdSel; b.style.display = on ? '' : 'none'; });
    document.querySelectorAll('.gd-o').forEach(function (o) { var on = +o.getAttribute('data-i') === window.gdSel; o.classList.toggle('on', on);
      if (on) { var d = o.querySelector('.gd-dot'), t = document.querySelector('.gd-block[data-i="' + window.gdSel + '"] .gd-bdot'); if (d && t) t.style.background = d.style.background; } });
    var q = document.querySelector('.gd-qs[data-empty="1"]'), c = document.getElementById('gd_rq');
    if (q && c && !window.gdRqSeen) { c.classList.add('open'); window.gdRqSeen = true; }
  }
  window.gdSelect = function (i) { window.gdSel = i; apply(); };
  window.gdToggleRq = function () { var c = document.getElementById('gd_rq'); if (c) c.classList.toggle('open'); window.gdRqSeen = true; };
  window.gdOpenTables = function () { var t = document.getElementById('gd_tables'); if (t) t.scrollIntoView({ behavior: 'smooth', block: 'start' }); };
  window.gdSendWriting = function () { var r = document.querySelector('input[name="mode"][value="write"]'); if (r) { r.click(); window.scrollTo(0, 0); } };
  setInterval(apply, 400);
})();
