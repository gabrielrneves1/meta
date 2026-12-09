/*!
 * Ponderis Loader
 * Tela de carregamento que cobre o site e some sozinha quando a página termina de carregar.
 *
 * USO: coloque como PRIMEIRA linha dentro do <body>:
 *   <script src="ponderis-loader.js"></script>
 *
 * Opcional (sites em React/Vue/etc. que carregam dados depois):
 *   <script>window.PONDERIS_LOADER_MANUAL = true;</script>   // antes do script acima
 *   PonderisLoader.set(50);  // atualiza o progresso
 *   PonderisLoader.done();   // termina e esconde
 */
(function () {
  if (window.PonderisLoader) return;

  var MANUAL = window.PONDERIS_LOADER_MANUAL === true;
  var MIN_TIME = 3300; // ms mínimos de exibição, para a animação de entrada aparecer inteira

  var css = `
  #ponderis-loader{--pl-bg:#0F1B27;--pl-glow:#16283a;--pl-fg:#ECEFF2;--pl-muted:rgba(236,239,242,.45);--pl-track:rgba(236,239,242,.12);--pl-r1:#A8364A;--pl-r2:#E5566B;
    position:fixed;inset:0;z-index:2147483647;display:grid;place-items:center;
    background:radial-gradient(ellipse at 50% 42%,var(--pl-glow) 0%,var(--pl-bg) 62%);background-color:var(--pl-bg);color:var(--pl-fg);
    font-family:-apple-system,BlinkMacSystemFont,"Inter","Segoe UI",Helvetica,Arial,sans-serif;transition:opacity .55s ease,visibility .55s ease}
  @media (prefers-color-scheme: light){#ponderis-loader:not([data-theme="dark"]){--pl-bg:#F4F6F8;--pl-glow:#fff;--pl-fg:#1E3A5F;--pl-muted:rgba(30,58,95,.5);--pl-track:rgba(30,58,95,.12);--pl-r1:#7F1424;--pl-r2:#B01E32}}
  #ponderis-loader[data-theme="light"]{--pl-bg:#F4F6F8;--pl-glow:#fff;--pl-fg:#1E3A5F;--pl-muted:rgba(30,58,95,.5);--pl-track:rgba(30,58,95,.12);--pl-r1:#7F1424;--pl-r2:#B01E32}
  #ponderis-loader.pl-hide{opacity:0;visibility:hidden}
  #ponderis-loader .pl-progress{display:none}
  #ponderis-loader *{box-sizing:border-box;margin:0}
  #ponderis-loader .pl-box{display:flex;flex-direction:column;align-items:center;gap:36px;transition:transform .55s ease,filter .55s ease}
  #ponderis-loader.pl-hide .pl-box{transform:scale(.96);filter:blur(4px)}
  #ponderis-loader svg{width:min(280px,60vw);height:auto;overflow:visible}
  #ponderis-loader .ink{fill:var(--pl-fg)} #ponderis-loader .stroke{stroke:var(--pl-fg)}
  #ponderis-loader .r1{fill:var(--pl-r1)} #ponderis-loader .r2{fill:var(--pl-r2)}
  #ponderis-loader .axis{stroke-dasharray:1;stroke-dashoffset:1;animation:pl-draw .7s cubic-bezier(.65,0,.35,1) .1s forwards}
  #ponderis-loader .knob{transform-box:fill-box;transform-origin:50% 50%;transform:scale(0);animation:pl-pop .4s cubic-bezier(.34,1.56,.64,1) .05s forwards}
  #ponderis-loader .beam-line{transform-box:fill-box;transform-origin:50% 50%;transform:scaleX(0);animation:pl-grow .5s cubic-bezier(.22,1,.36,1) forwards;animation-delay:calc(.32s + var(--i)*.1s)}
  #ponderis-loader .weight{opacity:0;transform:translateY(-7px);animation:pl-drop .42s cubic-bezier(.34,1.56,.64,1) forwards;animation-delay:calc(.58s + var(--i)*.1s)}
  #ponderis-loader .beam{transform-box:fill-box;transform-origin:50% 50%;animation:pl-weigh 3.6s ease-in-out infinite;animation-delay:calc(1.15s + var(--i)*.18s)}
  #ponderis-loader .beam:nth-of-type(even){animation-direction:reverse}
  #ponderis-loader .plumb{transform-box:fill-box;transform-origin:50% 0%;opacity:0;transform:translateY(-10px) scale(.4);animation:pl-plumb .55s cubic-bezier(.34,1.56,.64,1) .95s forwards,pl-swing 3.6s ease-in-out 1.5s infinite}
  #ponderis-loader .plumb .r2{animation:pl-shine 3.6s ease-in-out 1.5s infinite}
  #ponderis-loader .shadow{fill:var(--pl-r2);opacity:0;transform-box:fill-box;transform-origin:50% 50%;animation:pl-shadow 3.6s ease-in-out 1.5s infinite}
  #ponderis-loader .wm{width:min(300px,70vw)}
  #ponderis-loader .wm path{opacity:0;transform:translateY(14px);animation:pl-up .6s cubic-bezier(.22,1,.36,1) forwards;animation-delay:calc(1.05s + var(--i)*.07s)}
  #ponderis-loader .wm-dot{transform-box:fill-box;transform-origin:50% 0%;opacity:0;transform:translateY(-40px);animation:pl-drop .55s cubic-bezier(.34,1.56,.64,1) 1.75s forwards}
  #ponderis-loader .pl-progress{width:min(200px,60vw);display:grid;gap:10px;opacity:0;animation:pl-fade .5s ease 1.5s forwards}
  #ponderis-loader .pl-bar{height:2px;background:var(--pl-track);border-radius:2px;overflow:hidden}
  #ponderis-loader .pl-bar i{display:block;height:100%;width:0;background:linear-gradient(90deg,var(--pl-r1),var(--pl-r2));border-radius:2px;transition:width .35s ease}
  #ponderis-loader .pl-meta{display:flex;justify-content:space-between;font-size:11px;letter-spacing:.14em;text-transform:uppercase;color:var(--pl-muted);font-variant-numeric:tabular-nums}
  @keyframes pl-draw{to{stroke-dashoffset:0}} @keyframes pl-pop{to{transform:scale(1)}} @keyframes pl-grow{to{transform:scaleX(1)}}
  @keyframes pl-drop{to{opacity:1;transform:translateY(0)}} @keyframes pl-fade{to{opacity:1}} @keyframes pl-up{to{opacity:1;transform:translateY(0)}}
  @keyframes pl-plumb{to{opacity:1;transform:translateY(0) scale(1)}}
  @keyframes pl-weigh{0%,100%{transform:rotate(0)}25%{transform:rotate(3.5deg)}60%{transform:rotate(-2deg)}80%{transform:rotate(.6deg)}}
  @keyframes pl-swing{0%,100%{transform:rotate(0)}25%{transform:rotate(-7deg)}60%{transform:rotate(5deg)}80%{transform:rotate(-1.5deg)}}
  @keyframes pl-shine{0%,100%{filter:brightness(1)}50%{filter:brightness(1.25)}}
  @keyframes pl-shadow{0%,100%{opacity:.18;transform:scaleX(1)}25%{opacity:.1;transform:scaleX(.7) translateX(-3px)}60%{opacity:.12;transform:scaleX(.8) translateX(2px)}}
  @media (prefers-reduced-motion: reduce){#ponderis-loader *{animation-duration:.01ms!important;animation-iteration-count:1!important;animation-delay:0s!important}}
  html.pl-lock,html.pl-lock body{overflow:hidden!important}
  `;

  var beams = [
    [30, 50, 14, 34.5, 9.5, 9], [22, 58, 26, 39.5, 22.5, 7],
    [14, 66, 38, 33, 35, 6], [6, 74, 50, 43.7, 47.7, 4.6]
  ].map(function (b, i) {
    return '<g class="beam" style="--i:' + i + '"><line class="beam-line stroke" style="--i:' + i + '" x1="' + b[0] + '" y1="' + b[2] + '" x2="' + b[1] + '" y2="' + b[2] + '" stroke-width="2.4"/>' +
      '<rect class="weight ink" style="--i:' + i + '" x="' + b[3] + '" y="' + b[4] + '" width="' + b[5] + '" height="' + b[5] + '"/></g>';
  }).join('');

  var wordmark = '<svg class="wm" viewBox="0 -82 421 86" aria-hidden="true"><path class="ink" style="--i:0" d="M5.7 0V-3.8L11 -4.5Q12.9 -4.7 13.5 -5.7Q14.1 -6.7 14.1 -9.6V-62.1Q14.1 -64.6 13.5 -65.6Q12.9 -66.6 10.8 -66.8L5.7 -67.4V-71.2H32Q37.3 -71.2 41.6 -70.45Q45.9 -69.7 49.25 -68.15Q52.6 -66.6 54.8 -64.2Q57 -61.8 58.1 -58.6Q59.2 -55.4 59.2 -51.2Q59.2 -46.8 57.95 -43.25Q56.7 -39.7 54.4 -37Q52.1 -34.3 48.95 -32.55Q45.8 -30.8 42.05 -29.85Q38.3 -28.9 34.2 -28.9Q31.5 -28.9 29.3 -29.05Q27.1 -29.2 26.2 -29.4V-9.4Q26.2 -6.8 26.9 -5.7Q27.6 -4.6 30 -4.4L36.8 -3.8V0ZM31.5 -33.5Q38.9 -33.5 42.7 -37.85Q46.5 -42.2 46.5 -50.9Q46.5 -56.6 44.85 -60.1Q43.2 -63.6 39.8 -65.2Q36.4 -66.8 31 -66.8H26.2V-33.9Q27 -33.7 28.45 -33.6Q29.9 -33.5 31.5 -33.5Z"/><path class="ink" style="--i:1" d="M89 1.4Q81.3 1.4 75.7 -1.7Q70.1 -4.8 67.05 -10.6Q64 -16.4 64 -24.4Q64 -33.3 67.25 -39.55Q70.5 -45.8 76.45 -49.15Q82.4 -52.5 90.5 -52.5Q97.9 -52.5 103.35 -49.45Q108.8 -46.4 111.85 -40.7Q114.9 -35 114.9 -26.9Q114.9 -18.2 111.7 -11.85Q108.5 -5.5 102.7 -2.05Q96.9 1.4 89 1.4ZM90.5 -3.5Q94.5 -3.5 97.2 -5.75Q99.9 -8 101.25 -12.65Q102.6 -17.3 102.6 -24.5Q102.6 -30.5 101.65 -34.85Q100.7 -39.2 98.9 -42.05Q97.1 -44.9 94.55 -46.35Q92 -47.8 88.8 -47.8Q84.8 -47.8 82 -45.65Q79.2 -43.5 77.7 -39.05Q76.2 -34.6 76.2 -27.4Q76.2 -19.4 77.95 -14.05Q79.7 -8.7 82.9 -6.1Q86.1 -3.5 90.5 -3.5Z"/><path class="ink" style="--i:2" d="M121.6 0V-3.7L126.1 -4.4Q127.7 -4.7 128.2 -5.65Q128.7 -6.6 128.7 -9.2V-40.2Q128.7 -43.7 128.1 -44.9Q127.5 -46.1 125.3 -46.3L120.7 -46.9L121.1 -50.7L137.8 -51.8L138.8 -51.1L139.2 -41.7H139.4Q141.9 -46.9 146.55 -49.7Q151.2 -52.5 156.7 -52.5Q162.1 -52.5 165.7 -50.5Q169.3 -48.5 171.15 -44.65Q173 -40.8 173 -35.2V-8.5Q173 -6.3 173.55 -5.45Q174.1 -4.6 176 -4.3L180.4 -3.7V0H154.7V-3.6L158.6 -4.2Q160.5 -4.5 161.05 -5.35Q161.6 -6.2 161.6 -8.4V-33.6Q161.6 -38.1 160.75 -40.8Q159.9 -43.5 157.9 -44.7Q155.9 -45.9 152.5 -45.9Q148.9 -45.9 146.05 -44.25Q143.2 -42.6 141.65 -39.6Q140.1 -36.6 140.1 -32.5V-8.8Q140.1 -6.6 140.55 -5.65Q141 -4.7 142.5 -4.5L147.3 -3.6V0Z"/><path class="ink" style="--i:3" d="M206.2 1.4Q199.6 1.4 194.95 -1.5Q190.3 -4.4 187.85 -10.1Q185.4 -15.8 185.4 -24Q185.4 -32.8 188.4 -39.2Q191.4 -45.6 196.9 -49.05Q202.4 -52.5 210 -52.5Q213.4 -52.5 216.65 -51.65Q219.9 -50.8 222.2 -49.3V-66Q222.2 -69.3 221.45 -70.35Q220.7 -71.4 217.9 -71.7L213.5 -72.2L213.9 -76.1L232.6 -76.6L233.6 -75.7V-8.7Q233.6 -6.3 234.2 -5.4Q234.8 -4.5 236.8 -4.2L241.4 -3.6V0.1L224 0.9L222.8 -7.5H222.5Q220.7 -4.6 218.3 -2.6Q215.9 -0.6 212.9 0.4Q209.9 1.4 206.2 1.4ZM209.9 -5Q213.6 -5 216.3 -6.65Q219 -8.3 220.6 -11.4Q222.2 -14.5 222.2 -18.8V-43.1Q219.8 -45.1 216.75 -46.15Q213.7 -47.2 210.5 -47.2Q206 -47.2 203.15 -44.95Q200.3 -42.7 198.9 -37.8Q197.5 -32.9 197.5 -25.3Q197.5 -18.4 198.95 -13.9Q200.4 -9.4 203.2 -7.2Q206 -5 209.9 -5Z"/><path class="ink" style="--i:4" d="M270 1.4Q262.5 1.4 257.1 -1.7Q251.7 -4.8 248.8 -10.65Q245.9 -16.5 245.9 -24.6Q245.9 -33.4 249.1 -39.6Q252.3 -45.8 257.95 -49.15Q263.6 -52.5 271.1 -52.5Q276.9 -52.5 281.25 -50.3Q285.6 -48.1 287.95 -43.95Q290.3 -39.8 290.3 -34.3Q290.3 -32.4 290.1 -30.35Q289.9 -28.3 289.4 -26.2H258Q258 -19.8 259.9 -15.5Q261.8 -11.2 265.25 -9.05Q268.7 -6.9 273.3 -6.9Q277.4 -6.9 281.1 -8.35Q284.8 -9.8 288.2 -13L290.9 -10.3Q287.3 -4.6 281.85 -1.6Q276.4 1.4 270 1.4ZM258 -30.6H278.8Q279 -31.7 279.05 -32.9Q279.1 -34.1 279.1 -35.4Q279.1 -42.1 276.85 -45.2Q274.6 -48.3 270.1 -48.3Q266.6 -48.3 264.05 -46.4Q261.5 -44.5 259.95 -40.6Q258.4 -36.7 258 -30.6Z"/><path class="ink" style="--i:5" d="M296.8 0V-3.8L301.3 -4.5Q302.9 -4.7 303.4 -5.7Q303.9 -6.7 303.9 -9.3V-40.1Q303.9 -43.6 303.3 -44.85Q302.7 -46.1 300.5 -46.3L295.9 -46.9L296.3 -50.7L312.8 -51.8L313.8 -51.1L314.4 -41.6H314.7Q317.2 -46.9 321.1 -49.7Q325 -52.5 329.6 -52.5Q334.5 -52.5 337.4 -49.85Q340.3 -47.2 340.3 -42.8Q340.3 -40.3 339.5 -38.45Q338.7 -36.6 337.1 -35.65Q335.5 -34.7 333 -34.7Q329.9 -34.7 328.3 -36Q326.7 -37.3 326.7 -39.4Q326.7 -40.3 327 -41.2Q327.3 -42.1 327.95 -43.35Q328.6 -44.6 329.5 -46.2Q327.2 -47.1 324.7 -46.4Q322.2 -45.7 320.05 -43.65Q317.9 -41.6 316.6 -38.65Q315.3 -35.7 315.3 -32.1V-9.1Q315.3 -6.7 315.75 -5.8Q316.2 -4.9 317.9 -4.7L325.9 -3.7V0Z"/><path class="ink" style="--i:6" d="M343.6 0V-3.8L348.8 -4.5Q350.6 -4.8 351.1 -5.8Q351.6 -6.8 351.6 -9.5V-40Q351.6 -43.6 351 -44.8Q350.4 -46 348.1 -46.2L343.5 -46.8L344 -50.6L362 -51.6L363 -51V-9.1Q363 -6.7 363.6 -5.75Q364.2 -4.8 365.9 -4.6L371.2 -3.7V0Z"/><path class="ink" style="--i:7" d="M378.4 1.4 376.9 -16.4 381.3 -16.7Q382.8 -12 384.95 -9.05Q387.1 -6.1 390 -4.7Q392.9 -3.3 396.3 -3.3Q401 -3.3 403.6 -5.7Q406.2 -8.1 406.2 -12.2Q406.2 -14.8 404.85 -16.4Q403.5 -18 400.85 -19.1Q398.2 -20.2 394.1 -21.3Q390.5 -22.3 387.5 -23.55Q384.5 -24.8 382.3 -26.55Q380.1 -28.3 378.95 -30.85Q377.8 -33.4 377.8 -37Q377.8 -41.7 379.95 -45.15Q382.1 -48.6 386.1 -50.55Q390.1 -52.5 395.5 -52.5Q399.3 -52.5 402.4 -51.4Q405.5 -50.3 407.5 -48.9L408.5 -52.5H412L413.2 -36.1L408.8 -36.5Q407.2 -42.1 403.95 -45.15Q400.7 -48.2 395.8 -48.2Q391.6 -48.2 389.15 -46.25Q386.7 -44.3 386.7 -40.7Q386.7 -38.1 388.05 -36.5Q389.4 -34.9 392.05 -33.8Q394.7 -32.7 398.6 -31.6Q402.4 -30.5 405.45 -29.2Q408.5 -27.9 410.7 -26.1Q412.9 -24.3 414.05 -21.75Q415.2 -19.2 415.2 -15.6Q415.2 -10.4 412.8 -6.6Q410.4 -2.8 406.2 -0.7Q402 1.4 396.4 1.4Q392.4 1.4 389 0.4Q385.6 -0.6 383 -2.5L381.8 1.4Z"/><g class="wm-dot"><polygon class="r1" points="355.95,-77.78 355.95,-59.72 348.91,-68.75"/><polygon class="r2" points="355.95,-77.78 362.99,-68.75 355.95,-59.72"/></g></svg>';

  var html =
    '<div class="pl-box">' +
      '<svg viewBox="-8 -8 96 100" aria-hidden="true">' +
        '<line class="axis stroke" x1="40" y1="3.5" x2="40" y2="58" stroke-width="2" pathLength="1"/>' +
        '<circle class="knob ink" cx="40" cy="3.5" r="2.6"/>' + beams +
        '<ellipse class="shadow" cx="40" cy="88" rx="7" ry="1.2"/>' +
        '<g class="plumb"><polygon class="r1" points="40,57 31,67 40,79"/><polygon class="r2" points="40,57 49,67 40,79"/></g>' +
      '</svg>' +
      wordmark +
      '<div class="pl-progress" style="display:none"><div class="pl-bar"><i></i></div><div class="pl-meta"><span class="pl-msg">Ponderando</span><span class="pl-pct">0%</span></div></div>' +
    '</div>';

  var style = document.createElement('style');
  style.textContent = css;
  (document.head || document.documentElement).appendChild(style);

  var el = document.createElement('div');
  el.id = 'ponderis-loader';
  el.setAttribute('role', 'status');
  el.setAttribute('aria-live', 'polite');
  el.setAttribute('aria-label', 'Carregando');
  el.innerHTML = html;
  if (window.PONDERIS_LOADER_THEME) el.setAttribute('data-theme', window.PONDERIS_LOADER_THEME);
  (document.body || document.documentElement).appendChild(el);
  document.documentElement.classList.add('pl-lock');

  var bar = el.querySelector('.pl-bar i');
  var pct = el.querySelector('.pl-pct');
  var msg = el.querySelector('.pl-msg');
  var messages = ['Ponderando', 'Pesando dados', 'Equilibrando', 'Quase lá'];
  var start = Date.now();
  var value = 0, timer, finished = false;

  function set(v) {
    value = Math.max(value, Math.min(100, v));
    bar.style.width = value + '%';
    pct.textContent = Math.round(value) + '%';
    msg.textContent = value >= 100 ? 'Pronto' : messages[Math.min(3, Math.floor(value / 25))];
  }

  // Progresso simulado que nunca passa de 90% sozinho; o resto vem quando a página termina.
  function tick() {
    if (finished) return;
    var step = value < 60 ? Math.random() * 6 + 2 : Math.random() * 1.5 + .2;
    set(Math.min(90, value + step));
    timer = setTimeout(tick, 160 + Math.random() * 220);
  }
  if (!MANUAL) setTimeout(tick, 1300);

  function done() {
    if (finished) return;
    finished = true;
    clearTimeout(timer);
    var wait = Math.max(0, MIN_TIME - (Date.now() - start));
    setTimeout(function () {
      set(100);
      setTimeout(function () {
        el.classList.add('pl-hide');
        document.documentElement.classList.remove('pl-lock');
        setTimeout(function () { el.remove(); style.remove(); }, 600);
      }, 300);
    }, wait);
  }

  if (!MANUAL) {
    if (document.readyState === 'complete') done();
    else window.addEventListener('load', done);
    setTimeout(done, 12000); // segurança: nunca prende o usuário
  }

  window.PonderisLoader = { set: set, done: done };
})();
