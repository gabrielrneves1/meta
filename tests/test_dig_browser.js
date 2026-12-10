const H = require('./browser_helpers');
const { chromium } = require(process.env.PLAYWRIGHT_MODULE || 'playwright');
const ok = (c, m) => { if (!c) { console.log('FAIL', m); process.exitCode = 1; } else console.log('OK  ', m); };
(async () => {
  const b = await chromium.launch({ executablePath: process.env.CHROMIUM_PATH || undefined });
  const pg = await b.newPage({ viewport: { width: 1600, height: 1500 } }); await H.setup(pg);
  const errs = []; pg.on('pageerror', e => errs.push(e.message)); pg.on('console', m => { if (m.type()==='error') errs.push(m.text()); });
  await pg.addInitScript(() => { setInterval(() => { const r = document.querySelector('input[name=mode]:checked'); const v = r && r.value; if (v !== window.__lm) { window.__lm = v; setTimeout(() => document.querySelectorAll('.step.collapsed .step-head').forEach(h => h.click()), 250); } }, 150); });
  await pg.goto('http://127.0.0.1:4747'); await pg.waitForTimeout(2500);
  await H.goMode(pg, 'dig'); await pg.waitForTimeout(800);
  await pg.setInputFiles('#dig_file', 'tests/out/synth_km.png'); await pg.waitForTimeout(1500);
  const clickPx = async (px, py) => {
    const r = await pg.evaluate(([px,py]) => { const c=document.getElementById('dig_canvas'), z=window.KMDigitizer.zoom; const b=c.getBoundingClientRect(); c.scrollIntoView({block:'center'}); const b2=c.getBoundingClientRect(); return {x:b2.left+px*z, y:b2.top+py*z}; }, [px,py]);
    await pg.mouse.click(r.x, r.y);
  };
  await pg.fill('#dig_x1v','0'); await pg.fill('#dig_x2v','60'); await pg.fill('#dig_y1v','0'); await pg.fill('#dig_y2v','1');
  for (const [m,px,py] of [['cal-x1',100,600],['cal-x2',960,600],['cal-y1',100,600],['cal-y2',100,40]]) {
    await pg.click(`[data-dig-mode="${m}"]`); await clickPx(px,py);
  }
  console.log('cal', await pg.textContent('#dig_calstate'));
  await H.digStudy(pg, 'Trial S'); 
  const arms = [['Intervention','#2F5D8A',0.025],['Control','#B23A48',0.045]];
  for (const [arm,col,rate] of arms) {
    await pg.fill('#dig_arm',arm);
    await pg.click('[data-dig-mode="pick"]');
    // pick colour at a curve point: t=6
    const px = 100 + 6/60*860, py = 600 - Math.exp(-rate*6)*560;
    await clickPx(px, py);
    console.log('colour', await pg.evaluate(()=>JSON.stringify(window.KMDigitizer.color))); await pg.click('[data-dig-act="trace"]'); await pg.waitForTimeout(300);
    console.log(arm, await pg.textContent('#dig_status'));
    const err = await pg.evaluate((rate) => { const S=window.KMDigitizer,c=S.cal; let mx=0; S.pts.forEach(p=>{ const x=c.x1.val+(p.px-c.x1.px)*(c.x2.val-c.x1.val)/(c.x2.px-c.x1.px), y=c.y1.val+(p.py-c.y1.py)*(c.y2.val-c.y1.val)/(c.y2.py-c.y1.py); const e=Math.abs(y-Math.exp(-rate*x)); if(e>mx){mx=e; window.__w=[x,y,p.px,p.py];} }); return mx+' worst '+JSON.stringify(window.__w); }, rate);
    console.log(arm, 'max abs error', err);
    ok(parseFloat(err) < 0.02, `${arm}: traced curve within 0.02 of the true curve (max ${parseFloat(err).toFixed(4)})`);
    await pg.click('[data-dig-act="save"]'); await pg.waitForTimeout(800);
  }
  await pg.screenshot({ path: 'tests/out/dig_1.png' });
  // arm form
  for (let i=1;i<=2;i++) {
    await H.digPair(pg, i); await pg.waitForTimeout(300);
    await H.pick(pg, 'dig_group', i===1?'treatment':'control');
    await pg.fill('#dig_ntotal','200'); await pg.fill('#dig_events', i===1?'90':'130');
    await pg.fill('#dig_times','0, 12, 24, 36, 48, 60');
    await pg.fill('#dig_nrisk', i===1?'200, 148, 109, 81, 60, 44':'200, 117, 68, 40, 23, 13');
    await pg.click('#dig_add_arm'); await pg.waitForTimeout(800);
  }
  await pg.screenshot({ path: 'tests/out/dig_2.png', fullPage: true });
  // the pooled analysis is built from the saved curves and their roles: open it (it used to need a "Use" button)
  await H.goMode(pg, 'km'); await pg.waitForTimeout(6000);
  await pg.screenshot({ path: 'tests/out/dig_3.png', fullPage: true });
  ok(await pg.isVisible('#km_tabs'), 'the Kaplan-Meier analysis opens with the digitized curves');
  // the figure was drawn with hazards 0.025 and 0.045, so the true hazard ratio is 0.556
  const hr = parseFloat(((await pg.locator('body').innerText()).match(/HR\s+(0\.\d+)/) || [])[1]);
  ok(Math.abs(hr - 0.025 / 0.045) < 0.05, `pooled hazard ratio ${hr} is close to the true 0.556`);
  ok(errs.length === 0, 'no page errors: ' + JSON.stringify(errs));
  await b.close();
})();
