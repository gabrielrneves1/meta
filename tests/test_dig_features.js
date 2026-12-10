const H = require('./browser_helpers');
// Browser test: digitize two arms of a figure with known curves, check the overlay, save the project,
// reload the page, open the project, and send everything to the Kaplan-Meier analysis.
const { chromium } = require(process.env.PLAYWRIGHT_PATH || process.env.PLAYWRIGHT_MODULE || 'playwright');
const fs = require('fs');
const url = process.argv[2] || 'http://127.0.0.1:4762';
const cal = JSON.parse(fs.readFileSync('tests/out/valfig_cal.json')).A;
const ok = (c, m) => { if (!c) { console.log('FAIL', m); process.exitCode = 1; } else console.log('OK  ', m); };
(async () => {
  const b = await chromium.launch({ executablePath: process.env.CHROME_PATH || process.env.CHROMIUM_PATH || undefined });
  const ctx = await b.newContext({ acceptDownloads: true, viewport: { width: 1600, height: 1500 } });
  const pg = await ctx.newPage(); await H.setup(pg); const errs = []; pg.on('pageerror', e => errs.push(e.message));
  await pg.addInitScript(() => { setInterval(() => { const r = document.querySelector('input[name=mode]:checked'); const v = r && r.value; if (v !== window.__lm) { window.__lm = v; setTimeout(() => document.querySelectorAll('.step.collapsed .step-head').forEach(h => h.click()), 250); } }, 150); });
  const setup = async () => { await pg.goto(url); await pg.waitForTimeout(2000); await H.goMode(pg, 'dig'); await pg.waitForTimeout(500);
    await pg.setInputFiles('#dig_file', 'tests/out/' + cal.file); await pg.waitForTimeout(1200); };
  const at = async (px, py) => pg.evaluate(([px, py]) => { const cv = document.getElementById('dig_canvas'); cv.scrollIntoView({ block: 'center' });
    const r = cv.getBoundingClientRect(), z = window.KMDigitizer.zoom; return { x: r.left + px * z, y: r.top + py * z }; }, [px, py]);
  await setup();
  await pg.fill('#dig_x1v', '0'); await pg.fill('#dig_x2v', '60'); await pg.fill('#dig_y1v', '0'); await pg.fill('#dig_y2v', '1');
  for (const [m, px, py] of [['cal-x1', cal.x0, cal.y0], ['cal-x2', cal.x60, cal.y0], ['cal-y1', cal.x0, cal.y0], ['cal-y2', cal.x0, cal.y1]]) {
    await pg.click(`[data-dig-mode="${m}"]`); const p = await at(px, py); await pg.mouse.click(p.x, p.y); }
  const arms = [['Intervention', 0.025, 'treatment', '90', '200, 148, 109, 81, 60, 44'], ['Control', 0.045, 'control', '130', '200, 117, 68, 40, 23, 13']];
  await H.digStudy(pg, 'Trial S');
  for (const [arm, rate] of arms) {
    await pg.fill('#dig_arm', arm); await pg.click('[data-dig-mode="pick"]');
    const t = 8, p = await at(cal.x0 + (cal.x60 - cal.x0) * t / 60, cal.y0 + (cal.y1 - cal.y0) * Math.exp(-rate * t)); await pg.mouse.click(p.x, p.y);
    await pg.click('[data-dig-act="trace"]'); await pg.waitForTimeout(250); await pg.click('[data-dig-act="save"]'); await pg.waitForTimeout(500);
  }
  for (let i = 0; i < 2; i++) {
    await H.digPair(pg, i + 1); await pg.waitForTimeout(300);
    await H.pick(pg, 'dig_group', arms[i][2]);
    await pg.fill('#dig_ntotal', '200'); await pg.fill('#dig_events', arms[i][3]); await pg.fill('#dig_times', '0, 12, 24, 36, 48, 60'); await pg.fill('#dig_nrisk', arms[i][4]);
    await pg.click('#dig_add_arm'); await pg.waitForTimeout(500);
  }
  // 1. overlay
  await pg.click('#dig_check'); await pg.waitForTimeout(6000);
  const ov = await pg.evaluate(() => window.KMDigitizer.overlay.map(o => ({ arm: o.arm, t: o.time, s: o.surv })));
  ok(ov.length === 2, 'the overlay has both rebuilt curves');
  const rate = { Intervention: 0.025, Control: 0.045 };
  for (const o of ov) { let mx = 0; for (let i = 0; i < o.t.length; i++) { if (o.t[i] > 2 && o.t[i] < 58) mx = Math.max(mx, Math.abs(o.s[i] - Math.exp(-rate[o.arm] * o.t[i]))); }
    ok(mx < 0.04, `rebuilt curve for ${o.arm} stays within 0.04 of the true curve (max ${mx.toFixed(3)})`); }
  await pg.screenshot({ path: 'tests/out/dig_overlay.png', fullPage: false });
  await pg.click('[data-dig-act="clear-overlay"]'); ok((await pg.evaluate(() => window.KMDigitizer.overlay.length)) === 0, 'overlay can be removed');
  // 2-3. saving the digitizer as a project file and opening it again: the file round trip is in tests/test_project.R;
  // in the app the curves are now saved inside the review (its Save), so the old hidden download is no longer wired
  // 4. use in the analysis
  await H.goMode(pg, 'km'); await pg.waitForTimeout(7000);   // the analysis reads the saved curves (no "Use" button now)
  ok(await pg.isVisible('a[data-value=pooled]'), 'the analysis opens with the digitized curves');
  await pg.click('#km_tabs a[data-value="hr"]'); await pg.waitForTimeout(2500);
  const hrTxt = (await pg.locator('#km_hr_table').innerText()).replace(/\s+/g, ' ');
  const m = hrTxt.match(/(\d\.\d+)\s*\((\d\.\d+)\s*(?:to|-|\u2013)\s*(\d\.\d+)\)/);
  console.log('   hazard ratio tab:', hrTxt.slice(0, 220));
  ok(!!m && Math.abs(parseFloat(m[1]) - 0.556) < 0.06, 'pooled HR is close to the true 0.556');
  await pg.screenshot({ path: 'tests/out/dig_after_project.png' });
  ok(errs.length === 0, 'no page errors: ' + JSON.stringify(errs));
  await b.close();
})();
