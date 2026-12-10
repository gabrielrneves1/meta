// Curve battery, browser part: every figure of tests/out/cb_battery.json (make_curve_battery.R) is digitized in the
// app the way a person does it: calibrate the axes, name the study, click the curve, trace, type the patients, the
// events and the risk table, save with its role; black-and-white figures tick "Ignore curves already saved" before
// the second curve. Then the pooled analysis of the app gives the hazard ratio.
// Writes tests/out/cb_digitized.json, read by val_curve_battery.R (errors at every stage and the pass/fail rules).
// Usage: node tests/validation/val_curve_battery.js http://127.0.0.1:4747 [keys, e.g. C1,N3]
const H = require('../browser_helpers');
const { chromium } = require(process.env.PLAYWRIGHT_PATH || process.env.PLAYWRIGHT_MODULE || 'playwright');
const fs = require('fs');
const url = process.argv[2] || 'http://127.0.0.1:4747';
const only = process.argv[3] ? process.argv[3].split(',') : null;
const bat = JSON.parse(fs.readFileSync('tests/out/cb_battery.json'));
const MAXT = 60;

// the true Kaplan-Meier value at time t (step function, right-continuous)
const km = (a, t) => { let s = 1; for (let i = 0; i < a.km_time.length; i++) { if (a.km_time[i] <= t) s = a.km_surv[i]; else break; } return s; };
// where to click to pick the colour: a flat stretch of the curve, away from any step and any censoring marker,
// and well away from the other curve (where the two are far apart)
function pickTime(a, other) {
  let best = null;
  for (let t = 4; t <= 52; t += 0.25) {
    const nearStep = a.km_time.some(x => Math.abs(x - t) < 0.8);
    const nearMark = a.censor_time.some(x => Math.abs(x - t) < 1.2);
    if (nearStep || nearMark) continue;
    const gap = Math.abs(km(a, t) - km(other, t));
    if (!best || gap > best.gap) best = { t, gap };
  }
  return best ? best.t : 10;
}

(async () => {
  const b = await chromium.launch({ executablePath: process.env.CHROME_PATH || process.env.CHROMIUM_PATH || undefined });
  const results = [];
  for (const key of Object.keys(bat)) {
    if (only && !only.includes(key)) continue;
    const F = bat[key], c = F.cal, arms = [F.truth.arms.Control, F.truth.arms.Treatment];
    const pg = await b.newPage({ viewport: { width: 1600, height: 1500 } }); await H.setup(pg);
    const errs = []; pg.on('pageerror', e => errs.push(e.message));
    await pg.goto(url); await pg.waitForTimeout(2000); await H.goMode(pg, 'dig');
    await pg.setInputFiles('#dig_file', 'tests/out/' + F.file); await pg.waitForTimeout(1500);
    const at = async (px, py) => pg.evaluate(([px, py]) => { const cv = document.getElementById('dig_canvas'); cv.scrollIntoView({ block: 'center' });
      const r = cv.getBoundingClientRect(), z = window.KMDigitizer.zoom; return { x: r.left + px * z, y: r.top + py * z }; }, [px, py]);
    const toPx = (t, s) => [c.x0 + (c.x60 - c.x0) * t / MAXT, c.y0 + (c.y1 - c.y0) * s];
    // 1. calibration: 0 and 60 months, 0 and 1
    await pg.fill('#dig_x1v', '0'); await pg.fill('#dig_x2v', String(MAXT)); await pg.fill('#dig_y1v', '0'); await pg.fill('#dig_y2v', '1');
    for (const [m, px, py] of [['cal-x1', c.x0, c.y0], ['cal-x2', c.x60, c.y0], ['cal-y1', c.x0, c.y0], ['cal-y2', c.x0, c.y1]]) {
      await pg.click(`[data-dig-mode="${m}"]`); const p = await at(px, py); await pg.mouse.click(p.x, p.y);
    }
    await H.digStudy(pg, 'Battery ' + key);
    await pg.fill('#dig_tt', arms[0].risk_time.join(', '));
    const out = { key, desc: F.desc, bw: F.bw, arms: {} };
    for (let i = 0; i < 2; i++) {
      const a = arms[i], other = arms[1 - i];
      if (F.bw && i === 1) await pg.check('#dig_mask');   // neutral figures: the saved curve is ignored when tracing the next one
      await pg.fill('#dig_arm', a.arm); await pg.click(`[data-dig-role="${a.arm === 'Treatment' ? 'treatment' : 'control'}"]`);
      await pg.click('[data-dig-mode="pick"]');
      const t0 = pickTime(a, other); const p = await at(...toPx(t0, km(a, t0))); await pg.mouse.click(p.x, p.y);
      await pg.click('[data-dig-act="trace"]'); await pg.waitForTimeout(400);
      const pts = await pg.evaluate(([x0, x60, y0, y1, T]) => window.KMDigitizer.pts.map(q => [(q.px - x0) * T / (x60 - x0), (y0 - q.py) / (y0 - y1)]), [c.x0, c.x60, c.y0, c.y1, MAXT]);
      const status = (await pg.textContent('#dig_status').catch(() => '')).trim();
      await pg.fill('#dig_n', String(a.n)); await pg.fill('#dig_ev', String(a.events)); await pg.fill('#dig_nr', a.n_risk.join(', '));
      await pg.click('[data-dig-act="save"]'); await pg.waitForTimeout(900);
      out.arms[a.arm] = { pick_time: t0, points: pts, status };
    }
    // 2. the pooled analysis of the app
    await H.goMode(pg, 'km'); await pg.waitForTimeout(8000);
    await pg.click('#km_tabs a[data-value="hr"]').catch(() => {}); await pg.waitForTimeout(2500);
    const hrTxt = ((await pg.locator('#km_hr_table').innerText().catch(() => '')) || '').replace(/\s+/g, ' ');
    const m = hrTxt.match(/(\d+\.\d+)\s*\((\d+\.\d+)\s*(?:to|-|–)\s*(\d+\.\d+)\)/);
    out.app_hr = m ? { hr: +m[1], lo: +m[2], hi: +m[3] } : null;
    out.page_errors = errs;
    await pg.screenshot({ path: `tests/out/cb_${key}_app.png`, fullPage: false });
    console.log(key.padEnd(3), F.desc.padEnd(58), 'points', Object.values(out.arms).map(x => x.points.length).join('/'),
                '| app HR', out.app_hr ? out.app_hr.hr : 'none', '| true', F.truth.hr.toFixed(3), errs.length ? '| errors ' + errs.length : '');
    results.push(out); await pg.close();
  }
  fs.writeFileSync('tests/out/cb_digitized.json', JSON.stringify(results));
  await b.close();
})();
