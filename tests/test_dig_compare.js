const H = require('./browser_helpers');
// Browser test of the library flow: save each curve once with all its details, then build comparisons from the saved curves
// (no digitizing again), check the hazard ratios, the names, the time multiplier and the project file.
const { chromium } = require(process.env.PLAYWRIGHT_PATH || process.env.PLAYWRIGHT_MODULE || 'playwright');
const fs = require('fs');
const url = process.argv[2] || 'http://127.0.0.1:4747';
const cal = JSON.parse(fs.readFileSync('tests/out/valfig_cal.json')).A;
const ok = (c, m) => { if (!c) { console.log('FAIL', m); process.exitCode = 1; } else console.log('OK  ', m); };
(async () => {
  const b = await chromium.launch({ executablePath: process.env.CHROME_PATH || process.env.CHROMIUM_PATH || undefined });
  const ctx = await b.newContext({ acceptDownloads: true, viewport: { width: 1600, height: 1500 } });
  const pg = await ctx.newPage(); await H.setup(pg); const errs = []; pg.on('pageerror', e => errs.push(e.message));
  await pg.addInitScript(() => { setInterval(() => { const r = document.querySelector('input[name=mode]:checked'); const v = r && r.value; if (v !== window.__lm) { window.__lm = v; setTimeout(() => document.querySelectorAll('.step.collapsed .step-head').forEach(h => h.click()), 250); } }, 150); });
  await pg.goto(url); await pg.waitForTimeout(2000); await H.goMode(pg, 'dig'); await pg.waitForTimeout(500);
  await pg.setInputFiles('#dig_file', 'tests/out/' + cal.file); await pg.waitForTimeout(1200);
  const at = async (px, py) => { await pg.click('#dig_tabs a[data-value="fig"]'); await pg.waitForTimeout(500); await pg.evaluate(() => document.getElementById('dig_canvas').scrollIntoView({ block: 'center', behavior: 'instant' })); await pg.waitForTimeout(450);
    return pg.evaluate(([px, py]) => { const cv = document.getElementById('dig_canvas'), r = cv.getBoundingClientRect(), z = window.KMDigitizer.zoom; return { x: r.left + px * z, y: r.top + py * z }; }, [px, py]); };
  // the figure's time axis runs 0 to 5 YEARS; the analysis wants months: multiplier 12
  await pg.fill('#dig_x1v', '0'); await pg.fill('#dig_x2v', '5'); await pg.fill('#dig_y1v', '0'); await pg.fill('#dig_y2v', '1');
  for (const [m, px, py] of [['cal-x1', cal.x0, cal.y0], ['cal-x2', cal.x60, cal.y0], ['cal-y1', cal.x0, cal.y0], ['cal-y2', cal.x0, cal.y1]]) {
    await pg.click(`[data-dig-mode="${m}"]`); const p = await at(px, py); await pg.mouse.click(p.x, p.y); }
  const arms = [['Intervention', 0.025, 'arm A', '200', '90', '200, 148, 109, 81, 60, 44', 'treatment'], ['Control', 0.045, 'arm B', '200', '130', '200, 117, 68, 40, 23, 13', 'control']];
  await H.digStudy(pg, 'Trial S'); await pg.fill('#dig_tt', '0, 1, 2, 3, 4, 5'); await pg.fill('#dig_tmult', '12');
  for (const [arm, rate, sub, n, ev, nr, role] of arms) {
    await pg.fill('#dig_arm', arm); await pg.click(`[data-dig-role="${role}"]`); await pg.click('[data-dig-mode="pick"]');
    const t = 8, p = await at(cal.x0 + (cal.x60 - cal.x0) * t / 60, cal.y0 + (cal.y1 - cal.y0) * Math.exp(-rate * t)); await pg.mouse.click(p.x, p.y);
    await pg.click('[data-dig-act="trace"]'); await pg.waitForTimeout(250);
    await pg.fill('#dig_sub', sub); await pg.fill('#dig_n', n); await pg.fill('#dig_ev', ev); await pg.fill('#dig_nr', nr);
    await pg.click('[data-dig-act="save"]'); await pg.waitForTimeout(900);
  }
  // 1. one save kept everything
  await pg.click('#dig_tabs a[data-value="saved"]'); await pg.waitForTimeout(2200);
  const tbl = (await pg.textContent('#dig_tbl_curves')).replace(/\s+/g, ' ');
  ok(/Intervention/.test(tbl) && /arm A/.test(tbl) && /arm B/.test(tbl) && /200/.test(tbl), 'one save stored the curves with subgroup and patients');
  ok((await pg.locator('#dig_tbl_arms tbody tr').count()) === 2 && (await pg.locator('#dig_tbl_risk tbody tr').count()) >= 6, 'the arms and the risk table came with it');
  const riskTxt = (await pg.textContent('#dig_tbl_risk')).replace(/\s+/g, ' ');
  console.log('   risk table:', riskTxt.slice(0, 200));
  ok(/Intervention12148/.test(riskTxt) && /Intervention6044/.test(riskTxt), 'the risk times were multiplied by 12 (years to months): 12 and 60 appear');
  const jt = await pg.evaluate(() => window.KMDigitizer.pts.length);   // points were cleared after saving
  ok(jt === 0, 'the points were cleared after saving');
  ok((await pg.inputValue('#dig_n')) === '' && (await pg.inputValue('#dig_tt')) === '0, 1, 2, 3, 4, 5' && (await pg.inputValue('#dig_tmult')) === '12', 'the details were cleared, the times and the multiplier kept');
  // the check overlay is drawn in the time unit of the figure (years), although the saved curves are in months
  await pg.click('#dig_check'); await pg.waitForTimeout(6500);
  const ovT = await pg.evaluate(() => (window.KMDigitizer.overlay || []).map(o => Math.max.apply(null, o.time)));
  ok(ovT.length === 2 && ovT.every(v => v > 3 && v <= 5.2), 'the check overlay is drawn in the figure\'s own time unit: ' + JSON.stringify(ovT));
  // 2. the pooled analysis builds the comparison from the roles chosen when saving (it replaced the comparison builder)
  const hr = async () => { await pg.click('#km_tabs a[data-value="hr"]'); await pg.waitForTimeout(2500);
    const t = (await pg.locator('#km_hr_table').innerText()).replace(/\s+/g, ' '); const m = t.match(/(\d\.\d+)\s*\((\d\.\d+)\s*(?:to|-|\u2013)\s*(\d\.\d+)\)/); return { m, t }; };
  await H.goMode(pg, 'km'); await pg.waitForTimeout(7000);
  ok(await pg.isVisible('a[data-value=pooled]'), 'the analysis opens from the saved curves and their roles');
  await pg.fill('#km_name_tx', 'Sex mismatch'); await pg.fill('#km_name_ctrl', 'Sex match'); await pg.locator('#km_name_ctrl').dispatchEvent('change'); await pg.waitForTimeout(4000);
  let r = await hr(); console.log('   A:', r.t.slice(0, 160));
  ok(!!r.m && Math.abs(parseFloat(r.m[1]) - 0.556) < 0.07, 'Intervention (treatment) against Control: the HR is close to the true 0.556');
  ok(/Sex mismatch/.test(r.t) || /Sex mismatch/.test(await pg.locator('body').innerText()), 'the names of the two sides reach the analysis');
  // 3. roles reversed in the Saved tab, nothing digitized again
  await H.goMode(pg, 'dig'); await pg.click('#dig_tabs a[data-value="saved"]'); await pg.waitForTimeout(2000);
  const rows = await pg.evaluate(() => [...document.querySelectorAll('#dig_pair_rows .dg-row b')].map(b => b.textContent));
  for (const [arm, role] of [['Intervention', 'control'], ['Control', 'treatment']]) {
    await H.digPair(pg, rows.findIndex(t => t.endsWith(arm)) + 1); await H.pick(pg, 'dig_group', role);
    await pg.click('#dig_add_arm'); await pg.waitForTimeout(1200);
  }
  await H.goMode(pg, 'km'); await pg.waitForTimeout(7000);
  r = await hr(); console.log('   B:', r.t.slice(0, 160));
  ok(!!r.m && Math.abs(parseFloat(r.m[1]) - 1 / 0.556) < 0.2, 'roles reversed: the HR is close to 1/0.556');
  // 3b. the same study and arm name with ANOTHER subgroup is a different curve and must not replace the first one
  await H.goMode(pg, 'dig'); await pg.waitForTimeout(800); await pg.click('#dig_tabs a[data-value="fig"]'); await pg.waitForTimeout(500);
  await pg.fill('#dig_arm', 'Control'); await pg.click('[data-dig-mode="pick"]');
  { const t = 8, p = await at(cal.x0 + (cal.x60 - cal.x0) * t / 60, cal.y0 + (cal.y1 - cal.y0) * Math.exp(-0.045 * t)); await pg.mouse.click(p.x, p.y); }
  await pg.click('[data-dig-act="trace"]'); await pg.waitForTimeout(250);
  await pg.fill('#dig_sub', 'arm C'); await pg.fill('#dig_n', '150'); await pg.fill('#dig_nr', '150, 90, 50, 30, 15, 8');
  await pg.click('[data-dig-act="save"]'); await pg.waitForTimeout(1200);
  await pg.click('#dig_tabs a[data-value="saved"]'); await pg.waitForTimeout(2200);
  const tb2 = (await pg.textContent('#dig_tbl_curves')).replace(/\s+/g, ' ');
  ok(/arm B/.test(tb2) && /arm C/.test(tb2) && /Control \(arm C\)/.test(tb2) && (await pg.locator('#dig_tbl_curves tbody tr').count()) === 3, 'a curve with the same arm name and another subgroup was kept as a new curve: ' + tb2.slice(0, 160));
  // saving the same curve again, with the same subgroup, replaces it (a re-trace)
  await pg.fill('#dig_arm', 'Control'); await pg.fill('#dig_sub', 'arm C'); await pg.fill('#dig_n', '150'); await pg.fill('#dig_nr', '150, 90, 50, 30, 15, 8');
  await pg.evaluate(() => { const S = window.KMDigitizer; S.pts = S.masks[S.masks.length - 1].map(q => Object.assign({}, q)); });
  await pg.click('[data-dig-act="save"]'); await pg.waitForTimeout(1200);
  ok((await pg.locator('#dig_tbl_curves tbody tr').count()) === 3, 'saving the same curve and subgroup again replaces it instead of adding another');
  // 4. (removed) comparisons saved in a project file: the comparison builder is gone; the pooled analysis builds them from the roles
  await pg.screenshot({ path: 'tests/out/dig_compare.png', fullPage: true });
  ok(errs.length === 0, 'no page errors: ' + JSON.stringify(errs));
  await b.close();
})();
