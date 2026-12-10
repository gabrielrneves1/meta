const H = require('./browser_helpers');
// Browser test: navigation, meta-regression, influence, PRISMA, risk of bias, GRADE, digitizer tabs.
const { chromium } = require(process.env.PLAYWRIGHT_MODULE || 'playwright');
const URL = process.argv[2] || 'http://127.0.0.1:4747', SHOTS = process.argv[3] || '';
let fails = 0; const ok = (c, m) => { console.log((c ? 'OK   ' : 'FAIL ') + m); if (!c) fails++; };
(async () => {
  const b = await chromium.launch({ executablePath: process.env.CHROMIUM_PATH || undefined });
  const pg = await b.newPage({ viewport: { width: 1440, height: 1000 } }); await H.setup(pg);
  const errs = []; pg.on('pageerror', e => errs.push(e.message));
  await pg.addInitScript(() => { setInterval(() => { const r = document.querySelector('input[name=mode]:checked'); const v = r && r.value; if (v !== window.__lm) { window.__lm = v; setTimeout(() => document.querySelectorAll('.step.collapsed .step-head').forEach(h => h.click()), 250); } }, 150); });
  await pg.goto(URL); await pg.waitForTimeout(2500);
  const shot = async n => { if (SHOTS) await pg.screenshot({ path: SHOTS + '/r_' + n + '.png', fullPage: true }); };
  const mode = async v => { await pg.evaluate(m => document.querySelector(`input[name=mode][value="${m}"]`).click(), v); await pg.waitForTimeout(900); };
  const tab = async (id, v) => { await pg.click(`#${id} a[data-value="${v}"]`); await pg.waitForTimeout(1800); };
  const txt = async sel => ((await pg.textContent(sel).catch(() => '')) || '').replace(/\s+/g, ' ');
  // the areas of the app (the top bar shows them inside a review; the mode input holds them all)
  const modes = await pg.$$eval('input[name=mode]', r => r.map(x => x.value));
  ok(['home', 'hub', 'overview', 'protocol', 'search', 'screen', 'collect', 'forest', 'dig', 'review', 'grade', 'evidence', 'write', 'km', 'code'].every(m => modes.includes(m)), 'every area of the app is in the navigation: ' + modes.join(','));
  // forest
  await mode('forest'); await pg.click('#load_example2'); await pg.waitForTimeout(4500);
  await tab('tabs', 'metareg');
  ok(await pg.locator('#mr_cov').count() === 1, 'meta-regression offers a covariate');
  const opts = await pg.$$eval('#mr_cov option', o => o.map(x => x.textContent)); console.log('   covariates:', opts.join(' | '));
  ok(opts.some(x => /year/.test(x)), 'year is offered as a covariate');
  await pg.waitForTimeout(1500); await shot('metareg');
  ok((await pg.locator('#mr_plot img').count()) === 1 && /Intercept|year/.test(await txt('#mr_tbl')), 'meta-regression plot and coefficient table appear: ' + (await txt('#mr_tbl')).slice(0, 120));
  await tab('tabs', 'influence'); await shot('influence');
  ok((await pg.locator('#baujat_plot img').count()) === 1 && (await pg.locator('#radial_plot img').count()) === 1, 'Baujat and Galbraith plots appear');
  ok(await pg.locator('#infl_tbl table tbody tr').count() >= 8, 'influence table has one row per study');
  // PRISMA is filled from Screening now (its typed inputs are hidden) and is checked in tests/test_review.R.
  // risk of bias: it lists the studies included in Full text; with no review open it explains where they come from
  await mode('review'); await pg.waitForTimeout(1500);
  ok(/No studies to assess yet/.test(await txt('#rb_main')), 'risk of bias with no included studies says where they come from');
  // GRADE: one outcome typed in, rated, explained
  await mode('grade'); await pg.waitForTimeout(1500);
  await pg.fill('#gr_intervention', 'PCI'); await pg.fill('#gr_comparison', 'CABG'); await pg.fill('#gr_population', 'Adults with a chronic total occlusion');
  await pg.fill('#gr_name_1', 'Mortality'); await H.pick(pg, 'gr_measure_1', 'RR');
  for (const [k, v] of [['est', '0.73'], ['lo', '0.58'], ['hi', '0.91'], ['k', '8'], ['n', '4293']]) await pg.fill(`#gr_${k}_1`, v);
  await pg.fill('#gr_ctrl_1', '100').catch(() => {});
  const rate = async (d, v) => { await pg.evaluate(([d, v]) => { const r = document.querySelector(`input[name="gr_${d}_1"][value="${v}"]`); r.click(); }, [d, String(v)]); await pg.waitForTimeout(300); };
  for (const d of ['rob', 'inc', 'ind', 'imp', 'pub']) await rate(d, 0);
  await pg.locator('#gr_n_1').dispatchEvent('change'); await pg.waitForTimeout(2000);
  await tab('gr_views', 'sof');
  ok(/PCI compared to CABG for Adults with a chronic total occlusion/.test(await txt('#gr_sof')), 'table title follows the review question');
  ok(/High/.test(await txt('#gr_sof')) && /per 1,000/.test(await txt('#gr_sof')), 'RCT with no concerns is High, with absolute effects: ' + (await txt('#gr_sof')).slice(0, 100));
  await rate('rob', 1); await rate('imp', 2); await pg.waitForTimeout(1500);
  ok(/Very low|Low/.test(await txt('#gr_sof')) && /explain/i.test(await txt('#gr_issues')), 'downgrades lower the certainty and ask for an explanation: ' + (await txt('#gr_issues')).slice(0, 100));
  await pg.fill('#gr_rob_t_1', 'Unclear allocation concealment.'); await pg.fill('#gr_imp_t_1', 'The 95% CI includes appreciable benefit and harm.');
  await pg.locator('#gr_imp_t_1').dispatchEvent('change'); await pg.waitForTimeout(2000);
  ok(/Unclear allocation concealment/.test(await txt('#gr_sof')) && /appreciable benefit and harm/.test(await txt('#gr_sof')), 'footnotes carry the explanations');
  await tab('gr_views', 'ep'); ok(/Certainty assessment/.test(await txt('#gr_profile')), 'evidence profile tab');
  await tab('gr_views', 'txt'); ok(/GRADE/.test(await txt('#gr_methods')) && /risk of bias/i.test(await txt('#gr_results')), 'text for the paper');
  await tab('gr_views', 'sof');
  for (let k = 0; k < 9; k++) { await pg.click('#gr_add'); await pg.waitForTimeout(350); }
  const nOut = await pg.locator('.gd-o').count();
  ok(nOut === 7, 'no more than seven outcomes: ' + nOut);
  await shot('grade');
  // digitizer tabs
  await mode('dig'); await shot('dig');
  for (const v of ['saved', 'fig']) { await tab('dig_tabs', v); }
  ok(await pg.locator('#dig_canvas').isVisible(), 'figure tab shows the canvas again');
  ok(errs.length === 0, 'no page errors: ' + JSON.stringify(errs.slice(0, 3)));
  await b.close(); console.log(fails ? fails + ' FAILED' : 'ALL OK'); process.exit(fails ? 1 : 0);
})();
