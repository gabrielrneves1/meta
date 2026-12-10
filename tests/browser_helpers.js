// Shared steps of the browser tests (Playwright). The app changed after these tests were written:
// - the top bar only shows inside a review, so the tests switch areas with the app's own mode input;
// - the side panels became tabs (one step open at a time), so the tests show every step at once, as before;
// - the digitizer takes its study from Data collection, or from "Not in Data collection" plus a typed name.

// every step body of every side panel visible (test only: the app itself is unchanged)
const OPEN_ALL_CSS = `.step.collapsed .step-body { height: auto !important; overflow: visible !important; visibility: visible !important; }
  .adv-box > .adv-body, details.adv > *:not(summary) { display: block !important; }`;

async function setup(pg) {
  await pg.addInitScript(css => {
    const add = () => { if (!document.head) return setTimeout(add, 20); const s = document.createElement('style'); s.textContent = css; document.head.appendChild(s); };
    add();
    // <details> boxes ("More options", "Another figure") open as soon as they appear
    setInterval(() => document.querySelectorAll('details:not([open])').forEach(d => { d.open = true; }), 200);
  }, OPEN_ALL_CSS);
}

// switch the area of the app (forest, dig, km, review, grade, ...)
async function goMode(pg, mode, wait = 900) {
  await pg.waitForFunction(m => !!document.querySelector(`input[name=mode][value="${m}"]`), mode, { timeout: 30000 });
  await pg.evaluate(m => document.querySelector(`input[name=mode][value="${m}"]`).click(), mode);
  await pg.waitForTimeout(wait);
}

// the study of the figure in the digitizer, typed by hand (no Data collection in these tests)
async function digStudy(pg, name) {
  // the select is drawn by the server after the figure loads and can be drawn again: set it, and retry until it holds
  await pg.waitForFunction(() => {
    const s = document.getElementById('dig_study_pick');
    if (!s || !s.selectize) return false;
    if (s.selectize.getValue() !== '__other') s.selectize.setValue('__other');
    return s.selectize.getValue() === '__other' && !!document.getElementById('dig_study_other');
  }, null, { timeout: 20000, polling: 250 });
  await pg.waitForTimeout(400);
  await pg.fill('#dig_study_other', name);
  await pg.locator('#dig_study_other').dispatchEvent('change');
  await pg.waitForTimeout(600);
}

// set a Shiny selectInput once the server has drawn it (and again if it is redrawn)
async function pick(pg, id, value, timeout = 20000) {
  await pg.waitForFunction(([id, v]) => {
    const s = document.getElementById(id); if (!s || !s.selectize) return false;
    if (s.selectize.getValue() !== v) s.selectize.setValue(v);
    return s.selectize.getValue() === v;
  }, [id, String(value)], { timeout, polling: 250 });
  await pg.waitForTimeout(300);
}

// open the details of saved curve i (1-based) in the Saved tab: the rows of the list are buttons now
async function digPair(pg, i) {
  await pg.evaluate(i => Shiny.setInputValue('dig_pair', i, { priority: 'event' }), Number(i));
  await pg.waitForFunction(() => !!document.getElementById('dig_ntotal'), null, { timeout: 20000 });
  await pg.waitForTimeout(500);
}

module.exports = { setup, goMode, digStudy, pick, digPair, OPEN_ALL_CSS };
