# Tests

Run everything from the repository root:

```sh
Rscript install_packages.R        # once
Rscript tests/run_all.R           # every tests/test_*.R, each in its own R process, with a summary
Rscript tests/run_all.R audit km_  # only the files whose name matches
```

`TEST_TIMEOUT` (seconds per file, default 600) and `OUT_DIR` (plots and scripts the tests write, default `tests/out`)
can be set in the environment. The runner exits with status 1 when a file fails, so CI uses it directly
(`.github/workflows/tests.yml`).

## What each file covers

| File | Level | What it checks |
|---|---|---|
| `test_audit.R` | unit | regressions from the 2026-12 QA audit; CSV reading (separators, decimal commas, encodings, BOM, limits); validation messages; parameter whitelisting; **user text never runs as code**; converters, PRISMA and GRADE math; AI error handling and key redaction; that the setup scripts install every package the code uses |
| `test_auth.R` | unit + server | accounts (hash, salt, lockout, folders without collisions, old demo folders kept) and saving: a failed save is logged, shown, and blocks leaving the review |
| `test_engine.R` | integration | each data type: generated code runs, plots draw, and the exported script runs on its own |
| `test_edge.R` | integration | odd inputs through the engine |
| `test_app.R`, `test_km_app.R`, `test_ai_app.R` | server (`shiny::testServer`) | the whole app server: data in, fit, result card, headline, methods, plots; AI panel key/consent/limits |
| `test_km_engine.R`, `test_km_extra.R`, `test_km_howto.R` | integration | Kaplan-Meier reconstruction, extra analyses, report text |
| `test_conv.R`, `test_grade.R`, `test_review.R`, `test_extra.R`, `test_howto.R`, `test_compare.R`, `test_project.R` | unit | converters, GRADE, PRISMA/RoB, meta-regression and influence, readings, digitizer library, project files |
| `test_ai.R` | unit | Claude API client with a fake transport (no network, no key) |
| `test_ai_live.R` | live | one real API call; skipped unless `PONDERIS_AI_LIVE=1` and `ANTHROPIC_API_KEY` are set |
| `test_*_browser.js`, `test_dig_*.js` | end-to-end | Playwright against a running app (see below) |

## Browser tests (Playwright)

```sh
npm install playwright && npx playwright install chromium    # once
bash tests/run_browser.sh                                     # all browser tests
bash tests/run_browser.sh dig_ review                         # only the files whose name matches
```

`run_browser.sh` makes the test figures (`tests/make_fig.R`, `tests/validation/make_figs.R`, `make_black_fig.R`),
starts the app on port 4747 in a temporary copy (so test accounts and reviews never land in `./projects`), runs every
browser test against it and prints a summary; a test that prints `FAIL` fails even when it forgets the exit code.
`PORT`, `BROWSER_TEST_TIMEOUT` (seconds per file, default 300) and `PLAYWRIGHT_MODULE` (a Playwright install elsewhere)
can be set. CI runs it in the `browser-tests` job of `.github/workflows/tests.yml`; on failure the screenshots and the
app log are uploaded as the `browser-test-out` artifact.

`tests/browser_helpers.js` holds the steps every browser test shares: `setup` (shows every step of the side panels,
which became tabs), `goMode` (switches the area of the app), `digStudy`, `pick` (a Shiny select) and `digPair`.
