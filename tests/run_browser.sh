#!/usr/bin/env bash
# Browser tests (Playwright): makes the test figures, starts the app, runs every browser test against it and
# prints a summary. Run from the repository root:
#
#   bash tests/run_browser.sh                 # all browser tests
#   bash tests/run_browser.sh dig_ review     # only the files whose name matches
#
# Needs R with the app's packages, Node and Playwright with Chromium (npm install playwright && npx playwright install chromium).
# Environment: PORT (default 4747), BROWSER_TEST_TIMEOUT (seconds per file, default 300),
# PLAYWRIGHT_MODULE (path to a Playwright install, default the `playwright` package Node finds).
# Exit status 1 when a file fails, so CI can use it directly.
set -u
cd "$(dirname "$0")/.."
PORT="${PORT:-4747}"; URL="http://127.0.0.1:$PORT"; TMO="${BROWSER_TEST_TIMEOUT:-300}"
mkdir -p tests/out

echo "Making the test figures..."
(cd tests && Rscript make_fig.R >/dev/null) || { echo "make_fig.R failed"; exit 1; }
(cd tests/validation && Rscript make_figs.R >/dev/null && Rscript make_black_fig.R >/dev/null && Rscript make_curve_battery.R >/dev/null) || { echo "test figures failed"; exit 1; }

# the app runs in a temporary copy, so the accounts and reviews the tests make never land in ./projects
APPDIR="$(mktemp -d)"; for f in app.R R www; do ln -s "$PWD/$f" "$APPDIR/$f"; done
LOG="tests/out/browser_app.log"
Rscript -e "shiny::runApp('$APPDIR', port = $PORT, launch.browser = FALSE)" > "$LOG" 2>&1 &
APP=$!
cleanup() { kill "$APP" 2>/dev/null; wait "$APP" 2>/dev/null; rm -rf "$APPDIR"; }
trap cleanup EXIT
for i in $(seq 1 120); do curl -s -o /dev/null "$URL" && break; sleep 1; done
curl -s -o /dev/null "$URL" || { echo "The app did not start:"; tail -30 "$LOG"; exit 1; }
echo "App running at $URL"

files=($(ls tests/test_*browser*.js tests/test_dig_*.js tests/validation/val_digitizer.js tests/validation/val_curve_battery.js | sort -u))
if [ "$#" -gt 0 ]; then
  sel=(); for f in "${files[@]}"; do for p in "$@"; do [[ "$(basename "$f")" == *"$p"* ]] && { sel+=("$f"); break; }; done; done
  files=("${sel[@]}")
fi
pass=0; fail=0; failed=()
for f in "${files[@]}"; do
  t0=$(date +%s)
  out=$(perl -e 'alarm shift; exec @ARGV' "$TMO" node "$f" "$URL" 2>&1); rc=$?
  secs=$(( $(date +%s) - t0 ))
  # a test that prints FAIL but forgets to set the exit code still fails
  if [ $rc -eq 0 ] && ! grep -q "^FAIL" <<<"$out"; then st=PASS; pass=$((pass + 1)); else st=FAIL; fail=$((fail + 1)); failed+=("$f"); fi
  [ $rc -eq 142 ] && st=TIMEOUT
  printf "%-8s %-40s %5ss\n" "$st" "$(basename "$f")" "$secs"
  if [ "$st" != PASS ]; then grep -E "^FAIL|Error|waiting for" <<<"$out" | head -8 | sed 's/^/    | /'; fi
done
# the curve battery: its browser part wrote tests/out/cb_digitized.json; the R part measures every stage against the truth
if [[ " ${files[*]} " == *"val_curve_battery.js"* ]] && [ -f tests/out/cb_digitized.json ]; then
  out=$(Rscript tests/validation/val_curve_battery.R 2>&1); rc=$?
  if [ $rc -eq 0 ]; then st=PASS; pass=$((pass + 1)); else st=FAIL; fail=$((fail + 1)); fi
  printf "%-8s %-40s %5s\n" "$st" "val_curve_battery.R (analysis)" "-"
  grep -E "figures pass" <<<"$out" | sed 's/^/    | /'
  [ "$st" = FAIL ] && grep -E "FALSE" <<<"$out" | head -10 | sed 's/^/    | /'
fi
echo; echo "$pass passed, $fail failed"
[ "$fail" -eq 0 ]
