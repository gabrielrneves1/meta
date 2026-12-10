# Curve battery, analysis part: the error at every stage, against the simulated patients behind each figure.
#   1. digitizing: every traced point against the true Kaplan-Meier step curve of its own arm (and of the other arm,
#      to catch a trace that followed the wrong curve)
#   2. reconstruction (Guyot, the app's code) from the traced points, against the true Cox hazard ratio and medians;
#      the same reconstruction from perfect points ("oracle") separates the digitizing error from the method's own error
#   3. the hazard ratio the app itself showed in its pooled analysis (from the browser)
# Run from the repository root after val_curve_battery.js:  Rscript tests/validation/val_curve_battery.R
# Writes tests/out/cb_report.csv and exits with status 1 when a figure breaks a rule (RULES below).
suppressMessages({ library(jsonlite); library(survival); library(IPDfromKM); library(meta); library(splines) })
suppressMessages({ source("R/helpers.R"); source("R/km_helpers.R"); source("R/km_extra.R") })
MAXT <- 60
RULES <- list(dig_p95 = 0.02, coverage = 0.95, loghr = 0.10, median = 2.5)   # points within 0.02 for 95%; HR within about 10%; medians within 2.5 months

bat <- fromJSON("tests/out/cb_battery.json", simplifyVector = FALSE)
dig <- fromJSON("tests/out/cb_digitized.json", simplifyVector = FALSE)
stepS <- function(a) { tt <- unlist(a$km_time); ss <- unlist(a$km_surv); function(t) ss[findInterval(t, tt)] }

# distance from a traced point to a step curve, allowing 2 pixels in x (a vertical drop is a single pixel column)
point_err <- function(x, y, S, cal) {
  tol <- 2 * MAXT / (cal$x60 - cal$x0); dx <- seq(-tol, tol, length.out = 9)
  vapply(seq_along(x), function(i) min(abs(y[i] - S(pmin(MAXT, pmax(0, x[i] + dx))))), 0)
}

rebuild <- function(curves, A) {   # curves: list(Control = data.frame(time, survival), Treatment = ...)
  cur <- do.call(rbind, lapply(names(curves), function(nm) data.frame(study_id = "S", arm = nm, time = curves[[nm]]$time, survival = curves[[nm]]$survival)))
  rk <- do.call(rbind, lapply(names(A), function(nm) data.frame(study_id = "S", arm = nm, time = unlist(A[[nm]]$risk_time), n_risk = unlist(A[[nm]]$n_risk))))
  ar <- data.frame(study_id = "S", arm = names(A), group = c("control", "treatment")[match(names(A), c("Control", "Treatment"))],
                   n_total = vapply(A, function(a) a$n, 0), total_events = vapply(A, function(a) a$events, 0))
  chr <- lapply(list(curve = cur, risk = rk, arms = ar), function(d) { d[] <- lapply(d, as.character); d })
  env <- new.env(parent = globalenv()); for (w in names(KM_COLS)) env[[w]] <- km_standardize(chr[[w]], w)$data
  code <- km_build_code(km_params(list())); eval(parse(text = code$prep), env); eval(parse(text = code$analysis), env)
  ipd <- env$ipd %||% NULL
  med <- if (!is.null(ipd)) tryCatch({ f <- survfit(Surv(time, status) ~ arm, data = ipd); s <- summary(f)$table[, "median"]; setNames(as.numeric(s), sub("^arm=", "", rownames(summary(f)$table))) }, error = function(e) NULL) else NULL
  list(hr = env$hr_study$effect[1], lo = env$hr_study$ci_lower[1], hi = env$hr_study$ci_upper[1], med = med)
}

rows <- list(); arm_rows <- list()
for (d in dig) {
  F <- bat[[d$key]]; A <- F$truth$arms; cal <- F$cal
  traced <- list()
  for (nm in c("Control", "Treatment")) {
    p <- d$arms[[nm]]$points; x <- vapply(p, `[[`, 0, 1); y <- vapply(p, `[[`, 0, 2)
    own <- point_err(x, y, stepS(A[[nm]]), cal); oth <- point_err(x, y, stepS(A[[setdiff(c("Control", "Treatment"), nm)]]), cal)
    traced[[nm]] <- data.frame(time = pmax(0, x), survival = pmin(1, pmax(0, y)))
    arm_rows[[length(arm_rows) + 1]] <- data.frame(key = d$key, arm = nm, points = length(x), mean_err = mean(own), p95_err = unname(quantile(own, .95)),
      max_err = max(own), coverage = max(x) / max(unlist(A[[nm]]$km_time)), closer_to_other = mean(oth < own - 0.005), pick_time = d$arms[[nm]]$pick_time)
  }
  oracle <- lapply(c(Control = "Control", Treatment = "Treatment"), function(nm) { tt <- seq(0, max(unlist(A[[nm]]$km_time)), by = 0.25); data.frame(time = tt, survival = stepS(A[[nm]])(tt)) })
  r_dig <- tryCatch(rebuild(traced, A), error = function(e) list(hr = NA, med = NULL, err = conditionMessage(e)))
  r_orc <- tryCatch(rebuild(oracle, A), error = function(e) list(hr = NA, med = NULL))
  tm <- c(Control = A$Control$median %||% NA, Treatment = A$Treatment$median %||% NA); tm <- vapply(tm, function(v) if (is.null(v)) NA_real_ else as.numeric(v), 0)
  md <- function(r) if (is.null(r$med)) NA_real_ else max(abs(r$med[names(tm)] - tm), na.rm = TRUE)
  rows[[length(rows) + 1]] <- data.frame(key = d$key, figure = d$desc, true_hr = F$truth$hr,
    oracle_hr = r_orc$hr, digitized_hr = r_dig$hr, app_hr = if (is.null(d$app_hr)) NA else d$app_hr$hr,
    loghr_err_digitized = log(r_dig$hr) - log(F$truth$hr), loghr_err_oracle = log(r_orc$hr) - log(F$truth$hr),
    median_err_digitized = md(r_dig), median_err_oracle = md(r_orc), page_errors = length(d$page_errors))
}
figs <- do.call(rbind, rows); arms <- do.call(rbind, arm_rows)

# rules: per arm (digitizing) and per figure (reconstruction and the app's own result)
arms$pass <- arms$p95_err <= RULES$dig_p95 & arms$coverage >= RULES$coverage & arms$closer_to_other < 0.2
fa <- tapply(arms$pass, arms$key, all)
figs$pass <- unname(fa[figs$key]) & abs(figs$loghr_err_digitized) <= RULES$loghr & !is.na(figs$app_hr) &
  abs(log(figs$app_hr) - log(figs$true_hr)) <= RULES$loghr + 0.01 & (is.na(figs$median_err_digitized) | figs$median_err_digitized <= RULES$median) & figs$page_errors == 0

op <- options(width = 220, digits = 3)
cat("\n== Stage 1: digitizing (error against the true step curve of the arm; closer_to_other = share of points nearer the OTHER curve)\n")
print(arms[, c("key", "arm", "points", "mean_err", "p95_err", "max_err", "coverage", "closer_to_other", "pass")], row.names = FALSE)
cat("\n== Stages 2-3: hazard ratio and medians (oracle = the same reconstruction from perfect points)\n")
print(figs[, c("key", "true_hr", "oracle_hr", "digitized_hr", "app_hr", "loghr_err_digitized", "loghr_err_oracle", "median_err_digitized", "median_err_oracle", "pass")], row.names = FALSE)
options(op)
write.csv(merge(figs, aggregate(cbind(p95_err, coverage, closer_to_other) ~ key, arms, max)), "tests/out/cb_report.csv", row.names = FALSE)
cat(sprintf("\n%d of %d figures pass\n", sum(figs$pass), nrow(figs)))
if (!all(figs$pass)) quit(save = "no", status = 1)
