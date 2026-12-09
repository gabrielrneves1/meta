# Validation of Ponderis against R, run from the project folder:
#   Rscript tests/validate_vs_r.R
# Part 1, forest plots: every analysis is built by the app's own code builder (build_code, the code the app runs and
# exports), then compared with (a) the same model called directly in meta and (b) an independent implementation,
# metafor::rma, on published datasets and the app's example data, across effect measures and settings.
# Part 2, time-to-event: trials are simulated with known patient data; their Kaplan-Meier curves are read the way a
# digitizer gives them (points every few months, 3 decimals) with a numbers-at-risk table; the app rebuilds the
# patients and its hazard ratio is compared with the Cox hazard ratio of the true patients.
# Writes tests/out/validation.json and prints a summary.
suppressMessages({ library(meta); library(metafor); library(survival); library(IPDfromKM); library(jsonlite) })
source("R/helpers.R"); source("R/km_helpers.R"); source("R/km_extra.R")
out <- Sys.getenv("OUT_DIR", "tests/out"); dir.create(out, showWarnings = FALSE, recursive = TRUE)

# ---------- part 1: forest plots ----------
datasets <- list()
get_data <- function(name, pkg) { e <- new.env(); data(list = name, package = pkg, envir = e); get(name, envir = e) }
f1 <- get_data("Fleiss1993bin", "meta")
datasets$fleiss_bin <- list(type = "dich", d = data.frame(study_id = f1$study, events_tx = f1$d.asp, n_tx = f1$n.asp, events_ctrl = f1$d.plac, n_ctrl = f1$n.plac))
o1 <- get_data("Olkin1995", "meta")
datasets$olkin <- list(type = "dich", d = data.frame(study_id = paste(o1$author, o1$year), events_tx = o1$ev.exp, n_tx = o1$n.exp, events_ctrl = o1$ev.cont, n_ctrl = o1$n.cont))
b <- get_data("dat.bcg", "metadat")
datasets$bcg <- list(type = "dich", d = data.frame(study_id = paste(b$author, b$year), events_tx = b$tpos, n_tx = b$tpos + b$tneg, events_ctrl = b$cpos, n_ctrl = b$cpos + b$cneg))
ex <- example_data("dich")
datasets$example_bin <- list(type = "dich", d = ex[, c("study_id", "events_tx", "n_tx", "events_ctrl", "n_ctrl")])
f2 <- get_data("Fleiss1993cont", "meta")
datasets$fleiss_cont <- list(type = "cont", d = data.frame(study_id = f2$study, mean_tx = f2$mean.psyc, sd_tx = f2$sd.psyc, n_tx = f2$n.psyc, mean_ctrl = f2$mean.cont, sd_ctrl = f2$sd.cont, n_ctrl = f2$n.cont))
a <- get_data("amlodipine", "meta")
datasets$amlodipine <- list(type = "cont", d = data.frame(study_id = a$study, mean_tx = a$mean.amlo, sd_tx = sqrt(a$var.amlo), n_tx = a$n.amlo, mean_ctrl = a$mean.plac, sd_ctrl = sqrt(a$var.plac), n_ctrl = a$n.plac))
exc <- example_data("cont")
datasets$example_cont <- list(type = "cont", d = exc[, c("study_id", "mean_tx", "sd_tx", "n_tx", "mean_ctrl", "sd_ctrl", "n_ctrl")])

app_run <- function(type, d, inp) {
  tmp <- file.path(out, "val.csv"); write.csv(d, tmp, row.names = FALSE, na = "")
  rd <- read_user_csv(tmp)
  map <- as.list(c(study = "study_id", setNames(names(SPEC[[type]]$cols), names(SPEC[[type]]$cols))))
  p <- make_params(inp, type)
  v <- validate_data(rd$data, type, map, p); if (length(v$errors)) stop(paste(v$errors, collapse = "; "))
  code <- build_code(p, map, v$need)
  env <- new.env(parent = globalenv()); env$dat <- rd$data
  eval(parse(text = code$prepare), env); eval(parse(text = code$model), env)
  env$m
}
direct_meta <- function(type, d, sm, tau, hk) {
  extra <- if (hk) list(method.random.ci = "HK", adhoc.hakn.ci = "se") else list()
  if (type == "dich") do.call(metabin, c(list(event.e = d$events_tx, n.e = d$n_tx, event.c = d$events_ctrl, n.c = d$n_ctrl, studlab = d$study_id,
    sm = sm, method = "MH", method.incr = "only0", incr = 0.5, common = FALSE, random = TRUE, method.tau = tau, prediction = FALSE), extra))
  else do.call(metacont, c(list(n.e = d$n_tx, mean.e = d$mean_tx, sd.e = d$sd_tx, n.c = d$n_ctrl, mean.c = d$mean_ctrl, sd.c = d$sd_ctrl,
    studlab = d$study_id, sm = sm, common = FALSE, random = TRUE, method.tau = tau, prediction = FALSE), if (sm == "SMD") list(method.smd = "Hedges"), extra))
}
metafor_ref <- function(type, d, sm, tau, hk) {
  if (type == "dich") {
    es <- escalc(measure = sm, ai = d$events_tx, n1i = d$n_tx, ci = d$events_ctrl, n2i = d$n_ctrl, add = 0.5, to = "only0", drop00 = TRUE)
  } else {
    es <- escalc(measure = if (sm == "SMD") "SMD" else "MD", m1i = d$mean_tx, sd1i = d$sd_tx, n1i = d$n_tx, m2i = d$mean_ctrl, sd2i = d$sd_ctrl, n2i = d$n_ctrl,
                 vtype = if (sm == "SMD") "UB" else "LS")
  }
  es <- es[is.finite(es$yi) & is.finite(es$vi), ]
  r <- rma(yi, vi, data = es, method = tau, test = "z", control = list(maxiter = 1000))
  est <- as.numeric(r$b); se <- r$se; k <- r$k
  if (hk) {   # Hartung-Knapp, with meta's ad hoc rule "se": never narrower than the classical interval's standard error
    rk <- rma(yi, vi, data = es, method = tau, test = "knha", control = list(maxiter = 1000))
    se_use <- max(rk$se, se); q <- qt(0.975, k - 1); lo <- est - q * se_use; hi <- est + q * se_use
  } else { lo <- r$ci.lb; hi <- r$ci.ub }
  # I2 as meta reports it (Higgins and Thompson, from Q); metafor's own I2 is built from tau2 instead
  list(est = est, lo = lo, hi = hi, tau2 = r$tau2, I2 = max(0, (r$QE - (k - 1)) / r$QE) * 100)
}
grid <- list(dich = expand.grid(sm = c("RR", "OR", "RD"), tau = c("REML", "DL", "PM"), hk = c(TRUE, FALSE), stringsAsFactors = FALSE),
             cont = expand.grid(sm = c("MD", "SMD"), tau = c("REML", "DL", "PM"), hk = c(TRUE, FALSE), stringsAsFactors = FALSE))
rows <- list()
for (nm in names(datasets)) {
  ds <- datasets[[nm]]; g <- grid[[ds$type]]
  for (i in seq_len(nrow(g))) {
    s <- g[i, ]
    m <- app_run(ds$type, ds$d, list(sm = s$sm, method = "MH", model = "random", tau = s$tau, hk = s$hk, pi = FALSE))
    dm <- direct_meta(ds$type, ds$d, s$sm, s$tau, s$hk)
    ref <- metafor_ref(ds$type, ds$d, s$sm, s$tau, s$hk)
    rows[[length(rows) + 1]] <- data.frame(dataset = nm, type = ds$type, sm = s$sm, tau = s$tau, hk = s$hk, k = m$k,
      app_est = m$TE.random, app_lo = m$lower.random, app_hi = m$upper.random, app_tau2 = m$tau2, app_I2 = 100 * m$I2,
      meta_diff = max(abs(c(m$TE.random - dm$TE.random, m$lower.random - dm$lower.random, m$upper.random - dm$upper.random, m$tau2 - dm$tau2))),
      ref_est = ref$est, ref_lo = ref$lo, ref_hi = ref$hi, ref_tau2 = ref$tau2, ref_I2 = ref$I2, stringsAsFactors = FALSE)
  }
}
F <- do.call(rbind, rows)
F$d_est <- abs(F$app_est - F$ref_est); F$d_ci <- pmax(abs(F$app_lo - F$ref_lo), abs(F$app_hi - F$ref_hi))
F$d_tau2 <- abs(F$app_tau2 - F$ref_tau2); F$d_I2 <- abs(F$app_I2 - F$ref_I2)
write.csv(F, file.path(out, "validation_forest.csv"), row.names = FALSE)

# ---------- part 2: time-to-event ----------
set.seed(20261117)
S <- 40
km_rows <- list()
for (s in seq_len(S)) {
  n <- sample(c(120, 200, 300, 450, 600), 1); hr <- round(runif(1, 0.5, 1.2), 2); shape <- runif(1, 0.8, 1.6)
  scale <- runif(1, 30, 80); follow <- sample(c(36, 48, 60), 1); by <- if (follow <= 36) 6 else 12
  ipd <- list(); curve <- risk <- arms <- list()
  for (g in c("control", "treatment")) {
    h <- if (g == "treatment") hr else 1
    t <- scale * (-log(runif(n)) / h)^(1 / shape); cens <- pmin(follow, rexp(n, 1 / 150))
    tm <- pmin(t, cens); st <- as.integer(t <= cens)
    ipd[[g]] <- data.frame(time = tm, status = st, tx = as.numeric(g == "treatment"))
    f <- survfit(Surv(tm, st) ~ 1); tt <- seq(0, follow, length.out = 40)
    arm <- if (g == "treatment") "T" else "C"
    curve[[g]] <- data.frame(study_id = paste("Trial", s), arm = arm, time = round(tt, 1), survival = round(summary(f, times = tt, extend = TRUE)$surv, 3))
    rt <- seq(0, follow, by = by)
    risk[[g]] <- data.frame(study_id = paste("Trial", s), arm = arm, time = rt, n_risk = vapply(rt, function(x) sum(tm >= x), 1))
    arms[[g]] <- data.frame(study_id = paste("Trial", s), arm = arm, group = g, n_total = n, total_events = sum(st),
                            hr_published = NA, hr_ci_lower = NA, hr_ci_upper = NA)
  }
  truth_fit <- coxph(Surv(time, status) ~ tx, data = do.call(rbind, ipd))
  true_hr <- unname(exp(coef(truth_fit))); true_ci <- unname(exp(confint(truth_fit)))
  ex <- lapply(list(curve = do.call(rbind, curve), risk = do.call(rbind, risk), arms = do.call(rbind, arms)), function(d) { d[] <- lapply(d, as.character); d })
  p <- km_params(list())
  env <- new.env(parent = globalenv())
  for (w in names(KM_COLS)) env[[w]] <- km_standardize(ex[[w]], w)$data
  v <- km_validate(env$curve, env$risk, env$arms, p); if (length(v$errors)) stop(paste(v$errors, collapse = "; "))
  code <- km_build_code(p); eval(parse(text = code$prep), env); eval(parse(text = code$analysis), env)
  h <- env$hr_study
  ev_true <- sum(vapply(ipd, function(d) sum(d$status), 1))
  ev_rec <- if (!is.null(env$checks$events_reconstructed)) sum(env$checks$events_reconstructed) else NA
  km_rows[[s]] <- data.frame(trial = s, n_per_arm = n, true_hr = true_hr, true_lo = true_ci[1], true_hi = true_ci[2],
    app_hr = h$effect[1], app_lo = h$ci_lower[1], app_hi = h$ci_upper[1], events_true = ev_true, events_app = ev_rec,
    curve_max_err = max(env$checks$max_abs_error))
}
K <- do.call(rbind, km_rows)
K$rel_err <- abs(K$app_hr - K$true_hr) / K$true_hr
K$d_loghr <- abs(log(K$app_hr) - log(K$true_hr))
K$same_side <- (K$app_hi < 1) == (K$true_hi < 1) & (K$app_lo > 1) == (K$true_lo > 1)
write.csv(K, file.path(out, "validation_km.csv"), row.names = FALSE)

res <- list(
  forest = list(analyses = nrow(F), datasets = length(datasets), studies = sum(vapply(datasets, function(x) nrow(x$d), 1)),
                identical_to_meta = sum(F$meta_diff < 1e-12), max_diff_meta = max(F$meta_diff),
                max_diff_est_metafor = max(F$d_est), max_diff_ci_metafor = max(F$d_ci), max_diff_tau2_metafor = max(F$d_tau2), max_diff_I2_metafor = max(F$d_I2),
                agree_4dp = sum(F$d_est < 5e-5 & F$d_ci < 5e-5), agree_3dp = sum(F$d_est < 5e-4 & F$d_ci < 5e-4)),
  km = list(trials = nrow(K), patients = sum(2 * K$n_per_arm), median_rel_err = median(K$rel_err), mean_rel_err = mean(K$rel_err), max_rel_err = max(K$rel_err),
            within_5pct = sum(K$rel_err <= 0.05), within_10pct = sum(K$rel_err <= 0.10), same_conclusion = sum(K$same_side),
            median_events_err = median(abs(K$events_app - K$events_true) / K$events_true, na.rm = TRUE),
            max_curve_err = max(K$curve_max_err)),
  versions = list(R = as.character(getRversion()), meta = as.character(packageVersion("meta")), metafor = as.character(packageVersion("metafor")),
                  survival = as.character(packageVersion("survival")), IPDfromKM = as.character(packageVersion("IPDfromKM"))),
  date = as.character(Sys.Date()))
writeLines(toJSON(res, auto_unbox = TRUE, pretty = TRUE, digits = 8), file.path(out, "validation.json"))
cat(toJSON(res, auto_unbox = TRUE, pretty = TRUE, digits = 6), "\n")
