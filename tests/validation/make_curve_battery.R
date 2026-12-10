# Curve battery: Kaplan-Meier figures drawn from SIMULATED PATIENTS, so the truth is known at every stage
# (the step curve of each arm, its risk table, its events, the Cox hazard ratio and the median survival).
# Each figure is drawn in a published style: coloured curves, or neutral black-and-white curves told apart by the
# line type and by markers (circles, squares, ticks) at the censoring times.
# Run from tests/validation:  Rscript make_curve_battery.R      (writes ../out/cb_*.png|jpg and ../out/cb_battery.json)
suppressMessages({ library(ragg); library(jsonlite); library(survival) })
out <- "../out"; dir.create(out, showWarnings = FALSE)
`%||%` <- function(a, b) if (is.null(a)) b else a
MAXT <- 60; RISK_T <- seq(0, MAXT, by = 12)

sim_trial <- function(seed, n = 200, rate0 = 0.03, hr = 0.6, shape0 = 1, shape1 = 1) {
  set.seed(seed)
  arm <- function(rate, shape) {
    t <- (rexp(n)^(1 / shape)) / rate; cz <- pmin(runif(n, 20, 90), MAXT + 5)   # staggered entry: censoring spread over follow-up
    data.frame(time = pmin(t, cz), status = as.integer(t <= cz))
  }
  ctrl <- arm(rate0, shape0); trt <- arm(rate0 * hr^(1 / shape1), shape1)
  list(Control = ctrl, Treatment = trt)
}

truth_of <- function(arms) {
  d <- rbind(cbind(arms$Control, g = 0), cbind(arms$Treatment, g = 1))
  cx <- summary(coxph(Surv(time, status) ~ g, data = d))
  per_arm <- lapply(names(arms), function(nm) {
    a <- arms[[nm]]; f <- survfit(Surv(time, status) ~ 1, data = a)
    keep <- f$time <= MAXT
    med <- unname(summary(f)$table["median"])
    list(arm = nm, n = nrow(a), events = sum(a$status & a$time <= MAXT),
         km_time = c(0, f$time[keep]), km_surv = c(1, f$surv[keep]),
         censor_time = a$time[a$status == 0 & a$time <= MAXT],
         risk_time = RISK_T, n_risk = vapply(RISK_T, function(u) sum(a$time >= u), 1),
         median = if (is.na(med)) NA else med)
  })
  names(per_arm) <- names(arms)
  list(hr = cx$conf.int[1, 1], hr_lo = cx$conf.int[1, 3], hr_hi = cx$conf.int[1, 4], arms = per_arm)
}

# figure styles. col/lty/pch per arm: Control first, Treatment second
STYLES <- list(
  C1 = list(desc = "colour, clean lines",                         col = c("#B23A48", "#2F5D8A"), lty = c(1, 1), pch = c(NA, NA), dev = "png"),
  C2 = list(desc = "colour, '+' censor marks",                    col = c("#B23A48", "#2F5D8A"), lty = c(1, 1), pch = c(3, 3), dev = "png"),
  C3 = list(desc = "colour, open circles vs filled squares",      col = c("#D62728", "#1F77B4"), lty = c(1, 1), pch = c(1, 15), dev = "png"),
  C4 = list(desc = "colour, circles and squares, JPEG quality 55", col = c("#D62728", "#1F77B4"), lty = c(1, 1), pch = c(1, 15), dev = "jpeg"),
  N1 = list(desc = "black, solid vs dashed",                      col = c("black", "black"), lty = c(1, 2), pch = c(NA, NA), dev = "png"),
  N2 = list(desc = "black, solid vs dashed, '|' censor ticks",    col = c("black", "black"), lty = c(1, 2), pch = c("|", "|"), dev = "png"),
  N3 = list(desc = "black, both solid, open circles vs filled squares", col = c("black", "black"), lty = c(1, 1), pch = c(1, 15), dev = "png"),
  N4 = list(desc = "black, solid vs dotted, circles vs squares, curves cross", col = c("black", "black"), lty = c(1, 3), pch = c(1, 0), dev = "png", cross = TRUE),
  G1 = list(desc = "grey scale, black vs grey, circles vs squares", col = c("black", "grey55"), lty = c(1, 1), pch = c(1, 15), dev = "png"))

draw <- function(key, st, tr, seed) {
  f <- file.path(out, sprintf("cb_%s.%s", key, if (st$dev == "jpeg") "jpg" else "png"))
  if (st$dev == "jpeg") agg_jpeg(f, width = 1000, height = 700, res = 100, quality = 55) else agg_png(f, width = 1000, height = 700, res = 100)
  par(mar = c(5, 5, 2, 2))
  plot(NA, xlim = c(0, MAXT), ylim = c(0, 1), xaxs = "i", yaxs = "i", xlab = "Months", ylab = "Overall survival", axes = FALSE)
  axis(1, at = RISK_T); axis(2, at = seq(0, 1, .2), las = 1); box()
  for (i in 1:2) {
    a <- tr$arms[[i]]
    lines(a$km_time, a$km_surv, type = "s", col = st$col[i], lty = st$lty[i], lwd = 2.5)
    if (!is.na(st$pch[i])) {   # the marker sits on the curve at each censoring time
      sv <- stats::stepfun(a$km_time[-1], a$km_surv)(a$censor_time)
      points(a$censor_time, sv, pch = st$pch[i], col = st$col[i], cex = if (identical(st$pch[i], "|")) 0.9 else 0.85, lwd = 1.3)
    }
  }
  px <- grconvertX(c(0, MAXT), "user", "device"); py <- grconvertY(c(0, 1), "user", "device"); dev.off()
  list(key = key, desc = st$desc, file = basename(f), bw = all(st$col %in% c("black", "grey55")), seed = seed,
       cal = list(x0 = px[1], x60 = px[2], y0 = py[1], y1 = py[2]), truth = tr)
}

bat <- list(); seed <- 100
for (key in names(STYLES)) {
  st <- STYLES[[key]]; seed <- seed + 1
  arms <- if (isTRUE(st$cross)) sim_trial(seed, hr = 0.9, shape0 = 1, shape1 = 1.8) else sim_trial(seed)   # N4: Weibull shapes differ, so the curves cross
  bat[[key]] <- draw(key, st, truth_of(arms), seed)
}
write_json(bat, file.path(out, "cb_battery.json"), auto_unbox = TRUE, digits = NA)
cat(sprintf("%-3s %-58s HR %.3f  medians %s\n", names(bat), vapply(bat, `[[`, "", "desc"), vapply(bat, function(b) b$truth$hr, 0),
            vapply(bat, function(b) paste(vapply(b$truth$arms, function(a) format(round(a$median %||% NA, 1)), ""), collapse = " / "), "")), sep = "")
