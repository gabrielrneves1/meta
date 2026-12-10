# QA audit (2026-12): regression tests for the bugs fixed in the audit, plus edge cases of the
# input layer (CSV reading, validation, code generation), the converters, PRISMA and GRADE math,
# and the security of the generated code. No network, no browser. Run: Rscript tests/run_all.R audit
suppressMessages(library(meta))
for (f in c("R/helpers.R", "R/review_helpers.R", "R/conv_skew_null.R", "R/conv_helpers.R", "R/grade_helpers.R",
            "R/km_report.R", "R/extra_helpers.R", "R/howto.R", "R/ai_client.R")) source(f)
n_ok <- 0L
ok <- function(cond, msg) {
  if (!isTRUE(cond)) { cat("FAIL", msg, "\n"); quit(save = "no", status = 1) }
  n_ok <<- n_ok + 1L; cat("OK  ", msg, "\n")
}
throws <- function(expr) inherits(tryCatch({ force(expr); NULL }, error = function(e) e), "error")
csv <- function(lines, enc = "UTF-8", bom = FALSE) {
  f <- tempfile(fileext = ".csv"); con <- file(f, "wb")
  if (bom) writeBin(as.raw(c(0xEF, 0xBB, 0xBF)), con)
  txt <- paste0(paste(lines, collapse = "\r\n"), "\r\n")
  writeBin(if (enc == "latin1") iconv(txt, "UTF-8", "latin1", toRaw = TRUE)[[1]] else charToRaw(enc2utf8(txt)), con)
  close(con); f
}
fit_dich <- function(d, p = make_params(list(), "dich")) {
  map <- as.list(guess_columns(c("study", names(SPEC$dich$cols)), names(d)))
  v <- validate_data(d, "dich", map, p); code <- build_code(p, map, v$need)
  env <- new.env(parent = globalenv()); env$dat <- d
  eval(parse(text = code$prepare), env); eval(parse(text = code$model), env)
  list(v = v, code = code, env = env, m = env$m)
}

# ======================= regressions: bugs fixed in this audit =======================

# BUG 1: proportions with the logit use a GLMM when lme4 is installed; meta then returns TWO Q tests
# (Wald and likelihood ratio), and every `if (p < ...)` on pval.Q stopped the reading, the code tab and the headline.
if (requireNamespace("lme4", quietly = TRUE)) {
  mg <- suppressWarnings(metaprop(c(14, 30, 9, 45, 22), c(120, 260, 95, 310, 190), method = "GLMM", sm = "PLOGIT"))
  ok(length(mg$pval.Q) == 2, "precondition: a GLMM gives two Q-test p-values")
  ok(length(pq1(mg)) == 1 && isTRUE(all.equal(pq1(mg), unname(mg$pval.Q[1]))), "pq1() returns the Wald p-value, one number")
  p <- make_params(list(type = "prop", sm = "PLOGIT"), "prop")
  ok(identical(p$prop_method, "GLMM"), "precondition: the default proportion analysis is a GLMM")
  r <- tryCatch(reading_forest(mg, p), error = function(e) e)
  ok(!inherits(r, "error") && any(grepl("Q test p", r)), "the forest-plot reading works for a GLMM")
}
ok(.hw_p(c(0.2, 0.3)) == "= 0.200" && .hw_p(NA) == "n/a" && .hw_p(numeric(0)) == "n/a" && .hw_p(1e-5) == "< 0.001", ".hw_p takes vectors, NA and empty input")
ok(.rp_p(c(0.02, 0.5)) == "P = 0.020" && .rp_p(NA) == "P not available", ".rp_p (report text) takes vectors")
ok(is.na(pq1(list(pval.Q = NULL))), "pq1 of a model without a Q test is NA")

# BUG 4: the result card looked the measure up with `[[`, which stops on a name that is not in the list:
# every proportion (PLOGIT, PFT, ...) and the "Other" measure (sm "") showed "subscript out of bounds" instead of the result
ok(measure_label("RR") == "Risk ratio" && measure_label("PLOGIT") == "Proportion" && measure_label("") == "Effect estimate" &&
   measure_label("IRFT") == "IRFT" && measure_label(NULL) == "Effect estimate" && measure_label(NA) == "Effect estimate", "measure_label never stops, whatever the measure")
ok(all(vapply(unlist(SM_CHOICES), function(x) nzchar(measure_label(x)), TRUE)), "every measure the app offers has a label")

# BUG 5 (found by the browser tests): every PDF download used cairo_pdf(), which fails on a Mac without XQuartz
# although capabilities("cairo") says TRUE; the download answered 404. pdf_dev() falls back to base pdf().
f <- tempfile(fileext = ".pdf"); pdf_dev(f, 6, 4); plot(1:3, main = "I\u00b2"); invisible(dev.off())
ok(file.exists(f) && file.size(f) > 1000 && identical(readBin(f, "raw", 4), charToRaw("%PDF")), "pdf_dev always writes a PDF (Cairo or base pdf)")
ok(!any(grepl("grDevices::cairo_pdf\\(", unlist(lapply(c("app.R", list.files("R", "\\.R$", full.names = TRUE)), readLines, warn = FALSE)))) |
   identical(sum(grepl("grDevices::cairo_pdf\\(", readLines("R/helpers.R"))), 2L), "no download calls cairo_pdf directly (only pdf_dev does)")

# BUG 2: PRISMA stopped with an R error ("invalid format '%d'") when a typed count had decimals and a step went negative
fl <- tryCatch(prisma_flow(db = 10.5, excl_screen = 20), error = function(e) e)
ok(!inherits(fl, "error") && length(fl$errors) >= 1 && grepl("-9.5", fl$errors[1], fixed = TRUE), "PRISMA: decimal counts give a readable error, not a crash")
fl <- prisma_flow(db = 100, dup = 10, excl_screen = 60, not_retrieved = 5, reasons = data.frame(reason = c("a", "b"), n = c(5, 3)))
ok(fl$identified == 100 && fl$screened == 90 && fl$sought == 30 && fl$assessed == 25 && fl$included == 17 && !length(fl$errors), "PRISMA arithmetic")
ok(length(prisma_flow(db = 0)$errors) == 1, "PRISMA: no records identified is an error")

# BUG 3: median -> mean converter accepted minimum == maximum and returned an SD of 0 (later pooled as a study with no variance)
ok(identical(conv_check(50, min = 5, med = 5, max = 5), "The maximum must be larger than the minimum."), "converter: equal extremes are refused")
ok(conv_row(50, min = 5, med = 5, max = 5)$source == "error", "converter: conv_row reports the error instead of SD 0")
ok(is.null(conv_check(50, q1 = 4, med = 5, q3 = 6)), "converter: quartiles only (no extremes) still accepted")

# ======================= CSV reading =======================
f <- csv(c("study_id;events_tx;n_tx", "A;1,5;10", "B;2;20"))
r <- read_user_csv(f); ok(r$sep == ";" && as_num(r$data$events_tx)[1] == 1.5, "semicolon CSV with decimal commas")
f <- csv(c("study_id,n", "São Paulo,10", "B,20"), enc = "latin1")
r <- read_user_csv(f); ok(r$enc == "latin1" && r$data$study_id[1] == "São Paulo", "Windows-1252/latin1 file keeps its accents")
r <- read_user_csv(csv(c("study_id,n", "A,1", "B,2"), bom = TRUE)); ok(names(r$data)[1] == "study_id", "Excel BOM is removed from the first header")
r <- read_user_csv(csv(c("study_id\tn", "A\t1", "B\t2"))); ok(r$sep == "\t", "tab-separated file")
r <- read_user_csv(csv(c("study_id,n", "A,1", ",", "B,2", ""))); ok(nrow(r$data) == 2, "fully empty rows are dropped")
e <- tempfile(); file.create(e); ok(throws(read_user_csv(e)), "empty file is an error")
ok(throws(read_user_csv(csv(c("onlyone", "1", "2")))), "a single column is an error")
ok(throws(read_user_csv(csv(c("a,b", sprintf("%d,1", seq_len(MAX_ROWS + 1)))))), "more than MAX_ROWS rows is an error")
ok(nrow(read_user_csv(csv(c("a,b", sprintf("%d,1", seq_len(MAX_ROWS)))))$data) == MAX_ROWS, "exactly MAX_ROWS rows is accepted")
big <- tempfile(); writeBin(as.raw(rep(65L, MAX_FILE_BYTES + 1)), big); ok(throws(read_user_csv(big)), "file over 5 MB is refused before reading")

# ======================= column detection =======================
ok(detect_type(c("study", "mean_tx", "sd_tx", "n_tx", "mean_ctrl", "sd_ctrl", "n_ctrl")) == "cont", "detects continuous")
ok(detect_type(c("Study", "Events T", "N T", "Events C", "N C")) == "dich", "detects dichotomous through aliases")
ok(detect_type(c("study", "HR", "lower", "upper")) == "gen", "detects pre-calculated effects")
ok(detect_type(c("study", "cases", "total")) == "prop", "detects single proportions")
ok(is.na(detect_type(c("foo", "bar"))), "unknown layout gives NA")
g <- guess_columns(c("n_tx", "n_ctrl"), c("n_tx", "n_tx2", "nc")); ok(g[["n_tx"]] == "n_tx" && g[["n_ctrl"]] == "nc", "guessing never reuses a column and prefers the exact name")

# ======================= validation =======================
base <- example_data("dich"); p <- make_params(list(), "dich")
map <- as.list(guess_columns(c("study", names(SPEC$dich$cols)), names(base)))
val <- function(d, pp = p, mp = map) validate_data(d, "dich", mp, pp)
d <- base; d$events_tx[1] <- 999; ok(any(grepl("Treatment events exceed treatment total", val(d)$errors)), "events above the total")
d <- base; d$n_ctrl[2] <- 0; ok(any(grepl("Total must be greater than 0", val(d)$errors)), "zero total")
d <- base; d$events_ctrl[3] <- -1; ok(any(grepl("cannot be negative", val(d)$errors)), "negative events")
d <- base; d$n_tx <- as.character(d$n_tx); d$n_tx[4] <- "abc"; ok(any(grepl("is not a number", val(d)$errors)) && grepl("row 5", val(d)$errors[1]), "text in a numeric column, with the spreadsheet row number")
d <- base; d$events_tx[1] <- 12.5; ok(any(grepl("not whole numbers", val(d)$warnings)), "non-integer counts warn")
d <- base; d$events_tx[1] <- NA; v <- val(d); ok(!length(v$errors) && v$k == 7 && any(grepl("Skipped", v$warnings)), "a row with missing values is skipped, with a warning")
d <- base[1, ]; ok(any(grepl("At least 2 studies", val(d)$errors)), "one study is not a meta-analysis")
d <- base[1:2, ]; ok(any(grepl("Only 2 studies", val(d)$warnings)) && isTRUE(val(d)$hk_off), "two studies: warning and Hartung-Knapp off")
d <- base; d$study_id[2] <- d$study_id[1]; ok(any(grepl("Duplicated study names", val(d)$warnings)), "duplicated study names")
d <- base; d$events_tx[1] <- 0; d$events_ctrl[1] <- 0; ok(any(grepl("No events in either arm", val(d)$warnings)), "double-zero study warns for ratios")
ok(!any(grepl("No events", val(d, make_params(list(sm = "RD"), "dich"))$warnings)), "double-zero study does not warn for the risk difference")
mp <- map; mp$n_ctrl <- mp$n_tx; ok(any(grepl("same column", val(base, p, mp)$errors)), "one column matched to two fields")
mp <- map; mp$n_ctrl <- ""; ok(any(grepl("Match these columns", val(base, p, mp)$errors)), "unmatched required column")
d <- base; d$design <- c(rep("RCT", 4), rep("retrospective cohort", 4)); ok(any(grepl("Randomized trials and non-randomized", val(d)$warnings)), "mixing RCTs and observational studies warns")

g <- example_data("gen"); pg <- make_params(list(sm = "HR"), "gen"); mg_ <- as.list(guess_columns(c("study", names(SPEC$gen$cols)), names(g))); mg_$se <- ""
g2 <- g; g2$ci_lower[1] <- 2; ok(any(grepl("lower limit is above", validate_data(g2, "gen", mg_, pg)$errors)), "inverted CI")
g2 <- g; g2$effect[1] <- -1; ok(any(grepl("Ratio estimates must be greater than 0", validate_data(g2, "gen", mg_, pg)$errors)), "negative hazard ratio")
g2 <- g; g2$effect[1] <- 5; ok(any(grepl("outside its CI", validate_data(g2, "gen", mg_, pg)$warnings)), "estimate outside its CI warns")

# ======================= parameters are whitelisted =======================
pp <- make_params(list(sm = "DROP TABLE", model = "x", tau = "y; system('id')", sort = "year", sq_col = "red", layout = "evil"), "dich")
ok(pp$sm == "RR" && pp$model == "random" && pp$tau == "REML" && pp$sort == "year_asc" && pp$sq_col == "#000000" && pp$layout == "meta", "unknown option values fall back to the defaults")
ok(make_params(list(method = "Peto", sm = "RR"), "dich")$method == "MH", "Peto is only used with the odds ratio")
ok(nchar(make_params(list(plot_title = strrep("x", 500)), "dich")$title) == 160 && !grepl("\n", make_params(list(label_left = "a\nb"), "dich")$left), "free text is cut and kept on one line")
ok(bias_resolve("auto", "dich", "OR") == "Harbord" && bias_resolve("auto", "dich", "RR") == "Peters" && bias_resolve("Peters", "cont", "MD") == "Egger", "small-study test choice follows the Cochrane Handbook")

# ======================= security: user text never becomes code =======================
evil <- 'x"); writeLines("PWNED", "pwned.txt"); ("'
d <- base; names(d)[names(d) == "events_tx"] <- evil; d$study_id[1] <- evil
map_e <- map; map_e$events_tx <- evil
pe <- make_params(list(arm_e = evil, plot_title = evil, label_left = evil), "dich")
old <- setwd(tempdir()); unlink("pwned.txt")
ve <- validate_data(d, "dich", map_e, pe); ce <- build_code(pe, map_e, ve$need)
env <- new.env(parent = globalenv()); env$dat <- d
for (part in c("prepare", "model")) eval(parse(text = ce[[part]]), env)
png(tf <- tempfile(fileext = ".png"), 900, 700); eval(parse(text = ce$forest), env); dev.off()
ok(!file.exists("pwned.txt") && env$m$k == 8, "column names, study names, labels and titles are quoted, never run")
setwd(old)
ok(all(vapply(ce, function(x) !inherits(tryCatch(parse(text = x), error = function(e) e), "error"), TRUE)), "every piece of generated code parses")

# ======================= the engine against hand calculations =======================
m <- metabin(c(10, 20), c(100, 100), c(20, 20), c(100, 100), sm = "RR", method = "Inverse", common = TRUE, random = FALSE)
lr <- log(c(0.5, 1)); vv <- c(1/10 - 1/100 + 1/20 - 1/100, 1/20 - 1/100 + 1/20 - 1/100); w <- 1 / vv
ok(isTRUE(all.equal(m$TE.common, sum(w * lr) / sum(w), tolerance = 1e-10)), "inverse-variance pooled log RR equals the hand formula")
r <- fit_dich(example_data("dich"))
ok(isTRUE(all.equal(r$m$TE, log((r$env$dat$events_tx / r$env$dat$n_tx) / (r$env$dat$events_ctrl / r$env$dat$n_ctrl)))), "study log risk ratios match the raw counts")

# ======================= converters (Cochrane Handbook 6.5.2) =======================
w <- conv_wan(100, min = 10, med = 50, max = 90); xi <- 2 * qnorm((100 - 0.375) / (100 + 0.25))
ok(isTRUE(all.equal(w$sd, 80 / xi)) && isTRUE(all.equal(w$mean, 50)), "Wan S1 SD and Luo mean (symmetric data: mean = median)")
w <- conv_wan(100, q1 = 40, med = 50, q3 = 60); ok(isTRUE(all.equal(w$mean, 50)) && w$sd > 14 && w$sd < 15.5, "Wan S2: IQR 20 gives an SD near 20 / 1.35")
ok(isTRUE(all.equal(conv_se_to_sd(2, 25), 10)), "SE to SD")
ok(isTRUE(all.equal(conv_ci_to_sd(-1.96, 1.96, 10000), 100, tolerance = 1e-3)), "95% CI to SD (large sample: width / 3.92)")
cb <- conv_combine(10, 5, 2, 10, 5, 2); ok(cb$n == 20 && cb$mean == 5 && cb$sd < 2 && cb$sd > 1.9, "combining two identical groups keeps the mean and about the SD")
cb <- conv_combine(50, 10, 3, 30, 14, 4); all_x <- NULL
ok(isTRUE(all.equal(cb$mean, (50 * 10 + 30 * 14) / 80)), "combined mean is the weighted mean")
ok(conv_row(30, mean = 5, sd = 1)$source == "reported" && conv_row(30, mean = 5, sd = 0)$source == "error", "reported mean/SD kept; SD 0 refused")
ok(grepl("in order", conv_check(30, min = 10, med = 5, max = 20)), "values out of order are refused")
ok(grepl("at least 3", conv_check(2, min = 1, med = 2, max = 3)), "sample size below 3 is refused")

# ======================= GRADE =======================
ok(grade_certainty("Randomized trials") == GRADE_LEVELS[4] || grade_certainty(GRADE_DESIGN_RCT) == GRADE_LEVELS[4], "RCT evidence starts high")
ok(grade_certainty(GRADE_DESIGN_RCT, rob = 1, imprecision = 1, inconsistency = 1, indirectness = 1) == GRADE_LEVELS[1], "certainty never goes below very low")
a <- grade_absolute("RR", 0.5, 0.25, 1, control = 2000); ok(is.null(a), "an assumed risk above 1,000 per 1,000 is refused")
a <- grade_absolute("OR", 1, 0.5, 2, control = 100); ok(isTRUE(all.equal(a$int, 100)), "OR 1 keeps the control risk")
ok(is.na(grade_ois(0, 0.25)) && is.na(grade_ois(0.2, 1)), "optimal information size: impossible inputs give NA")

# ======================= AI client: secrets never leak into messages =======================
ok(!grepl("sk-ant-abc", ai_redact("bad key sk-ant-abc_DEF-123 here")), "API keys are hidden in error text")
ok(!grepl("my.key+", ai_redact("x my.key+ y", "my.key+"), fixed = TRUE), "a custom key with regex characters is hidden too")
ok(ai_parse(list(status = 0L, body_text = "", error = "timeout"))$error == "timeout", "no answer after the wait is a timeout")
ok(ai_parse(list(status = 200L, body_text = "{not json"))$error == "bad_json", "invalid JSON from the API is not used")
ok(ai_call("", "m", "s", list(), list(), transport = function(...) stop("must not be called"))$error == "no_key", "no request without a key")

# ======================= setup: every package the code calls is installed by the setup scripts =======================
src <- unlist(lapply(c("app.R", list.files("R", "\\.R$", full.names = TRUE)), readLines, warn = FALSE))
used <- unique(sub("::$", "", unlist(regmatches(src, gregexpr("\\b[A-Za-z][A-Za-z0-9.]+::", src)))))
used <- setdiff(used, c(rownames(installed.packages(priority = "base")), "self", "ancestor"))
inst <- local({ e <- new.env(); eval(parse(text = grep("^pkgs <- |^ +\"|^          ", readLines("install_packages.R"), value = TRUE)), e); e$pkgs })
ra <- local({ l <- readLines("run_app.R"); i <- grep("^need <- ", l); e <- new.env(); eval(parse(text = l[i:(i + 1)]), e); e$need })
ok(length(setdiff(used, inst)) == 0, paste("install_packages.R lists every package used:", paste(setdiff(used, inst), collapse = ", ")))
ok(setequal(inst, ra), paste("run_app.R and install_packages.R agree:", paste(c(setdiff(inst, ra), setdiff(ra, inst)), collapse = ", ")))

cat(sprintf("\nAUDIT TESTS PASSED (%d checks)\n", n_ok))
