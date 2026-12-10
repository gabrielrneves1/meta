# Helpers for the forest plot app: column specs, CSV reading, validation,
# and a generator that turns the user's choices into plain R code.
#
# The app RUNS the generated code and also EXPORTS it, so the downloaded
# script is exactly what produced the plot on screen.

# ---- Column specification -------------------------------------------------

SPEC <- list(
  dich = list(
    title = "Dichotomous (events and totals)",
    cols = c(events_tx = "Treatment: events", n_tx = "Treatment: total",
             events_ctrl = "Control: events", n_ctrl = "Control: total")
  ),
  cont = list(
    title = "Continuous (mean, SD, n)",
    cols = c(mean_tx = "Treatment: mean", sd_tx = "Treatment: SD", n_tx = "Treatment: n",
             mean_ctrl = "Control: mean", sd_ctrl = "Control: SD", n_ctrl = "Control: n")
  ),
  gen = list(
    title = "Pre-calculated effect (HR, OR, RR, MD...)",
    cols = c(effect = "Effect estimate", ci_lower = "CI lower limit",
             ci_upper = "CI upper limit", se = "Standard error (of the log for HR, OR, RR)")
  ),
  prop = list(
    title = "Single proportion (prevalence, incidence)",
    cols = c(events = "Events", n = "Total")
  )
)

TYPE_CHOICES <- setNames(names(SPEC), vapply(SPEC, function(s) s$title, ""))

SM_CHOICES <- list(
  dich = c("Risk ratio (RR)" = "RR", "Odds ratio (OR)" = "OR", "Risk difference (RD)" = "RD"),
  cont = c("Mean difference (MD)" = "MD", "Standardized mean difference (SMD, Hedges' g)" = "SMD"),
  gen  = c("Hazard ratio (HR)" = "HR", "Odds ratio (OR)" = "OR", "Risk ratio (RR)" = "RR",
           "Mean difference (MD)" = "MD", "Standardized mean difference (SMD)" = "SMD",
           "Other (difference scale)" = "Other"),
  prop = c("Logit" = "PLOGIT", "Freeman-Tukey double arcsine" = "PFT",
           "Arcsine" = "PAS", "Raw proportion" = "PRAW")
)

SM_NAMES <- c(RR = "risk ratio", OR = "odds ratio", RD = "risk difference",
              MD = "mean difference", SMD = "standardized mean difference (Hedges' g)",
              HR = "hazard ratio", Other = "effect estimate",
              PLOGIT = "proportion (logit transformation)",
              PFT = "proportion (Freeman-Tukey double arcsine transformation)",
              PAS = "proportion (arcsine transformation)", PRAW = "proportion (untransformed)")

RATIO_SM <- c("HR", "OR", "RR")

# ---- Names, aliases, auto-detection ---------------------------------------

norm <- function(x) gsub("[^a-z0-9]", "", tolower(x))

ALIASES <- list(
  study       = c("study", "studyid", "studyname", "studylabel", "author", "authors", "firstauthor", "trial", "id"),
  year        = c("year", "pubyear", "publicationyear", "ano"),
  subgroup    = c("subgroup", "group", "category", "stratum", "subgrupo", "grupo"),
  events_tx   = c("eventstx", "eventst", "eventstreatment", "eventsexp", "eventsexperimental", "eventsintervention", "evente", "events1"),
  n_tx        = c("ntx", "nt", "ntreatment", "nexp", "nexperimental", "nintervention", "ne", "n1", "totaltx", "totaltreatment"),
  events_ctrl = c("eventsctrl", "eventsc", "eventscontrol", "eventsctl", "events2"),
  n_ctrl      = c("nctrl", "nc", "ncontrol", "nctl", "n2", "totalctrl", "totalcontrol"),
  mean_tx     = c("meantx", "meant", "meantreatment", "meanexp", "meane", "mean1"),
  sd_tx       = c("sdtx", "sdt", "sdtreatment", "sdexp", "sde", "sd1"),
  mean_ctrl   = c("meanctrl", "meanc", "meancontrol", "meanctl", "mean2"),
  sd_ctrl     = c("sdctrl", "sdc", "sdcontrol", "sdctl", "sd2"),
  effect      = c("effect", "effectsize", "es", "estimate", "te", "hr", "or", "rr", "md", "smd"),
  ci_lower    = c("cilower", "lower", "lcl", "cil", "lowerci", "cilow", "ll"),
  ci_upper    = c("ciupper", "upper", "ucl", "ciu", "upperci", "ciup", "ul"),
  se          = c("se", "sem", "stderr", "standarderror", "seloghr", "selogor", "selogrr"),
  events      = c("events", "event", "cases", "x"),
  n           = c("n", "total", "samplesize", "nn")
)

has_col <- function(key, nms) {
  any(c(norm(key), ALIASES[[key]]) %in% norm(nms))
}

detect_type <- function(nms) {
  all_has <- function(keys) all(vapply(keys, has_col, TRUE, nms = nms))
  if (all_has(names(SPEC$cont$cols))) return("cont")
  if (all_has(names(SPEC$dich$cols))) return("dich")
  if (has_col("effect", nms) && (has_col("se", nms) ||
      (has_col("ci_lower", nms) && has_col("ci_upper", nms)))) return("gen")
  if (all_has(names(SPEC$prop$cols))) return("prop")
  NA_character_
}

# Best guess of the user's column for each key; never reuses a column.
guess_columns <- function(keys, nms, aliases = ALIASES) {
  used <- character(0)
  out <- setNames(rep("", length(keys)), keys)
  for (k in keys) {
    cand <- c(norm(k), aliases[[k]])
    hit <- nms[norm(nms) %in% cand & !(nms %in% used)]
    # exact standard name wins over aliases
    exact <- hit[norm(hit) == norm(k)]
    pick1 <- if (length(exact)) exact[1] else if (length(hit)) hit[1] else ""
    out[k] <- pick1
    if (nzchar(pick1)) used <- c(used, pick1)
  }
  out
}

# ---- Templates and example data -------------------------------------------

template_cols <- function(type) c("study_id", names(SPEC[[type]]$cols), "year", "subgroup")

# Header-only CSV (UTF-8 with BOM so Excel shows accents correctly).
write_template <- function(file, type, sep = ",") {
  con <- file(file, open = "wb")
  on.exit(close(con))
  writeBin(as.raw(c(0xEF, 0xBB, 0xBF)), con)
  writeBin(charToRaw(paste0(paste(template_cols(type), collapse = sep), "\r\n")), con)
}

example_data <- function(type) {
  study <- c("Trial A 2009", "Trial B 2011", "Trial C 2012", "Trial D 2014",
             "Trial E 2015", "Trial F 2017", "Trial G 2018", "Trial H 2020")
  year <- c(2009, 2011, 2012, 2014, 2015, 2017, 2018, 2020)
  grp <- c("Low risk", "Low risk", "High risk", "Low risk", "High risk", "High risk", "Low risk", "High risk")
  switch(type,
    dich = data.frame(study_id = study,
      events_tx = c(12, 25, 9, 31, 18, 40, 15, 22), n_tx = c(150, 310, 120, 400, 210, 520, 180, 260),
      events_ctrl = c(18, 33, 14, 38, 27, 52, 19, 35), n_ctrl = c(148, 305, 118, 405, 215, 515, 182, 255),
      year = year, subgroup = grp),
    cont = data.frame(study_id = study,
      mean_tx = c(42.1, 38.5, 45.0, 40.2, 36.8, 41.5, 39.9, 43.3), sd_tx = c(10.2, 9.8, 11.5, 10.0, 9.1, 10.7, 9.6, 11.0),
      n_tx = c(60, 85, 40, 120, 75, 150, 90, 110),
      mean_ctrl = c(46.0, 41.0, 47.2, 44.5, 39.0, 45.1, 42.0, 47.0), sd_ctrl = c(10.5, 10.1, 11.2, 10.4, 9.5, 10.9, 9.9, 11.3),
      n_ctrl = c(58, 88, 42, 118, 72, 148, 92, 108), year = year, subgroup = grp),
    gen = data.frame(study_id = study,
      effect = c(0.78, 0.85, 0.65, 0.92, 0.71, 0.88, 0.80, 0.74),
      ci_lower = c(0.52, 0.66, 0.38, 0.74, 0.50, 0.70, 0.58, 0.55),
      ci_upper = c(1.17, 1.10, 1.11, 1.14, 1.01, 1.11, 1.10, 0.99),
      se = NA_real_, year = year, subgroup = grp),
    prop = data.frame(study_id = study,
      events = c(14, 30, 9, 45, 22, 60, 18, 35), n = c(120, 260, 95, 310, 190, 420, 140, 250),
      year = year, subgroup = grp)
  )
}

# ---- Reading a CSV ---------------------------------------------------------

NA_STRINGS <- c("", "NA", "na", "N/A", "n/a", "NaN", ".")
MAX_ROWS <- 2000
# CSV and project files; only the PDFs for the AI may be larger (options(shiny.maxRequestSize) in app.R)
MAX_FILE_BYTES <- 5 * 1024^2

# Returns list(data, sep, enc). Everything is read as text; numbers are converted
# later so that decimal commas (Brazilian/European Excel) work. Files saved by
# Excel as "CSV" are often Windows-1252 rather than UTF-8, so the encoding is checked.
BOM_PATTERN <- "^(\ufeff|\u00ef\\.\\.)"

read_user_csv <- function(path) {
  if (file.size(path) > MAX_FILE_BYTES) stop("The file is larger than 5 MB. Remove unused rows or columns.")
  lines <- readLines(path, warn = FALSE)
  if (!length(lines)) stop("The file is empty.")
  enc <- if (all(validUTF8(lines))) "UTF-8" else "latin1"
  first <- lines[1]
  counts <- c("," = lengths(regmatches(first, gregexpr(",", first, fixed = TRUE))),
              ";" = lengths(regmatches(first, gregexpr(";", first, fixed = TRUE))),
              "\t" = lengths(regmatches(first, gregexpr("\t", first, fixed = TRUE))))
  sep <- if (max(counts) == 0) "," else names(counts)[which.max(counts)]
  args <- list(path, sep = sep, colClasses = "character", na.strings = NA_STRINGS,
               check.names = FALSE, strip.white = TRUE, nrows = MAX_ROWS + 1,
               stringsAsFactors = FALSE)
  args$encoding <- enc  # declares the encoding without converting, so it works in any server locale
  d <- do.call(utils::read.csv, args)
  names(d) <- enc2utf8(names(d))
  d[] <- lapply(d, enc2utf8)
  names(d)[1] <- sub(BOM_PATTERN, "", names(d)[1])
  d <- d[rowSums(!is.na(d)) > 0, , drop = FALSE]  # drop fully empty rows
  if (nrow(d) > MAX_ROWS) stop(sprintf("The file has more than %d rows. Split it or remove unused rows.", MAX_ROWS))
  if (ncol(d) < 2) stop("The file has fewer than 2 columns. Check that it is a CSV with a header row.")
  list(data = d, sep = sep, enc = enc)
}

as_num <- function(x) suppressWarnings(as.numeric(gsub(",", ".", as.character(x), fixed = TRUE)))

# ---- Code-generation helpers (every interpolated value is whitelisted or deparsed) ----

q <- function(x) paste(deparse(as.character(x)[1], width.cutoff = 500L), collapse = "")
pick <- function(x, choices, default = choices[1]) {
  if (length(x) == 1 && !is.na(x) && x %in% choices) x else default
}
flag <- function(x, default = FALSE) if (length(x) == 1 && !is.na(x)) isTRUE(as.logical(x)) else default
txt <- function(x, max = 80) {
  if (length(x) != 1 || is.na(x)) return("")
  substr(gsub("[\r\n]+", " ", trimws(x)), 1, max)
}
colref <- function(name) sprintf("dat[[%s]]", q(name))
rbool <- function(x) if (isTRUE(x)) "TRUE" else "FALSE"

# Turn raw input values into a clean, whitelisted parameter list.
make_params <- function(input, type) {
  sm <- pick(input$sm, unname(SM_CHOICES[[type]]))
  method <- pick(input$method, c("MH", "Inverse", "Peto"))
  if (type == "dich" && method == "Peto" && sm != "OR") method <- "MH"
  list(
    type = type, sm = sm, method = method,
    incr = pick(input$incr, c("only0", "all")),
    model = pick(input$model, c("random", "common", "both")),
    tau = pick(input$tau, c("REML", "DL", "PM")),
    hk = flag(input$hk, TRUE), pi = flag(input$pi, TRUE),
    arm_e = txt(input$arm_e, 40), arm_c = txt(input$arm_c, 40),
    left = txt(input$label_left), right = txt(input$label_right),
    smlab = txt(input$smlab), title = txt(input$plot_title, 160),
    sq_col = pick(input$sq_col, c("#000000", "#555555", "#0000FF", "#D62728", "#2E8B3E", "#E8710A")),
    sort = sub("^year$", "year_asc", pick(input$sort, c("none", "year", "year_asc", "year_desc", "name_asc", "name_desc", "effect", "weight"))),
    layout = pick(input$layout, c("meta", "RevMan5", "JAMA", "BMJ")),
    weights = flag(input$weights, TRUE), het = flag(input$het, TRUE),
    overall_p = flag(input$overall_p, TRUE), details = flag(input$details, FALSE),
    trimfill = flag(input$trimfill, FALSE),
    bias = bias_resolve(pick(input$bias, c("auto", "Egger", "Harbord", "Peters", "Begg", "Thompson")), type, sm),
    prop_method = if (type == "prop" && sm == "PLOGIT") pick(input$prop_method, c(if (requireNamespace("lme4", quietly = TRUE)) "GLMM", "Inverse")) else "Inverse"
  )
}

# The small-study effects test. "auto" follows the Cochrane Handbook (13.3.5): for binary outcomes Harbord's test (odds ratio)
# or Peters' test (risk ratio, risk difference), because Egger's test gives false positives with binary data; Egger otherwise.
# Harbord and Peters only exist for binary data, so they fall back to Egger for other kinds of data.
bias_resolve <- function(b, type, sm) {
  if (identical(b, "auto")) return(if (type == "dich") (if (sm == "OR") "Harbord" else "Peters") else "Egger")
  if (b %in% c("Harbord", "Peters") && type != "dich") "Egger" else b
}
BIAS_NAMES <- c(Egger = "Egger", Harbord = "Harbord", Peters = "Peters", Begg = "Begg", Thompson = "Thompson-Sharp")
BIAS_LONG <- c(Egger = "Egger's regression test", Harbord = "Harbord's score test", Peters = "Peters' regression test", Begg = "Begg's rank correlation test", Thompson = "the Thompson-Sharp test")

# ---- Validation ------------------------------------------------------------

fmt_rows <- function(idx, labels, what, max_show = 4) {
  if (!length(idx)) return(character(0))
  shown <- idx[seq_len(min(length(idx), max_show))]
  s <- paste0("row ", shown + 1, " (", labels[shown], ")", collapse = ", ")  # +1: header row
  more <- if (length(idx) > max_show) sprintf(" and %d more", length(idx) - max_show) else ""
  paste0(what, ": ", s, more, ".")
}

# Returns list(errors, warnings, keep) where keep marks rows used in the analysis.
validate_data <- function(d, type, map, p) {
  errors <- character(0); warns <- character(0)
  need <- switch(type,
    dich = names(SPEC$dich$cols), cont = names(SPEC$cont$cols),
    prop = names(SPEC$prop$cols),
    gen = c("effect", if (nzchar(map$ci_lower %||% "") && nzchar(map$ci_upper %||% "")) c("ci_lower", "ci_upper"), if (nzchar(map$se %||% "")) "se"))
  if (type == "gen" && length(need) == 1) need <- c("effect", "ci_lower", "ci_upper")   # nothing matched yet: ask for the CI
  missing_map <- need[!nzchar(unlist(map[need]) %||% "")]
  if (length(missing_map)) {
    errors <- c(errors, paste0("Match these columns first: ",
                               paste(SPEC[[type]]$cols[missing_map], collapse = ", "), "."))
    return(list(errors = errors, warnings = warns, keep = NULL, need = need))
  }
  cols <- unlist(map[need])
  if (anyDuplicated(cols)) {
    errors <- c(errors, "The same column is matched to two different fields. Choose a different column for each field.")
    return(list(errors = errors, warnings = warns, keep = NULL, need = need))
  }
  labels <- if (nzchar(map$study %||% "")) as.character(d[[map$study]]) else paste("Study", seq_len(nrow(d)))
  labels[is.na(labels) | labels == ""] <- paste("Study", which(is.na(labels) | labels == ""))
  v <- lapply(cols, function(cn) as_num(d[[cn]])); names(v) <- need

  # Text that is not a number
  for (k in need) {
    raw_na <- is.na(d[[cols[[k]]]])
    bad <- which(is.na(v[[k]]) & !raw_na)
    if (length(bad)) errors <- c(errors, fmt_rows(bad, labels, paste0(SPEC[[type]]$cols[[k]], " is not a number")))
  }
  if (length(errors)) return(list(errors = errors, warnings = warns, keep = NULL, need = need))

  miss <- if (type == "gen") {   # a study counts when it has its estimate and either its CI or its SE
    has_ci <- if (!is.null(v$ci_lower)) !is.na(v$ci_lower) & !is.na(v$ci_upper) else FALSE
    has_se <- if (!is.null(v$se)) !is.na(v$se) else FALSE
    is.na(v$effect) | !(has_ci | has_se)
  } else Reduce(`|`, lapply(v, is.na))
  if (any(miss)) warns <- c(warns, fmt_rows(which(miss), labels, "Skipped because of missing values"))
  ok <- !miss
  chk <- function(cond, msg) { i <- which(cond & ok); if (length(i)) errors <<- c(errors, fmt_rows(i, labels, msg)); invisible() }
  wrn <- function(cond, msg) { i <- which(cond & ok); if (length(i)) warns <<- c(warns, fmt_rows(i, labels, msg)); invisible() }

  if (type == "dich") {
    chk(v$n_tx <= 0 | v$n_ctrl <= 0, "Total must be greater than 0")
    chk(v$events_tx < 0 | v$events_ctrl < 0, "Events cannot be negative")
    chk(v$events_tx > v$n_tx, "Treatment events exceed treatment total")
    chk(v$events_ctrl > v$n_ctrl, "Control events exceed control total")
    wrn(v$events_tx %% 1 != 0 | v$events_ctrl %% 1 != 0 | v$n_tx %% 1 != 0 | v$n_ctrl %% 1 != 0, "Counts are not whole numbers")
    if (p$sm != "RD") wrn(v$events_tx == 0 & v$events_ctrl == 0, sprintf("No events in either arm: these studies add no information to the %s and are left out of the pooling (the risk difference would keep them)", p$sm))
  } else if (type == "cont") {
    chk(v$n_tx < 1 | v$n_ctrl < 1, "n must be at least 1")
    chk(v$sd_tx < 0 | v$sd_ctrl < 0, "SD cannot be negative")
    wrn(v$sd_tx == 0 | v$sd_ctrl == 0, "SD is 0")
    wrn(v$n_tx < 2 | v$n_ctrl < 2, "A group has fewer than 2 participants, so its SD cannot be estimated")
  } else if (type == "prop") {
    chk(v$n <= 0, "Total must be greater than 0")
    chk(v$events < 0, "Events cannot be negative")
    chk(v$events > v$n, "Events exceed total")
    if (p$sm == "PFT") warns <- c(warns, "The Freeman-Tukey double arcsine transformation can give misleading pooled proportions when it is transformed back (Schwarzer 2019). The logit transformation with a GLMM is preferred.")
  } else {
    ratio <- p$sm %in% RATIO_SM
    use_ci <- "ci_lower" %in% need
    if (ratio) chk(v$effect <= 0, "Ratio estimates must be greater than 0")
    if (use_ci) {
      ci <- !is.na(v$ci_lower) & !is.na(v$ci_upper)
      chk(ci & v$ci_lower > v$ci_upper, "CI lower limit is above the upper limit")
      if (ratio) chk(ci & (v$ci_lower <= 0 | v$ci_upper <= 0), "Ratio CI limits must be greater than 0")
      wrn(ci & (v$effect < v$ci_lower | v$effect > v$ci_upper), "Estimate lies outside its CI")
    }
    if ("se" %in% need) chk(!is.na(v$se) & v$se <= 0, "Standard error must be greater than 0")
  }
  keep <- ok
  k <- sum(keep)
  # randomized trials pooled with non-randomized studies (the design column comes from Table 1 or from Evidence)
  dcol <- intersect(c("design", "Design", "study_design"), names(d))
  if (length(dcol) && !length(errors)) {
    ds <- tolower(as.character(d[[dcol[1]]])); ds[is.na(ds)] <- ""
    nrs <- grepl("non-?random|observational|cohort|registry|retrospective|case.control|cross.sectional|propensity|iptw|matched", ds)
    rct <- grepl("random|rct|trial", ds) & !nrs
    if (any(rct & keep) && any(nrs & keep))
      warns <- c(warns, paste0("Randomized trials and non-randomized studies are pooled together (non-randomized: ", paste(utils::head(labels[nrs & keep], 4), collapse = ", "),
        if (sum(nrs & keep) > 4) ", ..." else "", "). The Cochrane Handbook (24.6) advises analyzing them separately, or at least as subgroups by design, and using the adjusted estimate of each non-randomized study (enter it as a ready-made effect) rather than its raw counts."))
  }
  if (!length(errors)) {
    if (k < 2) errors <- c(errors, "At least 2 studies with complete data are needed for a meta-analysis.")
    else if (k < 3 && p$model != "common") warns <- c(warns, if (isTRUE(p$hk)) "Only 2 studies: the between-study variance cannot be estimated reliably. The Hartung-Knapp interval (t distribution with 1 degree of freedom) would be uninformatively wide, so it is not used here. Report a common-effect model as well, or describe the two studies without pooling." else "Only 2 studies: the between-study variance cannot be estimated reliably. Report a common-effect model as well, or describe the two studies without pooling.")
    dup <- unique(labels[keep][duplicated(labels[keep])])
    if (length(dup)) warns <- c(warns, paste0("Duplicated study names: ", paste(utils::head(dup, 4), collapse = ", "), ". If one trial has several arms against the same control, split the shared control group or combine the arms, so its patients are not counted twice (Cochrane Handbook 23.3.4)."))
  }
  list(errors = errors, warnings = warns, keep = keep, need = need, k = k, hk_off = k < 3)
}

`%||%` <- function(a, b) if (is.null(a) || length(a) == 0) b else a

# PDF device for every download. cairo_pdf embeds fonts and draws Unicode best, but on a Mac without XQuartz
# capabilities("cairo") says TRUE and cairo_pdf() then fails to load ("failed to load cairo DLL"): the download
# answered 404 and nothing was saved. It is tried once per R process; base pdf() is used when it does not work.
.pdf_env <- new.env()
cairo_pdf_ok <- function() {
  if (is.null(.pdf_env$ok)) .pdf_env$ok <- isTRUE(tryCatch({
    f <- tempfile(fileext = ".pdf"); before <- grDevices::dev.cur()
    suppressWarnings(grDevices::cairo_pdf(f, width = 2, height = 2))
    opened <- grDevices::dev.cur() != before && identical(names(grDevices::dev.cur()), "cairo_pdf")
    if (opened) { graphics::plot.new(); grDevices::dev.off() }
    opened && file.exists(f) && file.size(f) > 0
  }, error = function(e) FALSE))
  .pdf_env$ok
}
pdf_dev <- function(file, width, height) {
  if (cairo_pdf_ok()) grDevices::cairo_pdf(file, width = width, height = height)
  else grDevices::pdf(file, width = width, height = height, useDingbats = FALSE)
}

# p-value of the Q test as one number. A GLMM (metaprop with the logit) gives two, Wald and likelihood ratio:
# the Wald one is used everywhere (as in the Writing results), so `if (p < ...)` never sees a vector.
# Short name of the effect measure for the result card. `[[` on a named vector stops with "subscript out of bounds"
# for a name that is not there (every proportion, and "Other", whose sm is ""), so the lookup uses `[`.
MEASURE_LABELS <- c(RR = "Risk ratio", OR = "Odds ratio", HR = "Hazard ratio", RD = "Risk difference", MD = "Mean difference",
                    SMD = "Std. mean difference", IRR = "Incidence rate ratio",
                    PLOGIT = "Proportion", PFT = "Proportion", PAS = "Proportion", PRAW = "Proportion", PLN = "Proportion")
measure_label <- function(sm) {
  sm <- as.character(sm %||% "")[1]; if (is.na(sm)) sm <- ""
  l <- unname(MEASURE_LABELS[sm]); if (!is.na(l)) l else if (nzchar(sm)) sm else "Effect estimate"
}

pq1 <- function(m) { p <- suppressWarnings(as.numeric(m$pval.Q)); if (length(p)) p[1] else NA_real_ }

# ---- Code generation -------------------------------------------------------

# map: named list of the user's column names (study, year, group + required keys)
build_code <- function(p, map, need, group_col = "", year_col = "") {
  type <- p$type
  cols <- unlist(map[need])
  grp <- nzchar(group_col)
  use_year <- grepl("^year", p$sort)

  prepare <- c(
    "num <- function(x) suppressWarnings(as.numeric(gsub(\",\", \".\", as.character(x), fixed = TRUE)))",
    sprintf("num_cols <- c(%s)", paste(vapply(unname(cols), q, ""), collapse = ", ")),
    "dat[num_cols] <- lapply(dat[num_cols], num)",
    if (type == "gen" && "se" %in% need && "ci_lower" %in% need)
      sprintf("dat <- dat[!is.na(%s) & ((!is.na(%s) & !is.na(%s)) | !is.na(%s)), , drop = FALSE]  # each study: its CI, or its SE when there is no CI", colref(map$effect), colref(map$ci_lower), colref(map$ci_upper), colref(map$se))
    else "dat <- dat[complete.cases(dat[num_cols]), , drop = FALSE]",
    if (nzchar(map$study %||% ""))
      sprintf("study <- trimws(as.character(%s))", colref(map$study))
    else "study <- paste(\"Study\", seq_len(nrow(dat)))",
    if (grp) c(sprintf("grp <- trimws(as.character(%s))", colref(group_col)),
               "grp[is.na(grp) | grp == \"\"] <- \"Not specified\""),
    if (use_year) {
      if (nzchar(year_col)) sprintf("yr <- num(%s)", colref(year_col))
      else "yr <- suppressWarnings(as.numeric(sub(\".*((19|20)[0-9]{2}).*\", \"\\\\1\", study)))  # no year column: the year is read from the study name"
    }
  )

  rnd <- p$model %in% c("random", "both")
  cmn <- p$model %in% c("common", "both")
  common_args <- c(
    sprintf("common = %s", rbool(cmn)), sprintf("random = %s", rbool(rnd)),
    sprintf("method.tau = %s", q(if (identical(p$prop_method, "GLMM")) "ML" else p$tau)),   # a GLMM estimates tau-squared by maximum likelihood
    if (rnd && p$hk) c("method.random.ci = \"HK\"", if (!identical(p$prop_method, "GLMM")) "adhoc.hakn.ci = \"se\""),   # the ad hoc correction does not exist for a GLMM
    sprintf("prediction = %s", rbool(rnd && p$pi)),
    if (grp) c("subgroup = grp", "subgroup.name = \"\"")
  )
  arm <- c(if (nzchar(p$arm_e)) sprintf("label.e = %s", q(p$arm_e)),
           if (nzchar(p$arm_c)) sprintf("label.c = %s", q(p$arm_c)))

  model <- switch(type,
    dich = c("m <- metabin(",
      paste0("  ", c(sprintf("event.e = %s", colref(map$events_tx)), sprintf("n.e = %s", colref(map$n_tx)),
        sprintf("event.c = %s", colref(map$events_ctrl)), sprintf("n.c = %s", colref(map$n_ctrl)),
        "studlab = study", sprintf("sm = %s", q(p$sm)), sprintf("method = %s", q(p$method)),
        sprintf("method.incr = %s", q(p$incr)), "incr = 0.5", common_args, arm), collapse = ",\n"), ")"),
    cont = c("m <- metacont(",
      paste0("  ", c(sprintf("n.e = %s", colref(map$n_tx)), sprintf("mean.e = %s", colref(map$mean_tx)),
        sprintf("sd.e = %s", colref(map$sd_tx)), sprintf("n.c = %s", colref(map$n_ctrl)),
        sprintf("mean.c = %s", colref(map$mean_ctrl)), sprintf("sd.c = %s", colref(map$sd_ctrl)),
        "studlab = study", sprintf("sm = %s", q(p$sm)),
        if (p$sm == "SMD") "method.smd = \"Hedges\"", common_args, arm), collapse = ",\n"), ")"),
    prop = c("m <- metaprop(",
      paste0("  ", c(sprintf("event = %s", colref(map$events)), sprintf("n = %s", colref(map$n)),
        "studlab = study", sprintf("sm = %s", q(p$sm)), sprintf("method = %s", q(p$prop_method)), common_args), collapse = ",\n"), ")"),
    gen = {
      ratio <- p$sm %in% RATIO_SM
      use_ci <- "ci_lower" %in% need
      te <- if (ratio) sprintf("log(%s)", colref(map$effect)) else colref(map$effect)
      se_ci <- if (ratio) sprintf("(log(%s) - log(%s)) / (2 * qnorm(0.975))", colref(map$ci_upper), colref(map$ci_lower))
               else sprintf("(%s - %s) / (2 * qnorm(0.975))", colref(map$ci_upper), colref(map$ci_lower))
      se <- if (use_ci && "se" %in% need) sprintf("ifelse(is.na(%s) | is.na(%s), %s, %s)  # the SE (of the log, for ratios) when a study gives no CI", colref(map$ci_lower), colref(map$ci_upper), colref(map$se), se_ci)
            else if (use_ci) se_ci else colref(map$se)
      c(sprintf("te <- %s", te), sprintf("se_te <- %s", se),
        "m <- metagen(",
        paste0("  ", c("TE = te", "seTE = se_te", "studlab = study",
          sprintf("sm = %s", q(if (p$sm == "Other") "" else p$sm)), common_args), collapse = ",\n"), ")")
    }
  )

  # Forest plot call
  wcols <- c(if (cmn) "w.common", if (rnd) "w.random")
  rightcols <- if (p$weights) c("effect", "ci", wcols) else c("effect", "ci")
  sortarg <- switch(p$sort,
    year_asc = "sortvar = yr",
    year_desc = "sortvar = -yr",
    name_asc = "sortvar = rank(tolower(study), ties.method = \"first\")",
    name_desc = "sortvar = -rank(tolower(study), ties.method = \"first\")",
    effect = "sortvar = TE",
    weight = sprintf("sortvar = -%s", if (rnd) "w.random" else "w.common"),
    NULL)
  # with "Show study weights" off, the weight column is also taken out of the left side (the Default and RevMan 5 styles put it there)
  leftarg <- if (!p$weights && p$layout %in% c("meta", "RevMan5")) {
    lc <- switch(type, dich = c("studlab", "event.e", "n.e", "event.c", "n.c"), cont = c("studlab", "n.e", "mean.e", "sd.e", "n.c", "mean.c", "sd.c"),
                 prop = c("studlab", "event", "n"), c("studlab", "TE", "seTE"))
    if (p$layout == "RevMan5") lc <- c(lc, "effect.ci")
    sprintf("leftcols = c(%s)", paste(vapply(lc, q, ""), collapse = ", "))
  }
  fargs <- c(
    sprintf("layout = %s", q(p$layout)),
    sortarg, leftarg,
    sprintf("rightcols = c(%s)", paste(vapply(rightcols, q, ""), collapse = ", ")),
    sprintf("hetstat = %s", rbool(p$het)),
    sprintf("test.overall = %s", rbool(p$overall_p)),
    sprintf("details = %s", rbool(p$details)),
    if (grp) "sep.subgroup = \"\"",
    if (nzchar(p$left)) sprintf("label.left = %s", q(p$left)),
    if (nzchar(p$right)) sprintf("label.right = %s", q(p$right)),
    if (nzchar(p$smlab)) sprintf("smlab = %s", q(p$smlab)),
    sprintf("col.square = %s", q(p$sq_col)), sprintf("col.square.lines = %s", q(p$sq_col))
  )
  forest <- c("forest(m,", paste0("  ", fargs, collapse = ",\n"), ")")
  dims <- sub("^forest\\(", "forest_dims(", forest)
  # the title is drawn by hand, centred at the top, so it shows with every version of meta and every style
  if (nzchar(p$title %||% ""))
    forest <- c(forest, sprintf("grid::grid.text(%s, x = 0.5, y = grid::unit(1, \"npc\") - grid::unit(1.1, \"lines\"), gp = grid::gpar(fontface = \"bold\", cex = 1.3))", q(p$title)))

  loo_pooled <- if (rnd) "random" else "common"
  # leave-one-out follows the same study order as the forest plot
  loo_sort <- switch(p$sort,
    year_asc = "sortvar = yr", year_desc = "sortvar = -yr",
    name_asc = "sortvar = rank(tolower(study), ties.method = \"first\")",
    name_desc = "sortvar = -rank(tolower(study), ties.method = \"first\")",
    effect = "sortvar = m$TE",
    weight = sprintf("sortvar = -m$%s", if (rnd) "w.random" else "w.common"),
    NULL)
  loo_args <- c("details = FALSE",
                if (nzchar(p$left)) sprintf("label.left = %s", q(p$left)),
                if (nzchar(p$right)) sprintf("label.right = %s", q(p$right)))
  loo <- c(sprintf("inf <- metainf(m, pooled = %s%s)", q(loo_pooled), if (!is.null(loo_sort)) paste0(", ", loo_sort) else ""),
           sprintf("forest(inf, %s)", paste(loo_args, collapse = ", ")))
  loo_dims <- sub("forest\\(inf", "forest_dims(inf", loo[2])
  # the outcome's title above every figure of that outcome, centred on the whole figure
  if (nzchar(p$title %||% ""))
    loo <- c(loo, sprintf("grid::grid.text(%s, x = 0.5, y = grid::unit(1, \"npc\") - grid::unit(1.1, \"lines\"), gp = grid::gpar(fontface = \"bold\", cex = 1.3))", q(p$title)))

  funnel <- if (p$trimfill) c("tf <- trimfill(m)", "funnel(tf)") else "funnel(m)"
  if (nzchar(p$title %||% "")) funnel <- c("par(oma = c(0, 0, 1.8, 0))", funnel, sprintf("mtext(%s, side = 3, outer = TRUE, line = 0.2, font = 2, cex = 1.25)", q(p$title)))
  bias <- sprintf("metabias(m, method.bias = %s, k.min = 3)", q(p$bias))
  if (p$trimfill && (p$prop_method %||% "") == "GLMM") funnel <- sub("tf <- trimfill\\(m\\)", "tf <- trimfill(update(m, method = \"Inverse\", method.tau = \"REML\"))", funnel)

  list(prepare = paste(unlist(prepare), collapse = "\n"),
       model = paste(model, collapse = "\n"),
       forest = paste(forest, collapse = "\n"),
       dims = paste(dims, collapse = "\n"),
       loo = paste(loo, collapse = "\n"),
       loo_dims = paste(c(loo[1], loo_dims), collapse = "\n"),
       funnel = paste(funnel, collapse = "\n"),
       bias = bias)
}

# Reproducible script the user can download.
build_script <- function(code, p, csv_name, sep, enc, width_in, height_in) {
  stamp <- format(Sys.Date(), "%Y-%m-%d")
  c(
    sprintf("# Meta-analysis forest plot, generated by the app on %s", stamp),
    "# Requires R and the 'meta' package (version 8.0 or later): install.packages(\"meta\")",
    "# Put this script and your CSV in the same folder, then run it.",
    "",
    "library(meta)",
    "",
    "# 1. Read the data (everything is read as text; numbers are converted below,",
    "#    so decimal commas from Excel work).",
    sprintf("dat <- read.csv(%s, sep = %s, colClasses = \"character\",", q(csv_name), q(sep)),
    sprintf("                na.strings = c(%s),", paste(vapply(NA_STRINGS, q, ""), collapse = ", ")),
    sprintf("                check.names = FALSE, strip.white = TRUE, %s)",
            sprintf("encoding = %s", q(enc))),
    "names(dat)[1] <- sub(\"^(\\ufeff|\\u00ef\\\\.\\\\.)\", \"\", names(dat)[1])  # remove Excel's hidden marker",
    "",
    "# 2. Prepare the data",
    code$prepare,
    "",
    "# 3. Meta-analysis",
    code$model,
    "",
    "# 4. Print the results",
    "print(m)",
    "",
    "# 5. Forest plot (shown in the R graphics window)",
    code$forest,
    "",
    "# 6. Save the forest plot as PNG, PDF and SVG (publication size)",
    sprintf("png(\"forest_plot.png\", width = %s, height = %s, units = \"in\", res = 300)", width_in, height_in),
    code$forest, "dev.off()",
    sprintf("pdf(\"forest_plot.pdf\", width = %s, height = %s)", width_in, height_in),
    code$forest, "dev.off()",
    "# SVG: svglite if installed (base svg() needs Cairo, which macOS R gets from XQuartz)",
    svg_device_code("forest_plot.svg", width_in, height_in),
    code$forest, "dev.off()",
    "",
    "# 7. Optional: sensitivity and publication bias",
    "# Leave-one-out analysis",
    paste0("# ", strsplit(code$loo, "\n")[[1]]),
    "# Funnel plot and bias test (needs about 10 or more studies)",
    paste0("# ", strsplit(code$funnel, "\n")[[1]]),
    paste0("# ", code$bias),
    "",
    script_versions_code("meta")
  )
}

# Line that opens an SVG device in an exported script: svglite when installed,
# otherwise base svg() (which silently writes nothing when Cairo cannot load)
svg_device_code <- function(file, width, height) sprintf(
  "if (requireNamespace(\"svglite\", quietly = TRUE)) svglite::svglite(\"%1$s\", width = %2$s, height = %3$s) else svg(\"%1$s\", width = %2$s, height = %3$s)",
  file, width, height)

# Lines that record the R and package versions used, at the end of an exported script
script_versions_code <- function(pkgs) c(
  "# Versions used (report these in the methods; save them with your results)",
  sprintf("cat(\"R\", paste(R.version$major, R.version$minor, sep = \".\"), \"\\n\")"),
  sprintf("for (pkg in c(%s)) if (requireNamespace(pkg, quietly = TRUE)) cat(pkg, as.character(packageVersion(pkg)), \"\\n\")", paste0("\"", pkgs, "\"", collapse = ", ")),
  "sessionInfo()")

# Plot height in inches, from the number of studies and subgroups.
plot_height_in <- function(k, n_sub = 0, pi = FALSE, het = TRUE, details = FALSE, hdr = 1.1) {
  rows <- k + 7 + 3 * n_sub + (if (pi) 1 else 0) + (if (het) 1 else 0) + (if (details) 9 else 0)
  max(3.4, round(hdr + 0.27 * rows, 1))
}

methods_text <- function(p, k, ai = FALSE) {
  rnd <- p$model %in% c("random", "both"); cmn <- p$model %in% c("common", "both")
  what <- SM_NAMES[[p$sm]]
  mod <- if (rnd && cmn) "common-effect and random-effects models"
         else if (rnd) "a random-effects model" else "a common-effect model"
  est <- if (rnd) sprintf(" The between-study variance was estimated with the %s estimator%s.",
                          if (identical(p$prop_method, "GLMM")) "maximum likelihood (generalised linear mixed model)" else c(REML = "restricted maximum likelihood (REML)", DL = "DerSimonian-Laird",
                            PM = "Paule-Mandel")[[p$tau]],
                          if (p$hk && identical(p$prop_method, "GLMM")) " and confidence intervals used the Hartung-Knapp adjustment" else if (p$hk) " and confidence intervals used the Hartung-Knapp adjustment with the ad hoc variance correction (so the interval is never narrower than the standard one)" else "") else ""
  meth <- if (p$type == "dich" && cmn) sprintf(" The common-effect estimate used the %s method.",
                                              c(MH = "Mantel-Haenszel", Inverse = "inverse-variance", Peto = "Peto")[[p$method]]) else ""
  paste0("We pooled ", k, " studies using ", mod, ", with the ", what, " as the effect measure.", est, meth,
         " Heterogeneity was assessed with the I\u00b2 statistic and \u03c4\u00b2",
         if (rnd && p$pi) ", and a prediction interval is reported" else "",
         ". Analyses were performed in R (version ",
         paste(R.version$major, R.version$minor, sep = "."), ") with the meta package (version ",
         as.character(utils::packageVersion("meta")), ").",
         if (isTRUE(ai)) " Data were extracted with the help of a large language model (Claude, Anthropic) and checked by the authors against the source articles." else "",
         " Adapt this paragraph to your protocol before use.")
}
