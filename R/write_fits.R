# Writing: the meta-analysis of every outcome of Data collection, computed in the background from the project.
# The Writing mode does not depend on the Forest plot being open: each outcome is pooled with the settings saved for it
# in the Forest plot (S$fp "by"), or with the defaults. The result has the same shape as the Forest plot fit, so
# wr_pool() and wr_extras() read it the same way.

# settings saved for each outcome in the Forest plot (names are outcome ids)
wr_fp_settings <- function(fp_json) {
  st <- if (nzchar(fp_json %||% "")) tryCatch(jsonlite::fromJSON(fp_json, simplifyVector = FALSE), error = function(e) NULL) else NULL
  st$by %||% list()
}

# one outcome: list(ok, env, p, k) as the Forest plot fit, or list(ok = FALSE, why)
wr_fit_outcome <- function(oc, S, studies_ft, set = list()) {
  d <- tryCatch(dc_export(oc, S$data, studies_ft, S$records, S$chars, S$tcols, ev = tryCatch(S$ev_st, error = function(e) NULL)), error = function(e) NULL)
  if (is.null(d) || nrow(d) < 2) return(list(ok = FALSE, why = "Fewer than two studies have numbers for this outcome."))
  d[] <- lapply(d, function(x) ifelse(is.na(x), "", as.character(x)))
  type <- oc$type
  if (!type %in% names(SPEC)) return(list(ok = FALSE, why = "This kind of outcome is pooled in Time-to-event."))
  inp <- c(set, list(arm_e = oc$g1, arm_c = oc$g2, plot_title = oc$name))
  p <- make_params(inp, type)
  keys <- names(SPEC[[type]]$cols)
  g <- guess_columns(c("study", "year", "subgroup", keys), names(d))
  map <- c(list(study = g[["study"]] %||% ""), stats::setNames(lapply(keys, function(k) g[[k]] %||% ""), keys))
  v <- tryCatch(validate_data(d, type, map, p), error = function(e) list(errors = conditionMessage(e)))
  if (length(v$errors)) return(list(ok = FALSE, why = v$errors[1]))
  if (isTRUE(v$hk_off)) p$hk <- FALSE
  code <- tryCatch(build_code(p, map, v$need), error = function(e) NULL)
  if (is.null(code)) return(list(ok = FALSE, why = "The analysis could not be set up."))
  env <- new.env(parent = globalenv()); env$dat <- d
  err <- tryCatch({ eval(parse(text = code$prepare), env); eval(parse(text = code$model), env); NULL }, error = function(e) conditionMessage(e))
  if (!is.null(err) || is.null(env$m)) return(list(ok = FALSE, why = paste("The analysis could not run:", err %||% "")))
  # figure sizes, as the Forest plot computes them
  dm <- tryCatch(eval(parse(text = code$dims), env), error = function(e) NULL)
  dl <- tryCatch(eval(parse(text = code$loo_dims), env), error = function(e) NULL)
  k <- env$m$k
  list(ok = TRUE, env = env, code = code, p = p, k = k, oid = oc$oid, name = oc$name,
       w = if (is.null(dm)) 11 else round(dm$width * 1.12 + 0.3, 2), h = if (is.null(dm)) max(3, 0.3 * k + 2.5) else round(dm$height * 1.05 + 0.3 + 0.3, 2),
       loo_w = if (is.null(dl)) 9 else round(dl$width * 1.12 + 0.3, 2), loo_h = (if (is.null(dl)) max(3, 0.27 * k + 2.5) else round(dl$height * 1.05 + 0.3, 2)) + 0.3)
}

# every outcome, keyed by outcome id; cached on the data that feeds it
wr_fit_all <- function(S, studies_ft, cache) {
  oc <- S$outcomes; if (is.null(oc) || !nrow(oc)) return(list())
  by <- wr_fp_settings(S$fp)
  out <- list()
  for (i in seq_len(nrow(oc))) {
    o <- oc[i, , drop = FALSE]; set <- by[[as.character(o$oid)]] %||% list()
    key <- wr_hash(paste(o$oid, o$type, o$name, o$g1, o$g2, jsonlite::toJSON(set, auto_unbox = TRUE),
                         paste(unlist(S$data[S$data$oid == o$oid, , drop = FALSE]), collapse = "|"), paste(studies_ft$id, studies_ft$study, collapse = "|")))
    f <- cache[[key]]
    if (is.null(f)) { f <- tryCatch(wr_fit_outcome(o, S, studies_ft, set), error = function(e) list(ok = FALSE, why = conditionMessage(e))); cache[[key]] <- f }
    out[[as.character(o$oid)]] <- f
  }
  out
}

# The pooled result of one outcome for the Overview cards and the Evidence table: the same model as Analysis (the settings saved for
# this outcome), so every tab shows the same number. Falls back to the quick default pooling when the outcome cannot be fitted.
ov_pool_saved <- function(oc, S, studies_ft, d = NULL) {
  set <- wr_fp_settings(S$fp)[[as.character(oc$oid)]] %||% list()
  f <- tryCatch(wr_fit_outcome(oc, S, studies_ft, set), error = function(e) list(ok = FALSE))
  if (!isTRUE(f$ok)) return(ov_pool(oc, if (is.null(d)) tryCatch(dc_export(oc, S$data, studies_ft, S$records, S$chars), error = function(e) NULL) else d))
  m <- f$env$m; rnd <- f$p$model != "common"
  bt <- function(x) tryCatch(meta::backtransf(x, sm = m$sm, n = m$n.harmonic.mean), error = function(e) x)
  te <- if (rnd) m$TE.random else m$TE.common; lo <- if (rnd) m$lower.random else m$lower.common; hi <- if (rnd) m$upper.random else m$upper.common
  nn <- if (!is.null(m$n.e) && !is.null(m$n.c)) sum(m$n.e + m$n.c, na.rm = TRUE) else if (!is.null(m$n)) sum(m$n, na.rm = TRUE) else NA_real_
  list(k = m$k, sm = m$sm, est = bt(te), lo = bt(lo), hi = bt(hi), i2 = 100 * m$I2, n = nn, ratio = m$sm %in% c("RR", "OR", "HR", "IRR"),
       model = if (rnd) "random effects" else "common effect", hk = isTRUE(f$p$hk),
       st = data.frame(lab = m$studlab, te = bt(m$TE), lo = bt(m$lower), hi = bt(m$upper), stringsAsFactors = FALSE))
}
