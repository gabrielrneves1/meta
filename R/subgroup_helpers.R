# Subgroup analysis: split the studies by a column of the file and pool each group, with the test for subgroup differences.

# Columns that can split the studies: text (or a few repeated numbers) with 2 to 6 different values, repeated across studies.
sg_candidates <- function(dat, exclude = character(0)) {
  out <- character(0)
  for (cn in setdiff(names(dat), exclude)) {
    v <- trimws(as.character(dat[[cn]])); filled <- !is.na(v) & nzchar(v)
    if (sum(filled) < 3) next
    u <- unique(v[filled])
    if (length(u) < 2 || length(u) > 6 || length(u) >= sum(filled)) next      # every value different: it is an identifier, not a group
    nv <- suppressWarnings(as.numeric(gsub(",", ".", u, fixed = TRUE)))
    if (all(!is.na(nv)) && length(u) > 4) next                                   # a measured number, not a group
    out <- c(out, cn)
  }
  out
}

SG_MANUAL <- "__manual__"

sg_prep_code <- function(col, tau_common = FALSE, model = "random", name = "", manual = NULL) {
  grp_line <- if (identical(col, SG_MANUAL))
    c("# groups typed in the app, one per study, in the order of the file",
      sprintf("grp <- c(%s)", paste(vapply(manual, q, ""), collapse = ", ")))
  else sprintf("grp <- trimws(as.character(dat[[%s]]))", q(col))
  c(grp_line,
    "grp[is.na(grp) | grp == \"\"] <- \"Not specified\"",
    sprintf("m_sub <- update(m, subgroup = grp, subgroup.name = %s%s)", q(name), if (model != "common" && tau_common) ", tau.common = TRUE" else ""))
}

# the forest command of the page, drawn for the model split by subgroup
sg_forest_code <- function(code, name = "") {
  code <- sub("forest\\(m,", "forest(m_sub,", code)
  code <- gsub("\\n[ ]*sep\\.subgroup = [^\\n]*,", "", code)
  sub("forest\\(m_sub,", sprintf("forest(m_sub,\n  sep.subgroup = %s,", q(if (nzchar(name)) ": " else "")), code)
}

sg_run <- function(f, col, tau_common = FALSE, name = "", manual = NULL) {
  m <- f$env$m; dat <- f$env$dat
  name <- trimws(name %||% "")
  if (identical(col, SG_MANUAL)) {
    manual <- trimws(as.character(manual)); manual[is.na(manual)] <- ""
    if (length(manual) != m$k) return(list(ok = FALSE, error = "Write a group for each study."))
    if (length(unique(manual[nzchar(manual)])) < 2) return(list(ok = FALSE, error = "Type at least two different group names, for example \"Low risk\" and \"High risk\", so the studies can be compared."))
  } else if (is.null(dat[[col]])) return(list(ok = FALSE, error = "That column is not in the file."))
  env <- new.env(parent = f$env)
  prep <- sg_prep_code(col, tau_common, f$p$model, name, manual)
  err <- tryCatch({ eval(parse(text = prep), env); NULL }, error = function(e) conditionMessage(e))
  if (!is.null(err)) return(list(ok = FALSE, error = paste("The subgroup analysis could not run:", err)))
  ms <- env$m_sub
  lv <- ms$subgroup.levels
  rnd <- f$p$model %in% c("random", "both"); cmn <- f$p$model %in% c("common", "both")
  bt <- function(x) tryCatch(meta::backtransf(x, sm = ms$sm, n = ms$n.harmonic.mean), error = function(e) x)
  fmt <- function(te, lo, hi) ifelse(is.na(te), "not estimable", sprintf("%.2f (%.2f to %.2f)", bt(te), bt(lo), bt(hi)))
  I2 <- function(x) { x <- as.numeric(x); ifelse(is.na(x), NA, round(100 * x)) }
  tab <- function(kind) {
    te <- ms[[paste0("TE.", kind, ".w")]]; lo <- ms[[paste0("lower.", kind, ".w")]]; hi <- ms[[paste0("upper.", kind, ".w")]]
    data.frame(Subgroup = lv, Studies = as.integer(ms$k.w[lv]), Estimate = fmt(te[lv], lo[lv], hi[lv]),
               `I² (%)` = I2(ms$I2.w[lv]), `τ²` = if (kind == "random") signif(as.numeric(ms$tau2.w[lv]), 3) else NA_real_,
               check.names = FALSE, stringsAsFactors = FALSE, row.names = NULL)
  }
  tests <- list()
  if (rnd) tests$random <- list(q = ms$Q.b.random, df = ms$df.Q.b.random, p = ms$pval.Q.b.random)
  if (cmn) tests$common <- list(q = ms$Q.b.common, df = ms$df.Q.b.common, p = ms$pval.Q.b.common)
  tabs <- list(); if (rnd) tabs$random <- tab("random"); if (cmn) tabs$common <- tab("common")
  # size of the figure
  fc <- sg_forest_code(f$code$forest, name)
  # only the forest( ... ) call measures the figure: the lines after it (the title) are drawn on top
  fl <- strsplit(fc, "\n", fixed = TRUE)[[1]]; ie <- which(fl == ")")[1]
  fcall <- if (is.na(ie)) fc else paste(fl[seq_len(ie)], collapse = "\n")
  dm <- tryCatch(eval(parse(text = sub("^forest\\(", "forest_dims(", fcall)), env), error = function(e) NULL)
  if (!is.list(dm) || length(dm$width) != 1 || length(dm$height) != 1 || !is.finite(dm$width) || !is.finite(dm$height)) dm <- NULL
  k <- ms$k
  w <- if (is.null(dm)) 11 else round(dm$width * 1.12 + 0.3, 2)
  h <- if (is.null(dm)) max(4, 0.3 * k + 1.6 * length(lv) + 3) else round(dm$height * 1.05 + 0.3 + if (nzchar(f$p$title %||% "")) 0.3 else 0, 2)
  list(ok = TRUE, ms = ms, env = env, levels = lv, k_w = ms$k.w[lv], tabs = tabs, tests = tests, prep = prep, forest = fc, w = w, h = h, k = k, col = col, name = if (nzchar(name)) name else if (identical(col, SG_MANUAL)) "group" else col,
       small = any(ms$k.w[lv] < 2), tau_common = tau_common && f$p$model != "common")
}

sg_reading <- function(r, f) {
  if (!isTRUE(r$ok)) return(character(0))
  kind <- if (!is.null(r$tests$random)) "random" else "common"
  tb <- r$tabs[[kind]]; ts <- r$tests[[kind]]
  sm <- f$p$sm
  est <- paste0(sprintf("%s (%d %s): %s", tb$Subgroup, tb$Studies, ifelse(tb$Studies == 1, "study", "studies"), tb$Estimate), collapse = "; ")
  p <- ts$p
  txt <- sprintf("The studies were split by %s. Pooled %s by subgroup: %s.", r$name, sm, est)
  txt <- c(txt, sprintf("The test for subgroup differences gave Q = %.2f, df = %d, p %s (%s model), so %s.", ts$q, as.integer(ts$df), .hw_p(p),
                        if (kind == "random") "random-effects" else "common-effect",
                        if (is.na(p)) "it could not be judged" else if (p < 0.05) "there is evidence that the effect differs between the subgroups" else "there is no clear evidence that the effect differs between the subgroups"))
  if (r$small) txt <- c(txt, "At least one subgroup has a single study, so its estimate is that study alone.")
  if (r$k < 10) txt <- c(txt, sprintf("Only %d studies in total: treat the comparison as exploratory.", r$k))
  txt
}

guide_subgroups <- function() howto_list(
  list("One forest plot, one block per subgroup.", "Each block pools only its own studies. The diamond of each block is the pooled estimate of that subgroup."),
  list("The test for subgroup differences.", "Asks whether the pooled effects of the subgroups differ more than chance would explain. A p value below 0.05 suggests the effect depends on the subgroup."),
  list("A common τ².", "With few studies per subgroup, one shared between-study variance is steadier than one per subgroup. Tick the box if most subgroups have fewer than 5 studies."),
  list("Cautions.", "Subgroup comparisons are between studies, not between patients, and have little power. Decide the subgroups before looking at the results and report all of them, not only the ones that differ."))
