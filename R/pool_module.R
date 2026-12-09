# Pooled analysis: what is compared, outcome by outcome.
# The curves saved in Digitize carry an outcome and a role (treatment or control). Here every outcome is its own pooled analysis:
# every study is one unit, its curves marked Treatment are one side, those marked Control the other (several on one side are pooled).
# The three tables the analysis reads are built from that, automatically, for the outcome that is open.

pool_enc <- function(k) utils::URLencode(k, reserved = TRUE)
pool_label <- function(o) if (nzchar(o)) o else "No outcome"
pool_esc <- function(x) gsub("'", "\\\\'", x)

# which side an arm name suggests: it contains the name of a side, or a word that usually marks the control arm
pool_guess_side <- function(arm, tx = "", ct = "") {
  a <- tolower(arm); tx <- tolower(trimws(tx)); ct <- tolower(trimws(ct))
  if (nzchar(tx) && !tx %in% c("treatment") && grepl(tx, a, fixed = TRUE)) return("treatment")
  if (nzchar(ct) && !ct %in% c("control") && grepl(ct, a, fixed = TRUE)) return("control")
  if (grepl("control|placebo|standard|usual|sham|conventional|comparator|observation|no treatment|surgery|cabg", a)) return("control")
  if (grepl("interven|treat|experiment|active|pci|stent|drug", a)) return("treatment")
  ""
}

# The panel of the side menu: the Compared step
pool_step_ui <- function() tagList(
  div(class = "ctl-h", "What is compared"),
  uiOutput("pool_chips"),
  textInput("km_name_tx", "Treatment side is called", "Treatment", width = "100%"),
  textInput("km_name_ctrl", "Control side is called", "Control", width = "100%"),
  uiOutput("pool_units"))

pool_server <- function(input, output, session, dig, files, core, report_parts, plot_p) {
  # the result of the outcome that is open comes from the analysis on screen, when it was made from these very tables
  open_res <- function(o, sig) {
    if (is.null(sig) || !identical(o, cur_oc())) return(NULL)
    f <- tryCatch(core(), error = function(e) NULL)
    if (is.null(f) || !isTRUE(f$ok) || !identical(f$src$curve, sig$curve) || !identical(f$src$arms, sig$arms)) return(NULL)
    h <- f$env$hr_pooled; list(hr = h$hr, lo = h$lo, hi = h$hi, p = h$p, sig = sig)
  }
  oc_open <- reactiveVal(NULL)
  shown <- reactiveVal(list())          # outcome -> studies to show even when none of their curves is placed yet
  stash <- new.env()                    # the settings of each outcome, kept while another is open
  applied <- reactiveVal(NULL)
  ov <- reactiveValues(res = list())    # table of all outcomes: results calculated so far
  txt_cache <- new.env()                # the Methods and Results text of every outcome calculated so far

  info <- function() if (is.function(session$userData$cf_outinfo)) tryCatch(session$userData$cf_outinfo(), error = function(e) list()) else list()
  oc_all <- reactive({
    o <- dig$curve$outcome; o <- unique(o[!is.na(o)]); if (!NROW(dig$curve)) return(character(0))
    dc <- names(info()); c(intersect(dc, o), setdiff(o, dc))
  })
  cur_oc <- reactive({ o <- oc_all(); x <- oc_open(); if (!length(o)) NULL else if (!is.null(x) && x %in% o) x else o[1] })

  # the curves of one outcome, with their role and patients
  curves_of <- function(o) {
    cv <- unique(dig$curve[, c("study_id", "arm", "outcome")]); cv$outcome[is.na(cv$outcome)] <- ""; cv <- cv[cv$outcome == o, , drop = FALSE]
    a <- dig$arms; j <- match(dig_key(cv), dig_key(a))
    cv$key <- dig_key(cv); cv$group <- a$group[j]; cv$group[is.na(cv$group)] <- ""
    cv$n <- suppressWarnings(as.numeric(a$n_total[j])); cv
  }
  set_group <- function(keys, side) {
    a <- dig$arms; j <- match(keys, dig_key(a)); j <- j[!is.na(j)]
    if (length(j)) { a$group[j] <- side; dig$arms <- a }
  }

  # ---- the outcome that is open: its own settings
  apply_oc <- function(o, prev = NULL) {
    if (!is.null(prev)) {
      st <- list(); for (n in PROJECT_SETTINGS) { v <- isolate(input[[paste0("km_", n)]]); if (!is.null(v) && length(v) == 1) st[[n]] <- v }
      assign(paste0("o:", prev), st, envir = stash)
    }
    s <- if (exists(paste0("o:", o), envir = stash, inherits = FALSE)) get(paste0("o:", o), envir = stash) else {
      oi <- info()[[o]]
      list(scale = "proportion", curve_type = "survival", name_tx = txt(oi$a1 %||% "Treatment", 40), name_ctrl = txt(oi$a2 %||% "Control", 40),
           outcome = if (nzchar(o)) txt(o, 80) else "", display = if (identical(oi$ct, "cumulative")) "cumulative" else "survival")
    }
    s$scale <- "proportion"; s$curve_type <- "survival"   # saved curves are always survival proportions
    for (n in names(s)) session$sendInputMessage(paste0("km_", n), list(value = s[[n]]))
    applied(o)
  }
  observeEvent(input$pool_oc, {
    o <- as.character(input$pool_oc); if (!o %in% oc_all()) return()
    prev <- applied(); oc_open(o); if (!identical(prev, o)) apply_oc(o, prev)
  })

  # ---- what the analysis reads: built from the roles, for the open outcome
  valid_cmp <- function(o) {
    cm <- dig_cmp_from_arms(dig$arms, o)
    ok <- vapply(unique(cm$unit), function(u) all(c("treatment", "control") %in% cm$group[cm$unit == u]), TRUE)
    cm[cm$unit %in% unique(cm$unit)[ok], , drop = FALSE]
  }
  build_tables <- function(o) {
    cm <- valid_cmp(o); if (!nrow(cm)) return(NULL)
    b <- dig_build_comparison(cm, dig$curve, dig$risk, dig$arms)
    if (!is.null(b$error)) return(NULL)
    b$curve$survival <- as.character(dig_clamp01(as.numeric(b$curve$survival)))
    b
  }
  observe({
    if (!NROW(dig$curve)) return()
    o <- cur_oc(); if (is.null(o)) return()
    if (is.null(isolate(applied()))) apply_oc(o)
    b <- build_tables(o)
    if (is.null(b)) { if (!is.null(isolate(files$curve))) { files$curve <- NULL; files$risk <- NULL; files$arms <- NULL }; return() }
    for (w in c("curve", "risk", "arms"))
      if (!identical(isolate(files[[w]]$data), b[[w]]))
        files[[w]] <- list(data = b[[w]], orig = setNames(KM_COLS[[w]], KM_COLS[[w]]), name = paste0("digitized_", w, ".csv"), sep = ",", enc = "UTF-8")
  })
  output$pool_has_curves <- reactive(NROW(dig$curve) > 0)
  outputOptions(output, "pool_has_curves", suspendWhenHidden = FALSE)

  # ---- the side panel
  output$pool_chips <- renderUI({
    o <- oc_all(); cur <- cur_oc()
    if (!length(o)) return(div(class = "aside", "Nothing digitized yet. Trace and save curves in Digitize curves, marking each as Treatment or Control; they appear here."))
    div(class = "pl-oc", lapply(o, function(x) tags$button(type = "button", class = paste("pl-chip", if (identical(x, cur)) "on"), `data-oc` = x,
      onclick = "Shiny.setInputValue('pool_oc', this.getAttribute('data-oc'), {priority: 'event'})", pool_label(x))))
  })
  output$pool_units <- renderUI({
    o <- cur_oc(); if (is.null(o)) return(NULL)
    cv <- curves_of(o); sh <- shown()[[o]] %||% character(0)
    placed <- unique(cv$study_id[cv$group != ""]); studies <- unique(c(placed, sh))
    chip <- function(r, side) tags$span(class = paste("pl-cv", if (side == "control") "c", if (is.na(r$n)) "w"), r$arm, if (is.na(r$n)) " (patients missing)",
      tags$button(type = "button", `data-k` = pool_enc(r$key), `aria-label` = paste("Remove", r$arm), onclick = "Shiny.setInputValue('pool_rm', this.getAttribute('data-k'), {priority: 'event'})", "×"))
    adder <- function(free, side) if (nrow(free)) tags$select(class = "pl-add", `aria-label` = "Add a curve",
      onchange = sprintf("if (this.value) { Shiny.setInputValue('pool_add', {k: this.value, side: '%s', r: Math.random()}, {priority: 'event'}); }", side),
      tags$option(value = "", "+ add curve"), lapply(seq_len(nrow(free)), function(i) tags$option(value = pool_enc(free$key[i]), free$arm[i])))
    unit <- function(st) {
      cs <- cv[cv$study_id == st, , drop = FALSE]; free <- cs[cs$group == "" & !is.na(cs$n), , drop = FALSE]
      sd <- function(side, lab) { m <- cs[cs$group == side, , drop = FALSE]
        div(class = "pl-slot", div(class = "pl-st", lab), lapply(seq_len(nrow(m)), function(i) chip(m[i, ], side)), adder(free, side)) }
      nt <- sum(cs$n[cs$group == "treatment"], na.rm = TRUE); nc <- sum(cs$n[cs$group == "control"], na.rm = TRUE)
      both <- any(cs$group == "treatment") && any(cs$group == "control")
      div(class = paste("pl-unit", if (!both) "bad"), tags$b(st), sd("treatment", "Treatment"), sd("control", "Control"),
          div(class = "aside", if (both) sprintf("%s vs %s patients%s", format(nt, big.mark = ","), format(nc, big.mark = ","), if (sum(cs$group == "treatment") > 1 || sum(cs$group == "control") > 1) ". Two curves on one side are joined into one group (their patients are put together)." else "")
                               else "Needs at least one curve on each side to be part of the analysis."))
    }
    addable <- setdiff(unique(cv$study_id), studies)
    miss <- unique(cv$study_id[is.na(cv$n)])
    warn <- c(
      vapply(studies, function(st) { cs <- cv[cv$study_id == st, ]; hasT <- any(cs$group == "treatment"); hasC <- any(cs$group == "control")
        if (hasT && hasC) "" else if (!hasT && !hasC) sprintf("%s has no curve placed yet.", st) else sprintf("%s has curves, but none on the %s side yet. It is left out until it has both.", st, if (hasT) "control" else "treatment") }, ""),
      if (length(miss)) sprintf("%s: some curves have no number of patients, so they cannot be used. Add it in the Saved tab of Digitize curves.", paste(miss, collapse = ", ")))
    warn <- warn[nzchar(warn)]
    tagList(
      lapply(studies, unit),
      if (length(addable)) tags$select(class = "pl-addstudy", `aria-label` = "Add a study",
        onchange = "if (this.value) { Shiny.setInputValue('pool_study', {s: this.value, r: Math.random()}, {priority: 'event'}); }",
        tags$option(value = "", sprintf("Add a study (%d not used yet)", length(addable))), lapply(addable, function(s) tags$option(value = s, s))),
      lapply(warn, function(w) div(class = "pl-wrn", w)),
      div(class = "pl-foot",
        tags$button(type = "button", class = "ctl-link", onclick = "Shiny.setInputValue('pool_suggest', Math.random(), {priority: 'event'})", "Suggest from arm names"),
        NULL))
  })

  observeEvent(input$pool_rm, set_group(utils::URLdecode(as.character(input$pool_rm)), ""))
  observeEvent(input$pool_add, { x <- input$pool_add; if (as.character(x$side) %in% c("treatment", "control")) set_group(utils::URLdecode(as.character(x$k)), as.character(x$side)) })
  suggest <- function(cv) {
    tx <- input$km_name_tx %||% ""; ct <- input$km_name_ctrl %||% ""; cv <- cv[cv$group == "" & !is.na(cv$n), , drop = FALSE]
    if (!nrow(cv)) return(0L)
    sd <- vapply(cv$arm, pool_guess_side, "", tx = tx, ct = ct)
    for (s in c("treatment", "control")) set_group(cv$key[sd == s], s)
    sum(sd != "")
  }
  observeEvent(input$pool_study, {
    o <- cur_oc(); st <- as.character(input$pool_study$s); req(!is.null(o), nzchar(st))
    l <- shown(); l[[o]] <- unique(c(l[[o]], st)); shown(l)
    cv <- curves_of(o); n <- suggest(cv[cv$study_id == st, , drop = FALSE])
    if (!n) showNotification("The names of the arms did not say which side they are on. Add the curves with + add curve.", type = "message", duration = 6)
  })
  observeEvent(input$pool_suggest, {
    o <- cur_oc(); req(!is.null(o)); n <- suggest(curves_of(o))
    showNotification(if (n) sprintf("%d %s placed from the arm names. Check them.", n, if (n == 1) "curve" else "curves") else "Nothing left to place, or the names do not say which side.", type = "message", duration = 5)
  })

  # the settings of an outcome: the ones on screen when it is open, the ones kept for it otherwise
  settings_of <- function(o) {
    sg <- if (exists(paste0("o:", o), envir = stash, inherits = FALSE)) get(paste0("o:", o), envir = stash) else list()
    if (identical(o, cur_oc())) { sg <- list(); for (n in PROJECT_SETTINGS) { v <- isolate(input[[paste0("km_", n)]]); if (!is.null(v) && length(v) == 1) sg[[n]] <- v } }
    sg$scale <- "proportion"; sg$curve_type <- "survival"; sg
  }

  # ---- the text for Writing and the script for Audit trail
  # Methods and Results of every outcome that has been calculated (the open one is always up to date).
  session$userData$km_text <- function() {
    if (is.null(files$curve) || !length(oc_all())) return(NULL)
    out <- list(); miss <- character(0)
    for (o in oc_all()) {
      sig <- if (nrow(valid_cmp(o))) build_tables(o) else NULL
      if (is.null(sig)) next
      t <- NULL
      if (identical(o, cur_oc())) {
        f <- tryCatch(core(), error = function(e) NULL)
        if (!is.null(f) && isTRUE(f$ok) && identical(f$src$curve, sig$curve) && identical(f$src$arms, sig$arms)) {
          r <- tryCatch(report_parts(), error = function(e) NULL)
          if (!is.null(r)) { t <- list(methods = r$methods, results = r$results, sig = sig); assign(paste0("o:", o), t, envir = txt_cache) }
        }
      }
      if (is.null(t)) { c0 <- if (exists(paste0("o:", o), envir = txt_cache, inherits = FALSE)) get(paste0("o:", o), envir = txt_cache) else NULL; if (!is.null(c0) && identical(c0$sig$curve, sig$curve) && identical(c0$sig$arms, sig$arms)) t <- c0 }
      if (is.null(t)) miss <- c(miss, o) else out[[length(out) + 1L]] <- list(outcome = o, methods = t$methods, results = t$results)
    }
    attr(out, "missing") <- miss
    out
  }
  # the pooled hazard ratio of every outcome that can be calculated now (read by Evidence)
  session$userData$km_pooled <- function() {
    out <- list()
    for (o in oc_all()) {
      cm <- valid_cmp(o); if (!nrow(cm)) next; sig <- build_tables(o); if (is.null(sig)) next
      r <- ov$res[[o]]; if (is.null(r) || !is.null(r$err) || !identical(r$sig$curve, sig$curve) || !identical(r$sig$arms, sig$arms)) r <- open_res(o, sig)
      if (!is.null(r) && is.null(r$err) && is.finite(r$hr)) out[[o]] <- list(hr = r$hr, lo = r$lo, hi = r$hi, p = r$p, k = length(unique(cm$unit)))
    }
    out
  }
  session$userData$km_outcome <- function() { o <- cur_oc(); if (is.null(o)) "" else o }

  # ---- all outcomes in one table
  status_of <- function(o) {
    cv <- curves_of(o); cm <- valid_cmp(o); k <- length(unique(cm$unit))
    list(curves = nrow(cv), studies = length(unique(cv$study_id)), k = k,
         note = if (k == 0) "needs a curve on each side" else if (k == 1) "one study" else "ready")
  }
  calc_all <- function() {
    outs <- oc_all(); req(length(outs))
    withProgress(message = "Calculating every outcome", value = 0, {
      for (i in seq_along(outs)) { o <- outs[i]; incProgress(1 / length(outs), detail = pool_label(o))
        b <- build_tables(o); if (is.null(b)) { ov$res[[o]] <- NULL; next }
        sg <- settings_of(o)
        r <- tryCatch(km_run_core(b$curve, b$risk, b$arms, km_params(sg), environment(km_run_core)), error = function(e) list(ok = FALSE, errors = conditionMessage(e)))
        ov$res[[o]] <- if (isTRUE(r$ok)) { h <- r$env$hr_pooled; list(hr = h$hr, lo = h$lo, hi = h$hi, p = h$p, k = nlevels(r$env$ipd$study_id), sig = b) } else list(err = paste(r$errors, collapse = " "), sig = b)
        if (isTRUE(r$ok)) { tt <- tryCatch(km_text_for(r, sg), error = function(e) NULL); if (!is.null(tt)) assign(paste0("o:", o), c(tt, list(sig = b)), envir = txt_cache) }
      }
    })
  }
  observeEvent(input$pool_calc, calc_all())
  overview <- function() {
    outs <- oc_all(); cur <- cur_oc()
    if (!length(outs)) return(div(class = "aside", "Nothing digitized yet."))
    row <- function(o) {
      st <- status_of(o); sig <- if (st$k > 0) build_tables(o) else NULL; r <- ov$res[[o]]; if (is.null(r)) r <- open_res(o, sig)
      cell <- if (is.null(r)) list("not calculated", "", "") else if (!is.null(r$err)) list("could not run", "", "") else
        list(sprintf("%.2f (%.2f to %.2f)", r$hr, r$lo, r$hi), if (r$p < 0.001) "< 0.001" else sprintf("%.3f", r$p), "")
      stale <- !is.null(r) && !identical(r$sig, sig)
      tags$tr(class = paste("pl-ov-r", if (identical(o, cur)) "on"), `data-oc` = o, onclick = "Shiny.setInputValue('pool_oc', this.getAttribute('data-oc'), {priority: 'event'})",
        tags$td(tags$b(pool_label(o))), tags$td(st$studies), tags$td(st$curves),
        tags$td(span(class = paste("dg-tag", if (st$note == "ready") "ok" else "warn"), st$note), if (stale) span(class = "dg-tag warn", "changed since")),
        tags$td(cell[[1]]), tags$td(cell[[2]]))
    }
    tagList(
      tags$table(class = "pl-ov", tags$thead(tags$tr(lapply(c("Outcome", "Studies", "Curves", "Status", "Hazard ratio (95% CI)", "p"), tags$th))),
                 tags$tbody(lapply(outs, row))),
      div(class = "downloads", tags$button(type = "button", class = "btn btn-primary btn-sm", onclick = "Shiny.setInputValue('pool_calc', Math.random(), {priority: 'event'})", "Calculate every outcome"),
          span(class = "aside", "Takes a few seconds for each outcome. Click a row to open that outcome.")))
  }
  output$pool_overview <- renderUI(overview())
  output$pool_overview2 <- renderUI(overview())
  invisible(NULL)
}
