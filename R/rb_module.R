# "Assess studies": risk of bias appraisal while reading the PDF (RoB 2, ROBINS-I V2).
# The panel lives in the Risk of bias mode; its server runs inside the screening project so it can reach the PDFs and the reviewers.

rb_panel_ui <- function() {
  nav_panel("Assess studies", value = "assess",
    div(class = "sq-step1",
      uiOutput("sq_chips"),
      uiOutput("rb_main", class = "sq-mainw")))
}

# ---- the look of the Risk of bias tab: a symbol always goes with the colour
SQ_SYM <- c(lo = "+", sc = "?", hi = "−", cr = "×")
SQ_LAB <- c(Low = "Low risk", "Low*" = "Low risk", "Some concerns" = "Some concerns", High = "High risk", Moderate = "Moderate risk", Serious = "Serious risk",
            Critical = "Critical risk", Good = "Good quality", Fair = "Fair quality", Poor = "Poor quality")
sq_lab <- function(l) if (is.null(l) || length(l) != 1 || is.na(l)) "" else if (l %in% names(SQ_LAB)) unname(SQ_LAB[l]) else as.character(l)
sq_cls <- function(l) if (!is.null(l) && length(l) == 1 && !is.na(l) && l %in% c("Good", "Fair", "Poor")) c(Good = "lo", Fair = "sc", Poor = "hi")[[l]] else rb_cls(l)
sq_circ <- function(cls, size = 26, ring = FALSE) tags$span(class = paste("sq-c", cls, if (ring) "ring"), style = sprintf("width:%dpx;height:%dpx;font-size:%dpx", size, size, round(size * 0.62)),
  if (cls %in% names(SQ_SYM)) SQ_SYM[[cls]])
SQ_PIN <- HTML('<svg width="12" height="12" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="2.4" stroke-linecap="round" stroke-linejoin="round" aria-hidden="true"><path d="M12 21s-6-5.6-6-10a6 6 0 1 1 12 0c0 4.4-6 10-6 10z"></path><circle cx="12" cy="11" r="2"></circle></svg>')

RB_TOOL_NAME <- c(rob2 = "RoB 2", robins2 = "ROBINS-I")   # Newcastle-Ottawa was taken out: RoB 2 for trials, ROBINS-I for non-randomized studies
RB_MARK <- list(rob2 = list("1.1" = c("Y", "PY"), "1.2" = c("Y", "PY"), "2.6" = c("Y", "PY"), "3.1" = c("Y", "PY"), "5.1" = c("Y", "PY")),
                rob2bad = list("1.2" = c("N", "PN"), "1.3" = c("Y", "PY"), "2.6" = c("N", "PN"), "4.1" = c("Y", "PY"), "4.2" = c("Y", "PY"), "5.2" = c("Y", "PY"), "5.3" = c("Y", "PY")),
                rob2good_n = c("1.3", "4.1", "4.2", "5.2", "5.3"))
rb_js <- function(.id, ...) paste0("Shiny.setInputValue('", .id, "',", jsonlite::toJSON(list(...), auto_unbox = TRUE), ",{priority:'event'})")
rb_h <- function(x) htmltools::htmlEscape(as.character(x))

`%|||%` <- function(x, y) if (is.na(x)) y else unname(x)
rb_server <- function(input, output, session, ctx, prefill) {
  S <- ctx$S; me <- ctx$me; cn <- ctx$cn
  toast <- reactiveVal(NULL); cur <- reactiveVal(NA_integer_); dom_i <- reactiveVal(1L); editing <- reactiveVal(""); active_q <- reactiveVal("")
  tick <- reactiveVal(0L)
  bump <- function() tick(tick() + 1L)

  # the studies of the review: those of the meta-analysis first, then those in the review only; studies added only for the discussion are not assessed
  studies <- reactive({ s <- S$ev_st; s <- s[s$kind == "review", , drop = FALSE]; ma <- cn()$ma_ids
    s$in_ma <- s$rid %in% ma; s[order(!s$in_ma, tolower(s$name)), , drop = FALSE] })
  observe({ s <- studies(); if (nrow(s) && (is.na(cur()) || !(cur() %in% s$eid))) isolate(cur(s$eid[1])) })
  row_of <- function(e) { s <- S$ev_st; i <- match(e, s$eid); if (is.na(i)) NULL else s[i, , drop = FALSE] }
  pdf_id <- function(row) ev_study_pdf_id(row)

  # ---------- stored values
  meta <- function(e, key, default = "") rb_val(S$rb, e, "*", key, default)
  set_meta <- function(e, key, v) S$rb <- rb_set(S$rb, e, "*", key, value = v)
  tool_of <- function(e) { t <- meta(e, "tool", "rob2"); if (identical(t, "nos")) "robins2" else if (t %in% names(RB_TOOL_NAME)) t else "rob2" }
  variant_of <- function(e, tool) if (tool == "rob2") (if (identical(meta(e, "variant"), "adhere")) "adhere" else "assign") else if (tool == "robins2") (if (identical(meta(e, "c4"), "Y")) "B" else "A") else "A"
  nos_design <- function(e) if (identical(meta(e, "design"), "case")) "case" else "cohort"
  doms_of <- function(e) { t <- tool_of(e); if (t == "nos") NULL else rb_domains(if (t == "robins2") "robins" else t, variant_of(e, t)) }
  k_of <- function(tool, id) paste0(tool, ":", id)
  dom_ans <- function(e, who, dom, tool = tool_of(e)) {
    rows <- rb_get(S$rb, e, who); ids <- rb_qids(dom); a <- rb_answers(rows, k_of(tool, ids)); names(a) <- ids; a
  }
  lvl_tool <- function(tool) if (tool == "rob2") "rob2" else "robins"
  # proposed + final judgement of one domain
  dom_final <- function(e, who, di) {
    tool <- tool_of(e); doms <- doms_of(e); dom <- doms[[di]]; a <- dom_ans(e, who, dom, tool)
    pr <- rb_domain_result(dom, a)
    ov <- rb_val(S$rb, e, who, k_of(tool, paste0("J:", dom$id))); note <- { i <- which(S$rb$eid == e & S$rb$who == who & S$rb$key == k_of(tool, paste0("J:", dom$id))); if (length(i)) S$rb$note[i[1]] else "" }
    lev <- if (nzchar(ov)) ov else pr$level
    if (tool != "rob2" && !is.null(lev) && !is.na(lev)) lev <- c("Some concerns" = "Moderate", High = "Serious")[lev] %|||% lev   # ROBINS scale is Low / Moderate / Serious / Critical
    list(proposed = pr, override = if (nzchar(ov)) ov else NA_character_, note = note, level = lev, why = pr$why, dom = dom, a = a)
  }
  study_levels <- function(e, who) {
    doms <- doms_of(e); if (is.null(doms)) return(NULL)
    vapply(seq_along(doms), function(i) { l <- dom_final(e, who, i)$level; if (is.null(l) || is.na(l)) NA_character_ else l }, "")
  }
  overall_final <- function(e, who) {
    tool <- tool_of(e); lv <- study_levels(e, who); if (is.null(lv)) return(NULL)
    po <- rb_overall(lv, lvl_tool(tool)); ov <- rb_val(S$rb, e, who, k_of(tool, "J:overall"))
    note <- { i <- which(S$rb$eid == e & S$rb$who == who & S$rb$key == k_of(tool, "J:overall")); if (length(i)) S$rb$note[i[1]] else "" }
    list(proposed = po, level = if (nzchar(ov)) ov else po$level, override = if (nzchar(ov)) ov else NA_character_, note = note)
  }
  # ---------- the AI's answers (kept apart from every assessor: who "*", key "ai:<tool>:<question>")
  ai_busy <- reactiveVal(integer()); ai_err <- reactiveVal(list()); rb_runner <- NULL
  ai_key <- function(tool, q) paste0("ai:", tool, ":", q)
  ai_info <- function(e, tool, q) { i <- which(S$rb$eid == e & S$rb$who == "*" & S$rb$key == ai_key(tool, q)); if (!length(i)) return(NULL)
    m <- tryCatch(jsonlite::fromJSON(S$rb$note[i[1]], simplifyVector = FALSE), error = function(x) list())
    list(a = S$rb$value[i[1]], page = S$rb$page[i[1]], why = m$why %||% "", quote = m$quote %||% "", checked = m$checked %||% "") }
  ai_ans <- function(e, tool, dom) { ids <- rb_qids(dom); a <- stats::setNames(vapply(ids, function(q) { x <- ai_info(e, tool, q); if (is.null(x)) NA_character_ else x$a }, ""), ids); a }
  ai_has <- function(e, tool) any(S$rb$eid == e & S$rb$who == "*" & startsWith(S$rb$key, paste0("ai:", tool, ":")))
  ai_dom <- function(e, di) { tool <- tool_of(e); dom <- doms_of(e)[[di]]; a <- ai_ans(e, tool, dom); if (all(is.na(a))) return(NULL)
    r <- rb_domain_result(dom, a); lev <- r$level
    if (tool != "rob2" && !is.null(lev) && !is.na(lev)) lev <- c("Some concerns" = "Moderate", High = "Serious")[lev] %|||% lev
    list(level = lev, why = r$why, a = a) }
  nos_ans <- function(e, who) { rows <- rb_get(S$rb, e, who); ids <- vapply(rb_nos_items(nos_design(e)), `[[`, "", "id"); a <- rb_answers(rows, k_of("nos", ids)); names(a) <- ids; a }
  who_list <- reactive({ w <- unique(c(me(), S$rb$who[S$rb$who != "*"])); w })

  # ---------- progress of one assessor, the step bar and the study chips
  nos_done <- function(e, w) { x <- rb_nos_score(nos_ans(e, w), nos_design(e)); !is.na(x$quality) }
  done_of <- function(w) { s <- studies(); sum(vapply(s$eid, function(e) { t <- tool_of(e); if (t == "nos") nos_done(e, w) else !any(is.na(study_levels(e, w))) }, TRUE)) }
  output$sq_bar <- renderUI({
    tick(); n <- nrow(studies()); act <- input$rev_tabs %||% "assess"; mine <- me(); others <- setdiff(who_list(), mine)
    stp <- function(i, val, t, sub) tags$button(type = "button", class = paste("sq-step", if (identical(act, val)) "on"),
      onclick = sprintf("var a=document.querySelector('#rev_tabs a[data-value=\"%s\"]'); if(a) a.click();", val),
      span(class = "sq-num", i), span(class = "sq-st", tags$strong(t), span(sub)))
    div(class = "sq-bar",
      stp(1, "assess", "Assess each study", sprintf("%d of %d %s done", done_of(mine), n, if (n == 1) "study" else "studies")),
      stp(2, "rob", "Summary and figure", "Traffic-light plot"),
      div(class = "sq-as", span("Assessing as"), span(class = "sq-who", span(class = "av you", toupper(substr(mine, 1, 2))), "You"),
        lapply(others, function(w) span(class = "sq-who sq-oth", span(class = "av", toupper(substr(w, 1, 2))), w, span(class = "sq-prog", sprintf("%d of %d", done_of(w), n)))),
        tags$button(type = "button", class = "sq-ghost", onclick = ov_go("overview", NULL, "team"), "+ Second reviewer")))
  })
  output$sq_chips <- renderUI({
    tick(); s <- studies(); e <- cur(); who <- me()
    if (!nrow(s)) return(NULL)
    state <- function(id) {
      if (tool_of(id) == "nos") { x <- rb_nos_score(nos_ans(id, who), nos_design(id)); return(if (!is.na(x$quality)) sq_cls(x$quality) else if (x$done > 0) "part" else "none") }
      lv <- study_levels(id, who); if (!any(is.na(lv))) rb_cls(overall_final(id, who)$level) else if (any(!is.na(lv))) "part" else "none"
    }
    div(class = "sq-chips", span(class = "sq-chl", "Study"),
      lapply(seq_len(nrow(s)), function(i) tags$button(type = "button", class = paste("sq-chip", if (!is.na(e) && s$eid[i] == e) "on"),
        onclick = sprintf("Shiny.setInputValue('rb_study', %d, {priority:'event'})", s$eid[i]), span(class = paste("sq-dot", state(s$eid[i]))), s$name[i])),
      span(class = "sq-chn", sprintf("The %d studies of the review: %d in the meta-analysis, then %d in the review only", nrow(s), sum(s$in_ma), sum(!s$in_ma))))
  })

  # ---------- disagreements between reviewers (answers that both gave and differ)
  rb_disagreements <- reactive({
    tick(); rb <- S$rb; rb <- rb[rb$who != "*" & !grepl(":J:|:CF$", rb$key) & nzchar(rb$value), , drop = FALSE]
    if (!nrow(rb)) return(data.frame())
    w <- unique(rb$who); if (length(w) < 2) return(data.frame())
    a <- rb[rb$who == me(), , drop = FALSE]; b <- rb[rb$who != me(), , drop = FALSE]
    m <- merge(a[, c("eid", "key", "value")], b[, c("eid", "key", "value", "who")], by = c("eid", "key"), suffixes = c("_me", "_other"))
    m[m$value_me != m$value_other, , drop = FALSE]
  })

  # ---------- PDF
  marked_n <- function(e) { tool <- tool_of(e); i <- which(S$rb$eid == e & S$rb$who == me() & startsWith(S$rb$key, paste0(tool, ":")) & !is.na(S$rb$page)); length(i) }
  output$sq_mkcount <- renderUI({ tick(); e <- cur(); if (is.na(e)) return(NULL); span(class = "sq-mkc", sprintf("%d marked", marked_n(e))) })
  output$sq_toast <- renderUI({
    t <- toast(); if (is.null(t)) return(NULL)
    div(class = "sq-toast", `data-n` = t$n, span(class = "sq-tsq"), t$text, if (!is.null(t$undo)) tags$button(type = "button", onclick = rb_js("rb_undo", n = t$n), "Undo"))
  })
  output$rb_pdf <- renderUI({
    e <- cur(); row <- row_of(e); if (is.null(row)) return(NULL)
    pid <- pdf_id(row)
    if (file.exists(ctx$pdf_path(pid)))
      tagList(div(class = "sq-pdfhead", span(class = "sq-pdfname", row$name), uiOutput("sq_mkcount", inline = TRUE)),
              div(class = "sq-markban", id = "sq_markban", hidden = NA,
                HTML('<svg width="20" height="20" viewBox="0 0 24 24" fill="none" stroke="#6B46C1" stroke-width="2" stroke-linecap="round" stroke-linejoin="round" aria-hidden="true"><path d="M12 21s-6-5.6-6-10a6 6 0 1 1 12 0c0 4.4-6 10-6 10z"></path><circle cx="12" cy="11" r="2"></circle></svg>'),
                div(class = "sq-mbt", "Where does the paper answer question ", tags$b(id = "sq_mq"), "?", tags$br(), span("Select the sentence in the PDF with the mouse. It is marked as soon as you let go.")),
                tags$button(type = "button", onclick = "rbMarkStop()", "Cancel")),
              div(class = "rb-pdfbox", pdf_viewer_ui(pid, paste0(ctx$pdf_url(pid), "?v=", row$pdf, row$status), isolate(S$hl[[as.character(pid)]]), class = "dc-pdf rb-pdfv")),
              uiOutput("sq_toast"))
    else div(class = "ft-nopdf", tags$b("This study has no PDF in the project"), p("Upload the PDF in Full text or in the Evidence tab, then come back to read it beside the questions."))
  })

  # ---------- questions
  # the mark of a question: where the paper answers it
  mark_ctl <- function(id, pg) {
    if (is.finite(pg)) span(class = "sq-mk on", tags$button(type = "button", class = "sq-mkshow", onclick = sprintf("rbShowMark('%s', %d)", id, pg), SQ_PIN, sprintf("p. %d", pg)),
      tags$button(type = "button", class = "sq-mkx", `aria-label` = "Remove this mark", onclick = rb_js("rb_unmark", q = id), HTML("&times;")))
    else tags$button(type = "button", class = "sq-mkb", onclick = sprintf("event.stopPropagation(); rbMarkStart('%s')", id), SQ_PIN, "Mark in PDF")
  }
  note_ui <- function(id, note) {
    if (identical(editing(), id)) div(class = "rb-note", tags$textarea(id = "rb_note_txt", rows = 2, placeholder = "Comment or quote from the article", onclick = "event.stopPropagation();", onblur = sprintf("Shiny.setInputValue('rb_note_save',{q:'%s',t:this.value,n:Date.now()},{priority:'event'})", id), note))
    else if (nzchar(note)) div(class = "rb-note", onclick = rb_js("rb_note_edit", q = id), note) else NULL
  }
  qcard <- function(e, tool, q, a, who, mine = TRUE) {
    id <- q$id; key <- k_of(tool, id); i <- which(S$rb$eid == e & S$rb$who == who & S$rb$key == key)
    val <- if (length(i)) S$rb$value[i[1]] else ""; pg <- if (length(i)) S$rb$page[i[1]] else NA_integer_; note <- if (length(i)) S$rb$note[i[1]] else ""
    skip <- if (is.null(q$when)) NULL else q$when(a)
    head <- tagList(span(class = "sq-qid", id), span(class = "sq-qt", q$text))
    if (!is.null(skip) && !nzchar(val)) return(div(class = "sq-q skip", div(class = "sq-qh", head), div(class = "rb-skip", "Not needed: ", skip)))
    btns <- lapply(RB_SCALE[[q$scale]], function(o) tags$span(class = paste("rb-a", if (identical(val, o)) "on"), role = "button", tabindex = 0, onclick = rb_js("rb_ans", q = id, v = o), rb_lab(o)))
    editing_now <- identical(editing(), id)
    addnote <- if (!editing_now && !nzchar(note)) span(class = "sq-cm", onclick = rb_js("rb_note_edit", q = id), "+ comment") else NULL
    oth <- NULL
    if (nzchar(val) || !isTRUE(ctx$blind())) {
      ow <- setdiff(who_list(), who); ov <- vapply(ow, function(w) rb_val(S$rb, e, w, key), ""); ov <- ov[nzchar(ov)]
      if (length(ov)) oth <- div(class = "rb-others", lapply(names(ov), function(w) span(class = paste("rb-oth", if (nzchar(val) && ov[[w]] != val) "diff"), sprintf("%s: %s", w, rb_lab(ov[[w]])))))
    }
    ai <- ai_info(e, tool, id)
    ailine <- if (!is.null(ai) && nzchar(ai$a)) div(class = paste("rb-aiq", if (identical(val, ai$a)) "same"),
        span(class = "k", "AI"), tags$b(rb_lab(ai$a)), span(class = "why", ai$why, if (is.finite(ai$page)) tags$a(class = "pg", href = "#", title = "Open this page of the PDF", onclick = sprintf("event.stopPropagation(); if (window.pvGoto) window.pvGoto('.rb-pdfbox', %d); return false;", as.integer(ai$page)), sprintf(" p. %d", as.integer(ai$page))),
          if (identical(ai$checked, "not_found")) span(class = "chk", " \u00b7 quote not found in the PDF")),
        if (identical(val, ai$a)) span(class = "ok", "\u2713 your answer") else tags$button(type = "button", class = "use", onclick = paste0("event.stopPropagation();", rb_js("rb_ai_use", q = id)), if (nzchar(val)) "Use instead" else "Use"))
    div(class = "sq-q rb-q", onclick = sprintf("rbActivate('%s')", id), `data-q` = id,
      div(class = "sq-qh", head, mark_ctl(id, pg)), div(class = "sq-pills", btns, addnote), ailine, note_ui(id, note), oth)
  }

  # ---------- judgement banner
  judge_bar <- function(title, pr, ov, note, level, key_dom, overall = FALSE) {
    has <- !is.null(level) && !is.na(level); cls <- sq_cls(level)
    head <- if (has) sprintf("%s: %s", if (!is.na(ov)) "Your judgment" else if (overall) "Overall" else "Suggested", sq_lab(level))
            else if (overall) "Overall is worked out when every domain is answered" else "Answer all the questions to get a suggestion"
    sub <- if (!has) (pr$why %||% "") else if (!is.na(ov)) tagList(sprintf("Changed from %s. ", { x <- sq_lab(pr$level); if (nzchar(x)) x else "no suggestion" }), if (nzchar(note)) note else "")
           else if (overall) "The worst of the domains, using the official algorithm. You can change it." else "From your answers, using the official algorithm. You can change it."
    div(class = paste("sq-judge", cls), sq_circ(cls, 30), div(class = "sq-jt", tags$strong(head), tags$br(), span(sub)),
      if (has || !is.na(ov)) tags$button(type = "button", class = "sq-jbtn", onclick = rb_js("rb_override", d = key_dom), if (is.na(ov)) "Your judgment: same ▾" else sprintf("Your judgment: %s ▾", sq_lab(ov))),
      if (!is.na(ov)) tags$button(type = "button", class = "sq-jlnk", onclick = rb_js("rb_override_clear", d = key_dom), "Use proposed"))
  }

  # ---------- confounder table (ROBINS-I domain 1)
  cf_get <- function(e, who) { j <- rb_val(S$rb, e, who, "robins2:CF"); if (!nzchar(j)) return(data.frame(name = character(0), variable = character(0), ctl = character(0), bias = character(0), stringsAsFactors = FALSE))
    d <- tryCatch(as.data.frame(jsonlite::fromJSON(j), stringsAsFactors = FALSE), error = function(e) NULL); if (is.null(d) || !nrow(d)) return(data.frame(name = character(0), variable = character(0), ctl = character(0), bias = character(0), stringsAsFactors = FALSE)); d }
  cf_put <- function(e, who, d) S$rb <- rb_set(S$rb, e, who, "robins2:CF", value = as.character(jsonlite::toJSON(d, dataframe = "rows")))
  cf_ui <- function(e, who) {
    d <- cf_get(e, who)
    cell <- function(i, f, v, w = NULL) tags$input(type = "text", value = v, class = "rb-cfin", onchange = rb_js_this("rb_cf", i = i, f = f), `aria-label` = f)
    sel <- function(i, f, v, ch) tags$select(class = "rb-cfin", onchange = rb_js_this("rb_cf", i = i, f = f), lapply(ch, function(x) tags$option(value = x, selected = if (identical(v, x)) NA, x)))
    rows <- lapply(seq_len(nrow(d)), function(i) div(class = paste("rb-cfr", if (identical(d$ctl[i], "No")) "warn"),
      cell(i, "name", d$name[i]), cell(i, "variable", d$variable[i]), sel(i, "ctl", d$ctl[i], c("Yes", "No")), sel(i, "bias", d$bias[i], c("None", "Upward", "Downward")),
      tags$span(class = "rb-x", title = "Remove", onclick = rb_js("rb_cf_del", i = i), HTML("&times;"))))
    div(class = "rb-cf", div(class = "rb-sect", "EVALUATE EACH CONFOUNDING FACTOR FIRST"),
      div(class = "rb-cft", div(class = "rb-cfh", span("CONFOUNDING FACTOR"), span("VARIABLE MEASURED"), span("CONTROLLED?"), span("FAILURE BIASES")), rows,
        div(class = "rb-cfadd", onclick = rb_js("rb_cf_add", a = 1), "+ Add a factor (from your protocol or identified by the authors)")))
  }
  rb_js_this <- function(.id, ...) { l <- list(...); paste0("Shiny.setInputValue('", .id, "',Object.assign(", jsonlite::toJSON(l, auto_unbox = TRUE), ",{v:this.value,n:Date.now()}),{priority:'event'})") }

  # ---------- the form (right side)
  result_row <- function(e, tool) {
    cur_r <- meta(e, "result"); od <- S$outcomes
    set <- function(v) sprintf("Shiny.setInputValue('rb_meta',{k:'result',v:%s,n:Date.now()},{priority:'event'})", jsonlite::toJSON(v, auto_unbox = TRUE))
    chips <- if (nrow(od)) lapply(seq_len(nrow(od)), function(i) tags$button(type = "button", class = paste("sq-och", if (identical(cur_r, od$name[i])) "on"), onclick = set(od$name[i]),
        span(class = "sq-od", style = paste0("background:", dc_col(od$oid[i])[1])), od$name[i])) else NULL
    txt_js <- "Shiny.setInputValue('rb_meta',{k:'result',v:this.value,n:Date.now()},{priority:'event'})"
    legacy <- if (nzchar(cur_r) && !(cur_r %in% od$name)) tags$input(type = "text", class = "rb-in", value = cur_r, onchange = txt_js) else NULL
    free <- if (!nrow(od)) tags$input(type = "text", class = "rb-in", value = cur_r, placeholder = "e.g. Mortality at 30 days, RR 0.44", onchange = txt_js) else NULL
    ver <- if (tool == "rob2") tagList(span(class = "sq-k sq-k2", "Version"), tags$select(class = "rb-in sq-sel", onchange = "Shiny.setInputValue('rb_meta',{k:'variant',v:this.value,n:Date.now()},{priority:'event'})",
        tags$option(value = "assign", selected = if (variant_of(e, tool) == "assign") NA, "Parallel-group, effect of assignment (ITT)"), tags$option(value = "adhere", selected = if (variant_of(e, tool) == "adhere") NA, "Parallel-group, effect of adhering (per-protocol)"))) else NULL
    div(class = "sq-row", span(class = "sq-k", "Result assessed"), chips, legacy, free, ver)
  }
  output$rb_form <- renderUI({
    tick(); e <- cur(); row <- row_of(e); if (is.null(row)) return(NULL)
    who <- me(); tool <- tool_of(e)
    tseg <- div(class = "sq-seg", lapply(names(RB_TOOL_NAME), function(t) tags$button(type = "button", class = if (t == tool) "on", onclick = rb_js("rb_tool", t = t), RB_TOOL_NAME[[t]])))
    busy <- e %in% ai_busy(); err <- ai_err()[[as.character(e)]]; has_ai <- tool != "nos" && ai_has(e, tool); pdf_ok <- file.exists(ctx$pdf_path(pdf_id(row)))
    aibtn <- if (tool == "nos") span(class = "sq-hint", "The AI suggestions work with RoB 2 and ROBINS-I.")
      else if (busy) span(class = "rb-aist", span(class = "pm-spin", `aria-hidden` = "true"), "The AI is assessing this study\u2026")
      else tags$button(type = "button", class = "rb-aibtn", disabled = if (!pdf_ok) NA, title = if (!pdf_ok) "Upload the PDF of this study first." else sprintf("The AI answers every signalling question of %s from the article, with the reason and the page. The judgments come from the official algorithm. You decide.", RB_TOOL_NAME[[tool]]),
          onclick = rb_js("rb_ai_go", e = e), if (has_ai) "Ask the AI again" else sprintf("Suggest with AI (%s rules)", RB_TOOL_NAME[[tool]]))
    card <- function(...) div(class = "sq-card sq-card1", div(class = "sq-row", span(class = "sq-k", "Tool"), tseg, span(class = "sq-hint", rb_suggest(e)), aibtn),
      if (!is.null(err)) div(class = "rb-aierr", err), ...)
    if (tool == "nos") return(tagList(card(result_row(e, tool)), div(class = "sq-scroll", `data-key` = paste(e, "nos"), nos_ui(e, who))))
    variant <- variant_of(e, tool); doms <- doms_of(e); all_on <- dom_i() > length(doms); di <- min(dom_i(), length(doms)); dom <- doms[[di]]
    pre <- if (tool == "robins2") div(class = "rb-info rb-pre", tags$b("Before you start "), span(class = "rb-hintt", "(agreed once, shared by all assessors)"),
        div(class = "rb-prerow",
          span("Target trial: ", tags$input(type = "text", class = "rb-in", value = meta(e, "target"), placeholder = "e.g. PCI vs CABG in multivessel disease", onchange = "Shiny.setInputValue('rb_meta',{k:'target',v:this.value,n:Date.now()},{priority:'event'})")),
          span("Does the analysis account for switches or deviations during follow-up (per-protocol effect)? ", tags$select(class = "rb-in", onchange = "Shiny.setInputValue('rb_meta',{k:'c4',v:this.value,n:Date.now()},{priority:'event'})",
            tags$option(value = "N", selected = if (variant == "A") NA, "No: intention-to-treat (Variant A)"), tags$option(value = "Y", selected = if (variant == "B") NA, "Yes: per-protocol (Variant B)"))))) else NULL
    levs <- lapply(seq_along(doms), function(i) dom_final(e, who, i)$level)
    ov <- overall_final(e, who)
    dots <- lapply(seq_along(doms), function(i) { l <- levs[[i]]; a <- dom_ans(e, who, doms[[i]], tool); part <- (is.null(l) || is.na(l)) && any(!is.na(a) & nzchar(a))
      tags$button(type = "button", class = paste("sq-dom", if (!all_on && i == di) "on"), onclick = rb_js("rb_dom", i = i), sq_circ(sq_cls(l), 26, part), tags$strong(doms[[i]]$short), span(doms[[i]]$title)) })
    dots[[length(dots) + 1]] <- tags$button(type = "button", class = paste("sq-dom", if (all_on) "on"), onclick = rb_js("rb_dom", i = length(doms) + 1L), sq_circ(sq_cls(ov$level), 26), tags$strong("All"), span("Overall"))
    body <- if (all_on) {
      tagList(div(class = "sq-dt", "Overall risk of bias"),
        judge_bar("Overall", ov$proposed, ov$override, ov$note, ov$level, "overall", overall = TRUE),
        { al <- lapply(seq_along(doms), function(i) ai_dom(e, i)); if (all(!vapply(al, is.null, TRUE))) { ao <- rb_overall(vapply(al, function(z) z$level %||% NA_character_, ""), lvl_tool(tool))
          div(class = paste("rb-aidom", sq_cls(ao$level)), sq_circ(sq_cls(ao$level), 22), div(class = "t", tags$b(sprintf("AI suggests overall: %s", if (is.na(ao$level)) "no judgment" else sq_lab(ao$level))), span(sprintf(" \u00b7 %s", ao$why)))) } },
        div(class = "rb-ovtab", lapply(seq_along(doms), function(i) { l <- levs[[i]]; div(class = "rb-ovrow", onclick = rb_js("rb_dom", i = i), span(doms[[i]]$short), span(doms[[i]]$name), if (is.null(l) || is.na(l)) span(class = "rb-jd na", "Not yet") else span(class = paste("rb-jd", rb_cls(l)), sq_lab(l))) })))
    } else {
      df <- dom_final(e, who, di); a <- df$a
      tagList(div(class = "sq-dt", sprintf("Domain %s: %s", sub("D", "", dom$id), paste0(tolower(substr(dom$name, 1, 1)), substring(dom$name, 2)))),
        judge_bar(dom$title, df$proposed, df$override, df$note, df$level, dom$id),
        { ad <- ai_dom(e, di); if (!is.null(ad)) { same <- identical(unname(ad$a[!is.na(ad$a)]), unname(df$a[!is.na(ad$a)]))
          div(class = paste("rb-aidom", sq_cls(ad$level)), sq_circ(sq_cls(ad$level), 22), div(class = "t", tags$b(sprintf("AI suggests: %s", if (is.null(ad$level) || is.na(ad$level)) "no judgment" else sq_lab(ad$level))),
              span(sprintf(" \u00b7 %s", ad$why)), div(class = "s", "From the AI's answers below, by the official algorithm of the tool. Read each reason and keep or change it.")),
            if (same) span(class = "ok", "\u2713 your answers") else tags$button(type = "button", class = "use", onclick = rb_js("rb_ai_use_dom", d = di), "Use all the AI answers")) } },
        if (tool == "robins2" && dom$id == "D1") cf_ui(e, who),
        lapply(dom$qs, function(q) qcard(e, tool, q, a, who)))
    }
    nxt <- if (all_on) "Save, next study" else if (di < length(doms)) sprintf("Next: %s %s →", doms[[di + 1]]$short, doms[[di + 1]]$title) else "Next: overall →"
    all_done <- !any(vapply(levs, function(l) is.null(l) || is.na(l), TRUE))   # "Save, next study" only once every domain has a judgement
    save_next <- paste0(rb_js("rb_nextstudy", a = 1), ";document.getElementById('scr_save').click()")
    foot <- div(class = "sq-foot",
      if (!all_on) tags$button(type = "button", class = "sq-next", onclick = rb_js("rb_dom", i = di + 1L), nxt),
      if (all_done) tags$button(type = "button", class = if (all_on) "sq-next" else "sq-ghost2", onclick = save_next, "Save, next study"),
      span(class = "sq-hint", "Answers are saved as you click"))
    tagList(card(result_row(e, tool), pre), div(class = "sq-doms", style = sprintf("--n:%d", length(dots)), dots),
      div(class = "sq-scroll", `data-key` = paste(e, dom_i()), body, foot))
  })
  rb_suggest <- function(e) {
    cd <- tryCatch(ev_card_from_json(S$ev_st$card[match(e, S$ev_st$eid)]), error = function(x) NULL); des <- tryCatch(cd$design$value %||% cd$design %||% "", error = function(x) "")
    des <- if (is.list(des)) "" else as.character(des)
    if (grepl("random|RCT|trial", des, ignore.case = TRUE)) "Suggested for this design: RoB 2 (randomized)" else if (grepl("cohort|observ|case|registry|retrospec", des, ignore.case = TRUE)) "Suggested for this design: ROBINS-I (non-randomized)" else "Pick the tool that fits the study design"
  }

  # ---------- Newcastle-Ottawa
  nos_ui <- function(e, who) {
    des <- nos_design(e); a <- nos_ans(e, who); sc <- rb_nos_score(a, des); it <- rb_nos_items(des); doms <- c("Selection", "Comparability", if (des == "cohort") "Outcome" else "Exposure")
    star <- function(n, mx) HTML(paste0(strrep("&#9733;", n), strrep("&#9734;", mx - n)))
    dom_block <- function(d) {
      its <- Filter(function(x) x$dom == d, it); k <- if (d == "Selection") sc$sel else if (d == "Comparability") sc$comp else sc$out; mx <- if (d == "Comparability") 2 else if (d == "Selection") 4 else 3
      tagList(div(class = "rb-nosh", div(class = "sq-dt", d), span(class = "rb-stars", star(k, mx))),
        lapply(its, function(x) { cur <- a[[x$id]]; i <- which(S$rb$eid == e & S$rb$who == who & S$rb$key == k_of("nos", x$id)); note <- if (length(i)) S$rb$note[i[1]] else ""; pg <- if (length(i)) S$rb$page[i[1]] else NA_integer_
          div(class = "sq-q rb-q", `data-q` = x$id, onclick = sprintf("rbActivate('%s')", x$id), div(class = "sq-qh", span(class = "sq-qt", tags$b(x$text)), mark_ctl(x$id, pg)),
            lapply(seq_along(x$opts), function(k) div(class = "rb-nosopt", role = "radio", `aria-checked` = identical(as.character(cur), as.character(k)), onclick = rb_js("rb_nos", q = x$id, k = k),
              span(class = paste("rb-radio", if (identical(as.character(cur), as.character(k))) "on")), span(class = "rb-nost", x$opts[[k]]$text), span(class = "rb-nostar", if (x$opts[[k]]$star) HTML("&#9733;")))),
            if (identical(editing(), x$id)) note_ui(x$id, note) else if (nzchar(note)) note_ui(x$id, note) else span(class = "sq-cm", onclick = rb_js("rb_note_edit", q = x$id), "+ comment")) }))
    }
    q <- sc$quality; cls <- if (is.na(q)) "na" else sq_cls(q)
    tagList(div(class = paste("sq-judge", cls), sq_circ(cls, 30),
        div(class = "sq-jt", tags$strong(if (!is.na(q)) sprintf("%d of 9 stars: %s", sc$total, sq_lab(q)) else sprintf("%d of 9 stars so far", sc$total)), tags$br(),
            span(if (!is.na(q)) "Good quality: 3 or 4 stars in selection, 1 or 2 in comparability and 2 or 3 in outcome or exposure (AHRQ thresholds)." else sprintf("%d of %d items answered", sc$done, sc$n)))),
      div(class = "rb-info", span(tags$b("Design: "), div(class = "rb-seg sm", span(class = if (des == "cohort") "on", role = "button", onclick = rb_js("rb_nosdesign", d = "cohort"), "Cohort"), span(class = if (des == "case") "on", role = "button", onclick = rb_js("rb_nosdesign", d = "case"), "Case-control")))),
      lapply(doms, dom_block),
      div(class = "sq-foot", if (!is.na(q)) tags$button(type = "button", class = "sq-next", onclick = paste0(rb_js("rb_nextstudy", a = 1), ";document.getElementById('scr_save').click()"), "Save, next study"), span(class = "sq-hint", "Answers are saved as you click")))
  }

  output$rb_main <- renderUI({
    s <- studies()
    if (!nrow(s)) return(div(class = "empty", h2("No studies to assess yet"), p("Studies marked as included in Full text appear here. You can also add a study with its PDF in the Evidence tab.")))
    div(class = "sq-grid", div(class = "sq-pdfpanel", uiOutput("rb_pdf")), div(class = "sq-right", uiOutput("rb_form")))
  })

  # ---------- events
  observeEvent(input$rb_study, { e <- suppressWarnings(as.integer(unlist(input$rb_study))[1]); if (!is.na(e)) { cur(e); dom_i(1L); active_q(""); editing("") } })
  observeEvent(input$rb_nextstudy, { s <- studies(); k <- match(cur(), s$eid); if (is.na(k)) return(); cur(s$eid[(k %% nrow(s)) + 1L]); dom_i(1L); active_q(""); editing(""); bump() })
  observeEvent(input$rb_tool, { e <- cur(); if (!is.na(e)) { set_meta(e, "tool", input$rb_tool$t); dom_i(1L); bump() } })
  observeEvent(input$rb_dom, { dom_i(as.integer(input$rb_dom$i)); active_q(""); editing("") })
  observeEvent(input$rb_meta, { e <- cur(); m <- input$rb_meta; if (!is.na(e)) { set_meta(e, m$k, m$v); if (m$k %in% c("variant", "c4", "result")) bump() } })
  observeEvent(input$rb_nosdesign, { e <- cur(); if (!is.na(e)) { set_meta(e, "design", input$rb_nosdesign$d); bump() } })
  observeEvent(input$rb_focus, { active_q(as.character(input$rb_focus)) })
  # ---------- the AI: answer the signalling questions of one study, in the background
  rb_get_runner <- function() {
    r <- getOption("ponderis.ai_runner")
    if (identical(r, "sync")) return(function(job, done) done(rb_ai_job(job, transport = getOption("ponderis.ai_transport", ai_http_transport))))
    if (is.function(r)) return(r)
    if (is.null(rb_runner)) { dir <- normalizePath("."); waiting <- list()
      task <- ExtendedTask$new(function(job) mirai::mirai({ for (f in c("helpers.R", "ai_client.R", "ai_extract.R", "rb_ai.R")) source(file.path(dir, "R", f)); rb_ai_job(job) }, job = job, dir = dir))
      observeEvent(task$status(), { st <- task$status(); if (!st %in% c("success", "error") || !length(waiting)) return(); cb <- waiting[[1]]; waiting <<- waiting[-1]; cb(tryCatch(task$result(), error = function(x) NULL)) })
      rb_runner <<- function(job, done) { waiting[[length(waiting) + 1]] <<- done; task$invoke(job) } }
    rb_runner
  }
  observeEvent(input$rb_ai_go, {
    e <- suppressWarnings(as.integer(input$rb_ai_go$e)); row <- row_of(e); if (is.null(row) || e %in% ai_busy()) return()
    ai <- ctx$ai; if (is.null(ai) || !ai$ready()) { showNotification(if (is.null(ai)) "The AI is not available." else ai$reason(), type = "warning", duration = 8); return() }
    tool <- tool_of(e); if (tool == "nos") return(); path <- ctx$pdf_path(pdf_id(row)); if (!file.exists(path)) { showNotification("Upload the PDF of this study first.", type = "warning"); return() }
    qs <- list(); for (d in doms_of(e)) for (q in d$qs) qs[[length(qs) + 1]] <- list(id = q$id, domain = paste(d$short, d$title), text = q$text, allowed = as.list(RB_SCALE[[q$scale]]))
    q <- S$q; lab <- c(p = "Population", i = "Intervention", c = "Comparator", o = "Outcome", t = "Time or design")
    topic <- paste(vapply(names(lab), function(k) { v <- trimws(as.character(q[[k]] %||% "")); if (nzchar(v)) sprintf("%s: %s%s", lab[[k]], v, q_syn_line(q, k)) else "" }, "")[nzchar(vapply(names(lab), function(k) trimws(as.character(q[[k]] %||% "")), ""))], collapse = "\n")
    variant <- variant_of(e, tool); vtxt <- if (tool == "rob2") (if (variant == "adhere") "effect of adhering to the intervention (per-protocol)" else "effect of assignment to the intervention (intention-to-treat)") else (if (variant == "B") "Variant B: per-protocol effect" else "Variant A: intention-to-treat effect")
    job <- list(path = path, tool = tool, questions = qs, result = meta(e, "result"), variant = vtxt, target = meta(e, "target"), topic = topic, key = ai$key(), model = ai$model())
    ai_busy(union(ai_busy(), e)); er <- ai_err(); er[[as.character(e)]] <- NULL; ai_err(er)
    rb_get_runner()(job, function(r) {
      ai_busy(setdiff(isolate(ai_busy()), e))
      if (is.null(r)) r <- list(ok = FALSE, message = "The background worker stopped. Try again.")
      if (isTRUE(r$called)) ai$record_usage(r$usage, job$model)
      if (!isTRUE(r$ok)) { er <- isolate(ai_err()); er[[as.character(e)]] <- as.character(r$message %||% "The AI could not assess this study."); ai_err(er); bump(); return() }
      rb <- isolate(S$rb); rb <- rb[!(rb$eid == e & rb$who == "*" & startsWith(rb$key, paste0("ai:", tool, ":"))), , drop = FALSE]
      for (x in r$answers) rb <- rb_set(rb, e, "*", ai_key(tool, x$q), value = x$a, page = if (is.na(x$page)) NULL else x$page,
                                        note = as.character(jsonlite::toJSON(list(why = x$why, quote = x$quote, checked = x$checked), auto_unbox = TRUE)))
      S$rb <- rb; bump()
    })
  })
  # use the AI's answer for one question, or all of them for one domain (the person can change any of them afterwards)
  observeEvent(input$rb_ai_use, { e <- cur(); tool <- tool_of(e); x <- ai_info(e, tool, as.character(input$rb_ai_use$q)); req(!is.null(x))
    S$rb <- rb_set(S$rb, e, me(), k_of(tool, input$rb_ai_use$q), value = x$a, page = if (is.finite(x$page)) x$page else NULL, note = x$why); active_q(input$rb_ai_use$q); bump() })
  observeEvent(input$rb_ai_use_dom, { e <- cur(); tool <- tool_of(e); dom <- doms_of(e)[[as.integer(input$rb_ai_use_dom$d)]]; rb <- S$rb
    for (q in rb_qids(dom)) { x <- ai_info(e, tool, q); if (is.null(x) || !nzchar(x$a)) next; rb <- rb_set(rb, e, me(), k_of(tool, q), value = x$a, page = if (is.finite(x$page)) x$page else NULL, note = x$why) }
    S$rb <- rb; bump() })
  observeEvent(input$rb_ans, {
    e <- cur(); x <- input$rb_ans; who <- me(); tool <- tool_of(e); key <- k_of(tool, x$q)
    old <- rb_val(S$rb, e, who, key); new <- if (identical(old, x$v)) "" else x$v
    S$rb <- rb_set(S$rb, e, who, key, value = new); active_q(x$q)
    bump()
  })
  observeEvent(input$rb_nos, { e <- cur(); x <- input$rb_nos; who <- me(); key <- k_of("nos", x$q); old <- rb_val(S$rb, e, who, key); S$rb <- rb_set(S$rb, e, who, key, value = if (identical(old, as.character(x$k))) "" else as.character(x$k)); active_q(x$q); bump() })
  observeEvent(input$rb_pagenow, { e <- cur(); x <- input$rb_pagenow; if (is.na(e) || is.null(x$p)) return(); who <- me(); key <- k_of(tool_of(e), x$q)
    S$rb <- rb_set(S$rb, e, who, key, page = x$p); bump() })
  observeEvent(input$rb_note_edit, { editing(input$rb_note_edit$q); active_q(input$rb_note_edit$q); bump() })
  observeEvent(input$rb_note_save, { e <- cur(); x <- input$rb_note_save; who <- me(); key <- k_of(tool_of(e), x$q); S$rb <- rb_set(S$rb, e, who, key, note = trimws(x$t %||% "")); editing(""); bump() })
  # a passage selected in the PDF becomes the mark of the question: its page and its words
  prev_of <- function(e, who, key) { i <- which(S$rb$eid == e & S$rb$who == who & S$rb$key == key); list(page = if (length(i)) S$rb$page[i[1]] else NA_integer_, note = if (length(i)) S$rb$note[i[1]] else "") }
  put_toast <- function(text, e, who, key, prev) toast(list(n = as.numeric(Sys.time()) * 1000, text = text, undo = list(e = e, who = who, key = key, prev = prev)))
  observeEvent(input$rb_mark, {
    e <- cur(); x <- input$rb_mark; q <- if (nzchar(x$q %||% "")) x$q else active_q(); if (is.na(e) || !nzchar(q %||% "")) { showNotification("Press Mark in PDF on a question first, then select the passage.", type = "warning"); return() }
    who <- me(); key <- k_of(tool_of(e), q); txt <- trimws(x$text %||% ""); pg <- suppressWarnings(as.integer(x$page))
    if (!nzchar(txt) && !is.finite(pg)) return()
    prev <- prev_of(e, who, key)
    if (nzchar(txt)) { if (nchar(txt) > 400) txt <- paste0(substr(txt, 1, 397), "...")
      S$rb <- rb_set(S$rb, e, who, key, note = if (nzchar(prev$note) && is.na(prev$page)) paste0(prev$note, " | ", txt) else txt) }
    if (is.finite(pg)) S$rb <- rb_set(S$rb, e, who, key, page = pg)
    put_toast(sprintf("Saved for %s%s", q, if (is.finite(pg)) sprintf(" · page %d", pg) else ""), e, who, key, prev); bump() })
  observeEvent(input$rb_unmark, {
    e <- cur(); q <- input$rb_unmark$q; if (is.na(e)) return(); who <- me(); key <- k_of(tool_of(e), q); prev <- prev_of(e, who, key)
    S$rb <- rb_set(S$rb, e, who, key, page = NA_integer_, note = ""); put_toast(sprintf("Removed the mark for %s", q), e, who, key, prev); bump() })
  observeEvent(input$rb_undo, {
    t <- toast(); u <- t$undo; if (is.null(u) || !identical(as.numeric(input$rb_undo$n), as.numeric(t$n))) return()
    S$rb <- rb_set(S$rb, u$e, u$who, u$key, page = u$prev$page, note = u$prev$note); toast(NULL); bump() })
  # the marks of this study, drawn in purple on the PDF
  observe({
    tick(); e <- cur(); if (is.na(e)) return(); who <- me(); tool <- tool_of(e)
    d <- S$rb[S$rb$eid == e & S$rb$who == who & startsWith(S$rb$key, paste0(tool, ":")) & !is.na(S$rb$page) & nzchar(S$rb$note), , drop = FALSE]
    mk <- unlist(lapply(seq_len(nrow(d)), function(i) lapply(strsplit(d$note[i], " | ", fixed = TRUE)[[1]], function(q) list(k = sub("^[^:]*:", "", d$key[i]), q = q, p = d$page[i], c = "rb"))), recursive = FALSE)
    session$sendCustomMessage("rb_marks", list(eid = e, marks = if (is.null(mk)) list() else mk))
  })
  # override of a domain judgement, with a justification
  observeEvent(input$rb_override, {
    e <- cur(); d <- input$rb_override$d; tool <- tool_of(e); lv <- if (tool == "rob2") RB_LEVELS$rob2 else c(RB_LEVELS$robins)
    if (tool == "robins2" && !identical(d, "overall")) lv <- RB_LEVELS$robins
    cur_o <- rb_val(S$rb, e, me(), k_of(tool, paste0("J:", d)))
    showModal(modalDialog(title = "Override the judgment", easyClose = TRUE,
      p("The proposed judgment follows the official algorithm. Change it when you have a reason, and write the reason."),
      selectInput("rb_ov_level", "Judgment", choices = stats::setNames(lv, rb_lab(lv)), selected = if (nzchar(cur_o)) cur_o else NULL),
      textAreaInput("rb_ov_note", "Why", rows = 3, width = "100%"), footer = tagList(modalButton("Cancel"), actionButton("rb_ov_ok", "Save judgment", class = "btn-primary"))))
    S$rb_ov_target <- d })
  observeEvent(input$rb_ov_ok, { e <- cur(); d <- S$rb_ov_target; tool <- tool_of(e)
    S$rb <- rb_set(S$rb, e, me(), k_of(tool, paste0("J:", d)), value = input$rb_ov_level, note = trimws(input$rb_ov_note %||% "")); removeModal(); bump() })
  observeEvent(input$rb_override_clear, { e <- cur(); d <- input$rb_override_clear$d; S$rb <- rb_clear(S$rb, e, me(), k_of(tool_of(e), paste0("J:", d))); bump() })
  # confounder table
  observeEvent(input$rb_cf_add, { e <- cur(); d <- cf_get(e, me()); d[nrow(d) + 1, ] <- c("", "", "Yes", "None"); cf_put(e, me(), d); bump() })
  observeEvent(input$rb_cf, { e <- cur(); x <- input$rb_cf; d <- cf_get(e, me()); i <- as.integer(x$i); if (i >= 1 && i <= nrow(d)) { d[[x$f]][i] <- x$v; cf_put(e, me(), d); if (x$f %in% c("ctl", "bias")) bump() } })
  observeEvent(input$rb_cf_del, { e <- cur(); d <- cf_get(e, me()); i <- as.integer(input$rb_cf_del$i); if (i >= 1 && i <= nrow(d)) { cf_put(e, me(), d[-i, , drop = FALSE]); bump() } })

  # ---------- summary across studies (the Summary and figure step)
  summary_rows <- reactive({
    tick(); s <- studies(); who <- me()
    lapply(seq_len(nrow(s)), function(i) { e <- s$eid[i]; t <- tool_of(e)
      if (t == "nos") { x <- rb_nos_score(nos_ans(e, who), nos_design(e)); list(eid = e, name = s$name[i], tool = t, nos = x, levels = NULL, overall = x$quality) }
      else { lv <- study_levels(e, who); ov <- overall_final(e, who); list(eid = e, name = s$name[i], tool = t, levels = lv, overall = ov$level, nos = NULL) } })
  })
  if (!is.null(ctx$reg)) ctx$reg$rb_rows <- summary_rows
  # the tool whose table and figure are showing: the one the person picked, else the one most studies use
  s2_tool <- reactiveVal(NULL)
  tool_now <- reactive({
    t <- s2_tool(); if (!is.null(t)) return(t)
    have <- vapply(summary_rows(), `[[`, "", "tool"); if (!length(have)) return("rob2")
    tb <- table(factor(have, names(RB_TOOL_NAME))); names(RB_TOOL_NAME)[which.max(tb)]
  })
  observeEvent(input$rb_s2tool, s2_tool(input$rb_s2tool$t))
  # GRADE reads every outcome of the project, pooled in the background with the settings saved for it in Analysis
  gr_cache <- new.env()
  all_fits <- function() {
    ids <- ctx$cn()$ma_ids; if (!length(ids)) return(list())
    a <- S$records[match(ids, S$records$id), ]
    nm <- vapply(seq_along(ids), function(i) { r <- S$ft[S$ft$id == ids[i], ]; if (nrow(r) && nzchar(r$study[1])) r$study[1] else scr_default_study(a$authors[i], a$year[i]) }, "")
    tryCatch(wr_fit_all(S, data.frame(id = ids, study = nm, stringsAsFactors = FALSE), gr_cache), error = function(e) list())
  }
  # the design of the included studies, for the starting point of GRADE: the tool chosen in Risk of bias when there is one,
  # otherwise what the studies say they are (the study card of Evidence, or the design words of the title and abstract)
  design_hint <- reactive({
    s <- studies(); if (!nrow(s)) return("")
    set <- S$rb[S$rb$who == "*" & S$rb$key == "tool" & S$rb$eid %in% s$eid, , drop = FALSE]
    if (nrow(set)) { tb <- table(ifelse(set$value == "rob2", "rct", "robins")); return(names(tb)[which.max(tb)]) }
    one <- vapply(seq_len(nrow(s)), function(i) {
      cd <- tryCatch(ev_card_from_json(s$card[i]), error = function(e) NULL); des <- tryCatch(as.character(ev_field(cd, "design")$value %||% ""), error = function(e) "")
      if (grepl("random", des, ignore.case = TRUE) && !grepl("non-?random", des, ignore.case = TRUE)) return("rct")
      if (grepl("cohort|observ|retrospect|prospective|registry|case", des, ignore.case = TRUE)) return("nrs")
      rid <- s$rid[i]; if (is.na(rid)) return("")
      fcd <- tryCatch(ft_card_from_json(S$ftai[[as.character(rid)]]), error = function(e) NULL); fd <- as.character(fcd$fields$design$value %||% "")
      if (grepl("random", fd, ignore.case = TRUE) && !grepl("non-?random", fd, ignore.case = TRUE)) return("rct")
      if (grepl("cohort|observ|retrospect|prospective|registry|case", fd, ignore.case = TRUE)) return("nrs")
      ti <- tryCatch(ta_item_from_json(S$taai[[as.character(rid)]])$type, error = function(e) NULL) %||% ""
      if (identical(ti, "rct")) return("rct"); if (ti %in% c("cohort", "case_control", "cross_sectional", "case_series")) return("nrs")
      rec <- S$records[match(rid, S$records$id), , drop = FALSE]; if (!nrow(rec) || is.na(rec$id)) return("")
      ty <- ta_local_type(rec$title, rec$abstract)$type; if (identical(ty, "rct")) return("rct"); if (ty %in% c("cohort", "case_control", "cross_sectional", "case_series")) return("nrs")
      txt <- tolower(paste(rec$title, rec$abstract))
      if (grepl("retrospective|retrospectively|propensity|registry|database|single[- ]cent|consecutive patients|were reviewed|chart review|observational", txt)) "nrs" else "" }, "")
    one <- one[nzchar(one)]; if (!length(one)) return(""); tb <- table(one); names(tb)[which.max(tb)]
  })
  observe({ prefill(list(rows = summary_rows(), tool = tool_now(), design = design_hint(), outs = S$outcomes[, intersect(c("oid", "name", "type"), names(S$outcomes)), drop = FALSE], q = S$q, fits = all_fits, gget = function() S$grade %||% "", gset = function(x) S$grade <- x)) })

  sq_domdefs <- function(tool) rb_domains(if (tool == "robins2") "robins" else tool, if (tool == "rob2") "assign" else "A")
  output$rb_summary <- renderUI({
    rows <- summary_rows(); tool <- tool_now(); nt <- length(rows)
    if (!nt) return(div(class = "empty", h2("No studies to assess yet"), p("Studies marked as included in Full text appear here.")))
    mine <- Filter(function(r) r$tool == tool, rows); other <- nt - length(mine)
    dd <- if (tool == "nos") NULL else sq_domdefs(tool); nd <- if (tool == "nos") 3L else length(dd)
    heads <- if (tool == "nos") c("SELECTION", "COMPARABILITY", "OUTCOME") else vapply(dd, function(d) d$short, "")
    grid <- sprintf("grid-template-columns:1.7fr repeat(%d,.7fr) .8fr", nd)
    cell <- function(l) tags$span(class = "sq-cell", sq_circ(sq_cls(l), 28))
    body <- lapply(mine, function(r) {
      cells <- if (tool == "nos") list(tags$span(class = "sq-cell", span(class = "sq-star", sprintf("%d ★", r$nos$sel))), tags$span(class = "sq-cell", span(class = "sq-star", sprintf("%d ★", r$nos$comp))), tags$span(class = "sq-cell", span(class = "sq-star", sprintf("%d ★", r$nos$out))))
               else lapply(seq_len(nd), function(j) cell(if (j <= length(r$levels)) r$levels[j] else NA))
      ov <- if (tool == "nos") tags$span(class = "sq-cell", if (is.na(r$overall)) sq_circ("na", 28) else tagList(sq_circ(sq_cls(r$overall), 28), span(class = "sq-star", sprintf(" %d/9", r$nos$total)))) else cell(r$overall)
      div(class = "sq-trow", style = grid, onclick = sprintf("Shiny.setInputValue('rb_study', %d, {priority:'event'}); var a=document.querySelector('#rev_tabs a[data-value=\"assess\"]'); if(a) a.click();", r$eid), tags$span(class = "sq-sn", r$name), cells, ov)
    })
    dis <- rb_disagreements(); oth <- setdiff(who_list(), me())
    cmp <- if (length(oth)) div(class = "sq-cmp", tags$b(sprintf("Compare with %s: ", oth[1])),
      if (!nrow(dis)) "no answers differ so far." else sprintf("%d %s differ. Open the study to agree on one.", nrow(dis), if (nrow(dis) == 1) "answer" else "answers"))
    pill <- function(cls, lab) span(class = paste("sq-leg", cls), sq_circ(cls, 16), lab)
    tagList(
      div(class = "sq-s2h", div(class = "sq-s2t", "Your assessments, study by study"), span(class = "sq-hint", "Click a row to open that study."),
        div(class = "sq-seg sq-s2seg", lapply(names(RB_TOOL_NAME), function(t) tags$button(type = "button", class = if (t == tool) "on", onclick = rb_js("rb_s2tool", t = t), RB_TOOL_NAME[[t]])))),
      div(class = "sq-thead", style = grid, span("STUDY"), lapply(heads, function(h) span(class = "sq-hc", h)), span(class = "sq-hc", if (tool == "nos") "QUALITY" else "OVERALL")),
      div(class = "sq-tbody", if (length(mine)) body else div(class = "sq-none", sprintf("No study is assessed with %s. Choose the tool for a study in step 1.", RB_TOOL_NAME[[tool]]))),
      div(class = "sq-legs", pill("lo", "Low"), pill("sc", "Some concerns / Moderate"), pill("hi", "High / Serious"), pill("na", "Not assessed yet")),
      cmp,
      div(class = "sq-s2f", span(sprintf("%d %s from Data collection.", nt, if (nt == 1) "study" else "studies")),
        tags$a(href = "#", onclick = "document.querySelector('input[name=\"mode\"][value=\"evidence\"]').click(); return false;", "+ Add a study that is not in the project"),
        if (other > 0) span(sprintf("%d %s another tool.", other, if (other == 1) "study uses" else "studies use")),
        span(class = "sq-fr", "The overall judgment is the worst domain (RoB 2, ROBINS-I) or the star cut-offs (Newcastle-Ottawa). Change it in step 1.")))
  })
  output$sq_bars <- renderUI({
    rows <- Filter(function(r) r$tool == tool_now(), summary_rows()); tool <- tool_now()
    seg <- function(k, n, tot) { pc <- if (tot) round(100 * n / tot) else 0; span(class = paste("sq-seg3", k), style = sprintf("width:%d%%", pc), if (pc >= 15) sprintf("%d%%", pc)) }
    if (tool == "nos") {
      q <- vapply(rows, function(r) if (is.na(r$overall)) NA_character_ else as.character(r$overall), ""); q <- q[!is.na(q)]; tot <- length(q)
      N <- length(rows)
      bars <- div(class = "sq-bar3", span(class = "sq-bl", tags$strong("Quality"), " of the studies", span(class = "sq-bn", sprintf(" %d of %d scored", tot, N))), div(class = "sq-bt3", seg("lo", sum(q == "Good"), N), seg("sc", sum(q == "Fair"), N), seg("hi", sum(q == "Poor"), N), seg("na", N - tot, N)))
    } else {
      dd <- sq_domdefs(tool); lv <- lapply(rows, `[[`, "levels")
      bars <- lapply(seq_along(dd), function(j) { col <- vapply(lv, function(l) if (j <= length(l) && !is.na(l[j])) l[j] else NA_character_, ""); col <- col[!is.na(col)]; tot <- length(col)
        cl <- vapply(col, rb_cls, "")
        N <- length(rows)   # every study of this tool: the ones not judged yet stay grey, so a share is never read off a few studies
        div(class = "sq-bar3", span(class = "sq-bl", tags$strong(dd[[j]]$short), " ", dd[[j]]$title, span(class = "sq-bn", sprintf(" %d of %d judged", tot, N))), div(class = "sq-bt3", seg("lo", sum(cl == "lo"), N), seg("sc", sum(cl == "sc"), N), seg("hi", sum(cl %in% c("hi", "cr")), N), seg("na", N - tot, N))) })
    }
    tagList(div(class = "sq-s2h", div(class = "sq-s2t", "The figure"), span(class = "sq-hint", "drawn from the judgments on the left")),
      div(class = "sq-sub", if (tool == "nos") "Share of studies by quality" else "Share of studies at each level, by domain"), div(class = "sq-bars", bars))
  })
  output$sq_drawbtn <- renderUI(tags$button(type = "button", class = "sq-next", onclick = rb_js("rb_draw", t = tool_now()), sprintf("Draw the figure for %s", RB_TOOL_NAME[[tool_now()]])))
  output$rb_dl_csv <- downloadHandler(function() paste0("risk_of_bias_answers-", format(Sys.Date(), "%Y-%m-%d"), ".csv"), function(file) {
    d <- S$rb[S$rb$who != "*", , drop = FALSE]
    nm <- S$ev_st$name[match(d$eid, S$ev_st$eid)]
    out <- data.frame(study = nm, assessor = d$who, tool = sub(":.*$", "", d$key), item = sub("^[^:]*:", "", d$key), answer = d$value, page = d$page, comment = d$note, stringsAsFactors = FALSE)
    utils::write.csv(out, file, row.names = FALSE) })
  outputOptions(output, "rb_dl_csv", suspendWhenHidden = FALSE)
  invisible(NULL)
}

# Step 2 of Risk of bias: the table of judgements, the share of studies per level, and the robvis figure when it is asked for
rb_step2_ui <- function() {
  div(class = "sq-s2",
    div(class = "sq-s2main",
      div(class = "sq-card sq-tablecard", uiOutput("rb_summary")),
      div(class = "sq-card sq-figcard",
        uiOutput("sq_bars"),
        div(class = "sq-flex"),
        conditionalPanel("output.rob_fig_on", div(class = "sq-letter", textInput("rob_letter", "Panel letter on the figure (optional)", "", placeholder = "A", width = "auto"))),
        div(class = "sq-btnrow", uiOutput("sq_drawbtn", inline = TRUE), downloadButton("rb_dl_csv", "Answers (CSV)", class = "sq-ghost2"),
          tags$button(type = "button", class = "sq-ghost2", onclick = "gdSendWriting()", "Send to Writing")),
        uiOutput("rob_note"))),
    conditionalPanel("output.rob_shown",
      div(class = "sq-card sq-figure",
        div(class = "sq-s2h", div(class = "sq-s2t", "Risk-of-bias figure"), span(class = "sq-hint", "the same judgments, drawn for a paper")),
        conditionalPanel("output.rob_fig_on", div(class = "sheet", plotOutput("rob_fig", width = "auto", height = "auto"))),
        conditionalPanel("!output.rob_fig_on",
          div(class = "sheet", plotOutput("rob_traffic", width = "auto", height = "auto")),
          conditionalPanel("output.rob_not_nos", div(class = "sheet", plotOutput("rob_summary", width = "760px", height = "380px")))),
        h3("Table"),
        tableOutput("rob_tbl"),
        div(class = "downloads", span("Download"),
          downloadButton("dl_rob_png", "Figure (PNG, 300 dpi)", class = "btn-outline-primary btn-sm"),
          downloadButton("dl_rob_tiff", "Figure (TIFF, 300 dpi)", class = "btn-outline-primary btn-sm"),
          downloadButton("dl_rob_pdf", "Figure (PDF)", class = "btn-outline-primary btn-sm"),
          downloadButton("dl_rob_csv", "Table (CSV)", class = "btn-outline-primary btn-sm")))))
}
