# "Evidence" mode: a card for each study (written by the AI from the PDF and checked against its text), a table of all the
# cards, a comparison of each outcome with your pooled results (Forest and time-to-event), an AI discussion of the PDFs, a chat, the arguments for the paper, and Word and Excel files.
# Everything is stored in the project file (S$ev_st, S$ev_notes, S$ev_draft) and shared with the team like the screening.

EV_BANDS <- c(about = "About the study", out = "Outcomes against your result", read = "Reading the result", qual = "Quality and context", use = "Use it")
EV_MAX_OUT <- 12L

ev_ui <- function() {
  div(class = "review screen ev",
    div(class = "workspace scr-ws ev-ws",
      uiOutput("ev_nav", class = "ev-navw"),
      div(class = "results scr-content ev-content",
        navset_underline(id = "ev_tabs",
          nav_panel("Studies", value = "studies", uiOutput("ev_studies")),
          nav_panel("Study card", value = "card", uiOutput("ev_card_ui")),
          nav_panel("By outcome", value = "compare", uiOutput("ev_compare_ui")),
          nav_panel("Arguments", value = "args", uiOutput("ev_args_ui")),
          nav_panel("Export", value = "export", uiOutput("ev_export_ui"))),
        div(class = "imp-hidden", downloadButton("ev_dl_docx", ".docx"), downloadButton("ev_dl_xlsx", "Excel"))),
      uiOutput("ev_chat_ui")))
}

ev_runner_mirai <- function() {
  dir <- normalizePath("."); waiting <- list()
  task <- ExtendedTask$new(function(job) mirai::mirai({
    source(file.path(dir, "R", "helpers.R")); source(file.path(dir, "R", "ai_client.R")); source(file.path(dir, "R", "ai_extract.R")); source(file.path(dir, "R", "ev_helpers.R"))
    ev_run_job(job)
  }, job = job, dir = dir))
  observeEvent(task$status(), {
    st <- task$status(); if (!st %in% c("success", "error") || !length(waiting)) return()
    cb <- waiting[[1]]; waiting <<- waiting[-1]
    cb(tryCatch(task$result(), error = function(e) NULL))
  })
  function(job, done) { waiting[[length(waiting) + 1]] <<- done; task$invoke(job) }
}

ev_h <- function(x) htmltools::htmlEscape(as.character(x))
ev_pill <- function(v, extra = "") if (nzchar(v)) span(class = paste0("ev-pill v-", v), EV_VERDICT[[v]], extra) else NULL

ev_server <- function(input, output, session, ctx, ai) {
  S <- ctx$S; me <- ctx$me; cn <- ctx$cn
  cur <- reactiveVal(NA_integer_); filt <- reactiveVal("all"); card_rev <- reactiveVal(0L); card_view <- reactiveVal("card"); sel_oc <- reactiveVal(NA_character_)
  runner <- NULL; queue_running <- reactiveVal(FALSE)
  nowt <- function() format(Sys.time(), "%Y-%m-%d %H:%M")
  get_runner <- function() {
    r <- getOption("ponderis.ai_runner")
    if (identical(r, "sync")) return(function(job, done) done(ev_run_job(job, transport = getOption("ponderis.ai_transport", ai_http_transport))))
    if (is.function(r)) return(r)
    if (is.null(runner)) runner <<- ev_runner_mirai()
    runner
  }
  study_name <- function(id) { r <- S$ft[S$ft$id == id, ]; if (nrow(r) && nzchar(r$study[1])) r$study[1] else { a <- S$records[match(id, S$records$id), ]; scr_default_study(a$authors, a$year) } }
  idx <- function(eid) match(eid, S$ev_st$eid)
  row_of <- function(eid) { i <- idx(eid); if (is.na(i)) NULL else S$ev_st[i, , drop = FALSE] }
  card_of <- function(eid) { i <- idx(eid); if (is.na(i)) NULL else ev_card_from_json(S$ev_st$card[i]) }
  set_card <- function(eid, card) { i <- idx(eid); if (!is.na(i)) S$ev_st$card[i] <- ev_card_to_json(card) }
  pdf_file <- function(row) ctx$pdf_path(ev_study_pdf_id(row))
  has_pdf <- function(row) file.exists(pdf_file(row))

  # ---- the included studies are always in the table; added ones come from "Add a study"
  disc_tagged <- reactive({ d <- S$dec; me0 <- ctx$me(); d <- d[d$stage == "ta" & d$reviewer %in% c(me0, "(resolved)") & grepl("(^|\\|)Discussion($|\\|)", d$tags), , drop = FALSE]; unique(as.integer(d$id)) })
  observe({
    ids <- cn()$included_ids; st <- isolate(S$ev_st)
    # studies marked "Discussion" at title and abstract come in as Discussion rows (read only when asked)
    dd <- setdiff(disc_tagged(), ids); auto <- st$kind == "added" & st$added_by == "Discussion tag"
    gone <- auto & !(st$rid %in% dd) & !nzchar(st$card); if (any(gone)) S$ev_st <- st <- st[!gone, , drop = FALSE]
    newd <- setdiff(dd, st$rid[st$kind == "added" & !is.na(st$rid)])
    if (length(newd)) { e0 <- max(c(0L, st$eid))
      S$ev_st <- st <- rbind(st, data.frame(eid = e0 + seq_along(newd), kind = "added", rid = newd, name = vapply(newd, study_name, ""), pdf = "", status = "new", confirmed = FALSE, conf_by = "", card = "", outcomes = "",
        added_by = "Discussion tag", added_at = "", err = "", stringsAsFactors = FALSE)) }
    nm <- vapply(ids, study_name, "")
    keep <- !(st$kind == "review" & !(st$rid %in% ids) & !nzchar(st$card))
    if (!all(keep)) S$ev_st <- st <- st[keep, , drop = FALSE]
    new <- setdiff(ids, st$rid[st$kind == "review"])
    if (length(new)) {
      e0 <- max(c(0L, st$eid))
      add <- data.frame(eid = e0 + seq_along(new), kind = "review", rid = new, name = nm[match(new, ids)], pdf = "", status = "new", confirmed = FALSE, conf_by = "", card = "", outcomes = "", added_by = "", added_at = "", err = "", stringsAsFactors = FALSE)
      S$ev_st <- st <- rbind(st, add)
    }
    j <- which(st$kind == "review" & st$rid %in% ids); nn <- nm[match(st$rid[j], ids)]
    ch <- j[st$name[j] != nn]; if (length(ch)) { st$name[ch] <- nn[st$name[j] != nn]; S$ev_st <- st }
  })
  rows <- reactive({ s <- S$ev_st; ma <- cn()$ma_ids
    s$grp <- if (nrow(s)) ifelse(s$kind == "added", "disc", ifelse(s$rid %in% ma, "meta", "rev")) else character()
    s[order(match(s$grp, c("meta", "rev", "disc")), tolower(s$name)), , drop = FALSE] })
  cards <- reactive({ s <- S$ev_st; stats::setNames(lapply(s$card, ev_card_from_json), s$eid) })
  analysed <- function(cd) !is.null(cd) && !isTRUE(cd$from_fulltext)
  observe({ r <- rows(); if (nrow(r) && (is.na(cur()) || !(cur() %in% r$eid))) isolate(cur(r$eid[1])) })

  # ---- outcomes: those of Data collection (with their pooled result) and the ones only the cards mention
  outcomes <- reactive({
    o <- S$outcomes; o <- o[, c("oid", "name", "type", "g1", "g2"), drop = FALSE]
    extra <- unique(trimws(unlist(strsplit(S$ev_st$outcomes, "|", fixed = TRUE)))); extra <- extra[nzchar(extra) & !(extra %in% o$name)]
    if (length(extra)) o <- rbind(o, data.frame(oid = -seq_along(extra), name = extra, type = "gen", g1 = "Group 1", g2 = "Group 2", stringsAsFactors = FALSE))
    o
  })
  pooled <- reactive({
    o <- outcomes(); ma <- cn()$ma_ids; ft <- S$ft[S$ft$id %in% ma, , drop = FALSE]
    stats::setNames(lapply(seq_len(nrow(o)), function(i) if (o$oid[i] < 0) list(k = 0L) else ov_pool_saved(o[i, ], S, ft)), o$oid)
  })
  verdict_for <- function(cd, oc, p, row = NULL) {
    r <- if (is.null(cd)) NULL else ev_result(cd, oc$name); ratio <- isTRUE(p$ratio)
    # a study of the review that has numbers in Data collection: its result is the one in the meta-analysis, whatever the AI read
    j <- if (!is.null(row) && identical(row$kind, "review") && !is.null(p$st) && nrow(p$st)) match(row$name, p$st$lab) else NA
    if (!is.na(j) && is.finite(p$st$te[j])) {
      eff <- list(est = p$st$te[j], lo = p$st$lo[j], hi = p$st$hi[j], measure = p$sm, derived = FALSE, dc = TRUE)
      auto <- if (!is.null(p$est) && is.finite(p$est)) ev_verdict(eff, p, ratio) else ""; ov <- r$override %||% ""
      return(list(r = r, eff = eff, auto = auto, v = if (nzchar(ov)) ov else auto, reported = TRUE, dc = TRUE))
    }
    eff <- ev_study_effect(r, ratio); auto <- if (!is.null(p$est) && is.finite(p$est)) ev_verdict(eff, p, ratio) else ""
    ov <- r$override %||% ""
    list(r = r, eff = eff, auto = auto, v = if (nzchar(ov)) ov else auto, reported = !is.null(r) && isTRUE(r$reported))
  }
  # the risk of bias comes from Risk of bias (RoB 2 / ROBINS-I), never from a free guess here
  rob_of <- function(eid) { f <- ctx$reg$rb_rows; if (!is.function(f)) return(NULL); r <- Filter(function(z) identical(as.integer(z$eid), as.integer(eid)), tryCatch(f(), error = function(x) list())); if (length(r)) r[[1]] else NULL }
  rob_cell <- function(eid, long = FALSE) { r <- rob_of(eid); go <- "var r=document.querySelector('input[name=\"mode\"][value=\"review\"]'); if (r) r.click();"
    if (is.null(r) || is.null(r$overall) || is.na(r$overall)) return(tags$a(href = "#", class = "ev-rob r-unclear", onclick = paste0(go, " return false;"), if (long) "Not assessed yet \u00b7 open Risk of bias" else "Not assessed"))
    lv <- as.character(r$overall); cls <- if (lv %in% c("Low", "Low*", "Good")) "low" else if (lv %in% c("Some concerns", "Moderate", "Fair")) "some" else "high"
    tagList(span(class = paste0("ev-rob r-", cls), sq_lab(lv)), if (long) span(style = "font-size:12.5px;color:#52606D", sprintf("%s \u00b7 ", RB_TOOL_NAME[[r$tool]] %||% r$tool), tags$a(href = "#", onclick = paste0(go, " return false;"), "open"))) }
  groups_text <- function() { o <- S$outcomes; if (nrow(o)) paste(o$g1[1], "vs", o$g2[1]) else "" }

  # ---------------------------------------------------------------- reading the PDFs with the AI
  start_read <- function(eids, outcome_names = NULL) {
    if (!ai$ready()) { showNotification(ai$reason(), type = "warning", duration = 8); return(invisible()) }
    if (isTRUE(queue_running()) || nzchar(busy())) { showNotification("The AI is still working. Wait for it to finish.", type = "warning"); return(invisible()) }
    todo <- Filter(function(e) { r <- row_of(e); !is.null(r) && has_pdf(r) }, eids)
    if (!length(todo)) { showNotification("These studies have no PDF yet. Upload the PDF first.", type = "warning"); return(invisible()) }
    for (e in todo) { i <- idx(e); S$ev_st$status[i] <- "reading"; S$ev_st$err[i] <- ""
      if (!is.null(outcome_names) && length(outcome_names)) S$ev_st$outcomes[i] <- paste(outcome_names, collapse = "|")
      else if (S$ev_st$kind[i] == "review") S$ev_st$outcomes[i] <- paste(S$outcomes$name, collapse = "|") }
    queue_running(TRUE); run_next(todo)
  }
  run_next <- function(q) {
    if (!length(q)) { queue_running(FALSE); card_rev(card_rev() + 1L); return(invisible()) }
    e <- q[1]; rest <- q[-1]; row <- row_of(e)
    if (is.null(row)) return(run_next(rest))
    if (!isolate(ai$ready())) { for (k in q) { i <- idx(k); if (!is.na(i)) { S$ev_st$status[i] <- "error"; S$ev_st$err[i] <- isolate(ai$reason()) } }; return(run_next(integer(0))) }
    outs <- trimws(strsplit(row$outcomes, "|", fixed = TRUE)[[1]]); outs <- outs[nzchar(outs)]
    oc <- S$outcomes; prt <- stats::setNames(lapply(outs, function(n) { i <- match(n, oc$name); if (is.na(i)) character() else oc_parts(oc[i, , drop = FALSE]) }), outs)
    job <- list(path = pdf_file(row), outcomes = outs, parts = prt, groups = groups_text(), notes = "", topic = topic_text(), key = ai$key(), model = isolate(ai$model()))
    get_runner()(job, function(r) {
      i <- idx(e)
      if (is.null(r)) r <- list(ok = FALSE, message = "The background worker stopped unexpectedly. Try again.", called = FALSE)
      if (isTRUE(r$called)) ai$record_usage(r$usage, job$model)
      if (!is.na(i)) {
        if (isTRUE(r$ok)) { S$ev_st$card[i] <- ev_card_to_json(r$card); S$ev_st$status[i] <- "ready"; S$ev_st$err[i] <- ""; S$ev_st$confirmed[i] <- FALSE; S$ev_st$conf_by[i] <- "" }
        else { S$ev_st$status[i] <- "error"; S$ev_st$err[i] <- as.character(r$message %||% "The AI could not read this PDF.") }
      }
      card_rev(card_rev() + 1L); run_next(rest)
    })
  }
  # Studies in the meta-analysis are read on their own, in the background, as soon as they have a PDF and no study card of their
  # own yet (a short draft from Full text does not count). Each study is tried once per session; a failure waits for its button.
  auto_tried <- character()
  observe({
    st <- S$ev_st; if (!nrow(st) || is.null(ai) || !isTRUE(ai$ready()) || isTRUE(queue_running()) || nzchar(busy())) return()
    isolate({
      ma <- cn()$ma_ids
      fresh <- vapply(seq_len(nrow(st)), function(i) { if (st$kind[i] != "review" || !(st$rid[i] %in% ma) || st$status[i] %in% c("reading", "error") || isTRUE(st$confirmed[i])) return(FALSE)
        if (as.character(st$eid[i]) %in% auto_tried) return(FALSE)
        cd <- if (nzchar(st$card[i])) ev_card_from_json(st$card[i]) else NULL; if (!is.null(cd) && !isTRUE(cd$from_fulltext)) return(FALSE)
        has_pdf(st[i, , drop = FALSE]) }, TRUE)
      e <- st$eid[fresh]; if (!length(e)) return()
      auto_tried <<- c(auto_tried, as.character(e)); start_read(e)
    })
  })
  observeEvent(input$ev_read_one, { e <- as.integer(input$ev_read_one); if (!is.na(e)) start_read(e) })
  observeEvent(input$ev_read_all, {
    r <- rows(); cds <- cards(); e <- r$eid[(r$status %in% c("new", "error") | !vapply(as.character(r$eid), function(k) analysed(cds[[k]]), TRUE)) & r$status != "reading" & vapply(seq_len(nrow(r)), function(i) has_pdf(r[i, ]), TRUE)]
    if (!length(e)) { showNotification("Nothing left to read: every study with a PDF already has a card.", duration = 5); return() }
    start_read(e)
  })

  # ---------------------------------------------------------------- the table of studies
  col_defs <- function(oc) {
    d <- list(list("design", "Design", 130, "about"), list("pop", "Population", 230, "about"), list("ivc", "Intervention vs comparator", 170, "about"), list("n", "N by group", 120, "about"),
              list("fu", "Follow-up", 80, "about"), list("prim", "Primary outcome", 170, "about"))
    for (j in seq_len(nrow(oc))) d[[length(d) + 1L]] <- list("out", paste0(oc$name[j], if (oc$type[j] == "dich") " (RR)" else ""), 135, "out", j)
    c(d, list(list("why", "Why the result may look like this", 300, "read"), list("str", "Strengths", 240, "read"), list("lim", "Limitations (authors)", 260, "read"),
              list("rob", "Risk of bias (suggested)", 150, "qual"), list("fund", "Funding and conflicts", 190, "qual"), list("disc", "For your discussion", 300, "use"), list("notes", "Notes", 100, "use")))
  }
  output$ev_studies <- renderUI({
    r <- rows(); oc <- outcomes(); pl <- pooled(); cds <- cards(); card_rev()
    # All; Meta-analysis only; Review = review only first, then the meta-analysis; Discussion only
    f <- filt(); if (!f %in% c("all", "meta", "review", "disc")) f <- "all"
    show <- switch(f, meta = r[r$grp == "meta", , drop = FALSE], review = { x <- r[r$grp %in% c("rev", "meta"), , drop = FALSE]; x[order(x$grp != "rev", tolower(x$name)), , drop = FALSE] },
                   disc = r[r$grp == "disc", , drop = FALSE], r)
    if (!nrow(r)) return(div(class = "empty guided-lite", tags$h3("No studies yet"), p("The studies you include after reading the full text appear here. You can also add any other article you want to read or cite."),
      actionButton("ev_add_open", "+ Add a study", class = "btn-primary")))
    cols <- col_defs(oc); tot <- sum(vapply(cols, function(z) max(140, z[[3]]), 1)) + 200
    tcount <- function(k) sum(r$kind == k)
    seg <- function(id, lab, n, cls = "") tags$button(type = "button", class = paste("ev-seg", cls, if (identical(f, id)) "on"), onclick = scr_js("ev_filter", sprintf("'%s'", id)), lab, span(class = "ct", n))
    conf <- sum(r$confirmed); n_read <- sum(nzchar(r$card))
    bands <- split(seq_along(cols), vapply(cols, function(z) z[[4]], ""))[names(EV_BANDS)]
    colchk <- lapply(c(design = "Design", pop = "Population", ivc = "Intervention vs comparator", n = "N by group", fu = "Follow-up", prim = "Primary outcome", out = "Outcomes", why = "Why the result may look like this", str = "Strengths", lim = "Limitations (authors)", rob = "Risk of bias", fund = "Funding and conflicts", disc = "For your discussion", notes = "Notes"),
                     identity)
    head1 <- tags$tr(class = "ev-band", tags$th(class = "st", ""), lapply(names(EV_BANDS), function(b) { w <- sum(vapply(cols[bands[[b]]], function(z) z[[3]], 1)); n <- length(bands[[b]]); if (!n) NULL else tags$th(colspan = n, class = paste("bd", b), EV_BANDS[[b]]) }))
    head2 <- tags$tr(class = "ev-hd", tags$th(class = "st", "Study"), lapply(cols, function(z) tags$th(class = paste0("k-", z[[1]]), style = sprintf("width:%dpx", max(140L, as.integer(z[[3]]))), z[[2]])))
    pooled_cells <- lapply(cols, function(z) {
      txt <- if (z[[1]] == "out") { p <- pl[[as.character(oc$oid[z[[5]]])]]; if (!is.null(p$est)) paste0(p$sm, " ", formatC(p$est, digits = 2, format = "f")) else "" } else if (z[[1]] == "ivc") groups_text() else if (z[[1]] == "n") { ma <- cn()$ma_ids; "" } else ""
      tags$td(class = paste0("k-", z[[1]], if (z[[1]] == "out") " pl-hi"), txt) })
    ec <- isolate(S$ev_cells)
    body <- lapply(seq_len(nrow(show)), function(i) {
      s <- show[i, ]; cd <- cds[[as.character(s$eid)]]
      fv <- function(k) if (is.null(cd)) "" else ev_field(cd, k)$value
      av <- function(k) if (is.null(cd)) "" else (cd$ai[[k]]$value %||% "")
      dot <- c(ready = "#0E7C6B", new = "#9AA8B5", reading = "#3A6EA5", error = "#B01E32")[[s$status]]; if (s$confirmed) dot <- "#0E7C6B" else if (identical(s$status, "ready")) dot <- "#E0A82E"
      nnote <- sum(S$ev_notes$eid == s$eid)
      mk_cell <- function(z) {
        k <- z[[1]]; cls <- paste0("k-", k)
        txt <- switch(k, design = fv("design"), pop = fv("population"), ivc = if (is.null(cd)) "" else paste(fv("intervention"), "vs", fv("comparator")),
          n = { g <- if (s$kind == "review") ev_group_n(S$data, S$outcomes, s$rid) else ""; if (nzchar(g)) g else fv("n_by_group") },
          fu = fv("followup"), prim = fv("primary_outcome"), why = av("why"), str = av("strengths"), lim = fv("limitations"), fund = fv("funding"), disc = av("discussion"), rob = "", notes = "", out = "")
        if (k == "out") {
          o <- oc[z[[5]], ]; vf <- verdict_for(cd, o, pl[[as.character(o$oid)]], s)
          inner <- if (is.null(cd) && !isTRUE(vf$dc)) NULL else if (!vf$reported) span(class = "ev-none", "Not reported") else tagList(span(ev_fmt_eff(vf$eff)), ev_pill(vf$v))
          return(tags$td(class = cls, inner)) }
        if (k == "rob") return(tags$td(class = cls, rob_cell(s$eid)))
        if (k == "notes") return(tags$td(class = cls, if (nnote) span(class = "ev-notes-ct", sprintf("%d %s", nnote, if (nnote == 1) "note" else "notes")) else span(class = "ev-none", "–")))
        if (s$status == "reading" && k == "design") return(tags$td(class = cls, span(class = "ev-reading", "Reading the PDF…")))
        if (s$status == "new" && k == "design") return(tags$td(class = cls, span(class = "ev-none", if (has_pdf(s)) "Not read yet" else "No PDF yet")))
        if (s$status == "error" && k == "design") return(tags$td(class = cls, span(class = "ev-err", "Could not read")))
        tags$td(class = cls, tags$div(class = "cl4", title = txt, txt)) }
      cells <- lapply(cols, function(z) { td <- mk_cell(z); if (identical(z[[1]], "notes")) return(td)
        key <- if (identical(z[[1]], "out")) paste0("out:", oc$oid[z[[5]]]) else z[[1]]; ce <- ec[ec$eid == s$eid & ec$col == key, , drop = FALSE]
        col <- if (nrow(ce)) ce$color[1] else ""; nt <- if (nrow(ce)) ce$note[1] else ""
        td$attribs$class <- paste(td$attribs$class, "ev-cell", if (nzchar(col)) paste0("hl-", col)); td$attribs[["data-eid"]] <- s$eid; td$attribs[["data-col"]] <- key; td$attribs[["data-label"]] <- z[[2]]
        if (nrow(ce)) { td$attribs[["data-color"]] <- col; td$attribs[["data-note"]] <- nt; td$attribs[["data-by"]] <- ce$author[1]; td$attribs[["data-time"]] <- ce$time[1] }
        if (nzchar(nt)) td$children <- c(td$children, list(tags$i(class = "ev-pi", title = nt)))
        td })
      tags$tr(class = paste("ev-row", if (identical(cur(), s$eid)) "cur"), onclick = scr_js("ev_open", s$eid),
        tags$td(class = "st", span(class = "ev-name", tags$i(class = "ev-dot", style = paste0("background:", dot)), tags$b(s$name)),
                ev_grp_tag(s$grp), if (!is.null(cd) && !analysed(cd)) span(class = "ev-tag pico", title = "This card only has the PICOT parts found in Full text. The AI analysis has not run.", "PICOT only")), cells) })
    n_unread <- sum((r$status %in% c("new", "error") | !vapply(as.character(r$eid), function(k) analysed(cds[[k]]), TRUE)) & r$status != "reading" & vapply(seq_len(nrow(r)), function(i) has_pdf(r[i, ]), TRUE))
    tagList(
      div(class = "ev-top",
        div(class = "ev-segs", seg("all", "All", nrow(r)), seg("meta", "Meta-analysis", sum(r$grp == "meta"), "green"), seg("review", "Review", sum(r$grp %in% c("meta", "rev")), "blue"), seg("disc", "Discussion", sum(r$grp == "disc"), "amber")),
        div(class = "ev-tools", span(class = "ev-hint", "Drag the table sideways to see more →"),
          tags$details(class = "ev-cols", tags$summary("Columns ▾"), div(class = "ev-colbox", lapply(names(colchk), function(k) tags$label(tags$input(type = "checkbox", class = "ev-colchk", `data-col` = k, checked = NA), colchk[[k]])))),
          div(class = "ev-prog", div(span("Cards confirmed"), tags$b(sprintf("%d / %d", conf, nrow(r)))), div(class = "ev-bar", tags$i(style = sprintf("width:%d%%", floor(100 * conf / nrow(r)))))))),
      if (!ai$ready() && n_unread > 0) div(class = "notice info", ai$reason()),
      div(class = "ev-card ev-tblwrap", div(class = "ev-scroll", tags$table(class = "ev-tbl", style = sprintf("min-width:%dpx", tot),
          # the widths go on a colgroup: with a fixed layout the browser reads them from the first row, which here is the band of groups
          tags$colgroup(tags$col(style = "width:200px"), lapply(cols, function(z) tags$col(style = sprintf("width:%dpx", max(140L, as.integer(z[[3]])))))), head1, head2,
        tags$tr(class = "ev-pooled", tags$td(class = "st", "Your pooled result"), pooled_cells), body)), div(class = "ev-fade")),
      div(class = "ev-foot",
        tags$button(type = "button", class = "btn btn-outline-primary", onclick = "$('.ev-nav .ev-tb[data-tab=export]').click()", HTML("&darr; Export (.docx or Excel)")),
        actionButton("ev_add_open", "+ Add a study", class = "btn-primary"),
        if (n_unread > 0) actionButton("ev_read_all", sprintf("Analyze %d with AI (about $%.2f)", n_unread, n_unread * 0.15), class = "ai-look"),
        tags$button(type = "button", class = "btn btn-primary", onclick = "$('.ev-nav .ev-tb[data-tab=compare]').click()", HTML("Compare by outcome &rarr;")),
        span(class = "ev-note", "Group names and numbers come from Data collection. The explanations are written by AI from the PDF and are yours to edit. Click a row for the full card. Point at a cell to color it or to leave a note on it."))
    )
  })
  # ---- notes (post-its) and colours on the cells of the table: the page updates itself, the server only stores them
  EV_CELL_COLORS <- c("yellow", "green", "pink", "blue", "orange")
  observeEvent(input$ev_cell, {
    z <- input$ev_cell; e <- as.integer(z$eid); key <- as.character(z$col %||% ""); if (is.na(e) || !nzchar(key) || is.null(row_of(e))) return()
    color <- as.character(z$color %||% ""); if (!(color %in% EV_CELL_COLORS)) color <- ""
    note <- substr(trimws(as.character(z$note %||% "")), 1, 2000); x <- S$ev_cells; i <- which(x$eid == e & x$col == key)
    if (!nzchar(color) && !nzchar(note)) { if (length(i)) S$ev_cells <- x[-i, , drop = FALSE]; return() }
    same <- length(i) && identical(x$note[i[1]], note)
    new <- data.frame(eid = e, col = key, color = color, note = note, author = if (same) x$author[i[1]] else if (nzchar(note)) me() else "", time = if (same) x$time[i[1]] else if (nzchar(note)) nowt() else "", stringsAsFactors = FALSE)
    S$ev_cells <- rbind(if (length(i)) x[-i, , drop = FALSE] else x, new)
  })
  observeEvent(input$ev_filter, filt(input$ev_filter))
  observeEvent(input$ev_open, { e <- as.integer(input$ev_open); if (!is.na(e)) { cur(e); card_rev(card_rev() + 1L); session$sendCustomMessage("ev_tab", "card") } })

  # ---------------------------------------------------------------- the card of one study
  output$ev_pdf <- renderUI({
    e <- cur(); row <- row_of(e); if (is.null(row)) return(NULL)
    if (has_pdf(row)) pdf_viewer_ui(ev_study_pdf_id(row), paste0(ctx$pdf_url(ev_study_pdf_id(row)), "?v=", row$pdf, row$status), isolate(S$hl[[as.character(ev_study_pdf_id(row))]]), class = "dc-pdf ev-pdfv")
    else div(class = "ft-nopdf", tags$b("This study has no PDF in the project"), p("The card needs the PDF: without it nothing can be checked, so the AI is not used."),
             fileInput("ev_pdf_up", NULL, accept = c(".pdf", "application/pdf"), buttonLabel = "Upload the PDF", placeholder = "No PDF yet", width = "300px"))
  })
  observeEvent(input$ev_pdf_up, {
    f <- input$ev_pdf_up; e <- cur(); row <- row_of(e); req(f, !is.null(row))
    chk <- ai_pdf_check(f$datapath); if (!is.null(chk) && !identical(chk$error, "bad_pdf")) showNotification(chk$message, type = "warning", duration = 10)
    file.copy(f$datapath, pdf_file(row), overwrite = TRUE)
    i <- idx(e); S$ev_st$pdf[i] <- format(Sys.time(), "%H%M%S")
    if (row$kind == "review") { k <- match(row$rid, S$ft$id); if (!is.na(k)) S$ft$pdf[k] <- format(Sys.time(), "%H%M%S") }
    card_rev(card_rev() + 1L)
  })

  output$ev_card_ui <- renderUI({
    card_rev(); r <- rows(); e <- cur(); if (!nrow(r) || is.na(e)) return(div(class = "empty guided-lite", tags$h3("No study selected"), p("Pick a study in the table.")))
    row <- isolate(row_of(e)); if (is.null(row)) return(NULL); cd <- isolate(card_of(e)); view <- card_view()
    sel <- stats::setNames(r$eid, paste0(ifelse(r$confirmed, "✓ ", ""), r$name, ifelse(r$grp == "disc", "  (discussion)", ifelse(r$grp == "rev", "  (review only)", ""))))
    head <- div(class = "ev-chead",
      div(class = "ev-selrow",
        tags$button(type = "button", class = "scr-link", onclick = scr_js("ev_step", "-1"), "‹"),
        selectInput("ev_study", NULL, sel, selected = e, width = "100%"),
        tags$button(type = "button", class = "scr-link", onclick = scr_js("ev_step", "1"), "›"),
        ev_grp_tag(r$grp[match(e, r$eid)])),
      div(class = "ev-seg2", tags$button(type = "button", class = if (view == "card") "on", onclick = scr_js("ev_view", "'card'"), "Card"),
          tags$button(type = "button", class = if (view == "notes") "on", onclick = scr_js("ev_view", "'notes'"), sprintf("Notes (%d)", sum(S$ev_notes$eid == e)))))
    right <- if (view == "notes") isolate(ev_notes_ui(e)) else if (is.null(cd)) {
      outs <- if (row$kind == "review") S$outcomes$name else trimws(strsplit(row$outcomes, "|", fixed = TRUE)[[1]])
      div(class = "ev-empty",
        if (row$status == "reading") div(class = "notice info", "The AI is reading this PDF… this takes about a minute.")
        else tagList(
          if (row$status == "error") div(class = "notice error", row$err),
          if (!has_pdf(row)) div(class = "notice warn", "Upload the PDF first (on the left). Without it the card cannot be made or checked.")
          else tagList(p("No card yet. The AI reads the PDF and fills the card; every sentence it quotes is checked against the text of the PDF."),
            if (length(outs)) p(class = "aside", "Outcomes it will read: ", paste(outs, collapse = ", ")),
            actionButton("ev_read_this", "Read with AI", class = "ai-look"),
            span(class = "aside", sprintf(" About $%.2f with the model chosen in the AI panel (estimate).", ev_cost_estimate(tryCatch(pdftools::pdf_info(pdf_file(row))$pages, error = function(e) 20))))),
          if (!ai$ready()) div(class = "notice info", ai$reason())))
    } else ev_card_form(row, cd)
    leg <- div(class = "ev-legend", span(class = "ev-lgl", "AI marks in the PDF"), lapply(list(c("p", "Population"), c("i", "Intervention"), c("c", "Comparator"), c("o", "Outcome and results"), c("t", "Design, N, follow-up"), c("y", "Limitations, funding")), function(z) span(class = "ev-lg", span(class = paste("ev-dot k-", z[1], sep = "")), z[2])),
      tags$button(type = "button", class = "ev-link", onclick = "evToggleMarks()", id = "ev_mk_tgl", "Hide marks"))
    div(class = "ev-cardtab", div(class = "ev-left", leg, uiOutput("ev_pdf")), div(class = "ev-right", head, right))
  })
  observeEvent(input$ev_study, { v <- as.integer(input$ev_study); if (!is.na(v) && !identical(v, cur())) { cur(v); card_rev(card_rev() + 1L) } })
  observeEvent(input$ev_step, { r <- rows(); p <- match(cur(), r$eid); if (!is.na(p)) { cur(r$eid[max(1L, min(nrow(r), p + input$ev_step))]); card_rev(card_rev() + 1L) } })
  observeEvent(input$ev_view, { card_view(input$ev_view); card_rev(card_rev() + 1L) })
  observeEvent(input$ev_read_this, start_read(cur()))

  chip <- function(f, key = NULL) {
    st <- f$status %||% "empty"; pg <- ev_num_or_na(f$page)
    lab <- c(verified = "verified", quote_only = "check", not_found = "check", unverifiable = "not checked", empty = "", edited = "edited", ai = "AI")[[st]]
    if (!nzchar(lab)) return(NULL)
    tags$button(type = "button", class = paste("ev-chip", paste0("st-", st)), title = paste0(EV_STATUS_LABEL[[st]], if (nzchar(f$quote %||% "")) paste0(" “", f$quote, "”") else "", if (is.finite(pg)) " Click to see it in the PDF." else ""),
      onclick = if (is.finite(pg)) sprintf("evFocus('%s', %d)", key %||% "", pg), if (is.finite(pg)) paste0("p.", pg, " · "), lab) }

  # the passages the AI quoted, drawn on the PDF in a colour by kind (the reader checks them there instead of reading the whole article)
  EV_MARK_COL <- c(design = "t", population = "p", intervention = "i", comparator = "c", n_by_group = "t", followup = "t", primary_outcome = "o", limitations = "y", funding = "y")
  card_marks <- function(cd) {
    ms <- list()
    for (k in names(EV_FIELDS)) { f <- ev_field(cd, k); pg <- ev_num_or_na(f$page)
      if (nzchar(f$quote %||% "") && is.finite(pg) && !identical(f$status, "empty")) ms[[length(ms) + 1L]] <- list(k = paste0("f:", k), c = EV_MARK_COL[[k]], p = pg, q = f$quote, t = EV_FIELDS[[k]]) }
    for (j in seq_along(cd$results)) { r <- cd$results[[j]]; pg <- ev_num_or_na(r$page)
      if (isTRUE(r$reported) && nzchar(r$quote %||% "") && is.finite(pg)) ms[[length(ms) + 1L]] <- list(k = paste0("r:", j), c = "o", p = pg, q = r$quote, t = paste("Result:", r$outcome %||% "")) }
    ms
  }
  observe({ card_rev(); e <- cur(); cd <- if (is.na(e)) NULL else card_of(e)
    session$sendCustomMessage("ev_marks", list(marks = if (is.null(cd)) list() else unname(card_marks(cd)), eid = if (is.na(e)) 0L else e)) })

  ev_card_form <- function(row, cd) {
    fld <- function(k) { f <- ev_field(cd, k); div(class = paste("ev-fbox", paste0("st-", f$status)), tags$label(`for` = paste0("ev_f_", k), span(class = paste0("ev-dot k-", EV_MARK_COL[[k]])), EV_FIELDS[[k]]), chip(f, paste0("f:", k)),
      textAreaInput(paste0("ev_f_", k), NULL, f$value, rows = if (k %in% c("population", "limitations", "funding")) 3 else 2, width = "100%")) }
    oc <- outcomes(); res <- cd$results
    resbox <- lapply(seq_along(res)[seq_len(min(length(res), EV_MAX_OUT))], function(j) { r <- res[[j]]
      div(class = paste("ev-fbox ev-res", paste0("st-", r$status %||% "empty")), tags$label(span(class = "ev-dot k-o"), r$outcome %||% ""), chip(list(status = if (isTRUE(r$reported)) r$status else "empty", page = r$page, quote = r$quote), paste0("r:", j)),
        if (!isTRUE(r$reported)) div(class = "ev-none", "Not reported in this article.") else div(class = "ev-resrow",
          selectInput(paste0("ev_r", j, "_meas"), NULL, c("RR", "OR", "HR", "MD", "SMD", "RD", "other"), selected = r$measure, width = "78px"),
          numericInput(paste0("ev_r", j, "_est"), NULL, ev_num_or_na(r$estimate), width = "84px"),
          numericInput(paste0("ev_r", j, "_lo"), NULL, ev_num_or_na(r$ci_low), width = "84px"), numericInput(paste0("ev_r", j, "_hi"), NULL, ev_num_or_na(r$ci_high), width = "84px"),
          span(class = "aside", "estimate, 95% CI")),
        if (nzchar(r$note %||% "")) div(class = "aside", r$note)) })
    aif <- function(k) div(class = "ev-fbox st-ai", tags$label(`for` = paste0("ev_a_", k), EV_AI_FIELDS[[k]]), chip(list(status = "ai")),
      textAreaInput(paste0("ev_a_", k), NULL, cd$ai[[k]]$value %||% "", rows = 3, width = "100%"))
    rob <- div(class = "ev-fbox", tags$label("Risk of bias (from the Risk of bias step)"), div(style = "display:flex;align-items:center;gap:10px;flex-wrap:wrap", rob_cell(e, TRUE)),
      div(style = "font-size:12.5px;color:#52606D;margin-top:4px", "Judged in Risk of bias with RoB 2 or ROBINS-I, question by question; the AI can suggest the answers there."))
    div(class = "ev-form",
      div(class = "ev-formtop", tags$button(type = "button", class = paste("btn", if (row$confirmed) "btn-success" else "btn-primary"), onclick = scr_js("ev_confirm", "Math.random()"),
          if (row$confirmed) paste("✓ Confirmed by", row$conf_by) else "Confirm this card"),
        actionButton("ev_read_this", if (analysed(cd)) "Read again with AI" else "Analyze with AI", class = "ai-look btn-sm"),
        if (row$kind == "added") tags$button(type = "button", class = "scr-link", onclick = scr_js("ev_remove", "Math.random()"), "Remove this study")),
      if (row$status == "error") div(class = "notice error", row$err),
      if (!analysed(cd)) div(class = "notice warn", span(tags$b("PICOT only. "), "This card only has the parts of the PICOT found in the Full text step. The analysis (results by outcome, why the result may look this way, strengths, risk of bias) has not run yet. Press ", tags$b("Analyze with AI"), ".")),
      if (length(cd$ambiguities)) div(class = "notice info", "Choices the AI made (check them): ", paste(cd$ambiguities, collapse = " ")),
      tags$h5(class = "ev-sec", "What the article says"), lapply(names(EV_FIELDS), fld),
      tags$h5(class = "ev-sec", "Results by outcome"), if (length(resbox)) resbox else div(class = "aside", "No outcome was read. Read again after adding outcomes in Data collection."),
      tags$h5(class = "ev-sec", "Reading the result (the AI’s own view – edit it)"), aif("why"), aif("strengths"), rob, aif("discussion"))
  }

  # edits of the card: the new text replaces the old one and the chip turns to "edited"
  upd_field <- function(k, v) { e <- cur(); cd <- card_of(e); if (is.null(cd)) return(); f <- ev_field(cd, k); v <- trimws(v %||% ""); if (identical(f$value, v)) return()
    cd$fields[[k]] <- modifyList(f, list(value = v, status = if (nzchar(v)) "edited" else "empty")); set_card(e, cd) }
  upd_ai <- function(k, v) { e <- cur(); cd <- card_of(e); if (is.null(cd)) return(); v <- v %||% ""; old <- if (k == "rob_reason") cd$ai$rob$reason else if (k == "rob") cd$ai$rob$value else cd$ai[[k]]$value
    if (identical(old %||% "", v)) return()
    if (k == "rob_reason") cd$ai$rob$reason <- v else if (k == "rob") cd$ai$rob$value <- v else cd$ai[[k]] <- list(value = v); set_card(e, cd) }
  lapply(names(EV_FIELDS), function(k) observeEvent(input[[paste0("ev_f_", k)]], upd_field(k, input[[paste0("ev_f_", k)]]), ignoreInit = TRUE))
  lapply(c("why", "strengths", "discussion", "rob", "rob_reason"), function(k) observeEvent(input[[paste0("ev_a_", k)]], upd_ai(k, input[[paste0("ev_a_", k)]]), ignoreInit = TRUE))
  for (j in seq_len(EV_MAX_OUT)) local({ j <- j
    for (pr in list(c("est", "estimate"), c("lo", "ci_low"), c("hi", "ci_high"), c("meas", "measure"))) local({ pr <- pr
      observeEvent(input[[paste0("ev_r", j, "_", pr[1])]], {
        e <- cur(); cd <- card_of(e); if (is.null(cd) || j > length(cd$results)) return()
        v <- input[[paste0("ev_r", j, "_", pr[1])]]; old <- cd$results[[j]][[pr[2]]]
        if (pr[1] == "meas") { if (identical(old, v)) return(); cd$results[[j]]$measure <- v }
        else { v <- suppressWarnings(as.numeric(v)); o <- ev_num_or_na(old); if ((is.na(v) && is.na(o)) || (!is.na(v) && !is.na(o) && v == o)) return(); cd$results[[j]][[pr[2]]] <- if (is.na(v)) NULL else v }
        cd$results[[j]]$status <- "edited"; cd$results[[j]]$override <- cd$results[[j]]$override %||% ""; set_card(e, cd) }, ignoreInit = TRUE) }) })
  observeEvent(input$ev_confirm, { e <- cur(); i <- idx(e); if (is.na(i)) return(); S$ev_st$confirmed[i] <- !S$ev_st$confirmed[i]; S$ev_st$conf_by[i] <- if (S$ev_st$confirmed[i]) me() else ""; card_rev(card_rev() + 1L) })
  observeEvent(input$ev_remove, {
    e <- cur(); row <- row_of(e); if (is.null(row) || row$kind != "added") return()
    showModal(modalDialog(title = "Remove this study?", paste0("“", row$name, "”, its card and its notes will be removed from the project."), footer = tagList(modalButton("Cancel"), actionButton("ev_remove_ok", "Remove", class = "btn-primary")), easyClose = TRUE)) })
  observeEvent(input$ev_remove_ok, {
    e <- cur(); row <- row_of(e); if (is.null(row) || row$kind != "added") return()
    unlink(pdf_file(row)); S$ev_st <- S$ev_st[S$ev_st$eid != e, , drop = FALSE]; S$ev_notes <- S$ev_notes[S$ev_notes$eid != e, , drop = FALSE]; S$ev_cells <- S$ev_cells[S$ev_cells$eid != e, , drop = FALSE]; removeModal(); cur(NA_integer_); card_rev(card_rev() + 1L); session$sendCustomMessage("ev_tab", "studies") })

  # ---- notes: shared with the team, each with the name of who wrote it. They are guidance and never part of the article.
  ev_notes_ui <- function(e) {
    n <- S$ev_notes[S$ev_notes$eid == e, , drop = FALSE]; n <- n[order(n$nid, decreasing = TRUE), , drop = FALSE]
    div(class = "ev-notes",
      div(class = "aside", "Notes are for the team to guide each other. They are not part of the article and they never go into your analysis. Each note carries the name of who wrote it."),
      textAreaInput("ev_note_text", NULL, "", rows = 3, width = "100%", placeholder = "What should the team keep in mind about this study?"),
      actionButton("ev_note_add", paste0("Add note as ", me()), class = "btn-primary btn-sm"),
      if (!nrow(n)) div(class = "ev-none", "No notes yet.") else lapply(seq_len(nrow(n)), function(i) div(class = "ev-note-i",
        div(class = "ev-note-h", span(class = "av", toupper(substr(n$author[i], 1, 2))), tags$b(n$author[i]), span(class = "aside", n$time[i]),
            if (identical(n$author[i], me())) tags$button(type = "button", class = "ev-x", `aria-label` = "Delete note", onclick = scr_js("ev_note_del", n$nid[i]), "×")),
        div(class = "ev-note-t", n$text[i]))))
  }
  observeEvent(input$ev_note_add, {
    tx <- trimws(input$ev_note_text %||% ""); e <- cur(); if (!nzchar(tx) || is.na(e)) return()
    S$ev_notes <- rbind(S$ev_notes, data.frame(nid = max(c(0L, S$ev_notes$nid)) + 1L, eid = e, author = me(), text = substr(tx, 1, 2000), time = nowt(), stringsAsFactors = FALSE)); card_rev(card_rev() + 1L) })
  observeEvent(input$ev_note_del, { k <- S$ev_notes$nid == as.integer(input$ev_note_del) & S$ev_notes$author == me(); S$ev_notes <- S$ev_notes[!k, , drop = FALSE]; card_rev(card_rev() + 1L) })

  # ---------------------------------------------------------------- add a study
  observeEvent(input$ev_add_open, {
    o <- outcomes(); ma <- cn()$ma_ids; mine <- S$ev_st[S$ev_st$kind == "review", , drop = FALSE]
    showModal(modalDialog(title = "Add a study", size = "l", easyClose = TRUE,
      div(class = "aside", "For something you want to read or cite, even if it is not in your review."),
      tags$h5(class = "ev-sec", "1. The PDF (required)"),
      fileInput("ev_add_pdf", NULL, accept = c(".pdf", "application/pdf"), buttonLabel = "Choose the PDF", placeholder = "No PDF chosen", width = "100%"),
      textInput("ev_add_name", "Name of the study", "", placeholder = "Lee 2021", width = "100%"),
      tags$h5(class = "ev-sec", "2. Where it belongs"),
      radioButtons("ev_add_kind", NULL, c("Added for discussion (stays out of your meta-analysis, marked Added everywhere)" = "added", "One of the included studies (link it to a study from Screening or Data collection)" = "review"), width = "100%"),
      conditionalPanel("input.ev_add_kind == 'review'", selectInput("ev_add_link", NULL, stats::setNames(mine$eid, mine$name), width = "100%")),
      tags$h5(class = "ev-sec", "3. Outcomes to read"),
      if (nrow(o)) checkboxGroupInput("ev_add_out", NULL, o$name, selected = o$name, inline = TRUE) else div(class = "aside", "You have no outcome in Data collection yet. Write the ones you want read below."),
      textInput("ev_add_newout", NULL, "", placeholder = "+ New outcome (comma-separated)", width = "100%"),
      uiOutput("ev_add_cost"),
      footer = tagList(actionButton("ev_add_go", "Read with AI", class = "ai-look"), modalButton("Cancel"))))
  })
  output$ev_add_cost <- renderUI({
    f <- input$ev_add_pdf; pg <- if (is.null(f)) NA else tryCatch(pdftools::pdf_info(f$datapath)$pages, error = function(e) NA)
    div(class = "aside", if (is.na(pg)) "Without the PDF nothing can be checked, so the AI is not used." else sprintf("%d pages. About $%.2f with the model chosen in the AI panel (estimate). The PDF goes to the AI service you set up.", pg, ev_cost_estimate(pg, ai$model())))
  })
  observeEvent(input$ev_add_pdf, { f <- input$ev_add_pdf; if (!is.null(f) && !nzchar(trimws(input$ev_add_name %||% ""))) updateTextInput(session, "ev_add_name", value = tools::file_path_sans_ext(f$name)) })
  observeEvent(input$ev_add_go, {
    f <- input$ev_add_pdf
    if (is.null(f)) { showNotification("The PDF is required: without it nothing can be checked.", type = "warning"); return() }
    chk <- ai_pdf_check(f$datapath); if (!is.null(chk)) { showNotification(chk$message, type = "error", duration = 10); return() }
    outs <- c(input$ev_add_out, trimws(unlist(strsplit(input$ev_add_newout %||% "", ",")))); outs <- unique(outs[nzchar(outs)])
    if (identical(input$ev_add_kind, "review") && nzchar(input$ev_add_link %||% "")) {
      e <- as.integer(input$ev_add_link); row <- row_of(e)
      file.copy(f$datapath, pdf_file(row), overwrite = TRUE); i <- idx(e); S$ev_st$pdf[i] <- format(Sys.time(), "%H%M%S")
      k <- match(row$rid, S$ft$id); if (!is.na(k)) S$ft$pdf[k] <- format(Sys.time(), "%H%M%S")
    } else {
      e <- max(c(0L, S$ev_st$eid)) + 1L; nm <- trimws(input$ev_add_name %||% ""); if (!nzchar(nm)) nm <- tools::file_path_sans_ext(f$name)
      S$ev_st <- rbind(S$ev_st, data.frame(eid = e, kind = "added", rid = NA_integer_, name = substr(nm, 1, 80), pdf = format(Sys.time(), "%H%M%S"), status = "new", confirmed = FALSE, conf_by = "", card = "",
        outcomes = paste(outs, collapse = "|"), added_by = me(), added_at = nowt(), err = "", stringsAsFactors = FALSE))
      file.copy(f$datapath, pdf_file(row_of(e)), overwrite = TRUE)
    }
    removeModal(); cur(e); card_rev(card_rev() + 1L); session$sendCustomMessage("ev_tab", "card")
    start_read(e, if (length(outs)) outs else NULL)
  })

  # ---------------------------------------------------------------- by outcome: pooled results side by side, the AI discussion, the chat
  observeEvent(input$ev_oc, sel_oc(as.character(input$ev_oc)))
  cur_o <- reactive({ oc <- outcomes(); if (!nrow(oc)) return(NULL); cho <- sel_oc(); if (is.na(cho) || !(cho %in% as.character(oc$oid))) cho <- as.character(oc$oid[1]); oc[match(cho, as.character(oc$oid)), ] })
  tte_for <- function(name) {
    f <- session$userData$km_pooled; if (!is.function(f)) return(NULL); z <- tryCatch(f(), error = function(e) NULL); if (!length(z)) return(NULL)
    j <- match(tolower(trimws(name)), tolower(trimws(names(z)))); if (is.na(j)) NULL else z[[j]]
  }
  ai_get <- function(k) { v <- S$ev_ai[[k]]; if (is.null(v) || !nzchar(v)) NULL else tryCatch(jsonlite::fromJSON(v, simplifyVector = FALSE), error = function(e) NULL) }
  ai_set <- function(k, obj) { a <- S$ev_ai; a[[k]] <- as.character(jsonlite::toJSON(obj, auto_unbox = TRUE, na = "null", null = "null", digits = NA)); S$ev_ai <- a }
  args <- reactive(ev_args_from_json(S$ev_ai[["args"]]))
  set_args <- function(a) { x <- S$ev_ai; x[["args"]] <- ev_args_to_json(a); S$ev_ai <- x }
  args_rev <- reactiveVal(0L); disc_rev <- reactiveVal(0L); chat_rev <- reactiveVal(0L); busy <- reactiveVal("")
  session$userData$ev_args_used <- function() { a <- args(); a[a$used & nzchar(trimws(a$claim)), , drop = FALSE] }

  build_facts <- function(o) {
    r <- rows(); pl <- pooled(); cds <- cards(); p <- pl[[as.character(o$oid)]]; ratio <- isTRUE(p$ratio); has_p <- !is.null(p$est) && is.finite(p$est)
    tte <- tte_for(o$name)
    vs <- lapply(seq_len(nrow(r)), function(i) { z <- c(list(row = r[i, ]), verdict_for(cds[[as.character(r$eid[i])]], o, p, r[i, ]))
      z$vt <- if (!is.null(tte) && isTRUE(z$reported) && is.finite(z$eff$est) && ratio) ev_verdict(z$eff, list(est = tte$hr, lo = tte$lo, hi = tte$hi), TRUE) else ""; z })
    loo <- if (has_p) tryCatch(ev_loo(p), error = function(e) NULL) else NULL
    list(o = o, p = p, tte = tte, vs = vs, loo = loo, ratio = ratio, has_p = has_p, cds = cds, pts = ev_calc_points(vs, p, tte, loo, cds))
  }
  oc_facts <- reactive({ card_rev(); o <- cur_o(); req(!is.null(o)); build_facts(o) })
  facts_text <- function(F) {
    p <- F$p; tte <- F$tte; L <- c(sprintf("Comparison: %s (treatment vs control).", groups_text()))
    L <- c(L, if (F$has_p) sprintf("Forest plot pooled result (random effects, %d studies): %s %.2f (95%% CI %.2f to %.2f), I2 = %s.", p$k, p$sm, p$est, p$lo, p$hi, if (isTRUE(is.finite(p$i2))) sprintf("%.0f%%", p$i2) else "n/a") else "Forest plot: no pooled result for this outcome.",
      if (!is.null(tte)) sprintf("Time-to-event pooled result (reconstructed patient data from Kaplan-Meier curves, %s comparisons): HR %.2f (95%% CI %.2f to %.2f).", as.character(tte$k %||% "?"), tte$hr, tte$lo, tte$hi) else "Time-to-event: no pooled result for this outcome.", "Studies:")
    for (z in F$vs) { cd <- F$cds[[as.character(z$row$eid)]]; fu <- if (is.null(cd)) "" else ev_field(cd, "followup")$value; rob <- if (is.null(cd)) "" else (cd$ai$rob$value %||% "")
      L <- c(L, sprintf("- %s (%s): %s; follow-up: %s; suggested risk of bias: %s; vs Forest pooled: %s; vs time-to-event pooled: %s", z$row$name, if (identical(z$row$kind, "added")) "added for discussion, not pooled" else "included in the pooled result",
        if (is.null(cd)) "card not read yet" else if (!isTRUE(z$reported)) "no result reported for this outcome" else if (is.finite(z$eff$est)) ev_fmt_eff(z$eff) else "result not comparable",
        if (nzchar(fu)) fu else "not reported", if (nzchar(rob)) rob else "unknown", if (nzchar(z$v)) z$v else "n/a", if (nzchar(z$vt %||% "")) z$vt else "n/a")) }
    if (!is.null(F$loo) && nrow(F$loo)) L <- c(L, "Leave-one-out (Forest):", sprintf("- without %s: %s %.2f (%.2f to %.2f)", F$loo$omit, p$sm, F$loo$est, F$loo$lo, F$loo$hi))
    c(L, if (length(F$pts$good)) c("Automatic checks that corroborate:", paste0("- ", F$pts$good)), if (length(F$pts$bad)) c("Automatic checks that disagree:", paste0("- ", F$pts$bad)))
  }
  topic_text <- function() {
    q <- S$q; get <- function(k) { v <- if (is.list(q)) q[[k]] else NULL; trimws(as.character(v %||% "")) }
    lab <- c(p = "Population", i = "Intervention", c = "Comparator", o = "Outcome", t = "Time or design")
    pc <- vapply(names(lab), function(k) if (nzchar(get(k))) sprintf("%s: %s%s", lab[[k]], get(k), q_syn_line(q, k)) else "", ""); pc <- pc[nzchar(pc)]
    trimws(paste0("Review: ", S$name %||% "", if (nzchar(S$desc %||% "")) paste0(". Question: ", S$desc) else "", if (length(pc)) paste0("\nPICOT (words the reviewer uses):\n", paste(pc, collapse = "\n")) else "",
                  if (nzchar(get("x"))) paste0("\nLeft out: ", get("x")) else "", "\nGroups: ", groups_text()))
  }
  pg_cache <- new.env()
  n_pages <- function(row) { k <- as.character(row$eid); if (!exists(k, envir = pg_cache, inherits = FALSE)) assign(k, tryCatch(pdftools::pdf_info(pdf_file(row))$pages, error = function(e) NA_integer_), envir = pg_cache); get(k, envir = pg_cache) }
  studies_ai <- function() { r <- rows(); lapply(which(vapply(seq_len(nrow(r)), function(i) has_pdf(r[i, ]), TRUE)), function(i) list(eid = r$eid[i], name = r$name[i], kind = r$kind[i], path = pdf_file(r[i, ]), pages = n_pages(r[i, ]))) }
  basis_text <- function(b) paste(vapply(b, function(x) sprintf("%s%s: “%s”", x$study, if (is.finite(suppressWarnings(as.numeric(x$page)))) paste0(" p. ", x$page) else "", x$quote), ""), collapse = " · ")
  kind_tag <- function(k) switch(k, quote = span(class = "evx-t ok", "quote found"), calculated = span(class = "evx-t neu", "calculated"), inference = span(class = "evx-t ai", "AI inference: check"),
    check = span(class = "evx-t warn", "check the quote"), unchecked = span(class = "evx-t neu", "not checked"), NULL)
  src_tags <- function(it) tagList(lapply(it$basis %||% list(), function(b) { pg <- suppressWarnings(as.numeric(b$page)); st <- b$status %||% "none"
      tagList(span(class = "evx-t pg", title = b$quote, paste0(b$study, if (is.finite(pg)) paste0(" p. ", pg) else "")), span(class = paste("evx-t", if (st == "verified") "ok" else if (st == "none") "neu" else "warn"), if (st == "verified") "quote found" else if (st == "none") "no quote" else "quote not found")) }),
    if (isTRUE(it$uses_calc)) span(class = "evx-t neu", "calculated"), if (!length(it$basis) && !isTRUE(it$uses_calc)) kind_tag("inference"))

  output$ev_compare_ui <- renderUI({
    r <- rows(); oc <- outcomes(); card_rev()
    if (!nrow(oc)) return(div(class = "empty guided-lite", tags$h3("No outcome yet"), p("Define an outcome in Data collection, or add a study with the outcomes you want to read."), tags$button(type = "button", class = "btn btn-primary", `data-go` = "collect", "Go to Data collection")))
    F <- oc_facts(); o <- F$o; p <- F$p; tte <- F$tte; vs <- F$vs; pl <- pooled(); cho <- as.character(o$oid)
    got <- Filter(function(z) isTRUE(z$reported) && is.finite(z$eff$est), vs)
    pills <- lapply(seq_len(nrow(oc)), function(j) { pj <- pl[[as.character(oc$oid[j])]]; tj <- tte_for(oc$name[j]); np <- (!is.null(pj$est) && is.finite(pj$est)) + !is.null(tj)
      tags$button(type = "button", class = paste("ev-oc", if (as.character(oc$oid[j]) == cho) "on"), onclick = scr_js("ev_oc", sprintf("'%s'", oc$oid[j])), oc$name[j], tags$small(if (np == 2) "2 pooled" else if (np == 1) "1 pooled" else "no pooled")) })
    ci <- function(lo, hi) sprintf("95%% CI %.2f to %.2f", lo, hi)
    card_forest <- div(class = "evx-pool",
      div(class = "evx-ph", span(class = "evx-eyebrow", "Pooled · Forest plot"), span(class = "evx-t neu", "Data collection")),
      if (F$has_p) tagList(div(class = "evx-big", paste(p$sm, sprintf("%.2f", p$est))), div(class = "evx-ci", ci(p$lo, p$hi)),
        div(class = "evx-chips", span(sprintf("%d in the meta-analysis", p$k)), if (isTRUE(is.finite(p$i2))) span(sprintf("I² %.0f%%", p$i2)), span("random effects")), if (!is.null(p$st)) div(class = "evx-fp", ov_mini_forest(p)))
      else div(class = "evx-none", "No pooled result: needs at least two studies with numbers in Data collection."))
    card_tte <- div(class = "evx-pool",
      div(class = "evx-ph", span(class = "evx-eyebrow", "Pooled · Time-to-event"), span(class = "evx-t neu", "Reconstructed curves")),
      if (!is.null(tte)) tagList(div(class = "evx-big", paste("HR", sprintf("%.2f", tte$hr))), div(class = "evx-ci", ci(tte$lo, tte$hi)),
        div(class = "evx-chips", span(sprintf("%s comparisons", as.character(tte$k %||% "?"))), span("random effects")), div(class = "aside", "From the curves you traced. Open the Pooled analysis to see the curves and the settings."))
      else div(class = "evx-none", "No time-to-event result for this outcome. Trace the curves and open the Pooled analysis (or press Calculate every outcome)."))
    agree <- if (F$has_p && !is.null(tte) && F$ratio) { ag <- ev_pool_agree(p, tte)
      div(class = paste("evx-agree", if (ag$state == "agree") "ok" else "warn"), tags$b(switch(ag$state, agree = "The two pooled results agree.", partial = "The two pooled results agree in direction, not in significance.", differ = "The two pooled results do not agree.")),
        sprintf(" %s %.2f against HR %.2f: %s.", p$sm, p$est, tte$hr, ag$why),
        " Both are discussed below. They answer slightly different questions: the Forest plot uses the summary each paper reports, the time-to-event result uses the curves.") } else NULL
    rows_ui <- lapply(vs, function(z) { s <- z$row; cd <- F$cds[[as.character(s$eid)]]
      res <- if (is.null(cd) && !isTRUE(z$dc)) span(class = "ev-none", "Not read yet") else if (!isTRUE(z$reported)) span(class = "ev-none", "Not reported") else if (!is.finite(z$eff$est)) span(class = "ev-none", "Result not comparable") else span(ev_fmt_eff(z$eff))
      vt <- if (nzchar(z$vt %||% "")) ev_pill(z$vt) else span(class = "ev-none", "–")
      tags$tr(onclick = scr_js("ev_open", s$eid), tags$td(tags$b(s$name), ev_grp_tag(s$grp)), tags$td(res),
        tags$td(if (nzchar(z$v)) tags$button(type = "button", class = "ev-vbtn", title = "Click to change the verdict. The app calculated it from the numbers.",
          onclick = sprintf("event.stopPropagation(); %s", scr_js("ev_cycle", sprintf("{eid: %d, oc: '%s', r: Math.random()}", s$eid, o$oid))), ev_pill(z$v, if (!identical(z$v, z$auto) && nzchar(z$auto)) " (edited)" else "")) else span(class = "ev-none", "–")),
        tags$td(vt), tags$td(if (!is.null(cd)) span(class = "evx-t ok", "card") else span(class = "evx-t neu", "no card"))) })
    bullets <- function(x, cls, ico) if (!length(x)) div(class = "aside", "Nothing to report yet.") else lapply(x, function(t) div(class = "evx-pt", span(class = paste("evx-ico", cls), ico), t))
    inf <- F$pts$inf
    inf_ui <- if (!length(inf)) div(class = "aside", "Nothing to show yet: read the cards and pool the studies first.") else tags$table(class = "ev-tbl cmp evx-inf", tags$tr(class = "ev-hd", tags$th("Factor"), tags$th("What the data show"), tags$th("Affects"), tags$th("Origin")),
      lapply(inf, function(z) tags$tr(tags$td(tags$b(z$factor), if (nzchar(z$flag)) span(class = paste("evx-t", if (z$flag == "low") "ok" else "warn"), z$flag)), tags$td(z$text), tags$td(z$affects),
        tags$td(span(class = paste("evx-t", if (z$origin == "calculated") "neu" else if (z$origin == "AI") "ai" else "pg"), z$origin)))))
    dr <- S$ev_draft[[o$name]] %||% ""
    tagList(
      div(class = "ev-ocrow", pills),
      div(class = "evx-pools", card_forest, card_tte), agree,
      div(class = "ev-card ev-cmp", div(class = "ev-cmphead", tags$h3("Study by study"), span(class = "aside", sprintf("%d of %d studies have a result for this outcome.", length(got), nrow(r)))),
        div(class = "ev-scroll", tags$table(class = "ev-tbl cmp", tags$tr(class = "ev-hd", tags$th("Study"), tags$th("Result in the article"), tags$th("Against Forest pooled"), tags$th("Against time-to-event pooled"), tags$th("Card")), rows_ui)),
        div(class = "aside", "Added studies are compared with the pooled result, never part of it. Supports: same direction and overlapping intervals. Differs: opposite direction or no overlap. Inconclusive: the interval includes no effect and is more than twice as wide. Hazard ratios and risk ratios are compared by direction and overlap only.")),
      div(class = "evx-two",
        div(class = "ev-card", tags$h4("What corroborates (calculated)"), bullets(F$pts$good, "g", "✓")),
        div(class = "ev-card", tags$h4("What does not (calculated)"), bullets(F$pts$bad, "r", "✗"))),
      div(class = "ev-card", tags$h4("What may be influencing this result"), inf_ui,
        div(class = "aside", "Design, population, outcome definition and reporting need the full text: they come from the AI discussion below.")),
      uiOutput("ev_disc_ui"),
      div(class = "ev-card", tags$h4("Draft for your Discussion"), div(class = "aside", "A starting paragraph from the verdicts and the cards. It is yours to edit and it is never inserted anywhere on its own. For arguments with their sources, use the Arguments step."),
        textAreaInput("ev_draft_text", NULL, dr, rows = 3, width = "100%"),
        actionButton("ev_draft_go", "Write a draft with AI", class = "ai-look btn-sm"), span(class = "aside", " About $0.01. Uses the verdicts and explanations, not the PDFs.")))
  })

  # ---- the AI discussion
  disc_item <- function(it) {
    good <- identical(it$side, "corroborates"); ico <- if (good) span(class = "evx-ico g", "✓") else span(class = paste("evx-ico", if (identical(it$strength, "weak")) "y" else "r"), if (identical(it$strength, "weak")) "!" else "✗")
    div(class = paste("evx-it", if (identical(it$status, "kept")) "kept"), ico, div(class = "evx-tx", it$text, div(class = "evx-src", span(class = paste("evx-t", if (it$strength == "strong") "ok" else if (it$strength == "weak") "warn" else "neu"), it$strength), src_tags(it))),
      div(class = "evx-ctl", if (identical(it$status, "kept")) span(class = "evx-t ok", "in Arguments") else tagList(
        tags$button(type = "button", onclick = scr_js("ev_dkeep", sprintf("'%s'", it$id)), "Keep"), tags$button(type = "button", onclick = scr_js("ev_ddrop", sprintf("'%s'", it$id)), "Drop"))))
  }
  output$ev_disc_ui <- renderUI({
    disc_rev(); card_rev(); o <- cur_o(); req(!is.null(o)); d <- ai_get(paste0("disc:", o$name)); sts <- studies_ai(); b <- busy()
    head <- div(class = "evx-dh", div(span(class = "evx-eyebrow ai", "AI discussion · ", o$name), div(class = "aside", "The AI reads the full PDF of each study and discusses what corroborates and what disagrees, with the page of each claim. Frank, not flattering: it will say when the data do not support an idea.")))
    if (!length(sts)) return(div(class = "ev-card evx-ai", head, div(class = "notice warn", "No study has a PDF in the project yet. Upload the PDFs in Studies first: without them nothing can be checked.")))
    def <- character(); tot <- 0; for (z in sts) { pg <- z$pages %||% 20; if (is.na(pg)) pg <- 20; if (tot + pg <= 90) { def <- c(def, z$eid); tot <- tot + pg } }
    sel <- isolate(input$ev_disc_studies); sel <- if (is.null(sel)) as.character(def) else sel
    pick <- checkboxGroupInput("ev_disc_studies", NULL, choices = stats::setNames(vapply(sts, function(z) as.character(z$eid), ""), vapply(sts, function(z) sprintf("%s (%s pp.)", z$name, if (is.na(z$pages)) "?" else z$pages), "")), selected = sel, inline = TRUE)
    run <- div(class = "evx-run", pick, uiOutput("ev_disc_cost", inline = TRUE),
      if (identical(b, "disc")) span(class = "evx-busy", "The AI is reading the PDFs… this can take a few minutes. You can keep working.") else tagList(
        actionButton("ev_disc_go", if (is.null(d)) "Discuss with AI" else "Run again", class = "ai-look"), if (!ai$ready()) span(class = "aside", ai$reason())))
    if (is.null(d)) return(div(class = "ev-card evx-ai", head, run, if (!is.null(S$ev_ai[[paste0("err:", o$name)]])) div(class = "notice error", S$ev_ai[[paste0("err:", o$name)]])))
    keep <- function(x) Filter(function(it) !identical(it$status, "dropped"), x)
    co <- keep(d$corroborates); di <- keep(d$disagrees); nc <- length(co); nd <- length(di)
    div(class = "ev-card evx-ai", head, run, div(class = "aside", paste("Last run", d$ts)),
      div(class = "evx-two", div(class = "evx-col", tags$h4(class = "g", "Corroborates: what is good for your conclusion"), if (nc) lapply(co, disc_item) else div(class = "aside", "Nothing kept.")),
          div(class = "evx-col", tags$h4(class = "r", "Disagrees: what is bad or weakens it"), if (nd) lapply(di, disc_item) else div(class = "aside", "Nothing kept."))),
      if (nzchar(d$pooled_difference %||% "")) div(class = "evx-box", tags$h4("Why the two pooled results differ"), p(d$pooled_difference)),
      if (length(d$added)) div(class = "evx-box", tags$h4("Studies added for discussion"), lapply(d$added, function(a) div(class = "evx-add", tags$b(a$study), span(" "), a$text, div(class = "evx-src", src_tags(a))))),
      div(class = "evx-box", tags$h4("Balance, without hiding anything"),
        if (nc + nd > 0) div(class = "evx-bar", span(class = "g", style = sprintf("width:%d%%", round(100 * nc / (nc + nd)))), span(class = "r", style = sprintf("width:%d%%", 100 - round(100 * nc / (nc + nd))))),
        div(class = "evx-bal", span(tags$b(nc), " corroborate"), span(tags$b(nd), " disagree or weaken")), p(d$balance)),
      div(class = "evx-legend", span(class = "evx-t ok", "quote found"), " the app found the sentence on that page of the PDF. ", span(class = "evx-t neu", "calculated"), " a number computed by the app from your data. ", span(class = "evx-t ai", "AI inference: check"), " the AI's own reading, with no quote: keep only what you agree with. Nothing goes to Arguments or Writing until you press Keep."))
  })
  output$ev_disc_cost <- renderUI({
    ids <- as.integer(input$ev_disc_studies %||% integer()); sts <- studies_ai(); pg <- sum(vapply(Filter(function(z) z$eid %in% ids, sts), function(z) if (is.na(z$pages)) 20 else z$pages, 1))
    span(class = paste("aside", if (pg > 100) "evx-over"), sprintf(" %d pages, about $%.2f (estimate).%s", pg, ev_cost_estimate(max(1, pg)) * 1.3, if (pg > 100) " Too many pages for one request: choose fewer studies." else ""))
  })
  observeEvent(input$ev_disc_go, {
    o <- cur_o(); req(!is.null(o)); if (!ai$ready()) { showNotification(ai$reason(), type = "warning", duration = 8); return() }
    if (nzchar(busy()) || isTRUE(queue_running())) { showNotification("The AI is busy. Wait for it to finish.", type = "warning"); return() }
    ids <- as.integer(input$ev_disc_studies %||% integer()); sts <- Filter(function(z) z$eid %in% ids, studies_ai())
    if (!length(sts)) { showNotification("Choose at least one study.", type = "warning"); return() }
    if (sum(vapply(sts, function(z) if (is.na(z$pages)) 20 else z$pages, 1)) > 100) { showNotification("Too many pages for one request (100 at most). Choose fewer studies.", type = "warning", duration = 8); return() }
    F <- build_facts(o); nm <- o$name
    job <- list(what = "disc", key = ai$key(), model = isolate(ai$model()), outcome = nm, topic = topic_text(), facts = paste(facts_text(F), collapse = "\n"), studies = lapply(sts, function(z) z[c("name", "kind", "path")]))
    busy("disc"); x <- S$ev_ai; x[[paste0("err:", nm)]] <- NULL; S$ev_ai <- x; disc_rev(disc_rev() + 1L)
    get_runner()(job, function(r) {
      busy(""); if (is.null(r)) r <- list(ok = FALSE, message = "The background worker stopped unexpectedly. Try again.", called = FALSE)
      if (isTRUE(r$called)) ai$record_usage(r$usage, job$model)
      if (isTRUE(r$ok)) { ai_set(paste0("disc:", nm), r$disc); if (length(r$skipped)) showNotification(paste("Not sent:", paste(r$skipped, collapse = " ")), type = "warning", duration = 10) }
      else { x <- S$ev_ai; x[[paste0("err:", nm)]] <- as.character(r$message %||% "The AI could not discuss this outcome."); S$ev_ai <- x }
      disc_rev(disc_rev() + 1L) })
  })
  set_item_status <- function(id, st) { o <- cur_o(); k <- paste0("disc:", o$name); d <- ai_get(k); if (is.null(d)) return(NULL)
    side <- if (startsWith(id, "c")) "corroborates" else "disagrees"; it <- NULL
    for (j in seq_along(d[[side]])) if (identical(d[[side]][[j]]$id, id)) { d[[side]][[j]]$status <- st; it <- d[[side]][[j]] }
    ai_set(k, d); disc_rev(disc_rev() + 1L); it }
  add_arg <- function(outcome, claim, strength = "moderate", based = "", counter = "", sec = "main", origin = "manual") {
    a <- args(); aid <- max(c(0L, a$aid)) + 1L
    a <- rbind(a, data.frame(aid = aid, outcome = outcome, claim = claim, strength = strength, based = based, counter = counter, sec = sec, used = FALSE, origin = origin, stringsAsFactors = FALSE)); set_args(a); args_rev(args_rev() + 1L); aid }
  observeEvent(input$ev_dkeep, { id <- as.character(input$ev_dkeep); o <- cur_o(); it <- set_item_status(id, "kept"); if (is.null(it)) return()
    based <- if (length(it$basis)) basis_text(it$basis) else if (isTRUE(it$uses_calc)) "Calculated from the data" else "AI inference (no quote)"
    add_arg(o$name, it$text, if (it$strength %in% names(EV_STRENGTH)) it$strength else "moderate", based, "", if (identical(it$side, "corroborates")) "main" else "lim", "discussion")
    showNotification("Kept. It is now in Arguments.", duration = 3) })
  observeEvent(input$ev_ddrop, set_item_status(as.character(input$ev_ddrop), "dropped"))

  # ---- the chat
  chat_key <- function(o) paste0("chat:", o$name)
  chat_msgs <- function(o) { d <- ai_get(chat_key(o)); if (is.null(d)) list() else (d$msgs %||% list()) }
  send_chat <- function(q) {
    o <- cur_o(); req(!is.null(o)); q <- trimws(q %||% ""); if (!nzchar(q)) return()
    if (!ai$ready()) { showNotification(ai$reason(), type = "warning", duration = 8); return() }
    if (nzchar(busy()) || isTRUE(queue_running())) { showNotification("The AI is busy. Wait for it to finish.", type = "warning"); return() }
    msgs <- chat_msgs(o); msgs[[length(msgs) + 1L]] <- list(role = "user", text = q); ai_set(chat_key(o), list(msgs = msgs))
    F <- build_facts(o); d <- ai_get(paste0("disc:", o$name))
    dtxt <- if (is.null(d)) "The AI discussion has not been run yet." else paste(c("Earlier discussion (corroborates):", vapply(Filter(function(i) !identical(i$status, "dropped"), d$corroborates), function(i) paste0("- ", i$text), ""),
      "Earlier discussion (disagrees):", vapply(Filter(function(i) !identical(i$status, "dropped"), d$disagrees), function(i) paste0("- ", i$text), "")), collapse = "\n")
    hist <- utils::tail(msgs[-length(msgs)], 8); htxt <- if (length(hist)) paste(vapply(hist, function(m) paste0(if (m$role == "user") "REVIEWER: " else "YOU: ", m$text), ""), collapse = "\n") else "(no earlier messages)"
    cards_txt <- paste(vapply(F$vs, function(z) { cd <- F$cds[[as.character(z$row$eid)]]; if (is.null(cd)) paste0(z$row$name, ": no card.") else paste0(z$row$name, " | design: ", ev_field(cd, "design")$value, " | population: ", ev_field(cd, "population")$value, " | primary outcome: ", ev_field(cd, "primary_outcome")$value, " | limitations: ", ev_field(cd, "limitations")$value) }, ""), collapse = "\n")
    sts <- studies_ai(); with_pdf <- isTRUE(input$ev_chat_pdf) && length(sts) && sum(vapply(sts, function(z) if (is.na(z$pages)) 20 else z$pages, 1)) <= 100
    job <- list(what = "chat", key = ai$key(), model = isolate(ai$model()), with_pdf = with_pdf, studies = lapply(sts, function(z) z[c("name", "kind", "path")]),
      context = paste0("Topic of the review: ", topic_text(), "\nOutcome: ", o$name, "\n\nFACTS calculated by the app:\n", paste(facts_text(F), collapse = "\n"), "\n\nStudy cards:\n", cards_txt, "\n\n", dtxt, "\n\nConversation so far:\n", htxt, "\n\nLast message of the reviewer:\n", q))
    busy("chat"); nm <- o$name; chat_rev(chat_rev() + 1L); updateTextAreaInput(session, "ev_chat_q", value = "")
    get_runner()(job, function(r) {
      busy(""); if (is.null(r)) r <- list(ok = FALSE, message = "The background worker stopped unexpectedly. Try again.", called = FALSE)
      if (isTRUE(r$called)) ai$record_usage(r$usage, job$model)
      k <- paste0("chat:", nm); dd <- ai_get(k); ms <- if (is.null(dd)) list() else dd$msgs
      ms[[length(ms) + 1L]] <- if (isTRUE(r$ok)) r$msg else list(role = "assistant", text = paste("Could not answer:", as.character(r$message %||% "unknown error")), basis = list(), kind = "none")
      ai_set(k, list(msgs = ms)); chat_rev(chat_rev() + 1L) })
  }
  observeEvent(input$ev_chat_send, send_chat(input$ev_chat_q))
  observeEvent(input$ev_chat_quick, {
    q <- switch(as.character(input$ev_chat_quick), challenge = "Challenge my conclusion for this outcome. What is the weakest point, and what do the data actually allow me to say?",
      other = "Argue the other side: build the strongest case that the pooled conclusion for this outcome is wrong or misleading.",
      reviewer = "What would a critical peer reviewer say about this outcome, and how should I answer it?", "")
    send_chat(q) })
  observeEvent(input$ev_chat_clear, { o <- cur_o(); x <- S$ev_ai; x[[chat_key(o)]] <- NULL; S$ev_ai <- x; chat_rev(chat_rev() + 1L) })
  observeEvent(input$ev_chat_save, { o <- cur_o(); ms <- chat_msgs(o); i <- as.integer(input$ev_chat_save); if (is.na(i) || i < 1 || i > length(ms)) return(); m <- ms[[i]]
    add_arg(o$name, m$text, "moderate", if (length(m$basis)) basis_text(m$basis) else "From the chat (AI reasoning, no quote)", "", "main", "chat"); showNotification("Saved to Arguments.", duration = 3) })
  output$ev_chat_ui <- renderUI({
    chat_rev(); o <- cur_o(); req(!is.null(o)); ms <- chat_msgs(o); b <- busy()
    msg <- function(m, i) if (identical(m$role, "user")) div(class = "evx-msg me", m$text) else div(class = "evx-msg bot", span(class = "evx-eyebrow ai", "AI · frank"), div(m$text),
      div(class = "evx-src", lapply(m$basis %||% list(), function(x) { pg <- suppressWarnings(as.numeric(x$page)); tagList(span(class = "evx-t pg", title = x$quote, paste0(x$study, if (is.finite(pg)) paste0(" p. ", pg) else "")), span(class = paste("evx-t", if (identical(x$status, "verified")) "ok" else "warn"), if (identical(x$status, "verified")) "quote found" else "check the quote")) }),
        if (!length(m$basis %||% list()) && !identical(m$kind, "none")) kind_tag("inference")),
      if (!identical(m$kind, "none")) tags$button(type = "button", class = "btn btn-outline-primary btn-sm", onclick = scr_js("ev_chat_save", i), "Save to Arguments"))
    oc <- outcomes(); pick <- if (nrow(oc) > 1) tags$select(class = "ev-ocsel", onchange = "Shiny.setInputValue('ev_oc', this.value, {priority: 'event'})", lapply(seq_len(nrow(oc)), function(j) tags$option(value = as.character(oc$oid[j]), selected = if (identical(as.character(oc$oid[j]), as.character(o$oid))) NA, oc$name[j]))) else NULL
    tagList(tags$button(type = "button", class = "ev-fab", `data-evchat` = "1", "Chat with the AI"),
    div(class = "ev-drawer", div(class = "ev-card evx-chat", div(class = "evx-dh", span(class = "evx-eyebrow ai", "Chat with the AI"), span(class = "evx-dhr", if (length(ms)) tags$button(type = "button", class = "scr-link", onclick = scr_js("ev_chat_clear", "Math.random()"), "Clear"), tags$button(type = "button", class = "ev-x", `data-evchat` = "0", title = "Close", HTML("&times;")))), div(class = "ev-ocpick", span("Outcome"), pick %||% tags$b(o$name)),
      div(class = "aside", "Frank and scientific. It tests your ideas against the data instead of agreeing. It sees the calculated facts, the cards and the AI discussion for the chosen outcome; tick the box to let it read the PDFs again for a deep question."),
      div(class = "evx-quick", lapply(list(c("challenge", "Challenge my conclusion"), c("other", "Argue the other side"), c("reviewer", "What would a reviewer say?")), function(z) tags$button(type = "button", class = "evx-sg", onclick = scr_js("ev_chat_quick", sprintf("'%s'", z[1])), z[2]))),
      if (length(ms)) div(class = "evx-msgs", lapply(seq_along(ms), function(i) msg(ms[[i]], i))),
      if (identical(b, "chat")) div(class = "evx-busy", "The AI is answering…"),
      textAreaInput("ev_chat_q", NULL, "", rows = 2, width = "100%", placeholder = "Write your idea or question, for example: can I say that PCI is non-inferior?"),
      div(class = "evx-chatrow", actionButton("ev_chat_send", "Send", class = "btn-primary btn-sm"), checkboxInput("ev_chat_pdf", "Read the PDFs again for this question (more expensive)", FALSE)))))
  })

  # ---------------------------------------------------------------- arguments
  observeEvent(input$ev_ar_edit, { z <- input$ev_ar_edit; a <- args(); i <- match(as.integer(z$aid), a$aid); f <- as.character(z$f)
    if (is.na(i) || !(f %in% c("claim", "strength", "based", "counter", "sec"))) return(); a[[f]][i] <- as.character(z$v %||% ""); set_args(a) })
  observeEvent(input$ev_ar_use, { a <- args(); i <- match(as.integer(input$ev_ar_use), a$aid); if (is.na(i)) return(); a$used[i] <- !a$used[i]; set_args(a); args_rev(args_rev() + 1L) })
  observeEvent(input$ev_ar_del, { a <- args(); a <- a[a$aid != as.integer(input$ev_ar_del), , drop = FALSE]; set_args(a); args_rev(args_rev() + 1L) })
  observeEvent(input$ev_ar_new, { oc <- outcomes(); nm <- input$ev_ar_oc %||% (if (nrow(oc)) oc$name[1] else ""); add_arg(nm, "", "moderate", "", "", "main", "manual") })
  observeEvent(input$ev_ar_suggest, {
    oc <- outcomes(); nm <- input$ev_ar_oc %||% (if (nrow(oc)) oc$name[1] else ""); o <- oc[match(nm, oc$name), ]; req(nrow(o) == 1)
    if (!ai$ready()) { showNotification(ai$reason(), type = "warning", duration = 8); return() }
    if (nzchar(busy()) || isTRUE(queue_running())) { showNotification("The AI is busy. Wait for it to finish.", type = "warning"); return() }
    F <- build_facts(o); d <- ai_get(paste0("disc:", nm)); a <- args(); have <- a$claim[a$outcome == nm]
    dtxt <- if (is.null(d)) "The AI discussion has not been run yet." else paste(c("Discussion (corroborates):", vapply(Filter(function(i) !identical(i$status, "dropped"), d$corroborates), function(i) paste0("- ", i$text), ""), "Discussion (disagrees):", vapply(Filter(function(i) !identical(i$status, "dropped"), d$disagrees), function(i) paste0("- ", i$text), ""), paste("Balance:", d$balance)), collapse = "\n")
    job <- list(what = "suggest", key = ai$key(), model = isolate(ai$model()), context = paste0("Topic of the review: ", topic_text(), "\nOutcome: ", nm, "\n\nFACTS calculated by the app:\n", paste(facts_text(F), collapse = "\n"), "\n\n", dtxt, "\n\nArguments already listed (do not repeat):\n", if (length(have)) paste0("- ", have, collapse = "\n") else "(none)"))
    busy("suggest"); args_rev(args_rev() + 1L)
    get_runner()(job, function(r) {
      busy(""); if (is.null(r)) r <- list(ok = FALSE, message = "The background worker stopped unexpectedly. Try again.", called = FALSE)
      if (isTRUE(r$called)) ai$record_usage(r$usage, job$model)
      if (isTRUE(r$ok)) { for (z in r$args) add_arg(nm, as.character(z$claim %||% ""), if (as.character(z$strength) %in% names(EV_STRENGTH)) as.character(z$strength) else "moderate", as.character(z$based %||% ""), as.character(z$counter %||% ""), if (as.character(z$sec) %in% names(EV_ARG_SECS)) as.character(z$sec) else "main", "suggested") }
      else showNotification(as.character(r$message %||% "The AI could not suggest arguments."), type = "error", duration = 10)
      args_rev(args_rev() + 1L) })
  })
  output$ev_args_ui <- renderUI({
    args_rev(); oc <- outcomes(); a <- isolate(args()); b <- busy()
    ed <- function(aid, f) sprintf("Shiny.setInputValue('ev_ar_edit', {aid: %d, f: '%s', v: this.value, n: Math.random()}, {priority: 'event'})", aid, f)
    card <- function(i) { z <- a[i, ]
      div(class = "ev-card evx-arg", div(class = "evx-argh", span(class = paste("evx-t", c(strong = "ok", moderate = "neu", weak = "warn", exploratory = "warn")[[if (z$strength %in% names(EV_STRENGTH)) z$strength else "moderate"]]), EV_STRENGTH[[if (z$strength %in% names(EV_STRENGTH)) z$strength else "moderate"]]),
          span(class = "evx-t ai", z$origin), if (z$used) span(class = "evx-t ok", "in Writing")),
        tags$textarea(class = "evx-ta claim", rows = 2, onchange = ed(z$aid, "claim"), placeholder = "The claim, written as you would put it in the paper", z$claim),
        div(class = "evx-lbl", "Based on"), tags$textarea(class = "evx-ta", rows = 2, onchange = ed(z$aid, "based"), z$based),
        div(class = "evx-lbl", "Acknowledge (the counter-point)"), tags$textarea(class = "evx-ta", rows = 2, onchange = ed(z$aid, "counter"), placeholder = "What weakens it, or what the reader should keep in mind", z$counter),
        div(class = "evx-argf", div(span(class = "evx-lbl", "Use in "), tags$select(class = "evx-sel", onchange = ed(z$aid, "sec"), lapply(names(EV_ARG_SECS), function(k) tags$option(value = k, selected = if (identical(z$sec, k)) NA, EV_ARG_SECS[[k]]))),
            span(class = "evx-lbl", " Strength "), tags$select(class = "evx-sel", onchange = ed(z$aid, "strength"), lapply(names(EV_STRENGTH), function(k) tags$option(value = k, selected = if (identical(z$strength, k)) NA, EV_STRENGTH[[k]])))),
          div(tags$button(type = "button", class = "scr-link", onclick = scr_js("ev_ar_del", z$aid), "Delete"), tags$button(type = "button", class = paste("btn btn-sm", if (z$used) "btn-success" else "btn-primary"), onclick = scr_js("ev_ar_use", z$aid), if (z$used) "✓ In Writing (click to remove)" else "Add to Writing")))) }
    if (!nrow(oc)) return(div(class = "empty guided-lite", tags$h3("No outcome yet"), p("Define an outcome in Data collection first.")))
    sel <- isolate(input$ev_ar_oc) %||% oc$name[1]
    used <- table(factor(a$sec[a$used], levels = names(EV_ARG_SECS)))
    tagList(
      div(class = "ev-card", tags$h3("Arguments for the paper"), div(class = "aside", "Claims built from the numbers and the PDFs, each with what it rests on and the counter-point to admit. Edit them freely. 'Add to Writing' puts the claim in the Discussion or Conclusions of the manuscript, where you can edit it further."),
        div(class = "evx-argtop", selectInput("ev_ar_oc", NULL, oc$name, selected = sel, width = "220px"),
          if (identical(b, "suggest")) span(class = "evx-busy", "The AI is thinking…") else tagList(tags$button(type = "button", class = "btn ai-look", onclick = scr_js("ev_ar_suggest", "Math.random()"), "Suggest with AI"), tags$button(type = "button", class = "btn btn-outline-primary", onclick = scr_js("ev_ar_new", "Math.random()"), "+ New argument")),
          span(class = "aside", paste(vapply(names(EV_ARG_SECS), function(k) sprintf("%s: %d", sub("Discussion: ", "", EV_ARG_SECS[[k]]), used[[k]]), ""), collapse = " · "))),
        if (!nrow(a)) div(class = "ev-inempty", tags$b("No arguments yet."), span(" Run the AI discussion in By outcome and press Keep on the points you agree with, or press Suggest with AI."))),
      if (nrow(a)) lapply(unique(a$outcome), function(on) tagList(tags$h4(class = "evx-oh", if (nzchar(on)) on else "(no outcome)"), lapply(which(a$outcome == on), card))))
  })

  observeEvent(input$ev_cycle, {
    z <- input$ev_cycle; e <- as.integer(z$eid); oc <- outcomes(); o <- oc[match(as.character(z$oc), as.character(oc$oid)), ]; cd <- card_of(e); if (is.null(cd) || is.na(o$oid)) return()
    for (j in seq_along(cd$results)) if (identical(cd$results[[j]]$outcome, o$name)) {
      cur_v <- cd$results[[j]]$override %||% ""; nx <- c("", "supports", "differs", "inconclusive")[(match(cur_v, c("", "supports", "differs", "inconclusive")) %% 4) + 1]
      cd$results[[j]]$override <- nx; set_card(e, cd) }
    card_rev(card_rev() + 1L)
  })
  observeEvent(input$ev_draft_text, { cho <- sel_oc(); oc <- outcomes(); if (is.na(cho)) cho <- as.character(oc$oid[1]); o <- oc[match(cho, as.character(oc$oid)), ]; if (!nrow(o) || is.na(o$oid)) return()
    d <- S$ev_draft; if (!identical(d[[o$name]] %||% "", input$ev_draft_text %||% "")) { d[[o$name]] <- input$ev_draft_text %||% ""; S$ev_draft <- d } }, ignoreInit = TRUE)
  observeEvent(input$ev_draft_go, {
    if (!ai$ready()) { showNotification(ai$reason(), type = "warning", duration = 8); return() }
    r <- rows(); oc <- outcomes(); pl <- pooled(); cds <- cards(); cho <- sel_oc(); if (is.na(cho)) cho <- as.character(oc$oid[1]); o <- oc[match(cho, as.character(oc$oid)), ]; p <- pl[[cho]]
    lines <- vapply(seq_len(nrow(r)), function(i) { z <- verdict_for(cds[[as.character(r$eid[i])]], o, p, r[i, ]); if (!z$reported || !is.finite(z$eff$est)) return("")
      paste0("- ", r$name[i], " (", if (r$kind[i] == "added") "added study" else "included study", "): ", ev_fmt_eff(z$eff), if (nzchar(z$v)) paste0(" → ", EV_VERDICT[[z$v]]) else "", ". ", cds[[as.character(r$eid[i])]]$ai$why$value %||% "") }, "")
    lines <- lines[nzchar(lines)]; if (!length(lines)) { showNotification("No study has a result for this outcome yet.", type = "warning"); return() }
    pooled_txt <- if (!is.null(p$est)) paste0(p$sm, " ", ev_fmt_eff(list(est = p$est, lo = p$lo, hi = p$hi, measure = ""))) else "not pooled"
    withProgress(message = "Writing the draft…", value = 0.5, {
      res <- ai_call(ai$key(), ai$model(), "You help write the Discussion of a systematic review. Write one short paragraph (3 to 5 sentences) in English that compares the pooled result with the individual studies listed. Use only the facts given: do not invent numbers or studies. Say which studies agree, which differ and the plausible reasons given. Plain academic tone, no headings.",
        list(ai_text_block(paste0("Outcome: ", o$name, "\nPooled result of the review: ", pooled_txt, "\nStudies:\n", paste(lines, collapse = "\n")))),
        list(type = "object", additionalProperties = FALSE, required = list("paragraph"), properties = list(paragraph = list(type = "string"))), max_tokens = 2000, effort = "low", transport = getOption("ponderis.ai_transport", ai_http_transport))
    })
    if (!isTRUE(res$ok)) { showNotification(res$message, type = "error", duration = 10); return() }
    ai$record_usage(res$usage, ai$model())
    if (!length(res$data$paragraph) || !nzchar(res$data$paragraph[1])) { showNotification("The AI answer could not be used. Try again.", type = "error"); return() }
    d <- S$ev_draft; d[[o$name]] <- as.character(res$data$paragraph); S$ev_draft <- d; updateTextAreaInput(session, "ev_draft_text", value = d[[o$name]])
  })

  # ---------------------------------------------------------------- export
  output$ev_export_ui <- renderUI({
    r <- rows(); have <- c(docx = requireNamespace("officer", quietly = TRUE), xlsx = requireNamespace("openxlsx", quietly = TRUE))
    div(class = "ev-exp",
      div(class = "ev-card", tags$h3("Export"), div(class = "aside", "All text in English. Each note carries the name of who wrote it."),
        div(class = "ev-expopts",
          div(class = "ev-exo", span(class = "ev-ico w", "D"), div(tags$b(".docx"), div(class = "aside", "A comparison table for each outcome with the draft paragraph, then a card per study.")),
              tags$button(type = "button", class = "btn btn-primary", onclick = "document.getElementById('ev_dl_docx').click()", disabled = if (!have[["docx"]]) NA, HTML("&darr; Download the .docx"))),
          div(class = "ev-exo", span(class = "ev-ico x", "X"), div(tags$b("Excel"), div(class = "aside", "Sheets for the studies, the outcomes side by side and the notes.")),
              tags$button(type = "button", class = "btn btn-primary", onclick = "document.getElementById('ev_dl_xlsx').click()", disabled = if (!have[["xlsx"]]) NA, HTML("&darr; Download Excel file")))),
        if (!all(have)) div(class = "notice warn", "To export, install the R package", if (!have[["docx"]]) " officer (.docx)", if (!have[["docx"]] && !have[["xlsx"]]) " and", if (!have[["xlsx"]]) " openxlsx (Excel)", ": install.packages(c(\"officer\", \"openxlsx\")), then restart the app."),
        tags$h5(class = "ev-sec", "Include"),
        checkboxInput("ev_inc_src", "Source page next to every item", TRUE),
        checkboxInput("ev_inc_added", "Studies added for discussion, marked Added", TRUE),
        checkboxInput("ev_inc_conf", "Only studies whose card I confirmed", FALSE)))
  })
  export_data <- function() {
    r <- rows(); if (!isTRUE(input$ev_inc_added %||% TRUE)) r <- r[r$kind == "review", , drop = FALSE]; if (isTRUE(input$ev_inc_conf)) r <- r[r$confirmed, , drop = FALSE]
    oc <- outcomes(); list(studies = r, cards = cards(), outcomes = oc, pooled = pooled(), notes = S$ev_notes[S$ev_notes$eid %in% r$eid, , drop = FALSE])
  }
  output$ev_dl_xlsx <- downloadHandler(function() paste0("ponderis-evidence-", format(Sys.Date(), "%Y-%m-%d"), ".xlsx"), function(file) {
    d <- export_data(); ev_xlsx(file, d$studies, d$cards, d$outcomes, d$pooled, d$notes, S$data, isTRUE(input$ev_inc_src %||% TRUE), args()) })
  output$ev_dl_docx <- downloadHandler(function() paste0("ponderis-evidence-", format(Sys.Date(), "%Y-%m-%d"), ".docx"), function(file) {
    d <- export_data(); ev_docx(file, d$studies, d$cards, d$outcomes, d$pooled, d$notes, S$data, S$name, S$ev_draft, isTRUE(input$ev_inc_src %||% TRUE), args()) })

  # the hidden download links are clicked from the side menu and the Export tab, so they must have their address ready
  outputOptions(output, "ev_dl_docx", suspendWhenHidden = FALSE); outputOptions(output, "ev_dl_xlsx", suspendWhenHidden = FALSE)

  # ---------------------------------------------------------------- the tabs and the summary strip (no side bar)
  output$ev_nav <- renderUI({
    r <- rows(); oc <- outcomes(); n <- nrow(r); conf <- sum(r$confirmed); nread <- sum(vapply(cards(), analysed, TRUE)); act <- input$ev_tabs %||% "studies"
    n_oc <- nrow(oc); n_ai <- if (n_oc) sum(vapply(oc$name, function(z) !is.null(ai_get(paste0("disc:", z))), TRUE)) else 0L
    tb <- function(val, lab, ct = NULL) tags$button(type = "button", class = paste("ev-tb", if (identical(act, val)) "on"), `data-tab` = val, lab, if (!is.null(ct)) span(class = "ct", ct))
    au <- table(S$ev_notes$author); au <- au[order(-as.integer(au))]
    notes <- if (length(au)) span(class = "ev-pl", title = "Notes written in this project", "Notes ", tags$b(paste(vapply(names(au), function(a) sprintf("%s %d", if (identical(a, me())) "You" else a, as.integer(au[[a]])), ""), collapse = " · "))) else NULL
    div(class = "ev-nav",
      div(class = "ev-tabsrow", tb("studies", "Studies", n), tb("card", "Study card"), tb("compare", "By outcome", n_oc), tb("args", "Arguments", sum(args()$used)), tb("export", "Export"),
        span(class = "ev-tabfill"), span(class = "ev-small", sprintf("%d %s, %d for discussion", n, if (n == 1) "study" else "studies", sum(r$kind == "added"))),
        tags$button(type = "button", class = "ev-chatbtn", `data-evchat` = "1", "Chat with the AI")),
      div(class = "ev-strip",
        span(class = "ev-pl", "Analyzed by AI ", tags$b(sprintf("%d / %d", nread, n))), span(class = "ev-pl", "Confirmed ", tags$b(sprintf("%d / %d", conf, n))),
        span(class = "ev-pl", "AI discussion ", tags$b(sprintf("%d of %d %s", n_ai, n_oc, if (n_oc == 1) "outcome" else "outcomes"))), notes,
        span(class = "ev-tabfill")))
  })
  observeEvent(input$ev_tabs, {}, ignoreInit = TRUE)
  invisible(NULL)
}
