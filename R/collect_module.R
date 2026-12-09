# "Data collection" mode: the PDF of each included study on the left and, on the right, a hub where the outcomes are typed in.
# Every outcome becomes a table that goes straight to the Forest plot. The converter for medians, standard errors and confidence intervals is here too.

dc_ui <- function() {
  div(class = "screen dc dc-pm",
    div(class = "dc-wrap",
      uiOutput("dc_empty"),
      conditionalPanel("output.dc_has_studies", class = "dc-cp",
        uiOutput("dc_studybar"),
        div(class = "dc-main",
          div(class = "dc-left", uiOutput("dc_pdf")),
          div(class = "dc-right", uiOutput("dc_views"), uiOutput("dc_hub"))))))
}

# One colour per outcome (main, soft): the chips, the pins and the marks in the PDF all use it
DC_PAL <- list(c("#2B6CB0", "#DCEAFA"), c("#0E7C6B", "#D3F0E9"), c("#B7791F", "#FBE9C4"), c("#6B46C1", "#E5DAF7"), c("#B01E32", "#F7D4DA"), c("#33424F", "#DCE3EB"), c("#B83280", "#FAD9EA"), c("#5B7F1A", "#E4F0CC"))
dc_col <- function(oid) DC_PAL[[((as.integer(oid) - 1L) %% length(DC_PAL)) + 1L]]
dc_pin <- function(size = 13, sw = 2.4) HTML(sprintf('<svg width="%d" height="%d" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="%s" stroke-linecap="round" stroke-linejoin="round" aria-hidden="true"><path d="M12 21s-6-5.6-6-10a6 6 0 1 1 12 0c0 4.4-6 10-6 10z"></path><circle cx="12" cy="11" r="2"></circle></svg>', as.integer(size), as.integer(size), sw))
dc_eye <- HTML('<svg width="13" height="13" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round" stroke-linejoin="round" aria-hidden="true"><path d="M2 12s4-7 10-7 10 7 10 7-4 7-10 7S2 12 2 12z"></path><circle cx="12" cy="12" r="3"></circle></svg>')
# the marks of one study are saved as one JSON text: [{i: id, o: outcome, p: page, r: [x, y, w, h] as shares of the page, t: the text under the box}]
mk_read <- function(j) if (is.character(j) && length(j) && nzchar(j)) tryCatch(jsonlite::fromJSON(j, simplifyVector = FALSE), error = function(e) list()) else list()
mk_write <- function(l) as.character(jsonlite::toJSON(l, auto_unbox = TRUE, digits = 6))
mk_where <- function(m) { pg <- sort(unique(vapply(m, function(z) as.integer(z$p), 1L))); if (!length(pg)) "" else paste(if (length(pg) == 1) "Page" else "Pages", paste(pg, collapse = ", ")) }
mk_pages <- function(m) { pg <- sort(unique(vapply(m, function(z) as.integer(z$p), 1L))); paste0("p. ", paste(pg, collapse = ", ")) }

DC_KINDS <- c(meansd = "Mean ± SD", med_iqr = "Median (IQR)", med_range = "Median (range)", med_full = "Median (IQR, range)", mean_se = "Mean ± SE", mean_ci = "Mean (95% CI)")
# which typed fields each way of reporting uses
DC_RAW <- list(meansd = character(), med_iqr = c("med", "q1", "q3"), med_range = c("med", "min", "max"), med_full = c("med", "q1", "q3", "min", "max"), mean_se = c("mean", "se"), mean_ci = c("lo", "hi"))

dc_server <- function(input, output, session, ctx) {
  S <- ctx$S
  cur_s <- reactiveVal(NA_integer_); cur_o <- reactiveVal(NA_integer_); cur_c <- reactiveVal(NA_character_); view <- reactiveVal("out"); new_open <- reactiveVal(FALSE); form_ver <- reactiveVal(0L)

  studies <- reactive({
    ids <- ctx$cn()$ma_ids; if (!length(ids)) return(data.frame(id = integer(), study = character(), stringsAsFactors = FALSE))
    a <- S$records[match(ids, S$records$id), ]
    nm <- vapply(seq_along(ids), function(i) { r <- S$ft[S$ft$id == ids[i], ]; if (nrow(r) && nzchar(r$study[1])) r$study[1] else scr_default_study(a$authors[i], a$year[i]) }, "")
    d <- data.frame(id = ids, study = nm, stringsAsFactors = FALSE); d[order(tolower(d$study)), , drop = FALSE]
  })
  output$dc_has_studies <- reactive(nrow(studies()) > 0); outputOptions(output, "dc_has_studies", suspendWhenHidden = FALSE)
  output$dc_empty <- renderUI(if (!nrow(studies())) div(class = "empty guided-lite", tags$h3("No studies to collect from yet"),
    p("The studies you include after reading the full text appear here, with their PDF on one side and the data form on the other."),
    tags$button(type = "button", class = "btn btn-primary", `data-go` = "screen", "Go to Screening")))
  observe({ s <- studies(); if (nrow(s) && (is.na(cur_s()) || !(cur_s() %in% s$id))) isolate(cur_s(s$id[1])) })
  observe({ o <- S$outcomes; if (nrow(o) && (is.na(cur_o()) || !(cur_o() %in% o$oid))) isolate(cur_o(o$oid[1])); if (!nrow(o)) isolate(cur_o(NA_integer_)) })

  oc_now <- reactive({ o <- S$outcomes; if (is.na(cur_o()) || !(cur_o() %in% o$oid)) o[0, , drop = FALSE] else o[match(cur_o(), o$oid), , drop = FALSE] })
  drow <- function(id, oid) { d <- S$data[S$data$id == id & S$data$oid == oid, , drop = FALSE]; if (nrow(d)) d[1, ] else { b <- dc_blank_data()[1, ]; b[] <- NA; b$id <- id; b$oid <- oid; b$where <- ""; b$notrep <- FALSE; b } }
  state_of <- function(oc, id) dc_complete(oc$type, drow(id, oc$oid))

  # ---------------------------------------------------------------- the marks (where in the PDF each result was found)
  marks_of <- function(id) mk_read(S$mk[[as.character(id)]])
  marks_for <- function(id, oid) Filter(function(z) identical(as.integer(z$o), as.integer(oid)), marks_of(id))
  mk_save <- function(id, l) { z <- S$mk; z[[as.character(id)]] <- if (length(l)) mk_write(l) else NULL; S$mk <- z }
  mk_on <- reactive({ x <- input$dc_mkmode; isTRUE(x$on) && identical(suppressWarnings(as.integer(x$id)), cur_s()) })

  # ---------------------------------------------------------------- left: choose a study, read the PDF
  output$dc_studybar <- renderUI({
    s <- studies(); oc <- oc_now(); S$data; S$mk; cur <- cur_s()
    chips <- lapply(seq_len(nrow(s)), function(i) {
      st <- if (nrow(oc)) state_of(oc, s$id[i]) else "empty"; on <- identical(cur, s$id[i])
      pin <- nrow(oc) && length(marks_for(s$id[i], oc$oid)) > 0
      tags$button(type = "button", class = paste("dc-sc", if (on) "on"), onclick = scr_js("dc_pick_s", s$id[i]),
        span(class = paste("dc-dot", if (st == "empty") "none" else st)), s$study[i],
        if (pin) span(class = "dc-scpin", style = if (!on && nrow(oc)) paste0("color:", dc_col(oc$oid)[1]), title = "Source marked in the PDF", dc_pin(13)))
    })
    div(class = "dc-studybar",
      span(class = "dc-stlab", "Study"), div(class = "dc-schips", chips),
      span(class = "dc-sthint", "Pin = source marked in the PDF for the outcome selected below"))
  })

  output$dc_pdf <- renderUI({
    id <- cur_s(); if (is.na(id)) return(NULL)
    r <- S$ft[S$ft$id == id, ]; has <- nrow(r) && nzchar(r$pdf[1]) && file.exists(ctx$pdf_path(id))
    if (has) tagAppendAttributes(pdf_viewer_ui(id, paste0(ctx$pdf_url(id), "?v=", r$pdf[1]), isolate(S$hl[[as.character(id)]]), class = "dc-pdf"), `data-marking` = "1", `data-study` = isolate(studies()$study[match(id, studies()$id)]))
    else div(class = "dc-slim", div(class = "dc-slim-t", tags$b("No PDF for this study."), span(" Upload it to read it beside the form while you type the data.")),
             fileInput("dc_pdf_up", NULL, accept = c(".pdf", "application/pdf"), buttonLabel = "Upload the PDF", placeholder = "No PDF yet", width = "300px"))
  })
  observeEvent(input$dc_pdf_up, {   # its own id: the box it sits in is the output "dc_pdf"
    f <- input$dc_pdf_up; id <- cur_s(); req(f, !is.na(id)); file.copy(f$datapath, ctx$pdf_path(id), overwrite = TRUE)
    i <- match(id, S$ft$id); ft <- S$ft
    if (is.na(i)) { ft <- rbind(ft, data.frame(id = id, study = studies()$study[match(id, studies()$id)], pdf = "", nr = FALSE, stringsAsFactors = FALSE)); i <- nrow(ft) }
    ft$pdf[i] <- format(Sys.time(), "%H%M%S"); S$ft <- ft
  })

  has_pdf_now <- function(id) { r <- S$ft[S$ft$id == id, ]; nrow(r) > 0 && nzchar(r$pdf[1]) && file.exists(ctx$pdf_path(id)) }

  # the reader sends one message per mark added or removed; the marks are saved here and sent back to the reader
  observeEvent(input$dc_mk_set, {
    x <- input$dc_mk_set; id <- as.integer(x$id); req(!is.na(id)); l <- marks_of(id); oid <- NA_integer_
    if (identical(x$op, "add")) {
      m <- x$mark; r <- suppressWarnings(as.numeric(unlist(m$r))); o <- suppressWarnings(as.integer(m$o)); pg <- suppressWarnings(as.integer(m$p))
      req(length(r) == 4, all(is.finite(r)), !is.na(o), !is.na(pg), o %in% S$outcomes$oid)
      if (any(vapply(l, function(z) identical(z$i, as.character(m$i)), TRUE))) return()
      l[[length(l) + 1L]] <- list(i = as.character(m$i), o = o, p = pg, r = round(pmin(pmax(r, 0), 1), 5), t = substr(as.character(m$t %||% ""), 1, 160)); oid <- o
    } else {
      k <- vapply(l, function(z) identical(z$i, as.character(x$mid)), TRUE); if (!any(k)) return(); oid <- as.integer(l[k][[1]]$o); l <- l[!k]
    }
    mk_save(id, l)
    # "Where in the paper" follows the marks, unless the person typed their own text there
    if (!is.na(oid)) {
      auto <- mk_where(Filter(function(z) identical(as.integer(z$o), oid), l)); cur <- trimws(drow(id, oid)$where %||% ""); if (is.na(cur)) cur <- ""
      if ((!nzchar(cur) || grepl("^Pages? [0-9, ]+$", cur)) && !identical(cur, auto) && (nzchar(auto) || nrow(S$data[S$data$id == id & S$data$oid == oid, , drop = FALSE]))) put(id, oid, "where", auto)
    }
  })
  # state of the marks for the reader: the outcomes with their colours, the one being filled in, and the marks of this study
  observe({
    id <- cur_s(); S$mk; o <- S$outcomes; oc <- cur_o(); req(!is.na(id))
    session$sendCustomMessage("dc_mk", list(id = id, cur = if (is.na(oc)) 0L else oc,
      outs = lapply(seq_len(nrow(o)), function(i) { cl <- dc_col(o$oid[i]); list(oid = o$oid[i], name = o$name[i], c = cl[1], s = cl[2]) }),
      marks = marks_of(id)))
  })
  # the Source chips of the table: open that study's PDF on the marked spot
  observeEvent(input$dc_mk_show, {
    x <- input$dc_mk_show; id <- as.integer(x$id); oid <- as.integer(x$oid); req(!is.na(id))
    if (!identical(cur_s(), id)) cur_s(id)
    session$sendCustomMessage("dc_mk_show", list(id = id, oid = oid))
  })

  cf_new <- cf_server(input, output, session, ctx, cur_s, cur_c, studies, new_open, form_ver)
  # ---------------------------------------------------------------- right: what to show
  output$dc_views <- renderUI(div(class = "scr-seg dc-seg",
    tags$button(type = "button", class = if (view() == "out") "on", onclick = scr_js("dc_view", "'out'"), "Outcomes"),
    tags$button(type = "button", class = if (view() == "chars") "on", onclick = scr_js("dc_view", "'chars'"), title = "Study characteristics (Table 1)", "Table 1"),
    tags$button(type = "button", class = if (view() == "chars2") "on", onclick = scr_js("dc_view", "'chars2'"), title = "Patient characteristics (Table 2)", "Table 2"),
    tags$button(type = "button", class = if (view() == "mod") "on", onclick = scr_js("dc_view", "'mod'"), title = "Variables for meta-regression", "Meta-regression")))
  observeEvent(input$dc_view, view(input$dc_view))

  output$dc_hub <- renderUI(if (view() == "out") uiOutput("dc_out") else if (view() == "chars") uiOutput("dc_chars") else if (view() == "mod") uiOutput("dc_chars3") else uiOutput("dc_chars2"))

  # ---- outcomes
  has_o <- reactive(nrow(S$outcomes) > 0); has_cur <- reactive(!is.na(cur_o()))
  output$dc_out <- renderUI({
    tagList(
      uiOutput("dc_chips"),
      if (new_open() || (!has_o() && !has_c())) div(class = "dc-new",
        textInput("dc_new_name", "Name of the outcome", "", placeholder = "All-cause mortality at 30 days", width = "100%"),
        div(class = "form-group dc-types", tags$label(class = "control-label", "What the papers report (each outcome keeps its own type)"),
          lapply(names(DC_ALL), function(k) tags$label(class = "dc-type-opt", tags$input(type = "radio", name = "dc_type_r", value = k, checked = if (k == "dich") NA,
            onchange = "var w=document.getElementById('dc_unit_wrap'); if(w) w.style.display=(this.value==='cont')?'block':'none'; var c=document.getElementById('dc_ct_wrap'); if(c) c.style.display=(this.value==='curves')?'block':'none'"), DC_ALL[[k]]))),
        # a curve outcome says which way its curves run: falling (survival) or rising (cumulative incidence)
        div(id = "dc_ct_wrap", class = "form-group dc-types", style = "display:none", tags$label(class = "control-label", "This figure shows"),
          tags$label(class = "dc-type-opt", tags$input(type = "radio", name = "dc_ct_r", value = "survival", checked = NA), "Survival (falling curve)"),
          tags$label(class = "dc-type-opt", tags$input(type = "radio", name = "dc_ct_r", value = "cumulative"), "Cumulative incidence (rising curve)")),
        # a continuous outcome needs its unit: it goes into the title after a comma (for example "LVEF, %")
        div(id = "dc_unit_wrap", style = "display:none", textInput("dc_new_unit", "Unit (goes in the title after a comma)", "", placeholder = "e.g. %, mmHg, days, mL/min", width = "100%"),
          div(class = "aside", "The outcome will be called, for example, \"Left ventricular ejection fraction, %\" in every table and plot.")),
        fluidRow(column(6, textInput("dc_new_g1", "First group", "Intervention", width = "100%")), column(6, textInput("dc_new_g2", "Second group", "Control", width = "100%"))),
        textInput("dc_new_parts", "Combined outcome? Its parts (optional)", "", placeholder = "early mortality; neurological complications", width = "100%"),
        div(class = "aside", "For an outcome made of several events, write each part. The AI looks for the combined result and for each part, and the form helps you fill it."),
        div(class = "aside", "You can rename the groups for each outcome. The first group is the one the forest plot calls treatment."),
        tags$button(type = "button", class = "btn btn-primary", onclick = "var g=function(i){var e=document.getElementById(i);return e?e.value:''};var r=document.querySelector('input[name=dc_type_r]:checked');Shiny.setInputValue('dc_new_add',{parts:g('dc_new_parts'),name:g('dc_new_name'),type:r?r.value:'dich',unit:g('dc_new_unit'),ct:(function(){var q=document.querySelector('input[name=dc_ct_r]:checked');return q?q.value:'survival'})(),g1:g('dc_new_g1'),g2:g('dc_new_g2'),r:Math.random()},{priority:'event'})", "Add outcome")),
      if (!is.na(cur_c())) tagList(uiOutput("cf_form"), uiOutput("cf_foot"))
      else if (has_o() && has_cur()) tagList(uiOutput("dc_form"), uiOutput("dc_table")))
  })
  has_c <- reactive(length(cf_read(S$cfig)$outs) > 0)
  output$dc_chips <- renderUI({
    o <- S$outcomes; s <- studies(); S$data; S$mk; cl <- cf_read(S$cfig); cc <- cur_c()
    chips <- lapply(seq_len(nrow(o)), function(i) {
      done <- sum(vapply(s$id, function(id) state_of(o[i, ], id) %in% c("done", "notrep"), TRUE))
      span(class = paste("dc-ocw", if (identical(cur_o(), o$oid[i]) && is.na(cc)) "on"),
        tags$button(type = "button", class = paste("dc-oc", if (identical(cur_o(), o$oid[i]) && is.na(cc)) "on"), onclick = scr_js("dc_pick_o", o$oid[i]), span(class = "dc-ocdot", style = paste0("background:", dc_col(o$oid[i])[1])), o$name[i], tags$small(sprintf("%d/%d", done, nrow(s))), tags$em(class = "dc-tbadge", c(dich = "Dichotomous", cont = "Continuous", gen = "Effect", prop = "Proportion")[[o$type[i]]] %||% o$type[i]),
          if (!is.na(cur_s()) && length(marks_for(cur_s(), o$oid[i]))) span(class = "dc-ocpin", title = "Marked in the PDF", dc_pin(13))),
        tags$button(type = "button", class = "dc-ox", title = "Delete this outcome", `aria-label` = paste("Delete outcome", o$name[i]), onclick = scr_js("dc_del_o", o$oid[i]), "\u00d7"))
    })
    cchips <- lapply(seq_along(cl$outs), function(i) { z <- cl$outs[[i]]; on <- identical(cc, z$id); col <- dc_col(nrow(o) + i)
      n <- length(unique(unlist(lapply(cl$figs, function(f) if (identical(f$co, z$id) && nzchar(f$key %||% "") && as.integer(f$sid) %in% s$id) as.integer(f$sid)))))
      span(class = paste("dc-ocw", if (on) "on"),
        tags$button(type = "button", class = paste("dc-oc", if (on) "on"), onclick = scr_js("cf_pick", sprintf("'%s'", z$id)), span(class = "dc-ocdot", style = paste0("background:", col[1])), z$name, tags$small(sprintf("%d/%d", n, nrow(s))), tags$em(class = "dc-tbadge", "Curves")),
        tags$button(type = "button", class = "dc-ox", title = "Delete this outcome", `aria-label` = paste("Delete outcome", z$name), onclick = scr_js("cf_del_o", sprintf("'%s'", z$id)), "\u00d7")) })
    div(class = "dc-ochips", chips, cchips, tags$button(type = "button", class = "dc-oc add", onclick = scr_js("dc_new_toggle", "Math.random()"), if (new_open()) "\u00d7 Close" else "+ New outcome"))
  })
  observeEvent(input$dc_new_toggle, new_open(!new_open()))
  observeEvent(input$dc_new_add, {
    x <- input$dc_new_add; ty <- as.character(x$type %||% "dich"); if (!ty %in% names(DC_ALL)) ty <- "dich"
    nm <- trimws(x$name %||% ""); if (!nzchar(nm)) { showNotification("Give the outcome a name.", type = "warning"); return() }
    if (identical(ty, "curves")) { cf_new(x); return() }
    if (identical(ty, "cont")) {
      un <- trimws(x$unit %||% "")
      if (!nzchar(un)) { showNotification("A continuous outcome needs a unit, for example % or mmHg. It goes in the title after a comma.", type = "warning", duration = 8); return() }
      nm <- gsub("[ ,]+$", "", nm); if (!endsWith(tolower(nm), tolower(paste0(", ", un)))) nm <- paste0(nm, ", ", un)
    }
    oid <- as.integer(max(c(0L, S$outcomes$oid)) + 1L)
    if (is.null(S$outcomes$parts)) { o0 <- S$outcomes; o0$parts <- rep("", nrow(o0)); S$outcomes <- o0 }
    S$outcomes <- rbind(S$outcomes, data.frame(oid = oid, name = nm, type = ty, g1 = if (nzchar(trimws(x$g1 %||% ""))) trimws(x$g1) else "Intervention", g2 = if (nzchar(trimws(x$g2 %||% ""))) trimws(x$g2) else "Control", parts = oc_parts_clean(x$parts), stringsAsFactors = FALSE))
    cur_o(oid); new_open(FALSE); form_ver(form_ver() + 1L)
  })
  observeEvent(input$dc_pick_o, { cur_o(as.integer(input$dc_pick_o)); cur_c(NA_character_); new_open(FALSE); form_ver(form_ver() + 1L) })

  put <- function(id, oid, f, v) {
    d <- S$data; i <- which(d$id == id & d$oid == oid)
    if (!length(i)) { b <- drow(id, oid); d <- rbind(d, b); i <- nrow(d) }
    if (f %in% DC_FIELDS) d[[f]][i] <- as_num(v) else if (f == "where") d$where[i] <- as.character(v) else if (f == "notrep") d$notrep[i] <- isTRUE(as.logical(v))
    S$data <- d
  }
  observeEvent(input$dc_set, { x <- input$dc_set; put(as.integer(x$id), as.integer(x$oid), x$f, x$v) })

  # ---- the form for one study and one outcome. It is drawn once per study and outcome so that typing is never interrupted.
  output$dc_form <- renderUI({
    form_ver(); cur_o(); id <- cur_s(); oc <- isolate(oc_now()); req(!is.na(id), nrow(oc) == 1)
    sp <- dc_spec(oc$type, oc$g1, oc$g2); d <- isolate(drow(id, oc$oid)); nm <- isolate(studies()$study[match(id, studies()$id)])
    snd <- function(f) sprintf("Shiny.setInputValue('dc_set', {id: %d, oid: %d, f: '%s', v: %s}, {priority: 'event'})", id, oc$oid, f, if (f == "notrep") "this.checked" else "this.value")
    num <- function(i) { f <- sp$f[i]; v <- d[[f]]; div(class = "dc-field", tags$label(sp$label[i]), tags$input(type = "text", inputmode = "decimal", class = "form-control", autocomplete = "off", value = if (is.finite(v)) format(v, digits = 10) else "", onchange = snd(f))) }
    grp <- function(rows) div(class = "dc-grp", lapply(rows, num))
    cgrp <- function(g) {
      idx <- if (g == 1) 1:3 else 4:6; f <- sp$f[idx]; rw <- raw_of(d[[paste0("raw", g)]]); k <- rw$k %||% "meansd"; if (!(k %in% names(DC_KINDS))) k <- "meansd"
      rv <- function(key) { z <- rw$v[[key]]; if (is.null(z)) "" else as.character(z) }
      fld <- function(key, lab) div(class = paste("dc-field rf", paste0("k-", names(DC_RAW)[vapply(DC_RAW, function(q) key %in% q, TRUE)], collapse = " ")), tags$label(lab),
                                    tags$input(type = "text", inputmode = "decimal", class = "form-control", autocomplete = "off", `data-r` = key, value = rv(key)))
      res <- function(j, cls) { ff <- f[j]; val <- d[[ff]]
        div(class = "dc-field", tags$label(sp$label[idx[j]]), tags$input(type = "text", inputmode = "decimal", class = paste("form-control", cls), autocomplete = "off", `data-f` = ff, readonly = if (j < 3 && k != "meansd") NA,
          value = if (is.finite(val)) format(val, digits = 10) else "", onchange = snd(ff))) }
      div(class = "dc-grp dc-gblock", `data-g` = g, `data-id` = id, `data-oid` = oc$oid, `data-kind` = k,
        div(class = "dc-gname", if (g == 1) oc$g1 else oc$g2),
        div(class = "dc-howlab", "How does the paper report it?"),
        div(class = "dc-kinds", lapply(names(DC_KINDS), function(kk) tags$button(type = "button", class = paste("dc-kind", if (kk == k) "on"), `data-k` = kk, DC_KINDS[[kk]]))),
        div(class = "dc-raw", fld("med", "Median"), fld("q1", "Q1 (25%)"), fld("q3", "Q3 (75%)"), fld("min", "Minimum"), fld("max", "Maximum"), fld("mean", "Mean"), fld("se", "Standard error"), fld("lo", "Lower limit"), fld("hi", "Upper limit")),
        div(class = "dc-arrow", "Goes to the table as"),
        div(class = "dc-resrow", res(1, "dc-res"), res(2, "dc-res"), res(3, "dc-n")),
        div(class = "dc-cvnote", `aria-live` = "polite", rw$note %||% ""))
    }
    fields <- switch(oc$type, dich = div(class = "dc-cols", grp(1:2), grp(3:4)), cont = div(class = "dc-cols", cgrp(1), cgrp(2)),
                     gen = div(class = "dc-cols one", div(class = "dc-grp", lapply(1:4, num))), prop = div(class = "dc-cols one", div(class = "dc-grp", lapply(1:2, num))))
    div(class = "dc-form",
      div(class = "dc-fhead", tags$b(nm), span(class = "dc-fdash", "\u2014"), span(class = "dc-fout", oc$name),
          span(class = "dc-tpill", DC_TYPES[[oc$type]]),
          if (oc$type == "gen") span(class = "dc-vs", sprintf("%s versus %s", oc$g1, oc$g2))),
      { pts <- oc_parts(oc); if (length(pts)) div(class = "dc-comb",
          div(tags$b("Combined outcome: "), paste(pts, collapse = " + ")),
          div(class = "s", "Count the patients who had at least one of these, as the paper reports the combined result. When the paper gives only the parts, do not add them up if one patient can have more than one (for example a death after a stroke): use the combined number if it is given, otherwise mark it not reported or write in \u201cWhere in the paper\u201d which part you used."),
          { cd <- tryCatch(ev_card_from_json(S$ev_st$card[match(id, S$ev_st$rid)]), error = function(e) NULL); r <- if (!is.null(cd)) ev_result(cd, oc$name) else NULL
            if (!is.null(r) && nzchar(r$note %||% "")) div(class = "ai", tags$b("AI, from the article: "), r$note, if (is.finite(suppressWarnings(as.integer(r$page)))) sprintf(" (p. %s)", r$page)) }) },
      uiOutput("dc_src"),
      fields,
      div(class = "dc-extra",
        uiOutput("dc_where"),
        tags$label(class = "dc-check", tags$input(type = "checkbox", checked = if (isTRUE(d$notrep)) NA, onchange = snd("notrep")), "This outcome is not reported in this study")),
      div(class = "dc-savebar",
        tags$button(type = "button", class = "btn btn-primary", onclick = sprintf("if (document.activeElement) document.activeElement.blur(); setTimeout(function () { Shiny.setInputValue('dc_save', {id: %d, oid: %d, r: Math.random()}, {priority: 'event'}) }, 150)", id, oc$oid), "Save this study's data"),
        span(class = "aside", "Your numbers are also kept as you type.")),
      tags$details(class = "scr-set", tags$summary("Outcome settings"),
        div(class = "dc-set",
          div(class = "dc-field wide", tags$label("Outcome name"), tags$input(type = "text", class = "form-control", value = oc$name, onchange = sprintf("Shiny.setInputValue('dc_oset', {oid: %d, f: 'name', v: this.value}, {priority: 'event'})", oc$oid))),
          div(class = "dc-field", tags$label("First group"), tags$input(type = "text", class = "form-control", value = oc$g1, onchange = sprintf("Shiny.setInputValue('dc_oset', {oid: %d, f: 'g1', v: this.value}, {priority: 'event'})", oc$oid))),
          div(class = "dc-field", tags$label("Second group"), tags$input(type = "text", class = "form-control", value = oc$g2, onchange = sprintf("Shiny.setInputValue('dc_oset', {oid: %d, f: 'g2', v: this.value}, {priority: 'event'})", oc$oid))),
          div(class = "dc-field wide", tags$label("Combined outcome: its parts (optional, separated by ;)"), tags$input(type = "text", class = "form-control", value = gsub("|", "; ", oc$parts %||% "", fixed = TRUE), placeholder = "early mortality; neurological complications", onchange = sprintf("Shiny.setInputValue('dc_oset', {oid: %d, f: 'parts', v: this.value, r: Math.random()}, {priority: 'event'})", oc$oid))),
          tags$button(type = "button", class = "btn btn-outline-danger btn-sm", onclick = scr_js("dc_del", "Math.random()"), "Delete this outcome"))))
  })
  # the strip above the numbers: where the result was marked in the PDF (or an invitation to mark it)
  output$dc_src <- renderUI({
    id <- cur_s(); oc <- oc_now(); S$mk; req(!is.na(id), nrow(oc) == 1)
    if (!has_pdf_now(id)) return(NULL)
    mine <- marks_for(id, oc$oid); cl <- dc_col(oc$oid); on <- mk_on()
    go <- "if (window.pvMkMode) pvMkMode('.dc-left', true)"
    if (length(mine)) {
      chips <- lapply(mine, function(m) {
        t <- trimws(as.character(m$t %||% "")); lab <- if (nzchar(t)) paste0("\u201c", if (nchar(t) > 38) paste0(substr(t, 1, 36), "\u2026") else t, "\u201d") else "box in the page"
        span(class = "dc-mkchip",
          tags$button(type = "button", onclick = sprintf("if (window.pvMkShow) pvMkShow('.dc-left', '%s')", m$i), dc_eye, span(tags$b(paste0("p. ", m$p)), " \u00b7 ", lab)),
          tags$button(type = "button", class = "x", title = "Remove this mark", `aria-label` = "Remove this mark",
            onclick = sprintf("Shiny.setInputValue('dc_mk_set', {id: %d, op: 'rm', mid: '%s', r: Math.random()}, {priority: 'event'})", id, m$i), "\u00d7"))
      })
      div(class = "dc-src dc-src-on", style = sprintf("background:%s;border-left-color:%s", cl[2], cl[1]),
        div(class = "dc-src-h", span(class = "dc-srcdot", style = paste0("background:", cl[1])), tags$strong("Source marked in the PDF"),
          tags$button(type = "button", class = "dc-src-btn", onclick = go, "+ Mark another place")),
        div(class = "dc-mkchips", chips))
    } else if (!on) {
      div(class = "dc-src dc-src-off",
        span(class = "dc-src-ic", dc_pin(24, 1.8)),
        div(class = "dc-src-t", div(class = "dc-src-q", "Where did you find this result?"), div(class = "dc-src-s", "Mark it in the PDF so you, and anyone who checks your work, can get back to it in one click.")),
        tags$button(type = "button", class = "dc-src-go", onclick = go, "Mark it in the PDF"))
    }
  })
  output$dc_where <- renderUI({
    form_ver(); S$mk; id <- cur_s(); oc <- isolate(oc_now()); req(!is.na(id), nrow(oc) == 1)
    d <- isolate(drow(id, oc$oid)); w <- d$where; if (is.null(w) || is.na(w)) w <- ""
    mine <- marks_for(id, oc$oid); auto <- mk_where(mine)
    snd <- sprintf("Shiny.setInputValue('dc_set', {id: %d, oid: %d, f: 'where', v: this.value}, {priority: 'event'})", id, oc$oid)
    tags$label(class = "dc-where", span(class = "dc-wl", "Where in the paper", if (length(mine) && identical(trimws(w), auto)) span(class = "dc-fill", "filled from your marks \u00b7 you can edit it")),
      tags$input(type = "text", class = "form-control", placeholder = "Table 2, page 5", value = w, onchange = snd))
  })
  observeEvent(input$dc_oset, { x <- input$dc_oset; o <- S$outcomes; i <- match(as.integer(x$oid), o$oid); v <- trimws(x$v)
    if (!is.na(i) && identical(x$f, "parts")) { if (is.null(o$parts)) o$parts <- ""; o$parts[i] <- oc_parts_clean(v); S$outcomes <- o; form_ver(form_ver() + 1L); return() }
    if (!is.na(i) && nzchar(v)) { o[[x$f]][i] <- v; S$outcomes <- o; if (x$f != "name") form_ver(form_ver() + 1L) } })
  observeEvent(input$dc_save, {
    x <- input$dc_save; s <- studies(); i <- match(as.integer(x$id), s$id); oc <- S$outcomes[match(as.integer(x$oid), S$outcomes$oid), , drop = FALSE]
    if (is.na(i) || !nrow(oc)) return()
    showNotification(sprintf("Saved: %s (%s).", s$study[i], oc$name), duration = 3, type = "message")
    form_ver(form_ver() + 1L)
    if (i < nrow(s)) cur_s(s$id[i + 1L])
  })
  del_oid <- reactiveVal(NA_integer_)
  ask_del <- function(oid) {
    o <- S$outcomes[match(oid, S$outcomes$oid), , drop = FALSE]; if (!nrow(o)) return()
    del_oid(as.integer(oid))
    showModal(modalDialog(title = "Delete this outcome?", sprintf("\"%s\" and the numbers you typed for it are deleted. This cannot be undone.", o$name), footer = tagList(modalButton("Cancel"), actionButton("dc_del_ok", "Delete", class = "btn-danger")), easyClose = TRUE))
  }
  observeEvent(input$dc_del, ask_del(cur_o()))
  observeEvent(input$dc_del_o, ask_del(as.integer(input$dc_del_o)))
  observeEvent(input$dc_del_ok, { o <- del_oid(); S$outcomes <- S$outcomes[S$outcomes$oid != o, , drop = FALSE]; S$data <- S$data[S$data$oid != o, , drop = FALSE]
    z <- S$mk; for (k in names(z)) { l <- Filter(function(m) !identical(as.integer(m$o), o), mk_read(z[[k]])); z[[k]] <- if (length(l)) mk_write(l) else NULL }; S$mk <- z
    if (identical(cur_o(), o)) cur_o(NA_integer_); del_oid(NA_integer_); removeModal() })
  # empty one row of the table (the study stays in the list; only its numbers for this outcome are cleared)
  observeEvent(input$dc_clear_s, { x <- input$dc_clear_s; S$data <- S$data[!(S$data$id == as.integer(x$id) & S$data$oid == as.integer(x$oid)), , drop = FALSE]; form_ver(form_ver() + 1L) })

  # ---- one-click conversion: the person says how the paper reports the group (median and IQR, median and range...) and types the numbers.
  # The mean and SD are worked out at once and written to the table.
  raw_of <- function(x) if (is.character(x) && length(x) && nzchar(x)) tryCatch(jsonlite::fromJSON(x, simplifyVector = FALSE), error = function(e) list()) else list()
  observeEvent(input$dc_raw, {
    x <- input$dc_raw; id <- as.integer(x$id); oid <- as.integer(x$oid); g <- as.integer(x$g); k <- x$kind
    req(!is.na(id), !is.na(oid), g %in% 1:2, k %in% names(DC_KINDS))
    f <- if (g == 1) c("a", "b", "c") else c("d", "e", "f")
    v <- function(key) { z <- x$v[[key]]; if (is.null(z) || !nzchar(z)) NA_real_ else as_num(z) }
    n <- v("n"); res <- NULL; msg <- ""
    if (k != "meansd") {
      need <- switch(k, med_iqr = c("med", "q1", "q3"), med_range = c("med", "min", "max"), med_full = c("med", "q1", "q3", "min", "max"), mean_se = c("mean", "se"), mean_ci = c("lo", "hi"))
      if (!is.finite(n) || n < 2 || !all(vapply(need, function(q) is.finite(v(q)), TRUE))) msg <- "Fill in n and the numbers above."
      else {
        r <- tryCatch(switch(k,
          med_iqr = conv_row(n, med = v("med"), q1 = v("q1"), q3 = v("q3")),
          med_range = conv_row(n, med = v("med"), min = v("min"), max = v("max")),
          med_full = conv_row(n, med = v("med"), q1 = v("q1"), q3 = v("q3"), min = v("min"), max = v("max")),
          mean_se = data.frame(mean = v("mean"), sd = conv_se_to_sd(v("se"), n), source = "SD = SE × √n", note = "", stringsAsFactors = FALSE),
          mean_ci = data.frame(mean = (v("lo") + v("hi")) / 2, sd = conv_ci_to_sd(v("lo"), v("hi"), n), source = "SD from the 95% CI (t distribution)", note = "assumes a 95% interval for the mean", stringsAsFactors = FALSE)),
          error = function(e) data.frame(mean = NA_real_, sd = NA_real_, source = "error", note = conditionMessage(e), stringsAsFactors = FALSE))
        if (is.finite(r$mean) && is.finite(r$sd)) { res <- r; msg <- sprintf("Mean %s, SD %s · %s%s", signif(r$mean, 5), signif(r$sd, 5), r$source, if (nzchar(r$note)) paste0(" (", r$note, ")") else "") }
        else msg <- if (nzchar(r$note)) r$note else "These numbers cannot be converted."
      }
      put(id, oid, f[1], if (is.null(res)) NA else res$mean); put(id, oid, f[2], if (is.null(res)) NA else res$sd); put(id, oid, f[3], n)
    }
    # remember how the paper reported it, so the form opens the same way next time
    d <- S$data; i <- which(d$id == id & d$oid == oid)
    if (!length(i)) { d <- rbind(d, drow(id, oid)); i <- nrow(d) }
    col <- paste0("raw", g)
    d[[col]][i] <- as.character(jsonlite::toJSON(list(k = k, v = lapply(x$v, as.character), note = msg), auto_unbox = TRUE))
    S$data <- d
    session$sendCustomMessage("dc_conv", list(id = id, oid = oid, g = g, ok = !is.null(res), mean = if (is.null(res)) NA else signif(res$mean, 8), sd = if (is.null(res)) NA else signif(res$sd, 8), note = msg))
  })

  # ---- the table of the outcome, one row per study
  output$dc_table <- renderUI({
    oc <- oc_now(); req(nrow(oc) == 1); s <- studies(); sp <- dc_spec(oc$type, oc$g1, oc$g2); S$data; S$mk; cl <- dc_col(oc$oid)
    rows <- lapply(seq_len(nrow(s)), function(i) { d <- drow(s$id[i], oc$oid); st <- dc_complete(oc$type, d)
      tags$tr(class = paste(if (identical(cur_s(), s$id[i])) "cur"), onclick = scr_js("dc_pick_s", s$id[i]),
        tags$td(tags$span(class = paste("dc-dot", if (st == "empty") "none" else st)), s$study[i]),
        lapply(seq_len(nrow(sp)), function(j) tags$td(class = "num", if (st == "notrep") "" else if (is.finite(d[[sp$f[j]]])) format(d[[sp$f[j]]], digits = 8) else "")),
        tags$td(class = "dc-stl", c(done = "Complete", notrep = "Not reported", partial = "Incomplete", empty = "Empty")[[st]],
          if (st != "empty") tags$button(type = "button", class = "dc-rx", title = "Clear the numbers of this row", `aria-label` = paste("Clear row", s$study[i]),
            onclick = sprintf("event.stopPropagation(); Shiny.setInputValue('dc_clear_s', {id: %d, oid: %d, r: Math.random()}, {priority: 'event'})", s$id[i], oc$oid), "\u00d7")),
        tags$td(class = "dc-srccell", { m <- marks_for(s$id[i], oc$oid)
          if (length(m)) tags$button(type = "button", class = "dc-srcchip", style = sprintf("border-color:%s;background:%s", cl[1], cl[2]), title = "Open the PDF on the marked spot",
              onclick = sprintf("event.stopPropagation(); Shiny.setInputValue('dc_mk_show', {id: %d, oid: %d, r: Math.random()}, {priority: 'event'})", s$id[i], oc$oid), dc_pin(12), mk_pages(m))
          else if (st != "empty") span(class = "dc-nomark", "not marked") })) })
    div(class = "dc-tbl",
      div(class = "dc-thead", tags$b(oc$name), tags$small(DC_TYPES[[oc$type]])),
      div(class = "dc-scroll", tags$table(class = "scr-table", tags$thead(tags$tr(tags$th("Study"), lapply(sp$label, tags$th), tags$th("Status"), tags$th("Source"))), tags$tbody(rows))),
      div(class = "aside dc-tnote", "Click a page chip to open that study's PDF on the marked spot."),
      div(class = "dc-actions",
        downloadButton("dc_csv", "This table (CSV)", class = "btn-outline-primary btn-sm"),
        actionButton("dc_send", "Open the forest plot →", class = "btn-primary btn-sm")))
  })
  observeEvent(input$dc_pick_s, cur_s(as.integer(input$dc_pick_s)))

  export_now <- function() { oc <- oc_now(); s <- studies(); if (nrow(oc) != 1) return(NULL); dc_export(oc, S$data, data.frame(id = s$id, study = s$study, stringsAsFactors = FALSE), S$records, S$chars, S$tcols, ev = S$ev_st) }
  output$dc_csv <- downloadHandler(function() paste0(gsub("[^A-Za-z0-9]+", "_", oc_now()$name), ".csv"), function(file) {
    d <- export_now(); if (is.null(d)) d <- data.frame(); utils::write.csv(d, file, row.names = FALSE, na = "") })
  # Sends one outcome to the Forest plot (also used by the outcome buttons there)
  # ui = FALSE only refreshes the numbers (the title, arm names and settings the user edited stay as they are)
  send_outcome <- function(oid, go = TRUE, ui = TRUE, notify = TRUE) {
    o <- S$outcomes; oc <- o[match(oid, o$oid), , drop = FALSE]
    if (!nrow(oc) || is.na(oc$oid)) return(invisible(FALSE))
    s <- studies(); d <- dc_export(oc, S$data, data.frame(id = s$id, study = s$study, stringsAsFactors = FALSE), S$records, S$chars, S$tcols, ev = S$ev_st)
    if (is.null(d) || nrow(d) < 2) { if (notify) showNotification(sprintf("Collect the numbers of at least two studies for \"%s\" first.", oc$name), type = "warning"); return(invisible(FALSE)) }
    d[] <- lapply(d, function(x) ifelse(is.na(x), "", as.character(x)))
    if (ui) {
      by <- fp_by()[[as.character(oc$oid)]]
      fp_try$n <- 0L; fp_pend(list(type = oc$type, set = by %||% list()))
    }
    ctx$raw(list(data = d, sep = ",", enc = "UTF-8", name = paste0(oc$name, ".csv"), oid = oc$oid))
    ctx$detect_msg(sprintf("From Data collection: %s (%d studies). %s is the treatment group and %s the control.", oc$name, nrow(d), oc$g1, oc$g2))
    if (ui) {
      updateSelectInput(session, "type", selected = oc$type)
      updateTextInput(session, "plot_title", value = oc$name)
      updateTextInput(session, "arm_e", value = oc$g1); updateTextInput(session, "arm_c", value = oc$g2)
    }
    if (go) updateRadioButtons(session, "mode", selected = "forest")
    invisible(TRUE)
  }
  # ---- Forest plot state kept in the project: which outcome is loaded and the analysis settings
  FP_SEL <- c("sm", "method", "incr", "model", "tau", "sort", "layout"); FP_CHK <- c("hk", "pi")
  fp_pend <- reactiveVal(NULL); fp_try <- new.env(); fp_try$n <- 0L
  fp_by <- reactiveVal(list())   # analysis settings kept separately for each outcome (names are the outcome ids)
  observe({
    if (!is.null(fp_pend())) return()
    r <- ctx$raw(); if (is.null(r) || is.null(r$oid)) return()
    set <- list(); for (k in FP_SEL) { v <- input[[k]]; if (!is.null(v) && length(v) == 1 && nzchar(v)) set[[k]] <- v }
    for (k in FP_CHK) { v <- input[[k]]; if (!is.null(v)) set[[k]] <- isTRUE(v) }
    by <- isolate(fp_by()); by[[as.character(r$oid)]] <- set
    if (!identical(by, isolate(fp_by()))) fp_by(by)
    js <- as.character(jsonlite::toJSON(list(oid = r$oid, set = set, by = by), auto_unbox = TRUE))
    if (!identical(js, isolate(S$fp))) S$fp <- js
  })
  ctx$reg$fp_restore <- function(js) {
    st <- if (nzchar(js %||% "")) tryCatch(jsonlite::fromJSON(js, simplifyVector = FALSE), error = function(e) NULL) else NULL
    oid <- suppressWarnings(as.integer(st$oid %||% NA))
    o <- S$outcomes
    by <- st$by %||% list(); if (!length(by) && !is.na(oid)) by[[as.character(oid)]] <- st$set %||% list()
    fp_by(by)
    if (is.na(oid) || !(oid %in% o$oid)) { fp_pend(NULL); if (!is.null(ctx$raw())) ctx$raw(NULL); return(invisible()) }
    send_outcome(oid, go = FALSE, notify = FALSE)
  }
  observe({
    p <- fp_pend(); req(p)
    req(identical(input$type, p$type))
    fp_try$n <- fp_try$n + 1L
    done <- TRUE
    for (k in intersect(names(p$set), FP_SEL)) {
      want <- as.character(p$set[[k]]); have <- input[[k]]
      if (is.null(have) || !identical(as.character(have), want)) { done <- FALSE; updateSelectInput(session, k, selected = want) }
    }
    for (k in intersect(names(p$set), FP_CHK)) {
      want <- isTRUE(p$set[[k]]); have <- input[[k]]
      if (is.null(have) || !identical(isTRUE(have), want)) { done <- FALSE; updateCheckboxInput(session, k, value = want) }
    }
    if (done || fp_try$n > 8L) fp_pend(NULL)
  })
  observeEvent(input$dc_send, { oc <- oc_now(); if (nrow(oc)) { if (!identical(ctx$raw()$oid, oc$oid)) send_outcome(oc$oid, go = FALSE); updateRadioButtons(session, "mode", selected = "forest") } })
  observeEvent(input$fp_pick, { oid <- as.integer(input$fp_pick$oid); if (isTRUE(send_outcome(oid, go = FALSE))) { cur_o(oid); follow(oid) } })
  # The forest plot follows Data collection: it loads the outcome you are working on and keeps its numbers current as you type
  follow <- reactiveVal(NA_integer_)   # outcome the user picked in Data collection; the forest switches to it as soon as it has numbers
  live_sig <- reactive({ oc <- oc_now(); if (!nrow(oc)) return(NULL); list(oc, S$data[S$data$oid == oc$oid, , drop = FALSE], studies()$id, S$chars, S$tcols) }) |> debounce(500)
  observe({
    sig <- live_sig(); if (is.null(sig)) return()
    oid <- sig[[1]]$oid
    isolate({
      if (!is.null(fp_pend())) return()
      cur <- ctx$raw()$oid
      if (!is.null(cur) && identical(as.integer(cur), as.integer(oid))) send_outcome(oid, go = FALSE, ui = FALSE, notify = FALSE)
      else if (!is.null(cur) && identical(as.integer(follow()), as.integer(oid))) send_outcome(oid, go = FALSE, notify = FALSE)
      else if (is.null(cur) && identical(ctx$stage(), "project")) send_outcome(oid, go = FALSE, notify = FALSE)
    })
  })
  observeEvent(input$dc_pick_o, { oc <- oc_now(); follow(oc$oid); if (nrow(oc) && !identical(ctx$raw()$oid, oc$oid)) send_outcome(oc$oid, go = FALSE, notify = FALSE) }, priority = -1)
  observeEvent(input$dc_new_add, { oc <- oc_now(); follow(oc$oid); if (nrow(oc)) send_outcome(oc$oid, go = FALSE, notify = FALSE) }, priority = -1)
  outs_ui <- function() {
    o <- S$outcomes; if (nrow(o) < 1) return(NULL)
    cur <- ctx$raw()$oid %||% NA_integer_
    div(class = "fp-outs", span(class = "fp-lab", "Outcome"),
      lapply(seq_len(nrow(o)), function(i) tags$button(type = "button", class = paste("fp-out", if (isTRUE(o$oid[i] == cur)) "on"),
        onclick = sprintf("Shiny.setInputValue('fp_pick', {oid: %d, r: Math.random()}, {priority:'event'})", o$oid[i]), o$name[i])))
  }
  output$fp_outcomes <- renderUI(outs_ui())
  # Analysis inside a review: before two studies have numbers, the page says what is missing and leads to Data collection (not to a CSV)
  output$an_in_project <- reactive(identical(ctx$stage(), "project"))
  outputOptions(output, "an_in_project", suspendWhenHidden = FALSE)
  output$an_project_empty <- renderUI({
    req(identical(ctx$stage(), "project")); o <- S$outcomes; s <- studies(); n <- nrow(s)
    go <- tags$button(type = "button", class = "btn btn-primary an-go", `data-go-mode` = "collect", "Open Data collection")
    if (!nrow(o)) return(div(class = "empty guided", h2("Define an outcome first"), p(class = "lede", sprintf("The forest plot is built from the numbers you collect. Your review has %d %s in the meta-analysis; define the first outcome in Data collection and fill in its numbers.", n, if (n == 1) "study" else "studies")), div(class = "empty-actions", go)))
    have <- vapply(seq_len(nrow(o)), function(i) { d <- tryCatch(dc_export(o[i, , drop = FALSE], S$data, data.frame(id = s$id, study = s$study, stringsAsFactors = FALSE), S$records, S$chars, S$tcols, ev = S$ev_st), error = function(e) NULL); if (is.null(d)) 0L else nrow(d) }, 0L)
    div(class = "empty guided", h2("Your forest plot will appear here"),
      p(class = "lede", "It is built from the numbers in Data collection, as soon as two studies have them for an outcome."),
      tags$ul(class = "an-need", lapply(seq_len(nrow(o)), function(i) tags$li(.noWS = "inside", tags$b(o$name[i], .noWS = "after"), sprintf(": %d of %d %s with numbers%s", have[i], n, if (n == 1) "study" else "studies", if (have[i] < 2) sprintf(" (%d more needed)", 2L - have[i]) else " \u2014 open it above")))),
      div(class = "empty-actions", go))
  })
  output$wr_outcomes <- renderUI(outs_ui())

  # ---------------------------------------------------------------- Table 1 (study characteristics) and Table 2 (patient characteristics)
  # Both tables are editable: add columns, rename them, move them and delete the ready-made ones. Values are kept per study in S$chars.
  TBL_NAME <- c(t1 = "Table 1", t2 = "Table 2", mod = "the variables for meta-regression")
  tcols_of <- function(t) { d <- S$tcols; d[d$tbl == t, , drop = FALSE] }
  tbl_ui <- function(t) {
    s <- studies(); ch <- isolate(S$chars); cols <- tcols_of(t); n <- nrow(cols)
    for (k in setdiff(cols$key, names(ch))) ch[[k]] <- ""
    ico <- function(txt, title, act, key, cls = "") tags$button(type = "button", class = paste("dc-ci", cls), title = title, `aria-label` = title, onclick = sprintf("Shiny.setInputValue('dc_col', {t:'%s', key:'%s', act:'%s', r: Math.random()}, {priority:'event'})", t, key, act), HTML(txt))
    head <- tags$tr(tags$th("Study"), lapply(seq_len(n), function(j) { k <- cols$key[j]
      tags$th(div(class = "dc-th", span(class = "dc-tt", dc_col_title(cols$label[j], cols$type[j], cols$unit[j])),
        div(class = "dc-tools", if (j > 1) ico("&#9664;", "Move left", "left", k), if (j < n) ico("&#9654;", "Move right", "right", k), ico("&#9998;", "Rename or change the type", "edit", k), ico("&times;", "Delete this column", "del", k, "del")))) }))
    rows <- lapply(seq_len(nrow(s)), function(i) { r <- ch[ch$id == s$id[i], ]
      tags$tr(tags$td(tags$b(s$study[i])), lapply(seq_len(n), function(j) { k <- cols$key[j]; v <- if (nrow(r)) r[[k]][1] else ""; v <- if (is.na(v)) "" else v
        tags$td(div(class = "dc-cell", tags$input(type = "text", class = "form-control", value = v, placeholder = if (cols$type[j] == "cont") "mean ± SD" else if (cols$type[j] == "pct") "n (%)" else if (cols$type[j] == "num") "number" else if (cols$type[j] == "grp") "group" else "",
          onchange = sprintf("Shiny.setInputValue('dc_char', {id: %d, f: '%s', v: this.value}, {priority: 'event'})", s$id[i], k)))) })) })
    tagList(div(class = "aside", if (t == "mod") "One value per study, read from the PDF on the left. A number (mean age, follow-up) shows how the effect changes along it; a group (design, risk of bias) compares the groups. They appear in the Meta-regression and Subgroups tabs."
                                 else if (t == "t1") "Fill in what you want in Table 1. Add your own columns, rename them, move them with the arrows or delete the ones you do not need. The subgroup column is used by the forest plot to split studies into groups."
                                 else "Patient characteristics of each study. For a percentage no unit is needed. For a continuous variable (age, BMI, ejection fraction) type the unit when you add the column, and write the values as mean ± SD or median (IQR)."),
      div(class = "dc-actions dc-actions-top", tags$button(type = "button", class = "btn btn-primary btn-sm", onclick = sprintf("Shiny.setInputValue('dc_col_add', {t:'%s', r: Math.random()}, {priority:'event'})", t), if (t == "mod") "+ Add a variable" else "+ Add a column"),
        if (t != "mod") tags$button(type = "button", class = "btn btn-outline-primary btn-sm", onclick = sprintf("Shiny.setInputValue('dc_col_reset', {t:'%s', r: Math.random()}, {priority:'event'})", t), "Restore the ready-made columns"),
        downloadButton(paste0("dc_", t, "_csv"), sprintf("Download %s (CSV)", TBL_NAME[[t]]), class = "btn-outline-primary btn-sm")),
      if (!n) div(class = "empty", p(if (t == "mod") "No variable yet. Add one, for example Mean age (years) or Follow-up (months), then read its value in each paper." else "This table has no columns. Add one to start.")) else div(class = "dc-scroll", tags$table(class = "scr-table dc-chartbl", tags$thead(head), tags$tbody(rows))))
  }
  output$dc_chars <- renderUI({ S$tcols; tbl_ui("t1") })
  output$dc_chars2 <- renderUI({ S$tcols; tbl_ui("t2") })
  output$dc_chars3 <- renderUI({ S$tcols; tbl_ui("mod") })
  observeEvent(input$dc_char, {
    x <- input$dc_char; id <- as.integer(x$id); ch <- S$chars; i <- match(id, ch$id)
    if (!(x$f %in% names(ch))) ch[[x$f]] <- ""
    if (is.na(i)) { b <- ch[0, , drop = FALSE][1, , drop = FALSE]; b[] <- ""; b$id <- id; ch <- rbind(ch, b); i <- nrow(ch) }
    ch[[x$f]][i] <- x$v; S$chars <- ch
  })
  # moving, deleting and renaming columns
  observeEvent(input$dc_col, {
    x <- input$dc_col; tc <- S$tcols; i <- which(tc$tbl == x$t & tc$key == x$key); if (!length(i)) return()
    idx <- which(tc$tbl == x$t)
    if (x$act %in% c("left", "right")) {
      pos <- match(i, idx); to <- if (x$act == "left") pos - 1 else pos + 1; if (to < 1 || to > length(idx)) return()
      o <- seq_len(nrow(tc)); o[c(idx[pos], idx[to])] <- o[c(idx[to], idx[pos])]; S$tcols <- tc[o, , drop = FALSE]; rownames(S$tcols) <- NULL
    } else if (x$act == "del") {
      showModal(modalDialog(title = "Delete this column?", easyClose = TRUE, p(sprintf("The column \"%s\" and what you typed in it will be removed from %s.", tc$label[i], TBL_NAME[[x$t]])),
        footer = tagList(modalButton("Cancel"), actionButton("dc_col_del_ok", "Delete the column", class = "btn-danger"))))
      col_target(list(t = x$t, key = x$key))
    } else if (x$act == "edit") col_modal(x$t, x$key)
  })
  col_target <- reactiveVal(NULL)
  observeEvent(input$dc_col_del_ok, {
    tg <- col_target(); req(tg); tc <- S$tcols; S$tcols <- tc[!(tc$tbl == tg$t & tc$key == tg$key), , drop = FALSE]; rownames(S$tcols) <- NULL
    ch <- S$chars; if (tg$key %in% names(ch)) { ch[[tg$key]] <- NULL; S$chars <- ch }; removeModal()
  })
  col_modal <- function(t, key = NULL) {
    cur <- if (is.null(key)) NULL else { tc <- S$tcols; tc[tc$tbl == t & tc$key == key, , drop = FALSE] }
    col_target(list(t = t, key = key))
    if (t == "mod") return(showModal(modalDialog(title = if (is.null(key)) "Add a variable" else "Edit the variable", easyClose = TRUE,
      textInput("dc_col_label", "Name of the variable", value = if (is.null(cur)) "" else cur$label, width = "100%", placeholder = "e.g. Mean age, Follow-up, Risk of bias"),
      selectInput("dc_col_type", "What kind of variable?", c("A number (the effect may change along it)" = "num", "A group (compare the groups)" = "grp"), selected = if (is.null(cur)) "num" else cur$type, width = "100%"),
      conditionalPanel("input.dc_col_type == 'num'", textInput("dc_col_unit", "Unit (optional)", value = if (is.null(cur)) "" else cur$unit, width = "100%", placeholder = "e.g. years, months, %")),
      footer = tagList(modalButton("Cancel"), actionButton("dc_col_ok", if (is.null(key)) "Add the variable" else "Save", class = "btn-primary")))))
    showModal(modalDialog(title = if (is.null(key)) sprintf("Add a column to %s", TBL_NAME[[t]]) else "Edit the column", easyClose = TRUE,
      textInput("dc_col_label", "Name of the column", value = if (is.null(cur)) "" else cur$label, width = "100%", placeholder = if (t == "t2") "e.g. Atrial fibrillation" else "e.g. Setting"),
      selectInput("dc_col_type", "What goes in this column?", c("Text or number" = "text", "Percentage or count (no unit needed)" = "pct", "Continuous value (needs a unit)" = "cont"), selected = if (is.null(cur)) (if (t == "t2") "pct" else "text") else cur$type, width = "100%"),
      conditionalPanel("input.dc_col_type == 'cont'", textInput("dc_col_unit", "Unit", value = if (is.null(cur)) "" else cur$unit, width = "100%", placeholder = "e.g. years, kg/m2, mmHg, %")),
      footer = tagList(modalButton("Cancel"), actionButton("dc_col_ok", if (is.null(key)) "Add the column" else "Save", class = "btn-primary"))))
  }
  observeEvent(input$dc_col_add, col_modal(input$dc_col_add$t))
  observeEvent(input$dc_col_ok, {
    tg <- col_target(); req(tg); lab <- trimws(input$dc_col_label %||% ""); type <- input$dc_col_type %||% "text"; unit <- if (type %in% c("cont", "num")) trimws(input$dc_col_unit %||% "") else ""
    if (!nzchar(lab)) { showNotification("Give the column a name.", type = "warning"); return() }
    if (type == "cont" && !nzchar(unit)) { showNotification("A continuous variable needs a unit, for example years or kg/m2.", type = "warning"); return() }
    tc <- S$tcols
    if (is.null(tg$key)) {
      pre <- c(t1 = "x", t2 = "y", mod = "m")[[tg$t]]; n <- 1L; while (paste0(pre, "_c", n) %in% names(S$chars) || paste0(pre, "_c", n) %in% tc$key) n <- n + 1L
      key <- paste0(pre, "_c", n); S$tcols <- rbind(tc, data.frame(tbl = tg$t, key = key, label = lab, type = type, unit = unit, stringsAsFactors = FALSE))
      ch <- S$chars; ch[[key]] <- rep("", nrow(ch)); S$chars <- ch
    } else { i <- which(tc$tbl == tg$t & tc$key == tg$key); tc$label[i] <- lab; tc$type[i] <- type; tc$unit[i] <- unit; S$tcols <- tc }
    removeModal()
  })
  observeEvent(input$dc_col_reset, {
    t <- input$dc_col_reset$t; tc <- S$tcols; def <- dc_default_cols(t); miss <- def[!(def$key %in% tc$key[tc$tbl == t]), , drop = FALSE]
    if (!nrow(miss)) { showNotification("All the ready-made columns are already there.", type = "message"); return() }
    S$tcols <- rbind(tc, miss); ch <- S$chars; for (k in miss$key) if (!(k %in% names(ch))) ch[[k]] <- rep("", nrow(ch)); S$chars <- ch
    showNotification(sprintf("Restored %d ready-made %s.", nrow(miss), if (nrow(miss) == 1) "column" else "columns"), type = "message")
  })
  tbl_csv <- function(t) function(file) {
    s <- studies(); ch <- S$chars; cols <- tcols_of(t); out <- data.frame(Study = s$study, stringsAsFactors = FALSE)
    for (j in seq_len(nrow(cols))) { v <- if (cols$key[j] %in% names(ch)) ch[[cols$key[j]]][match(s$id, ch$id)] else rep("", nrow(s)); out[[dc_col_title(cols$label[j], cols$type[j], cols$unit[j])]] <- v }
    out[is.na(out)] <- ""; utils::write.csv(out, file, row.names = FALSE)
  }
  output$dc_t1_csv <- downloadHandler("table1.csv", tbl_csv("t1"))
  output$dc_t2_csv <- downloadHandler("table2.csv", tbl_csv("t2"))
  output$dc_mod_csv <- downloadHandler("variables_for_meta_regression.csv", tbl_csv("mod"))
  invisible(NULL)
}
