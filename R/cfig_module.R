# Time-to-event in Data collection: capture the figure of each study (from the PDF, a pasted screenshot or an uploaded image),
# type what is printed with it, and hand it to Analysis > Digitize, where the curves are traced.
# The image stays in the browser (www/figs.js). What is saved in the project is only the text below, kept as one JSON string in S$cfig:
#   {outs: [{id, name, a1, a2}], figs: [{key, co, sid, pg, src, lab, tt, hr, lo, hi, arms: [{arm, n, ev, nr, done}]}]}
# `co` is the curve outcome, `sid` the study, `key` the name of the image in the browser ("" = no image yet).

cf_read <- function(js) {
  x <- if (is.character(js) && length(js) == 1 && nzchar(js)) tryCatch(jsonlite::fromJSON(js, simplifyVector = FALSE), error = function(e) NULL) else NULL
  list(outs = if (is.list(x$outs)) x$outs else list(), figs = if (is.list(x$figs)) x$figs else list())
}
cf_write <- function(l) as.character(jsonlite::toJSON(list(outs = l$outs, figs = l$figs), auto_unbox = TRUE, null = "null"))
cf_out <- function(l, co) { k <- Filter(function(o) identical(o$id, co), l$outs); if (length(k)) k[[1]] else NULL }
cf_idx <- function(l, co, sid) { k <- which(vapply(l$figs, function(f) identical(f$co, co) && identical(as.integer(f$sid), as.integer(sid)), TRUE)); if (length(k)) k[1] else NA_integer_ }
cf_idxs <- function(l, co, sid) which(vapply(l$figs, function(f) identical(f$co, co) && identical(as.integer(f$sid), as.integer(sid)), TRUE))   # every figure of one study for one outcome (a study can have several: panels, other figures)
cf_key_idx <- function(l, key) { k <- which(vapply(l$figs, function(f) identical(f$key, key), TRUE)); if (length(k)) k[1] else NA_integer_ }
cf_txt <- function(x, n = 200) { x <- as.character(x %||% ""); if (!length(x) || is.na(x[1])) "" else substr(trimws(x[1]), 1, n) }
cf_blank_arm <- function(name) list(arm = name, n = "", ev = "", nr = "", done = FALSE)
cf_n_arms <- function(f) vapply(f$arms, function(a) cf_txt(a$n, 12), "")
# The name an arm gets in Digitize. Two figures of one study can both have an arm called "CTO" (panel A and panel B): the figure's name is added then,
# so that the second curve does not replace the first.
cf_arm_label <- function(l, f, j) { a <- cf_txt(f$arms[[j]]$arm, 80)
  same <- vapply(l$figs, function(g) !identical(g$key, f$key) && identical(g$co, f$co) && identical(as.integer(g$sid), as.integer(f$sid)) && any(vapply(g$arms, function(b) identical(cf_txt(b$arm, 80), a), TRUE)), TRUE)
  if (any(same)) paste0(a, " (", cf_txt(f$lab, 30), ")") else a }
cf_all_done <- function(f) length(f$arms) > 0 && all(vapply(f$arms, function(a) isTRUE(a$done), TRUE))

cf_server <- function(input, output, session, ctx, cur_s, cur_c, studies, new_open, form_ver) {
  S <- ctx$S
  cf <- reactive(cf_read(S$cfig))
  cfv <- reactiveVal(0L)                       # the form is redrawn when this changes (not while someone types)
  cf_open_key <- reactiveVal("")               # the figure open in Digitize
  fig_sel <- reactiveVal("")                   # the figure shown in the Data collection form (when a study has several)
  fig_new <- reactiveVal(FALSE)                # the form is waiting for one more figure of this study
  put <- function(l) { S$cfig <- cf_write(l); invisible(l) }
  study_name <- function(sid) { s <- studies(); v <- s$study[match(as.integer(sid), s$id)]; if (length(v) && !is.na(v)) v else "Study" }

  # ---- outcomes of the "curves" kind
  cf_new <- function(x) {
    l <- cf_read(isolate(S$cfig)); nm <- trimws(x$name %||% "")
    n <- suppressWarnings(max(c(0L, as.integer(sub("^c", "", vapply(l$outs, function(o) o$id, ""))))))
    id <- paste0("c", n + 1L)
    l$outs[[length(l$outs) + 1L]] <- list(id = id, name = nm, ct = if (identical(x$ct, "cumulative")) "cumulative" else "survival", a1 = if (nzchar(trimws(x$g1 %||% ""))) trimws(x$g1) else "Intervention", a2 = if (nzchar(trimws(x$g2 %||% ""))) trimws(x$g2) else "Control")
    put(l); cur_c(id); new_open(FALSE); cfv(cfv() + 1L); form_ver(form_ver() + 1L)
  }
  co_del <- reactiveVal("")
  observeEvent(input$cf_del_o, {
    id <- as.character(input$cf_del_o); o <- cf_out(cf(), id); req(!is.null(o)); co_del(id)
    showModal(modalDialog(title = "Delete this outcome?", sprintf("\"%s\", its figures and the details you typed for it are deleted. The digitized curves in Analysis are not touched. This cannot be undone.", o$name),
      footer = tagList(modalButton("Cancel"), actionButton("cf_del_ok", "Delete", class = "btn-danger")), easyClose = TRUE))
  })
  observeEvent(input$cf_del_ok, {
    id <- co_del(); l <- cf(); gone <- Filter(function(f) identical(f$co, id), l$figs)
    session$sendCustomMessage("cf_img_del", list(keys = as.list(vapply(gone, function(f) cf_txt(f$key), ""))))
    l$outs <- Filter(function(o) !identical(o$id, id), l$outs); l$figs <- Filter(function(f) !identical(f$co, id), l$figs); put(l)
    if (identical(cur_c(), id)) cur_c(NA_character_); co_del(""); removeModal()
  })
  observeEvent(input$cf_ct, {
    x <- input$cf_ct; l <- cf(); i <- which(vapply(l$outs, function(o) identical(o$id, as.character(x$co)), TRUE)); req(length(i) == 1, x$v %in% c("survival", "cumulative"))
    l$outs[[i]]$ct <- x$v; put(l); cfv(cfv() + 1L)
  })
  observeEvent(input$cf_pick, { cur_c(as.character(input$cf_pick)); new_open(FALSE); cfv(cfv() + 1L) })
  observeEvent(input$cf_msg, showNotification(as.character(input$cf_msg$t), type = "warning", duration = 8))

  # ---- an image arrived (captured, pasted or uploaded)
  observeEvent(input$cf_add, {
    x <- input$cf_add; co <- as.character(x$co); sid <- as.integer(x$sid); key <- cf_txt(x$key, 40); req(nzchar(key), !is.na(sid))
    l <- cf(); o <- cf_out(l, co); req(!is.null(o)); pg <- suppressWarnings(as.integer(x$pg)); if (is.na(pg)) pg <- 0L
    fk <- cf_txt(x$fk, 40); nw <- isTRUE(x$nw)   # fk: replace the picture of that figure; nw: one more figure of the same study
    i <- if (nzchar(fk)) cf_key_idx(l, fk) else if (nw) NA_integer_ else cf_idx(l, co, sid)
    src <- if (cf_txt(x$src) %in% c("pdf", "paste", "upload")) cf_txt(x$src) else "upload"
    if (is.na(i)) {
      nfig <- sum(vapply(l$figs, function(f) identical(as.integer(f$sid), sid), TRUE)) + 1L
      l$figs[[length(l$figs) + 1L]] <- list(key = key, co = co, sid = sid, pg = pg, src = src, lab = paste("Figure", nfig), tt = "", hr = "", lo = "", hi = "",
                                            arms = list(cf_blank_arm(o$a1), cf_blank_arm(o$a2)))
    } else {
      old <- cf_txt(l$figs[[i]]$key); if (nzchar(old)) session$sendCustomMessage("cf_img_del", list(keys = list(old)))
      l$figs[[i]]$key <- key; l$figs[[i]]$pg <- pg; l$figs[[i]]$src <- src
    }
    fig_sel(key); fig_new(FALSE); put(l); cfv(cfv() + 1L)
    showNotification(if (pg > 0) sprintf("Figure kept for %s (page %d). It now waits in Analysis, Digitize.", study_name(sid), pg) else sprintf("Figure kept for %s. It now waits in Analysis, Digitize.", study_name(sid)), type = "message", duration = 5)
  })
  observeEvent(input$cf_rm_print, {
    x <- input$cf_rm_print; l <- cf(); i <- cf_key_idx(l, cf_txt(x$key, 40)); req(!is.na(i))
    f <- l$figs[[i]]; session$sendCustomMessage("cf_img_del", list(keys = list(cf_txt(f$key))))
    if (length(cf_idxs(l, f$co, f$sid)) > 1L) { l$figs[[i]] <- NULL; fig_sel("") } else l$figs[[i]]$key <- ""   # one of several figures goes away completely
    put(l); cfv(cfv() + 1L)
  })
  # a study with several figures: pick which one is shown, or ask for one more
  observeEvent(input$cf_fig_pick, { fig_sel(cf_txt(input$cf_fig_pick$key, 40)); fig_new(FALSE); cfv(cfv() + 1L) })
  observeEvent(input$cf_fig_new, { fig_new(isTRUE(input$cf_fig_new$on)); cfv(cfv() + 1L) })
  observeEvent(list(cur_s(), cur_c()), fig_new(FALSE), ignoreInit = TRUE)

  # ---- what is typed beside the figure
  observeEvent(input$cf_set, {
    x <- input$cf_set; l <- cf(); i <- cf_key_idx(l, cf_txt(x$key, 40)); f <- cf_txt(x$f, 10); req(!is.na(i), f %in% c("lab", "tt", "hr", "lo", "hi"))
    l$figs[[i]][[f]] <- cf_txt(x$v, 120); put(l)
  })
  observeEvent(input$cf_arm, {
    x <- input$cf_arm; l <- cf(); i <- cf_key_idx(l, cf_txt(x$key, 40)); j <- suppressWarnings(as.integer(x$i)); f <- cf_txt(x$f, 10)
    req(!is.na(i), !is.na(j), f %in% c("arm", "n", "ev", "nr"), j >= 1, j <= length(l$figs[[i]]$arms))
    l$figs[[i]]$arms[[j]][[f]] <- cf_txt(x$v, 120)
    if (f %in% c("arm", "nr", "n", "ev")) l$figs[[i]]$arms[[j]]$done <- isTRUE(l$figs[[i]]$arms[[j]]$done)
    put(l)
  })
  observeEvent(input$cf_arm_add, {
    l <- cf(); i <- cf_key_idx(l, cf_txt(input$cf_arm_add$key, 40)); req(!is.na(i))
    l$figs[[i]]$arms[[length(l$figs[[i]]$arms) + 1L]] <- cf_blank_arm(paste("Arm", length(l$figs[[i]]$arms) + 1L)); put(l); cfv(cfv() + 1L)
  })
  observeEvent(input$cf_arm_rm, {
    x <- input$cf_arm_rm; l <- cf(); i <- cf_key_idx(l, cf_txt(x$key, 40)); j <- suppressWarnings(as.integer(x$i)); req(!is.na(i), !is.na(j), length(l$figs[[i]]$arms) > 1L, j >= 1, j <= length(l$figs[[i]]$arms))
    l$figs[[i]]$arms[[j]] <- NULL; put(l); cfv(cfv() + 1L)
  })
  observeEvent(input$cf_save, {
    s <- studies(); i <- match(as.integer(input$cf_save$id), s$id); co <- cf_out(cf(), cur_c()); req(!is.na(i), !is.null(co))
    showNotification(sprintf("Saved: %s (%s).", s$study[i], co$name), duration = 3, type = "message")
    cfv(cfv() + 1L); if (i < nrow(s)) cur_s(s$id[i + 1L])
  })

  # ---- the form
  output$cf_form <- renderUI({
    cfv(); id <- cur_s(); co <- cur_c(); req(!is.na(id), !is.na(co))
    l <- isolate(cf()); o <- cf_out(l, co); req(!is.null(o)); ix <- cf_idxs(l, co, id); adding <- isolate(fig_new()) && length(ix) > 0
    i <- if (adding || !length(ix)) NA_integer_ else { m <- match(isolate(fig_sel()), vapply(l$figs[ix], function(z) cf_txt(z$key), "")); ix[if (is.na(m)) 1L else m] }
    f <- if (is.na(i)) NULL else l$figs[[i]]
    nm <- isolate(study_name(id)); has_img <- !is.null(f) && nzchar(cf_txt(f$key)); r_pdf <- isolate(S$ft[S$ft$id == id, ]); pdf_ok <- nrow(r_pdf) > 0 && nzchar(r_pdf$pdf[1]) && file.exists(ctx$pdf_path(id))
    cl <- dc_col(isolate(nrow(S$outcomes)) + match(co, vapply(l$outs, function(z) z$id, "")))
    snd <- function(.nm, ...) { a <- list(...); sprintf("Shiny.setInputValue('%s', {%s, r: Math.random()}, {priority: 'event'})", .nm, paste(vapply(names(a), function(k) sprintf("%s: %s", k, a[[k]]), ""), collapse = ", ")) }
    q <- function(x) sprintf("'%s'", gsub("'", "\\\\'", x))
    head <- div(class = "dc-fhead", tags$b(nm), span(class = "dc-fdash", "—"), span(class = "dc-fout", o$name), span(class = "dc-tpill", if (identical(o$ct, "cumulative")) "Rising curves read from a figure" else "Curves read from a figure"))
    ct <- if (identical(o$ct, "cumulative")) "cumulative" else "survival"
    ct_ui <- div(class = "cf-ct", span(class = "cf-ct-l", "This figure shows"),
      tags$button(type = "button", class = paste("cf-ctb", if (ct == "survival") "on"), onclick = snd("cf_ct", co = q(co), v = "'survival'"), "Survival (falling curve)"),
      tags$button(type = "button", class = paste("cf-ctb", if (ct == "cumulative") "on"), onclick = snd("cf_ct", co = q(co), v = "'cumulative'"), "Cumulative incidence (rising curve)"))
    # 1. the print
    fkey <- if (!is.null(f)) cf_txt(f$key) else ""
    print_ui <- if (!has_img) div(class = "cf-slot cf-ask", `data-co` = co, `data-sid` = id, `data-nw` = if (adding) "1" else "0",
      HTML('<svg width="24" height="24" viewBox="0 0 24 24" fill="none" stroke="#7A4F00" stroke-width="1.8" stroke-linecap="round" stroke-linejoin="round" aria-hidden="true"><path d="M6 3v13a2 2 0 0 0 2 2h13M3 6h13a2 2 0 0 1 2 2v13"></path></svg>'),
      div(class = "cf-ask-t", div(class = "cf-ask-q", if (adding) "Where are the curves of the new figure?" else "Where are the curves?"), div(class = "cf-ask-s", "Capture the figure from the PDF, or paste a screenshot (Ctrl or Cmd + V), or upload an image.")),
      div(class = "cf-ask-b",
        tags$button(type = "button", class = "cf-go", disabled = if (!pdf_ok) NA, title = if (!pdf_ok) "This study has no PDF in the project" else NULL,
          onclick = sprintf("if (window.pvCapture) pvCapture('.dc-left', true, {co: '%s', sid: %d, nw: %s})", co, id, if (adding) "true" else "false"), "Capture from the PDF"),
        tags$button(type = "button", class = "cf-alt", onclick = "cfPick()", "Upload an image"),
        if (adding) tags$button(type = "button", class = "cf-alt", onclick = "Shiny.setInputValue('cf_fig_new', {on: false, r: Math.random()}, {priority: 'event'})", "Cancel")))
    else div(class = "cf-slot cf-have", `data-co` = co, `data-sid` = id, `data-fk` = fkey, `data-fcard` = "1",
      tags$img(class = "cf-thumb", `data-fkey` = f$key, alt = "Thumbnail of the captured figure", style = "visibility:hidden"),
      div(class = "cf-have-t", div(class = "cf-have-q", paste0("Print of ", cf_txt(f$lab), if (f$pg > 0) paste0(", page ", f$pg) else "")),
          div(class = "cf-have-s", span(class = "cf-ok", "Stays in your browser. Only the points are saved with the project."), span(class = "cf-no", "The image of this figure is not in this browser. Capture it again."))),
      tags$button(type = "button", class = "cf-sm cf-open", onclick = sprintf("cfLook(%s)", q(f$key)), "Open"),
      if (pdf_ok) tags$button(type = "button", class = "cf-sm", onclick = sprintf("pvCapture('.dc-left', true, {co: '%s', sid: %d, fk: '%s'})", co, id, fkey), "Capture again")
      else tags$button(type = "button", class = "cf-sm", onclick = "cfPick()", "Replace"),
      tags$button(type = "button", class = "cf-sm cf-x", title = "Remove the print", `aria-label` = "Remove the print", onclick = snd("cf_rm_print", key = q(f$key)), "×"))
    figs_ui <- if (length(ix) >= 1L && (has_img || adding)) div(class = "cf-figs",
      span(class = "cf-figs-l", "Figures of this study"),
      lapply(ix, function(z) tags$button(type = "button", class = paste("cf-figb", if (!adding && identical(cf_txt(l$figs[[z]]$key), fkey)) "on"),
        onclick = sprintf("Shiny.setInputValue('cf_fig_pick', {key: '%s', r: Math.random()}, {priority: 'event'})", cf_txt(l$figs[[z]]$key)), cf_txt(l$figs[[z]]$lab))),
      if (!adding && has_img) tags$button(type = "button", class = "cf-figb cf-figadd", onclick = "Shiny.setInputValue('cf_fig_new', {on: true, r: Math.random()}, {priority: 'event'})", "+ Add another figure"),
      div(class = "cf-figs-h", "One study can have several figures, for example panel A and panel B. Name the curves so that they differ, such as CTO (PCI) and CTO (CABG): you can compare curves from different figures later."))
    if (!has_img) return(div(class = "dc-form cf-form", head, figs_ui, ct_ui, print_ui))
    # 2. the curves (arms), patients and events
    arms <- lapply(seq_along(f$arms), function(j) { a <- f$arms[[j]]; k <- q(f$key)
      onc <- function(fld) snd("cf_arm", key = k, i = j, f = q(fld), v = "this.value")
      div(class = "cf-arm",
        span(class = "cf-dot", style = paste0("background:", c(cl[1], "#6B7A8A", "#B7791F", "#6B46C1")[(j - 1L) %% 4L + 1L])),
        tags$input(type = "text", class = "form-control cf-aname", value = a$arm, `aria-label` = "Name of the arm", onchange = onc("arm")),
        div(class = "cf-mini", tags$label("Patients"), tags$input(type = "text", inputmode = "numeric", class = "form-control", value = cf_txt(a$n), onchange = onc("n"))),
        div(class = "cf-mini", tags$label("Events"), tags$input(type = "text", inputmode = "numeric", class = "form-control", placeholder = "optional", value = cf_txt(a$ev), onchange = onc("ev"))),
        if (isTRUE(a$done)) span(class = "cf-pill g", "Digitized ✓") else span(class = "cf-pill n", "To digitize"),
        if (length(f$arms) > 1) tags$button(type = "button", class = "cf-sm cf-x", title = "Remove this curve", `aria-label` = paste("Remove", a$arm), onclick = snd("cf_arm_rm", key = k, i = j), "×")) })
    risk <- lapply(seq_along(f$arms), function(j) { a <- f$arms[[j]]
      div(class = "cf-risk-r", span(class = "cf-risk-n", a$arm),
        tags$input(type = "text", class = "form-control", placeholder = "250, 180, 120, 60", value = cf_txt(a$nr), `aria-label` = paste("Numbers at risk,", a$arm),
          onchange = snd("cf_arm", key = q(f$key), i = j, f = "'nr'", v = "this.value"))) })
    fl <- function(fld, lab, ph = "", w = NULL) div(class = "cf-fld", tags$label(lab), tags$input(type = "text", class = "form-control", value = cf_txt(f[[fld]]), placeholder = ph, onchange = snd("cf_set", key = q(f$key), f = q(fld), v = "this.value")))
    div(class = "dc-form cf-form", head, figs_ui, ct_ui, print_ui,
      div(class = "cf-sec", div(class = "cf-sec-h", tags$strong("Curves"), span(class = "cf-sec-s", "one per arm, as named in the paper")),
        fl("lab", "Figure", "Figure 2A"), arms,
        tags$button(type = "button", class = "cf-add", onclick = snd("cf_arm_add", key = q(f$key)), "+ Add another curve")),
      div(class = "cf-sec", div(class = "cf-sec-h", tags$strong("Numbers at risk"), span(class = "cf-sec-s", "optional, from the table under the figure")),
        fl("tt", "Times of that table", "0, 12, 24, 36"), risk),
      div(class = "cf-sec", div(class = "cf-sec-h", tags$strong("Hazard ratio in the paper"), span(class = "cf-sec-s", "optional, treatment versus control")),
        div(class = "cf-3", fl("hr", "HR", "0.62"), fl("lo", "CI lower", "0.44"), fl("hi", "CI upper", "0.88"))),
      div(class = "dc-savebar",
        tags$button(type = "button", class = "btn btn-primary", onclick = sprintf("if (document.activeElement) document.activeElement.blur(); setTimeout(function () { Shiny.setInputValue('cf_save', {id: %d, r: Math.random()}, {priority: 'event'}) }, 150)", id), "Save this study's curves"),
        span(class = "aside", "Saved figures wait in Analysis, Time-to-event, Digitize, under Collected in Data collection. There you pick them and extract the data.")))
  })

  # the line under the form: how many studies have a figure for this outcome
  output$cf_foot <- renderUI({
    co <- cur_c(); req(!is.na(co)); l <- cf(); o <- cf_out(l, co); req(!is.null(o)); s <- studies()
    n <- length(unique(unlist(lapply(l$figs, function(f) if (identical(f$co, co) && nzchar(cf_txt(f$key))) as.integer(f$sid)))))
    div(class = "cf-foot", HTML('<svg width="20" height="20" viewBox="0 0 24 24" fill="none" stroke="#1E3A5F" stroke-width="1.8" stroke-linecap="round" stroke-linejoin="round" aria-hidden="true"><path d="M4 20V4M4 20h16M8 16l4-5 3 3 5-7"></path></svg>'),
      span(class = "cf-foot-t", tags$b(sprintf("%d of %d studies", n, nrow(s))), sprintf(" have a figure for %s.", o$name)),
      tags$button(type = "button", class = "an-go cf-foot-b", `data-go-mode` = "dig", "Open Analysis, Digitize"))
  })

  # ---- Analysis > Digitize: the figures that wait there
  fig_rows <- reactive({
    l <- cf(); s <- studies()
    Filter(function(z) !is.null(z), lapply(l$figs, function(f) { if (!nzchar(cf_txt(f$key))) return(NULL); o <- cf_out(l, f$co); if (is.null(o)) return(NULL)
      i <- match(as.integer(f$sid), s$id); if (is.na(i)) return(NULL); list(f = f, o = o, study = s$study[i]) }))
  })
  session$userData$cf_wait <- reactive(sum(vapply(fig_rows(), function(r) !cf_all_done(r$f), TRUE)))   # figures still to digitize (read by the strip in Digitize)
  # the list of collected figures, in the side panel of Digitize (tab Figure)
  session$userData$cf_studies <- studies
  session$userData$cf_outinfo <- reactive(setNames(lapply(cf()$outs, function(o) list(a1 = cf_txt(o$a1, 40), a2 = cf_txt(o$a2, 40), ct = cf_txt(o$ct, 12))), vapply(cf()$outs, function(o) cf_txt(o$name, 80), "")))
  session$userData$cf_outcomes <- reactive(vapply(cf()$outs, function(o) cf_txt(o$name, 80), ""))
  output$dig_fig_list <- renderUI({
    rows <- fig_rows(); op <- cf_open_key()
    if (!length(rows)) return(div(class = "dg-none", "No figure collected yet. In Data collection, capture the figure of each study (from the PDF or a screenshot). They appear here to be traced.",
      tags$button(type = "button", class = "an-go dg-go", `data-go-mode` = "collect", "Go to Data collection")))
    row <- function(r) { f <- r$f; on <- identical(f$key, op); nd <- sum(vapply(f$arms, function(a) isTRUE(a$done), TRUE)); na <- length(f$arms)
      st <- if (na > 0 && nd == na) c(sprintf("%d %s", na, if (na == 1) "curve" else "curves"), "ok") else if (nd > 0) c(sprintf("%d of %d", nd, na), "warn") else c("to trace", "todo")
      tags$button(type = "button", class = paste("dg-row", if (on) "on"), `data-fcard` = "1",
        onclick = sprintf("Shiny.setInputValue('cf_use', {key: '%s', r: Math.random()}, {priority: 'event'})", f$key),
        span(class = "dg-th", tags$img(`data-fkey` = f$key, alt = "", style = "visibility:hidden"), span(class = "dg-noimg", "?")),
        span(class = "dg-rt", tags$b(r$study), tags$small(paste0(r$o$name, " \u00b7 ", cf_txt(f$lab)))),
        span(class = paste("dg-tag", st[2]), st[1])) }
    on <- vapply(rows, function(r) cf_txt(r$o$name, 80), ""); ord <- order(match(on, unique(on)))
    grp <- unlist(lapply(unique(on), function(o) list(div(class = "ctl-h ctl-h2 dg-oh", if (nzchar(o)) o else "Outcome"), lapply(rows[on == o], row))), recursive = FALSE)
    tagList(grp, tags$button(type = "button", class = "an-go dg-go", `data-go-mode` = "collect", "Add or edit figures in Data collection"))
  })
  outputOptions(output, "dig_fig_list", suspendWhenHidden = FALSE)
  # the arm names of the open figure, as one-click choices beside the arm name (Trace tab)
  output$dig_arm_chips <- renderUI({
    op <- cf_open_key(); l <- cf(); i <- if (nzchar(op)) cf_key_idx(l, op) else NA_integer_
    if (!is.na(i)) {
      f <- l$figs[[i]]
      div(class = "dg-chips", lapply(seq_along(f$arms), function(j) tags$button(type = "button", class = "dg-chip", `data-arm` = cf_arm_label(l, f, j),
        onclick = sprintf("Shiny.setInputValue('cf_arm_use', {key: '%s', i: %d, r: Math.random()}, {priority: 'event'})", f$key, j),
        cf_arm_label(l, f, j), if (isTRUE(f$arms[[j]]$done)) " \u2713")))
    } else div(class = "dg-chips", lapply(c("Intervention", "Control", "Placebo"), function(a) tags$button(type = "button", class = "dg-chip", `data-arm` = a, onclick = "digSetArm(this.dataset.arm)", a)))
  })
  outputOptions(output, "dig_arm_chips", suspendWhenHidden = FALSE)
  open_arm <- function(key, j, load = TRUE) {
    l <- cf(); i <- cf_key_idx(l, key); req(!is.na(i)); f <- l$figs[[i]]; j <- max(1L, min(as.integer(j), length(f$arms))); a <- f$arms[[j]]
    cf_open_key(key); o <- cf_out(l, f$co); updateSelectInput(session, "dig_ctype", selected = if (identical(o$ct, "cumulative")) "cumulative" else "survival")
    session$sendCustomMessage("cf_open", list(key = key, load = load, label = cf_txt(f$lab), study = study_name(f$sid), outcome = cf_txt(o$name, 80), role = if (j == 1L) "treatment" else if (j == 2L) "control" else "", arm = cf_arm_label(l, f, j), n = cf_txt(a$n), ev = cf_txt(a$ev), tt = cf_txt(f$tt), nr = cf_txt(a$nr), hr = cf_txt(f$hr), lo = cf_txt(f$lo), hi = cf_txt(f$hi)))
  }
  observeEvent(input$dig_other, cf_open_key(""))   # an image loaded by hand: it is not one of the collected figures
  observeEvent(input$cf_use, { key <- cf_txt(input$cf_use$key, 40); l <- cf(); i <- cf_key_idx(l, key); req(!is.na(i)); f <- l$figs[[i]]
    nxt <- which(!vapply(f$arms, function(a) isTRUE(a$done), TRUE)); open_arm(key, if (length(nxt)) nxt[1] else 1L, TRUE) })
  observeEvent(input$cf_arm_use, { x <- input$cf_arm_use; open_arm(cf_txt(x$key, 40), x$i, FALSE) })
  # a curve was saved in the digitizer: tick that arm and offer the next one
  observeEvent(input$dig_save, {
    s <- input$dig_save; st <- cf_txt(s$study, 80); ar <- cf_txt(s$arm, 80); oc <- cf_txt(s$outcome, 80); l <- cf(); ch <- FALSE; hit <- NULL
    oi <- cf_key_idx(l, cf_open_key())   # the figure that is open: the curve belongs to it
    cand <- if (!is.na(oi) && identical(study_name(l$figs[[oi]]$sid), st)) oi else seq_along(l$figs)
    for (i in cand) { f <- l$figs[[i]]; if (!nzchar(cf_txt(f$key)) || !identical(study_name(f$sid), st) || (nzchar(oc) && !identical(cf_txt(cf_out(l, f$co)$name, 80), oc))) next
      for (j in seq_along(f$arms)) if (!ch && identical(cf_arm_label(l, f, j), ar) && !isTRUE(f$arms[[j]]$done)) { l$figs[[i]]$arms[[j]]$done <- TRUE; ch <- TRUE; hit <- i } }
    if (ch) { put(l); f <- l$figs[[hit]]; nxt <- which(!vapply(f$arms, function(a) isTRUE(a$done), TRUE))
      if (length(nxt) && identical(cf_open_key(), f$key)) open_arm(f$key, nxt[1], FALSE) }
  }, priority = -5)
  cf_new
}
