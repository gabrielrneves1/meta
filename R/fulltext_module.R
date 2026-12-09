# Screening, part 4: reading the full text. The reports that passed title and abstract (include and maybe) are read here.
# The AI reads each PDF against the PICOT, says how likely it fits and drafts the study details; the reviewer decides.
# Included reports go on to Data collection. Reasons for excluding are counted for the PRISMA diagram.
# Look: the approved "Full text" design (three columns: reports, analysis, PDF).

FT_CARD <- "background:#fff;border:1px solid #D9E0E7;border-radius:16px;box-sizing:border-box;"
FT_ICON_AI <- '<svg width="18" height="18" viewBox="0 0 24 24" fill="none" stroke="#1E3A5F" stroke-width="1.8" stroke-linecap="round" stroke-linejoin="round" aria-hidden="true"><path d="M12 3l1.8 5.2L19 10l-5.2 1.8L12 17l-1.8-5.2L5 10l5.2-1.8z"></path></svg>'
FT_ICON_FILE <- '<svg width="16" height="16" viewBox="0 0 24 24" fill="none" stroke="#52606D" stroke-width="1.8" stroke-linecap="round" stroke-linejoin="round" aria-hidden="true"><path d="M14 3H7a2 2 0 0 0-2 2v14a2 2 0 0 0 2 2h10a2 2 0 0 0 2-2V8zM14 3v5h5"></path></svg>'
# soft colours of the PICOT letters and of the passages marked in the PDF: background, dark
FT_COL <- list(P = c("#D6E6FA", "#14406F"), I = c("#CDEDE6", "#0B4F44"), C = c("#FDE6B0", "#5C3B00"), O = c("#E5DAF7", "#3F2478"), T = c("#DCE3EB", "#26384A"))
# which colour each drafted detail gets in the PDF (p i c o t, or y for the yellow ones)
FT_FIELD_COL <- c(design = "t", participants = "p", mean_age = "y", follow_up = "t", funding = "y", out_tx = "o", out_ctrl = "o", effect = "o")

ft_badge <- function(k, size = 22) {
  c <- FT_COL[[k]]; span(style = sprintf("flex:0 0 auto;width:%dpx;height:%dpx;border-radius:6px;background:%s;color:%s;font-weight:700;font-size:13px;display:inline-flex;align-items:center;justify-content:center;box-shadow:inset 0 -2px 0 %s", size, size, c[1], c[2], c[2]), k)
}

ft_panel_ui <- function() {
  div(class = "pm-page pm-ft",
    uiOutput("ft_empty"),
    conditionalPanel("output.ft_has_pool", class = "pm-ta-cp",
      div(style = "padding:12px 32px 0;display:flex;flex-direction:column;gap:8px;flex:0 0 auto", uiOutput("ft_ftabs"), uiOutput("ft_aibar")),
      uiOutput("ft_alldone"),
      div(class = "pm-ft-body", id = "ft_main",
        tags$section(class = "pm-list pm-list-open",
          div(style = "display:flex;align-items:center;gap:8px;padding:8px 10px 0 14px", tags$strong(style = "font-size:14px", "Reports"), uiOutput("ft_nrec", inline = TRUE),
            tags$button(type = "button", `aria-label` = "Hide the list", title = "Hide the list", class = "pm-listbtn", style = "margin-left:auto", onclick = "$('.pm-ft').addClass('list-closed')", pm_dchev("left"))),
          div(style = "padding:8px 12px 10px;border-bottom:1px solid #E6EBF0;display:flex;flex-direction:column;gap:8px",
            tags$label(style = "display:flex;flex-direction:column;gap:3px;font-size:12px;color:#52606D", "Search", textInput("ft_search", NULL, placeholder = "Title, authors", width = "100%")),
            selectInput("ft_sort", NULL, c("Sort: Most likely eligible first" = "prob", "Sort: Original order" = "orig", "Sort: Title A → Z" = "title_asc", "Sort: Title Z → A" = "title_desc", "Sort: Author A → Z" = "au_asc", "Sort: Author Z → A" = "au_desc"), width = "100%")),
          uiOutput("ft_list"),
          div(class = "pm-drop", `data-target` = "ft_multi", onclick = "document.getElementById('ft_multi').click()", style = "margin:12px;border:2px dashed #C5CFDA;border-radius:12px;padding:12px;font-size:13px;line-height:1.45;color:#33424F;cursor:pointer",
            tags$strong(style = "color:#1E3A5F", "Drop several PDFs here."), " The app matches each one to its record by title and DOI, then reads it.")),
        tags$section(class = "pm-list pm-list-closed",
          tags$button(type = "button", `aria-label` = "Show the list", title = "Show the list", class = "pm-listbtn", onclick = "$('.pm-ft').removeClass('list-closed')", pm_dchev("right")),
          uiOutput("ft_nrec_v", inline = TRUE)),
        tags$section(class = "pm-abs-col",
          div(id = "ft_scroll", style = "flex:1 1 0;min-height:0;overflow-y:auto;position:relative;padding-right:4px;display:flex;flex-direction:column;gap:10px",
            uiOutput("ft_top", style = "display:flex;flex-direction:column;gap:10px"),
            uiOutput("ft_low")),
          # the decision buttons never move: they stay at the bottom of the column
          uiOutput("ft_dec", style = "flex:0 0 auto;display:flex;flex-direction:column;gap:10px;padding-top:10px")),
        tags$section(id = "ft_pdfcol", class = "ft-pdfcol", uiOutput("ft_pdfcol_in", class = "ft-pdfin")))),
    div(class = "imp-hidden",
      fileInput("ft_pdf", NULL, accept = c(".pdf", "application/pdf")),
      fileInput("ft_multi", NULL, accept = c(".pdf", "application/pdf"), multiple = TRUE)))
}

ft_runner_mirai <- function() {
  dir <- normalizePath("."); waiting <- list()
  task <- ExtendedTask$new(function(job) mirai::mirai({
    source(file.path(dir, "R", "helpers.R")); source(file.path(dir, "R", "ai_client.R")); source(file.path(dir, "R", "ai_extract.R")); source(file.path(dir, "R", "ft_ai.R")); source(file.path(dir, "R", "ev_helpers.R"))
    if (isTRUE(job$full)) ft_full_job(job) else ft_run_job(job)
  }, job = job, dir = dir))
  observeEvent(task$status(), {
    st <- task$status(); if (!st %in% c("success", "error") || !length(waiting)) return()
    cb <- waiting[[1]]; waiting <<- waiting[-1]
    cb(tryCatch(task$result(), error = function(e) NULL))
  })
  function(job, done) { waiting[[length(waiting) + 1]] <<- done; task$invoke(job) }
}

ft_server <- function(input, output, session, ctx) {
  S <- ctx$S; me <- ctx$me; n_rev <- ctx$n_rev; now <- ctx$now; active <- ctx$active; ai <- ctx$ai
  cur <- reactiveVal(NA_integer_); pin <- reactiveVal(NA_integer_)
  reading <- reactiveVal(integer()); full_ids <- reactiveVal(integer()); errs <- reactiveVal(list()); queue <- reactiveVal(integer()); busy <- reactiveVal(FALSE); runner <- NULL
  qj <- function(x) as.character(jsonlite::toJSON(x, auto_unbox = TRUE))
  h <- function(x) htmltools::htmlEscape(as.character(x))
  ai_ready <- function() !is.null(ai) && isTRUE(ai$ready())
  ai_why <- function() if (is.null(ai)) "" else as.character(ai$reason())

  pool <- reactive({
    a <- active(); v <- scr_status(a$id, S$dec, "ta", S$reviewers, n_rev())
    a[a$id %in% as.integer(names(v)[v %in% c("include", "maybe")]), , drop = FALSE]
  })
  output$ft_has_pool <- reactive(nrow(pool()) > 0); outputOptions(output, "ft_has_pool", suspendWhenHidden = FALSE)
  output$ft_empty <- renderUI(if (!nrow(pool())) div(style = "padding:48px 32px", div(style = paste0(FT_CARD, "padding:32px;max-width:560px"), tags$h3(style = "margin:0 0 8px;font-family:Literata,serif", "Nothing to read yet"),
    p(style = "margin:0;color:#33424F;line-height:1.5", "The records you include, or mark as maybe, at title and abstract come here so you can read the full text and decide."))))
  output$ft_nrec <- renderUI(span(style = "font-size:13px;color:#52606D", pm_fmt(length(ids()))))
  outputOptions(output, "ft_nrec", suspendWhenHidden = FALSE)
  output$ft_nrec_v <- renderUI(span(style = "writing-mode:vertical-rl;font-size:13px;font-weight:700;color:#33424F;letter-spacing:.3px", sprintf("Reports · %s", pm_fmt(length(ids())))))
  outputOptions(output, "ft_nrec_v", suspendWhenHidden = FALSE)

  frow <- function(id) { r <- S$ft[S$ft$id == id, , drop = FALSE]; if (nrow(r)) r[1, ] else NULL }
  upsert <- function(id, ...) {
    v <- list(...); f <- S$ft; i <- match(id, f$id)
    if (is.na(i)) { f <- rbind(f, data.frame(id = id, study = "", pdf = "", nr = FALSE, ma = TRUE, stringsAsFactors = FALSE)); i <- nrow(f) }
    for (k in names(v)) f[[k]][i] <- v[[k]]
    S$ft <- f
  }
  rec_of <- function(id) { p <- pool(); x <- p[match(id, p$id), ]; if (is.na(x$id)) NULL else x }
  study_of <- function(id) { r <- frow(id); x <- rec_of(id)
    if (!is.null(r) && nzchar(r$study)) r$study else if (is.null(x)) "Study" else scr_default_study(x$authors, x$year) }
  first_au <- function(a) { z <- trimws(sub(";.*$", "", a)); z <- trimws(sub(" and .*$", "", z)); if (grepl(",", z) && !grepl(" ", sub(",.*$", "", z))) z else trimws(sub(",.*$", "", z)) }
  has_pdf <- function(id) { r <- frow(id); !is.null(r) && nzchar(r$pdf) && file.exists(ctx$pdf_path(id)) }
  card_of <- function(id) ft_card_from_json(S$ftai[[as.character(id)]])
  file_of <- function(id) { f <- S$ftai[[paste0("f", id)]]; if (is.null(f) || !nzchar(f)) paste0(tolower(gsub("[^A-Za-z0-9]+", "_", study_of(id))), ".pdf") else f }
  q_set <- reactive({ q <- S$q; any(vapply(c("p", "i", "c", "o", "t"), function(k) nzchar(trimws(as.character(q[[k]] %||% ""))), TRUE)) })

  my_dec <- reactive({ d <- S$dec[S$dec$stage == "ft" & S$dec$reviewer == me() & nzchar(S$dec$decision), , drop = FALSE]; stats::setNames(d$decision, d$id) })
  verdict <- reactive(scr_status(pool()$id, S$dec, "ft", S$reviewers, n_rev()))
  ma_flag <- function(ids) !(ids %in% S$ft$id[S$ft$ma %in% FALSE])
  counts <- reactive({
    p <- pool(); md <- my_dec(); md <- md[names(md) %in% p$id]; ids <- as.integer(names(md)); v <- verdict()
    nr <- S$ft$id[S$ft$nr %in% TRUE & S$ft$id %in% p$id]; blind <- isTRUE(ctx$blind()) && n_rev() > 1
    inc <- md %in% "include"
    list(n = nrow(p), done = length(md) + length(setdiff(nr, ids)), ma = sum(inc & ma_flag(ids)), rev = sum(inc & !ma_flag(ids)), exc = sum(md %in% "exclude"), nr = length(nr),
         toread = nrow(p) - length(union(ids, nr)), conflict = if (blind) 0L else sum(v %in% "conflict"))
  })

  # ---- header, tabs and the AI bar
  output$scr_hd_ft <- renderUI({
    k <- counts()
    div(style = "display:flex;align-items:center;gap:12px",
      pm_prog(k$done, k$n, "read"))
  })
  # nothing left to read: one card with the counts and the next step
  output$ft_alldone <- renderUI({
    k <- counts(); f0 <- input$ft_filter %||% "toread"
    if (!k$n || f0 != "toread" || k$toread > 0) return(NULL)
    num <- function(v, lab) div(class = "scr-ad-n", tags$b(pm_fmt(v)), span(lab))
    div(class = "scr-alldone", div(class = "scr-ad-card",
      tags$h2(sprintf("All %s full texts read", pm_fmt(k$n))),
      div(class = "scr-ad-nums", num(k$ma, "in the meta-analysis"), num(k$rev, "in the review only"), num(k$exc, "excluded"), num(k$nr, "not found")),
      p(class = "scr-ad-p", if (k$conflict > 0) sprintf("Settle the %d %s, then collect the data of the included studies.", k$conflict, if (k$conflict == 1) "conflict" else "conflicts") else "The included studies go on to Data collection."),
      div(class = "scr-ad-btns",
        tags$button(type = "button", class = "btn btn-primary", onclick = "ovGo('collect')", HTML("Go to Data collection &rarr;")),
        tags$button(type = "button", class = "btn btn-outline-primary", onclick = scr_js("ft_filter", "'all'"), "See all reports"))))
  })
  output$ft_ftabs <- renderUI({
    k <- counts(); f0 <- input$ft_filter %||% "toread"
    tabs <- list(list("toread", "To read", k$toread, ""), list("ma", "Meta-analysis", k$ma, "inc"), list("rev", "Review only", k$rev, "inc2"),
                 list("exclude", "Excluded", k$exc, "exc"), list("nr", "Not found", k$nr, ""), list("conflict", "Conflicts", k$conflict, "exc"), list("all", "All", k$n, ""))
    div(class = "p-tabs",
      lapply(Filter(function(t) !(t[[1]] == "conflict" && t[[3]] == 0 && !identical(f0, "conflict")), tabs), function(t) { on <- identical(f0, t[[1]])
        tags$button(type = "button", class = paste("p-tab", if (on) "on"), onclick = scr_js("ft_filter", sprintf("'%s'", t[[1]])), t[[2]], span(class = paste("c", t[[4]]), pm_fmt(t[[3]]))) }))
  })
  n_read <- reactive({ p <- pool(); sum(vapply(as.character(p$id), function(i) !is.null(S$ftai[[i]]), TRUE)) })
  output$ft_aibar <- renderUI({
    n <- nrow(pool()); nr <- n_read(); ready <- ai_ready()
    div(style = "display:flex;align-items:center;gap:14px;flex-wrap:wrap;background:#E6EDF5;border-radius:10px;padding:5px 14px;font-size:13px;color:#14293F", HTML(FT_ICON_AI),
      span(tags$strong("AI reading"), if (!ready) sprintf(" · Off. %s It reads each PDF against your PICOT once it is on.", ai_why())
        else if (!q_set()) " · Write your PICOT in Import so the AI can judge each report. It still drafts the study details."
        else sprintf(" · %s of %s PDFs read against your PICOT. It estimates, you decide.", pm_fmt(nr), pm_fmt(n))),
      div(style = "width:160px;height:6px;background:#C5D3E3;border-radius:999px;overflow:hidden", div(style = sprintf("width:%.1f%%;height:100%%;background:#1E3A5F", if (n) 100 * nr / n else 0))),
      if (length(reading())) span(style = "color:#33424F", sprintf("Reading %d…", length(reading()))),
      tags$button(type = "button", style = "margin-left:auto;border:1.5px solid #1E3A5F;background:#fff;color:#1E3A5F;border-radius:10px;padding:3px 12px;font-family:inherit;font-size:13px;font-weight:700;cursor:pointer", onclick = "document.getElementById('ft_multi').click()", "Upload PDFs"))
  })

  # ---- the list of reports
  ids <- reactive({
    p <- pool(); f <- input$ft_filter %||% "toread"; md <- my_dec(); v <- verdict(); key <- as.character(p$id)
    nr <- p$id %in% S$ft$id[S$ft$nr %in% TRUE]
    keep <- switch(f, toread = !(key %in% names(md)) & !nr, ma = md[key] %in% "include" & ma_flag(p$id), rev = md[key] %in% "include" & !ma_flag(p$id), exclude = md[key] %in% "exclude",
                   conflict = v[key] %in% "conflict", nr = nr, rep(TRUE, nrow(p)))
    keep[is.na(keep)] <- FALSE
    pn <- pin(); if (!is.na(pn)) keep <- keep | p$id == pn
    q <- trimws(input$ft_search %||% ""); if (nzchar(q)) keep <- keep & grepl(tolower(q), tolower(paste(p$title, p$authors)), fixed = TRUE)
    d <- p[keep, , drop = FALSE]; mode <- input$ft_sort %||% "prob"
    if (identical(mode, "prob")) { pr <- vapply(as.character(d$id), function(i) { cd <- card_of(i); if (is.null(cd) || is.null(cd$probability) || is.na(cd$probability)) NA_real_ else as.numeric(cd$probability) }, 0)
      d$id[order(-pr, seq_along(pr), na.last = TRUE)] }
    else scr_sorted(d, mode)$id
  })
  observe({ i <- ids(); if (!length(i)) { cur(NA_integer_); return() }; if (is.na(cur()) || !(cur() %in% i)) isolate(cur(i[1])) })
  observeEvent(input$ft_pick, cur(as.integer(input$ft_pick)))
  observeEvent(input$ft_step, { i <- ids(); p <- match(cur(), i); if (!is.na(p)) cur(i[max(1L, min(length(i), p + input$ft_step$d))]) })

  chip_prob <- function(pr) { st <- if (pr >= 75) c("#0E7C6B", "#E1F3EF") else if (pr >= 40) c("#7A4F00", "#FDF1D6") else c("#B01E32", "#FBE7EA")
    span(style = sprintf("margin-left:auto;font-size:13px;font-weight:700;color:%s;background:%s;border-radius:999px;padding:2px 9px", st[1], st[2]), sprintf("%d%%", as.integer(pr))) }
  chip_txt <- function(t) span(style = "margin-left:auto;font-size:12px;font-weight:700;color:#52606D;background:#E6EBF0;border-radius:999px;padding:2px 8px;white-space:nowrap", t)
  output$ft_list <- renderUI({
    i <- ids(); p <- pool(); md <- my_dec(); n <- length(i)
    if (!n) return(div(style = "padding:14px;font-size:14px;color:#52606D", "No reports match this filter."))
    cap <- 300L; sel <- utils::head(i, cap); rr <- p[match(sel, p$id), ]; nrs <- S$ft$id[S$ft$nr %in% TRUE]; rd <- reading()
    items <- lapply(seq_len(nrow(rr)), function(k) { x <- rr[k, ]; d <- md[as.character(x$id)]; on <- identical(cur(), x$id)
      circ <- if (x$id %in% nrs) "background:#8796A5;color:#fff" else if (identical(unname(d), "include")) "background:#0E7C6B;color:#fff" else if (identical(unname(d), "exclude")) "background:#B01E32;color:#fff" else NA
      mark <- if (is.na(circ)) span(style = "flex:0 0 auto;width:20px;height:20px;border-radius:50%;border:2px solid #C5CFDA;box-sizing:border-box")
              else span(style = paste0("flex:0 0 auto;width:20px;height:20px;border-radius:50%;font-size:12px;font-weight:700;display:flex;align-items:center;justify-content:center;", circ), if (x$id %in% nrs) "?" else if (identical(unname(d), "include")) "✓" else "×")
      cd <- card_of(x$id)
      chip <- if (x$id %in% rd) chip_txt("Reading…") else if (!is.null(cd) && !is.null(cd$probability) && !is.na(cd$probability)) chip_prob(cd$probability) else if (!has_pdf(x$id)) chip_txt("No PDF") else chip_txt("Not read")
      div(class = "ft-item", style = paste0("display:flex;align-items:center;gap:10px;padding:10px 14px;border-bottom:1px solid #EDF0F4;cursor:pointer;", if (on) "background:#FFF8E6;box-shadow:inset 3px 0 0 #F2B84B;" else ""), onclick = scr_js("ft_pick", x$id),
        mark, span(style = "display:flex;flex-direction:column;min-width:0", span(style = "font-size:14px;font-weight:700;white-space:nowrap;overflow:hidden;text-overflow:ellipsis", title = x$title, x$title),
          span(style = "font-size:12px;color:#52606D", paste(first_au(x$authors), x$year, sep = " · "))), chip) })
    tagList(items, if (n > cap) div(style = "padding:10px 14px;font-size:12px;color:#52606D", sprintf("Showing the first %d of %s. Use the search to narrow the list.", cap, pm_fmt(n))))
  })

  # ---- reason, tags and comment of the report on screen (saved with the decision)
  rv <- reactiveValues(reason = "", tags = character(), note = "")
  observeEvent(cur(), {
    id <- cur(); if (is.na(id)) return()
    d <- isolate(S$dec[S$dec$id == id & S$dec$stage == "ft" & S$dec$reviewer == me(), , drop = FALSE])
    rv$reason <- if (nrow(d)) d$reason[1] else ""; rv$note <- if (nrow(d)) d$note[1] else ""
    rv$tags <- if (nrow(d) && nzchar(d$tags[1])) strsplit(d$tags[1], "\\|")[[1]] else character()
    if (!identical(isolate(pin()), id)) pin(NA_integer_)
    session$sendCustomMessage("pm_scroll_top", list(id = "ft_scroll"))
  }, ignoreNULL = TRUE)
  # the first report of the list is on screen as soon as the tab has any
  observe({ i <- ids(); c0 <- isolate(cur()); if (length(i) && (is.na(c0) || !(c0 %in% i))) cur(i[1]) })
  mine_row <- function(id) { d <- S$dec[S$dec$id == id & S$dec$stage == "ft" & S$dec$reviewer == me(), , drop = FALSE]; if (nrow(d)) d[1, ] else NULL }
  dec_now <- function() { m <- mine_row(cur()); if (is.null(m)) "" else m$decision }
  read_btn <- function(id, txt) tags$button(type = "button", style = paste0(PM_OUT, ";align-self:flex-start;padding:6px 12px;font-size:13px"), onclick = scr_js("ft_read_one", sprintf("{id: %d, r: Math.random()}", id)), txt)

  # ---- the analysis column: the report, how likely it fits, the decision
  # the report and its estimate scroll with the page; the decision buttons are a separate block that stays at the bottom of the column
  ft_view <- reactive({
    id <- cur(); if (is.na(id)) return(list(top = div(style = "font-size:14px;color:#52606D;padding:12px 0", "Choose a report in the list."), dec = NULL))
    x <- rec_of(id); if (is.null(x)) return(list(top = NULL, dec = NULL))
    i <- ids(); pos <- match(id, i); cd <- card_of(id); pdf <- has_pdf(id); r <- frow(id)
    mine <- mine_row(id); dec <- if (is.null(mine)) "" else mine$decision; nr <- !is.null(r) && isTRUE(r$nr)
    d <- S$dec[S$dec$id == id & S$dec$stage == "ft", , drop = FALSE]; v <- unname(verdict()[as.character(id)])
    blind <- isTRUE(ctx$blind()) && n_rev() > 1; conflict <- identical(v, "conflict") && !blind
    picked <- if (!nzchar(dec)) "" else if (dec == "exclude") "exc" else if (!is.null(r) && identical(r$ma, FALSE)) "rev" else "ma"
    jn <- pm_journal(x$journal); meta <- paste(c(sprintf("Report %d of %d", pos, length(i)), jn, x$year)[c(TRUE, nzchar(jn), nzchar(x$year))], collapse = " · ")
    err <- errs()[[as.character(id)]]; busy_now <- id %in% reading()
    fileline <- div(style = "display:flex;align-items:center;gap:10px;font-size:13px;color:#52606D;flex-wrap:wrap", HTML(FT_ICON_FILE),
      if (pdf) tagList(span(style = "color:#0F1B27;font-weight:700", file_of(id)), if (!is.null(cd)) sprintf(" · %s page%s · read in %s s", cd$pages, if (identical(as.integer(cd$pages), 1L)) "" else "s", format(round(as.numeric(cd$secs %||% 0)), trim = TRUE)))
      else span(style = "color:#0F1B27;font-weight:700", if (nr) "Marked as: full text not found" else "No PDF for this report yet"),
      tags$button(type = "button", style = "margin-left:auto;border:0;background:transparent;font-family:inherit;font-size:13px;color:#1E3A5F;text-decoration:underline;cursor:pointer", onclick = "document.getElementById('ft_pdf').click()", if (pdf) "Replace PDF" else "Upload PDF"),
      if (pdf) { full_now <- busy_now && id %in% full_ids()
        tags$button(type = "button", class = paste("ft-fullbtn", if (full_now) "busy"), disabled = if (busy_now) NA,
          title = "The AI reads the whole PDF against your PICOT, methods and results first, and suggests where it goes: the meta-analysis, the review only, or out with the reason. It runs on its own when you upload the PDF. You decide.",
          onclick = scr_js("ft_read_full", sprintf("{id: %d, r: Math.random()}", id)),
          if (full_now || busy_now) tagList(span(class = "pm-spin", `aria-hidden` = "true"), "Reading\u2026") else tagList(HTML('<svg width="14" height="14" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round" stroke-linejoin="round" aria-hidden="true"><path d="M12 3l1.8 5.2L19 10l-5.2 1.8L12 17l-1.8-5.2L5 10l5.2-1.8z"></path></svg>'), if (!is.null(cd)) "Read again with AI" else "Read with AI")) })
    sug <- if (!is.null(cd$suggest)) { sg <- cd$suggest; col <- c(meta = "#0E7C6B", review = "#2B6CB0", exclude = "#B01E32")[[sg$decision]]
      evj <- S$ftai[[paste0("ev", id)]]; eve <- S$ftai[[paste0("eve", id)]]; same <- (identical(sg$decision, "meta") && identical(dec, "include") && !identical(r$ma, FALSE)) || (identical(sg$decision, "review") && identical(dec, "include") && identical(r$ma, FALSE)) || (identical(sg$decision, "exclude") && identical(dec, "exclude"))
      div(class = "ft-sug", style = sprintf("--c:%s", col),
        div(class = "ft-sug-h", span(class = "k", "AI SUGGESTS"), tags$b(FT_DECISIONS[[sg$decision]], if (nzchar(sg$reason)) span(class = "rs", paste0("\u00b7 ", sg$reason))),
          if (same) span(class = "ok", "\u2713 Your decision") else tags$button(type = "button", class = "ft-sug-use", onclick = scr_js("ft_use_sug", "Math.random()"), "Use this decision")),
        if (nzchar(sg$why)) div(class = "ft-sug-why", sg$why, if (is.finite(sg$page)) span(class = "pg", sprintf(" p. %d", sg$page)), if (identical(sg$checked, "not_found")) span(class = "chk", " \u00b7 quote not found in the PDF, check it")),
        div(class = "ft-sug-ev", if (!is.null(evj) && nzchar(evj)) tagList(tags$b("\u2713 Evidence analysis ready."), " It is in the study card once the study is in the meta-analysis.")
          else if (identical(sg$decision, "exclude")) "Evidence: not read, the AI suggests leaving it out."
          else "Evidence reads the article on its own once you include it in the meta-analysis; for the review only, use its button in Evidence.")) }
    est <- if (!is.null(cd) && !is.null(cd$probability) && !is.na(cd$probability)) {
      pr <- cd$probability; colr <- if (pr >= 75) "#0E7C6B" else if (pr >= 40) "#7A4F00" else "#B01E32"
      div(style = "display:flex;align-items:center;gap:14px",
        div(style = "flex:0 0 auto;display:flex;flex-direction:column;line-height:1.1", span(style = sprintf("font-family:Literata,serif;font-size:36px;font-weight:700;color:%s", colr), sprintf("%d%%", pr)), span(style = "font-size:12px;color:#52606D", "chance it fits")),
        div(style = "flex:1;min-width:0;display:flex;flex-direction:column;gap:6px", div(style = "font-size:16px;font-weight:700", ft_headline(cd)),
          div(style = "position:relative;height:10px;border-radius:999px;background:linear-gradient(90deg,#F2C3CB 0%,#F5DCA0 45%,#A8DDD1 100%)", div(style = sprintf("position:absolute;left:%d%%;top:-4px;width:4px;height:18px;border-radius:2px;background:#0F1B27", pr))),
          div(style = "font-size:13px;color:#33424F", ft_match_line(cd))))
    } else if (!is.null(cd)) div(style = "display:flex;flex-direction:column;gap:4px", div(style = "font-size:16px;font-weight:700", "PDF read. No estimate yet."), div(style = "font-size:13px;color:#33424F", "Write your PICOT in Import, then read it again. The study details below are drafted already."), read_btn(id, "Read again"))
    else if (busy_now) div(style = "display:flex;flex-direction:column;gap:4px", div(style = "font-size:16px;font-weight:700", "Reading the PDF against your PICOT…"), div(style = "font-size:13px;color:#33424F", "This takes about 10 to 30 seconds. You can decide without waiting."))
    else if (!pdf) div(style = "display:flex;flex-direction:column;gap:4px", div(style = "font-size:16px;font-weight:700", "Upload the PDF to get an estimate"), div(style = "font-size:13px;color:#33424F", "The AI reads it against your PICOT and drafts the study details. You can also decide without it."))
    else if (!is.null(err)) div(style = "display:flex;flex-direction:column;gap:4px", div(style = "font-size:16px;font-weight:700;color:#B01E32", "The AI could not read this PDF"), div(style = "font-size:13px;color:#33424F", err), read_btn(id, "Try again"))
    else if (!ai_ready()) div(style = "display:flex;flex-direction:column;gap:4px", div(style = "font-size:16px;font-weight:700", "AI reading is off"), div(style = "font-size:13px;color:#33424F", ai_why()))
    else div(style = "display:flex;flex-direction:column;gap:4px", div(style = "font-size:16px;font-weight:700", "Not read yet"), read_btn(id, "Read it against my PICOT"))
    defs <- list(list("ma", "Include in meta-analysis", "Pooled · press I", "#0E7C6B", "#0B5E51", "ft_inc"), list("rev", "Include in review only", "Not pooled · press R", "#0E7C6B", "#0B5E51", "ft_rev"), list("exc", "Exclude", "Reason below · press E", "#B01E32", "#861726", "ft_exc"))
    btns <- lapply(defs, function(z) { on <- identical(picked, z[[1]])
      actionButton(z[[6]], label = tagList(span(style = "font-size:16px;font-weight:700", paste0(if (on) "✓ " else "", z[[2]])), span(style = "font-size:12px;opacity:.88", z[[3]])), class = "ft-dbtn",
        style = paste0("display:flex;flex-direction:column;align-items:center;justify-content:center;gap:2px;padding:9px 8px;border-radius:12px;cursor:pointer;font-family:inherit;min-height:56px;text-align:center;background:", z[[4]], ";color:#fff;border:2px solid ", z[[4]], ";", if (z[[1]] == "rev") "background:#fff;color:#0E7C6B;" else "",
                       if (on) sprintf("box-shadow:0 0 0 3px #fff,0 0 0 5px %s;", z[[5]]) else "opacity:.92;")) })
    others <- d[d$reviewer != me() & d$reviewer != "(resolved)" & nzchar(d$decision), , drop = FALSE]
    dup <- sum(S$ft$study == study_of(id) & S$ft$id != id & nzchar(S$ft$study)) > 0
    namebox <- tags$label(style = "display:flex;flex-direction:column;gap:4px;font-size:13px;font-weight:700;color:#33424F",
      span("Name in plots and tables ", span(style = "font-weight:400;color:#52606D", "(used in Data collection, the forest plot, the tables and the text)")),
      tags$input(type = "text", value = study_of(id), style = "padding:9px 11px;border:1.5px solid #C5CFDA;border-radius:10px;font-size:15px;font-family:inherit;box-sizing:border-box;width:100%;max-width:360px",
        onchange = sprintf("Shiny.setInputValue('ft_name', {id: %d, v: this.value}, {priority: 'event'})", id)),
      if (dup) span(style = "font-weight:400;font-size:13px;color:#7A4F00", "Another study already has this name: add a letter, such as Smith 2019b."))
    list(top = tagList(
      div(style = "font-size:13px;color:#52606D", meta),
      tags$h1(style = "margin:0;font-family:Literata,serif;font-weight:600;font-size:19px;line-height:1.3", x$title),
      # where the record came from, with its DOI as a link (as in Title & abstract)
      { src <- as.character(x$source %||% ""); doi <- as.character(x$doi %||% ""); pmid <- as.character(x$pmid %||% ""); src[is.na(src)] <- ""; doi[is.na(doi)] <- ""; pmid[is.na(pmid)] <- ""
        if (nzchar(src) || nzchar(doi) || nzchar(pmid)) div(style = "font-size:13px;color:#52606D", if (nzchar(src)) paste("From", src), if (nzchar(doi)) tagList(if (nzchar(src)) " · ", tags$a(href = paste0("https://doi.org/", doi), target = "_blank", rel = "noopener", style = "color:#1E3A5F", paste("DOI", doi))),
          if (nzchar(pmid)) paste0(if (nzchar(src) || nzchar(doi)) " · " else "", "PMID ", pmid)) },
      namebox,
      div(style = paste0(FT_CARD, "padding:12px 16px;display:flex;flex-direction:column;gap:8px"), fileline, est, sug)),
      dec = tagList(
      div(style = paste0(FT_CARD, "box-shadow:0 -4px 14px rgba(15,27,39,.05);padding:12px 16px;display:flex;flex-direction:column;gap:8px"),
        if (conflict) div(style = "background:#FBE7EA;border-radius:10px;padding:8px 12px;font-size:13px;color:#5E0C19", "The reviewers disagree. Pressing a button settles it for the whole team.")
        else if (!blind && nrow(others)) div(style = "font-size:13px;color:#33424F", paste(sprintf("%s: %s", others$reviewer, others$decision), collapse = " · ")),
        div(style = "display:grid;grid-template-columns:repeat(3,minmax(0,1fr));gap:10px", btns),
        div(style = "display:flex;align-items:center;gap:12px;flex-wrap:wrap;font-size:13px;color:#52606D", span("Keys: I meta-analysis, R review only, E exclude. The AI only estimates."),
          span(style = "margin-left:auto;display:flex;gap:8px",
            tags$button(type = "button", style = "border:1.5px solid #C5CFDA;background:#fff;color:#1E3A5F;border-radius:10px;padding:7px 12px;font-family:inherit;font-size:13px;font-weight:700;cursor:pointer", onclick = scr_js("ft_step", "{d: -1}"), HTML("&larr; Previous")),
            tags$button(type = "button", style = "border:0;background:#1E3A5F;color:#fff;border-radius:10px;padding:8px 14px;font-family:inherit;font-size:13px;font-weight:700;cursor:pointer", onclick = scr_js("ft_step", "{d: 1}"), HTML("Next report &rarr;")))))))
  })

  output$ft_top <- renderUI(ft_view()$top)
  output$ft_dec <- renderUI(ft_view()$dec)

  output$ft_low <- renderUI({
    id <- cur(); if (is.na(id)) return(NULL); x <- rec_of(id); if (is.null(x)) return(NULL)
    cd <- card_of(id); dec <- dec_now(); reason <- rv$reason; tg <- rv$tags; note <- isolate(rv$note); q <- S$q; r <- frow(id); nr <- !is.null(r) && isTRUE(r$nr)
    page_link <- function(p) if (is.finite(p)) span(style = "font-size:13px;color:#1E3A5F;text-decoration:underline;white-space:nowrap", sprintf("p. %d", as.integer(p))) else span()
    reasons <- if (identical(dec, "exclude")) div(style = paste0(FT_CARD, "padding:14px 18px;margin-bottom:14px;display:flex;flex-direction:column;gap:10px"),
      div(style = "font-size:14px;font-weight:700;color:#33424F", "Reason for excluding ", span(style = "font-weight:400;color:#B01E32", "(required)")),
      div(style = "display:flex;flex-wrap:wrap;gap:8px", lapply(S$reasons, function(z) { on <- identical(reason, z)
          tags$button(type = "button", onclick = scr_js("ft_reason_pick", qj(z)), style = paste0("padding:9px 14px;border-radius:999px;font-family:inherit;font-size:14px;cursor:pointer;", if (on) "background:#1E3A5F;color:#fff;border:1.5px solid #1E3A5F;font-weight:700" else "background:#fff;color:#1B2A38;border:1.5px solid #C5CFDA"), z) }),
        tags$button(type = "button", style = "padding:9px 14px;border-radius:999px;font-family:inherit;font-size:14px;cursor:pointer;background:#fff;color:#1E3A5F;border:1.5px dashed #9FB2C5;font-weight:700", onclick = "$('#ft_addr').css('display','flex').find('input').focus(); $(this).hide()", "+ Add reason")),
      div(id = "ft_addr", style = "display:none;gap:8px;align-items:center;flex-wrap:wrap",
        tags$input(type = "text", placeholder = "Write the reason, for example: conference abstract only", style = "flex:1 1 240px;padding:9px 11px;border:1.5px solid #C5CFDA;border-radius:10px;font-size:15px;font-family:inherit;box-sizing:border-box",
          onkeydown = "if(event.key==='Enter'){event.preventDefault();$('#ft_addr button.add').click();}"),
        tags$button(type = "button", class = "add", style = "border:0;background:#1E3A5F;color:#fff;border-radius:10px;padding:10px 16px;font-family:inherit;font-size:14px;font-weight:700;cursor:pointer", onclick = "var v=$('#ft_addr input').val(); if($.trim(v)) Shiny.setInputValue('ft_reason_add', v, {priority:'event'})", "Add"),
        tags$button(type = "button", style = "border:0;background:transparent;color:#1E3A5F;font-family:inherit;font-size:14px;text-decoration:underline;cursor:pointer", onclick = "$('#ft_addr').hide().find('input').val('')", "Cancel")))
    picot <- if (!is.null(cd)) {
      rows <- lapply(names(FT_PICOT), function(k) { p <- cd$picot[[k]]; prot <- trimws(as.character(q[[tolower(k)]] %||% "")); st <- p$status %||% "not_set"
        found <- !(p$checked %in% "not_found"); pg <- suppressWarnings(as.integer(p$page %||% NA)); cf <- as.integer(p$conf %||% 0)
        chip <- if (st == "not_set") span(style = ft_chip_style("none"), "Not set") else if (st == "match" && found) span(style = ft_chip_style("ok"), sprintf("✓ %d%%", cf))
          else if (st == "mismatch") span(style = ft_chip_style("bad"), sprintf("No match · %d%%", cf)) else span(style = ft_chip_style("check"), title = if (!found) "The sentence was not found in the PDF text. Check it." else NULL, sprintf("Check · %d%%", cf))
        lab <- sprintf("%s · protocol: %s", FT_PICOT[[k]], if (nzchar(prot)) prot else "not written in Import")
        can <- nzchar(trimws(p$quote %||% "")) && is.finite(pg)
        div(class = if (can) "ft-row", `data-fk` = if (can) k, `data-fp` = if (can) pg, `data-flabel` = if (can) sprintf("%s: %s (p. %d)", FT_PICOT[[k]], p$text, pg), onclick = if (can) "ftFocus(this)",
          style = "display:grid;grid-template-columns:26px minmax(0,1fr) auto;gap:10px;align-items:start;padding:11px 14px;border-bottom:1px solid #EDF0F4;", ft_badge(k),
          div(style = "display:flex;flex-direction:column;gap:3px;min-width:0", div(style = "font-size:12px;color:#52606D", lab),
            div(style = "font-size:14px;line-height:1.4", if (st == "not_set") span(style = "color:#52606D", "Write this part in Import to compare.") else tagList(if (nzchar(p$text)) p$text else span(style = "color:#52606D", "Not reported in this PDF."), " ", page_link(pg)))), chip) })
      tags$section(style = paste0(FT_CARD, "overflow:hidden;margin-bottom:14px"), div(style = "display:flex;align-items:baseline;gap:10px;padding:12px 14px;border-bottom:1px solid #E6EBF0;flex-wrap:wrap", tags$strong(style = "font-size:16px", "PICOT check"),
        span(style = "font-size:13px;color:#33424F", "What the PDF says, against your protocol. Click a row to see it in the PDF.")), rows)
    }
    fields <- if (!is.null(cd)) {
      nfil <- 0L; nchk <- 0L
      rows <- lapply(names(FT_FIELDS), function(k) { f <- cd$fields[[k]]; has <- nzchar(f$value %||% ""); pg <- suppressWarnings(as.integer(f$page %||% NA)); found <- !(f$checked %in% "not_found")
        ok <- has && identical(f$conf, "high") && found; if (has) { nfil <<- nfil + 1L; if (!ok) nchk <<- nchk + 1L }
        can <- has && nzchar(trimws(f$quote %||% "")) && is.finite(pg)
        div(class = if (can) "ft-row", `data-fk` = if (can) k, `data-fp` = if (can) pg, `data-flabel` = if (can) sprintf("%s: %s (p. %d)", FT_FIELDS[[k]], f$value, pg), onclick = if (can) "ftFocus(this)",
          style = "display:grid;grid-template-columns:130px minmax(0,1fr) auto auto;gap:10px;align-items:center;padding:8px 14px;border-bottom:1px solid #EDF0F4;",
          span(style = "font-size:13px;color:#52606D", FT_FIELDS[[k]]), span(style = paste0("font-size:14px;", if (has) "font-weight:700" else "color:#8796A5"), if (has) f$value else "Not reported"),
          if (has) page_link(pg) else span(), if (!has) span() else if (ok) span(style = "font-size:12px;font-weight:700;color:#0E7C6B;background:#E1F3EF;border-radius:999px;padding:2px 9px", "High")
            else span(style = "font-size:12px;font-weight:700;color:#7A4F00;background:#FDF1D6;border-radius:999px;padding:2px 9px", title = if (!found) "The sentence was not found in the PDF text. Check it." else NULL, "Check")) })
      npic <- sum(vapply(cd$picot, function(p) nzchar(p$text %||% ""), TRUE)); nchk <- nchk + sum(vapply(cd$picot, function(p) nzchar(p$text %||% "") && (p$status %in% c("check", "mismatch") || identical(p$checked, "not_found")), TRUE))
      tags$section(style = paste0(FT_CARD, "overflow:hidden;margin-bottom:14px"),
        div(style = "padding:12px 14px;border-bottom:1px solid #E6EBF0;display:flex;flex-direction:column;gap:3px", tags$strong(style = "font-size:16px", "Pulled from this PDF"),
          span(style = "font-size:13px;color:#33424F", "Saved as a draft for Data collection and Evidence. Click a value to see where it came from in the PDF.")), rows,
        div(style = "display:flex;align-items:center;gap:12px;flex-wrap:wrap;padding:12px 14px;background:#F3F5F8;font-size:13px;color:#33424F",
          span(style = "flex:1 1 260px;line-height:1.5", tags$strong(sprintf("%d fields drafted, %d to check.", nfil + npic, nchk)), " Only reports you include in the meta-analysis appear in Data collection. Evidence gets design, sample size, population, follow-up and results."),
          tags$button(type = "button", style = "border:1.5px solid #1E3A5F;background:#fff;color:#1E3A5F;border-radius:10px;padding:8px 14px;font-family:inherit;font-size:13px;font-weight:700;cursor:pointer", onclick = "Shiny.setInputValue('ft_to_collect', Math.random(), {priority:'event'})", HTML("Open in Data collection &rarr;"))))
    }
    notes <- div(style = paste0(FT_CARD, "padding:14px 18px;margin-bottom:14px;display:flex;flex-direction:column;gap:12px"),
      div(style = "display:flex;align-items:center;gap:8px;flex-wrap:wrap", span(style = "font-size:14px;font-weight:700;color:#33424F", "Tags"),
        pm_tag_chips(union(S$tags, tg), tg, "ft_tag_add", "ft_tag_rm"),
        tags$button(type = "button", style = "border:1.5px dashed #9FB2C5;background:#fff;color:#1E3A5F;border-radius:999px;padding:4px 12px;font-family:inherit;font-size:14px;cursor:pointer", onclick = "$(this).hide().next().css('display','inline-flex').find('input').focus()", "+ New tag"),
        # the new tag is confirmed with the Add button or Enter; Esc or the cross closes the box
        span(class = "tag-new", style = "display:none;gap:6px;align-items:center", tags$input(type = "text", list = "ft_taglist", placeholder = "New tag", style = "padding:5px 10px;border:1.5px solid #C5CFDA;border-radius:999px;font-size:14px;font-family:inherit;width:170px",
            oninput = "$(this).siblings('.tag-ok').prop('disabled', !$.trim(this.value));",
            onkeydown = "event.stopPropagation(); if(event.key==='Enter'){event.preventDefault(); var v=this.value; if($.trim(v)) Shiny.setInputValue('ft_tag_add', v, {priority:'event'});} else if(event.key==='Escape'){ $(this).parent().hide().prev().show(); }"),
          tags$button(type = "button", class = "tag-ok", disabled = NA, title = "Add this tag (Enter)", onclick = "var v=$(this).siblings('input').val(); if($.trim(v)) Shiny.setInputValue('ft_tag_add', v, {priority:'event'});", "Add"),
          tags$button(type = "button", class = "tag-x", title = "Cancel (Esc)", `aria-label` = "Cancel", onclick = "$(this).parent().hide().prev().show();", HTML("&times;")),
          tags$datalist(id = "ft_taglist", lapply(setdiff(S$tags, tg), function(z) tags$option(value = z))))),
      tags$label(style = "display:flex;flex-direction:column;gap:4px;font-size:14px;font-weight:700;color:#33424F", span("Comment ", span(style = "font-weight:400;color:#52606D", "(optional)")),
        tags$textarea(rows = 2, placeholder = "A note for yourself or for your co-reviewer", style = "padding:9px 11px;border:1.5px solid #C5CFDA;border-radius:10px;font-size:15px;font-family:inherit;box-sizing:border-box;width:100%;resize:vertical",
          onchange = "Shiny.setInputValue('ft_note_set', this.value, {priority:'event'})", note)),
      div(style = "display:flex;align-items:center;gap:12px;flex-wrap:wrap;border-top:1px solid #EDF0F4;padding-top:12px;font-size:14px;color:#33424F",
        span(tags$strong("Cannot find the full text?"), " PRISMA counts these reports on their own."),
        tags$button(type = "button", style = "margin-left:auto;border:1.5px solid #C5CFDA;background:#fff;color:#1E3A5F;border-radius:10px;padding:8px 14px;font-family:inherit;font-size:14px;font-weight:700;cursor:pointer", onclick = scr_js("ft_nr", "Math.random()"), if (nr) "Undo: not found" else "Mark as not found")))
    tagList(reasons, picot, fields, notes)
  })

  # ---- the PDF column
  output$ft_pdfcol_in <- renderUI({
    id <- cur(); if (is.na(id)) return(NULL); cd <- card_of(id); pdf <- has_pdf(id); r <- frow(id); x <- rec_of(id)
    if (!pdf) return(div(style = "flex:1 1 0;display:flex;align-items:center;justify-content:center;padding:24px", div(style = paste0(FT_CARD, "padding:24px 28px;max-width:360px;text-align:center;display:flex;flex-direction:column;gap:10px"),
      tags$strong(style = "font-size:16px", if (!is.null(r) && isTRUE(r$nr)) "Marked as: full text not found" else "No PDF for this report yet"),
      span(style = "font-size:14px;color:#33424F;line-height:1.5", "Upload it to read it here. It stays in the project and it is the same file you will see in Data collection."),
      tags$button(type = "button", style = paste0(PM_PRI, ";align-self:center"), onclick = "document.getElementById('ft_pdf').click()", "Upload the PDF"),
      if (!is.null(x) && !is.null(x$doi) && !is.na(x$doi) && nzchar(x$doi)) tags$a(href = paste0("https://doi.org/", x$doi), target = "_blank", rel = "noopener", style = "font-size:13px;color:#1E3A5F", "Open the article page ↗"))))
    marks <- list(); first <- NULL
    if (!is.null(cd)) {
      for (k in names(FT_PICOT)) { p <- cd$picot[[k]]; pg <- suppressWarnings(as.integer(p$page %||% NA)); if (nzchar(trimws(p$quote %||% "")) && is.finite(pg)) {
        bad <- p$status %in% c("check", "mismatch"); if (is.null(first) || (bad && !isTRUE(attr(first, "bad")))) { first <- k; attr(first, "bad") <- bad }
        marks[[length(marks) + 1L]] <- list(k = k, c = if (bad) "pc" else tolower(k), p = pg, q = p$quote, t = if (bad) "!" else k) } }
      for (k in names(FT_FIELDS)) { f <- cd$fields[[k]]; pg <- suppressWarnings(as.integer(f$page %||% NA)); if (nzchar(f$value %||% "") && nzchar(trimws(f$quote %||% "")) && is.finite(pg))
        marks[[length(marks) + 1L]] <- list(k = k, c = FT_FIELD_COL[[k]], p = pg, q = f$quote, t = "") }
    }
    leg <- function(k, t) span(style = "display:inline-flex;align-items:center;gap:5px", ft_badge(k, 18), t)
    tagList(
      div(style = "display:flex;align-items:center;gap:10px;padding:9px 14px;background:#fff;border-bottom:1px solid #D9E0E7;font-size:13px;color:#33424F;flex-wrap:wrap", tags$strong(style = "color:#0F1B27", file_of(id)),
        span(style = "margin-left:auto", "Page"),
        tags$button(type = "button", style = "border:1.5px solid #C5CFDA;background:#fff;border-radius:8px;padding:3px 9px;font-family:inherit;cursor:pointer", onclick = "pvPage('#ft_pdfcol', -1)", HTML("&lsaquo;")),
        tags$strong(id = "ft_pgno", style = "color:#0F1B27", "1 / 1"),
        tags$button(type = "button", style = "border:1.5px solid #C5CFDA;background:#fff;border-radius:8px;padding:3px 9px;font-family:inherit;cursor:pointer", onclick = "pvPage('#ft_pdfcol', 1)", HTML("&rsaquo;"))),
      div(id = "ft_banner", style = "display:none;align-items:center;gap:10px;padding:8px 14px;background:#FFF6E0;border-bottom:1px solid #F2D58C;font-size:13px;color:#4A3200",
        span(style = "flex:1;line-height:1.4", tags$strong("Check this:"), " ", span(id = "ft_banner_txt")),
        tags$button(type = "button", style = "border:0;background:transparent;color:#1E3A5F;font-family:inherit;font-size:13px;text-decoration:underline;cursor:pointer", onclick = "ftClear()", "Clear")),
      if (!is.null(cd)) div(style = "display:flex;align-items:center;gap:12px;padding:8px 14px;background:#F8FAFC;border-bottom:1px solid #E6EBF0;flex-wrap:wrap;font-size:12px;color:#33424F",
        leg("P", "Population"), leg("I", "Intervention"), leg("C", "Comparator"), leg("O", "Outcome"), leg("T", "Design or time"),
        span(style = "display:inline-flex;align-items:center;gap:5px", span(style = "width:18px;height:18px;border-radius:6px;background:#F7D4DA;color:#5E0C19;font-weight:700;font-size:13px;display:inline-flex;align-items:center;justify-content:center", "!"), "Conflict")),
      div(style = "flex:1 1 0;min-height:0;display:flex;flex-direction:column", pdf_viewer_ui(id, paste0(ctx$pdf_url(id), "?v=", r$pdf), isolate(S$hl[[as.character(id)]]), class = "ft-pdf")),
      tags$script(HTML(sprintf("pvMarks('#ft_pdfcol', %s, null, null); %s", as.character(jsonlite::toJSON(marks, auto_unbox = TRUE)),
        if (!is.null(first)) sprintf("setTimeout(function(){ var l=document.querySelector('.ft-row[data-fk=\"%s\"]'); if (l) ftFocus(l); }, 200);", as.character(first)) else ""))))
  })

  # ---- decisions
  save_dec <- function(decision, ma = TRUE) {
    id <- cur(); req(!is.na(id))
    resolved <- identical(unname(verdict()[as.character(id)]), "conflict") && !(isTRUE(ctx$blind()) && n_rev() > 1)
    tg <- rv$tags; rs <- trimws(rv$reason %||% "")
    row <- data.frame(id = id, reviewer = if (resolved) "(resolved)" else me(), stage = "ft", decision = decision, reason = if (identical(decision, "exclude")) rs else "",
                      tags = paste(tg, collapse = "|"), note = rv$note %||% "", time = now(), stringsAsFactors = FALSE)
    S$dec <- scr_merge_decisions(S$dec, row)
    if (length(tg)) S$tags <- union(S$tags, tg)
    if (nzchar(rs) && identical(decision, "exclude")) S$reasons <- union(S$reasons, rs)
    if (!resolved) S$reviewers <- union(S$reviewers, me())
    if (!nzchar(frow(id)$study %||% "")) upsert(id, study = study_of(id))
    if (identical(decision, "include")) upsert(id, nr = FALSE, ma = isTRUE(ma))
    invisible(TRUE)
  }
  advance_from <- function(p) { after <- isolate(ids())
    if (cur() %in% after) { if (!is.na(p) && p < length(after)) cur(after[min(p + 1L, length(after))]) } else if (length(after)) cur(after[min(p, length(after))]) }
  decide <- function(dc, ma = TRUE) { before <- ids(); p <- match(cur(), before); save_dec(dc, ma)
    pin(NA_integer_); advance_from(p) }
  observeEvent(input$ft_inc, decide("include", TRUE))
  observeEvent(input$ft_rev, decide("include", FALSE))
  observeEvent(input$ft_exc, decide("exclude"))
  pick_reason <- function(z) { id <- cur(); req(!is.na(id)); z <- trimws(z); req(nzchar(z)); was_empty <- !nzchar(trimws(rv$reason)); before <- ids(); p <- match(id, before)
    rv$reason <- z; save_dec("exclude"); if (was_empty) { pin(NA_integer_); advance_from(p) } }
  observeEvent(input$ft_reason_pick, pick_reason(input$ft_reason_pick))
  observeEvent(input$ft_reason_add, { z <- trimws(input$ft_reason_add); req(nzchar(z)); S$reasons <- union(S$reasons, z); pick_reason(z) })
  observeEvent(input$ft_tag_add, { z <- trimws(input$ft_tag_add); req(nzchar(z)); rv$tags <- union(rv$tags, z); save_dec(dec_now()) })
  observeEvent(input$ft_tag_rm, { rv$tags <- setdiff(rv$tags, input$ft_tag_rm); save_dec(dec_now()) })
  observeEvent(input$ft_note_set, { rv$note <- input$ft_note_set %||% ""; save_dec(dec_now()) })
  observeEvent(input$ft_name, { v <- trimws(input$ft_name$v); if (nzchar(v)) upsert(input$ft_name$id, study = v) })
  observeEvent(input$ft_nr, { id <- cur(); req(!is.na(id)); r <- frow(id); upsert(id, nr = !(!is.null(r) && isTRUE(r$nr))); if (!nzchar(frow(id)$study)) upsert(id, study = study_of(id)) })
  observeEvent(input$ft_to_collect, updateRadioButtons(session, "mode", selected = "collect"))

  # ---- PDFs: one for this report, or many at once matched by DOI and title
  attach_pdf <- function(id, path, name) {
    file.copy(path, ctx$pdf_path(id), overwrite = TRUE)
    upsert(id, pdf = format(Sys.time(), "%H%M%S"), nr = FALSE)
    if (!nzchar(frow(id)$study)) upsert(id, study = study_of(id))
    z <- S$ftai; z[[as.character(id)]] <- NULL; z[[paste0("f", id)]] <- name; S$ftai <- z
    e <- errs(); e[[as.character(id)]] <- NULL; errs(e)
  }
  observeEvent(input$ft_pdf, {
    f <- input$ft_pdf; id <- cur(); req(f, !is.na(id))
    if (!grepl("\\.pdf$", f$name, ignore.case = TRUE)) { showNotification("Choose a PDF file.", type = "error"); return() }
    attach_pdf(id, f$datapath, f$name); read_ids(id, quiet = TRUE)
  })
  observeEvent(input$ft_multi, {
    f <- input$ft_multi; req(f); f <- f[grepl("\\.pdf$", f$name, ignore.case = TRUE), , drop = FALSE]
    session$sendCustomMessage("ft_reset_files", list())
    if (!nrow(f)) { showNotification("Choose PDF files.", type = "error"); return() }
    p <- pool(); got <- integer(); lost <- character()
    withProgress(message = "Matching the PDFs to your records…", value = 0, {
      for (k in seq_len(nrow(f))) {
        incProgress(1 / nrow(f), detail = f$name[k])
        id <- ft_match_pdf(f$datapath[k], f$name[k], p)
        if (is.na(id) && nrow(f) == 1 && !is.na(cur())) id <- cur()
        if (is.na(id) || id %in% got) { lost <- c(lost, f$name[k]); next }
        attach_pdf(id, f$datapath[k], f$name[k]); got <- c(got, id)
      }
    })
    if (length(got)) { cur(got[1]); read_ids(got, quiet = TRUE) }
    showNotification(HTML(sprintf("%d of %d PDF%s matched to a record.%s", length(got), nrow(f), if (nrow(f) == 1) "" else "s",
      if (length(lost)) sprintf(" Could not match: %s. Open the record and use Upload PDF.", paste(h(lost), collapse = ", ")) else "")), type = if (length(lost)) "warning" else "message", duration = 10)
  })

  # ---- the AI reads the PDFs one after the other, in the background
  get_runner <- function() {
    r <- getOption("ponderis.ai_runner")
    if (identical(r, "sync")) return(function(job, done) { tr <- getOption("ponderis.ai_transport", ai_http_transport); done(if (isTRUE(job$full)) ft_full_job(job, transport = tr) else ft_run_job(job, transport = tr)) })
    if (is.function(r)) return(r)
    if (is.null(runner)) runner <<- ft_runner_mirai()
    runner
  }
  pump <- function() {
    q <- isolate(queue()); if (!length(q) || isolate(busy())) return(invisible())
    id <- q[1]; queue(q[-1])
    if (!has_pdf(id)) { reading(setdiff(isolate(reading()), id)); return(pump()) }
    busy(TRUE)
    qq <- isolate(S$q); job <- list(path = ctx$pdf_path(id), q = list(p = qq$p %||% "", i = qq$i %||% "", c = qq$c %||% "", o = qq$o %||% "", t = qq$t %||% "", x = qq$x %||% "", syn_p = qq$syn_p %||% "", syn_i = qq$syn_i %||% "", syn_c = qq$syn_c %||% "", syn_o = qq$syn_o %||% "", syn_t = qq$syn_t %||% ""), key = isolate(ai$key()), model = isolate(ai$model()))
    full <- TRUE
    if (full) { oc <- isolate(S$outcomes); grp <- if (nrow(oc)) paste(oc$g1[1], "vs", oc$g2[1]) else ""
      lab <- c(p = "Population", i = "Intervention", c = "Comparator", o = "Outcome", t = "Time or design"); pc <- vapply(names(lab), function(k) { v <- trimws(qq[[k]] %||% ""); if (nzchar(v)) sprintf("%s: %s%s", lab[[k]], v, q_syn_line(qq, k)) else "" }, ""); pc <- pc[nzchar(pc)]
      topic <- trimws(paste0("Review: ", isolate(S$name) %||% "", if (length(pc)) paste0("\nPICOT (words the reviewer uses):\n", paste(pc, collapse = "\n")) else "", if (nzchar(trimws(qq$x %||% ""))) paste0("\nLeft out: ", qq$x) else "", "\nGroups: ", grp))
      outs <- as.character(oc$name); if (!length(outs)) outs <- trimws(unlist(strsplit(qq$o %||% "", "[,;]"))); outs <- outs[nzchar(outs)]
      job$full <- TRUE; job$reasons <- as.list(isolate(S$reasons)); job$ev <- NULL }
    get_runner()(job, function(r) {
      if (is.null(r)) r <- list(ok = FALSE, message = "The background worker stopped unexpectedly. Try again.", called = FALSE)
      if (isTRUE(r$called)) ai$record_usage(r$usage, job$model)
      if (isTRUE(r$ok)) { z <- isolate(S$ftai); z[[as.character(id)]] <- ft_card_to_json(r$card)
        # the Evidence analysis read in the same pass: kept here until the study reaches Evidence
        if (!is.null(r$ev)) { if (isTRUE(r$ev$called)) ai$record_usage(r$ev$usage, job$model)
          if (isTRUE(r$ev$ok)) { z[[paste0("ev", id)]] <- ev_card_to_json(r$ev$card); z[[paste0("eve", id)]] <- NULL } else z[[paste0("eve", id)]] <- as.character(r$ev$message %||% "The Evidence reading failed.") }
        S$ftai <- z; e <- isolate(errs()); e[[as.character(id)]] <- NULL; errs(e) }
      else { e <- isolate(errs()); e[[as.character(id)]] <- as.character(r$message %||% "The AI could not read this PDF."); errs(e) }
      reading(setdiff(isolate(reading()), id)); full_ids(setdiff(isolate(full_ids()), id)); busy(FALSE); pump()
    })
  }
  read_ids <- function(ids_, quiet = FALSE) {
    ids_ <- ids_[!is.na(ids_) & !(ids_ %in% isolate(reading()))]
    if (!length(ids_)) return(invisible())
    if (is.null(ai) || !isolate(ai$ready())) { if (!quiet) showNotification(if (is.null(ai)) "The AI is not available." else isolate(ai$reason()), type = "warning"); return(invisible()) }
    reading(union(isolate(reading()), ids_)); queue(c(isolate(queue()), ids_)); pump()
  }
  # the full reading: decision, reason and, when it goes in, the Evidence analysis
  observeEvent(input$ft_read_full, { id <- as.integer(input$ft_read_full$id); if (is.na(id) || !has_pdf(id)) return()
    if (is.null(ai) || !ai$ready()) { showNotification(if (is.null(ai)) "The AI is not available." else ai$reason(), type = "warning", duration = 8); return() }
    if (id %in% reading()) { showNotification("The AI is already reading this PDF. Press the button again when it has finished.", type = "message", duration = 5); return() }
    z <- S$ftai; z[[as.character(id)]] <- NULL; S$ftai <- z; full_ids(union(full_ids(), id)); read_ids(id) })
  # one click takes the AI's suggestion as the decision (the reviewer can change it like any other)
  observeEvent(input$ft_use_sug, { id <- cur(); req(!is.na(id)); cd <- card_of(id); sg <- cd$suggest; req(!is.null(sg))
    if (identical(sg$decision, "meta")) decide("include", TRUE) else if (identical(sg$decision, "review")) decide("include", FALSE)
    else if (nzchar(sg$reason %||% "")) { S$reasons <- union(S$reasons, sg$reason); pick_reason(sg$reason) } else decide("exclude") })
  observeEvent(input$ft_read_one, { id <- as.integer(input$ft_read_one$id); if (!is.na(id)) { z <- S$ftai; z[[as.character(id)]] <- NULL; S$ftai <- z; read_ids(id) } })
  # the details drafted here become a first card in Evidence, for studies in the meta-analysis that have no card yet
  observe({
    ids_ <- ctx$cn()$ma_ids; st <- S$ev_st; z <- S$ftai; chg <- FALSE
    if (!nrow(st) || !length(z)) return()
    for (id in ids_) { js <- z[[as.character(id)]]; if (is.null(js)) next
      i <- which(st$kind == "review" & st$rid == id); if (!length(i)) next; i <- i[1]
      evj <- z[[paste0("ev", id)]]; old <- if (nzchar(st$card[i])) ev_card_from_json(st$card[i]) else NULL
      if (!is.null(evj) && nzchar(evj) && !isTRUE(st$confirmed[i]) && st$status[i] != "reading" && (is.null(old) || isTRUE(old$from_fulltext))) {
        st$card[i] <- evj; st$status[i] <- "ready"; st$confirmed[i] <- FALSE; st$outcomes[i] <- paste(S$outcomes$name, collapse = "|"); chg <- TRUE; next }
      if (identical(st$status[i], "new") && !nzchar(st$card[i])) { cd <- ft_card_from_json(js); if (is.null(cd)) next
        st$card[i] <- ev_card_to_json(ft_to_ev_card(cd)); st$status[i] <- "ready"; st$confirmed[i] <- FALSE; chg <- TRUE } }
    if (chg) S$ev_st <- st
  })
  invisible(NULL)
}
