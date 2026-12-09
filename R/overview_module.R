# The Overview of an open review: banner, Work, Studies, Results, Team & plan and Reporting.

# ---------------------------------------------------------------- small helpers
# JavaScript that moves to a mode (and a tab inside it, an Overview tab, a list filter and a record)
ov_go <- function(mode, tab = NULL, ovtab = NULL, filter = NULL, id = NULL) {
  a <- function(x) if (is.null(x)) "null" else if (is.numeric(x)) as.character(x) else sprintf("'%s'", x)
  sprintf("ovGo(%s,%s,%s,%s,%s)", a(mode), a(tab), a(ovtab), a(filter), a(id))
}
ov_inp <- function(name, value) sprintf("Shiny.setInputValue('%s', %s, {priority:'event'})", name, value)

# Cohen's kappa between two reviewers on title and abstract (include, maybe, exclude)
ov_kappa <- function(dec, ids, r1, r2) {
  d <- dec[dec$stage == "ta" & nzchar(dec$decision) & dec$id %in% ids, , drop = FALSE]
  x <- d[d$reviewer == r1, , drop = FALSE]; y <- d[d$reviewer == r2, , drop = FALSE]
  common <- intersect(x$id, y$id); if (length(common) < 2) return(NA_real_)
  lv <- c("include", "maybe", "exclude")
  tb <- table(factor(x$decision[match(common, x$id)], lv), factor(y$decision[match(common, y$id)], lv))
  n <- sum(tb); po <- sum(diag(tb)) / n; pe <- sum(rowSums(tb) * colSums(tb)) / n^2
  if (pe >= 1) return(NA_real_); (po - pe) / (1 - pe)
}

# Pooled estimate of one outcome for the Results cards (dichotomous and continuous outcomes)
# how many outcomes have all five GRADE domains rated, from the GRADE state saved in the project
ov_grade_rated <- function(j) {
  s <- if (nzchar(j %||% "")) tryCatch(jsonlite::fromJSON(j, simplifyVector = FALSE), error = function(e) NULL) else NULL
  if (is.null(s) || !length(s$o)) return(0L)
  sum(vapply(s$o, function(o) all(vapply(c("rob", "inc", "ind", "imp", "pub"), function(d) nzchar(as.character(o[[d]] %||% "")), TRUE)), TRUE))
}

ov_pool <- function(oc, d) {
  if (is.null(d) || nrow(d) < 1) return(list(k = 0L))
  num <- function(x) suppressWarnings(as.numeric(x))
  tryCatch({
    if (oc$type == "dich") {
      e1 <- num(d$events_tx); n1 <- num(d$n_tx); e2 <- num(d$events_ctrl); n2 <- num(d$n_ctrl)
      ok <- is.finite(e1) & is.finite(n1) & is.finite(e2) & is.finite(n2) & n1 > 0 & n2 > 0
      if (sum(ok) < 2) return(list(k = sum(ok)))
      m <- meta::metabin(e1[ok], n1[ok], e2[ok], n2[ok], studlab = d$study_id[ok], sm = "RR", method = "MH", method.incr = "only0", incr = 0.5, common = FALSE, random = TRUE, method.tau = "REML", method.random.ci = "HK", adhoc.hakn.ci = "se", warn = FALSE)
      ratio <- TRUE; nn <- sum(n1[ok] + n2[ok])
    } else if (oc$type == "cont") {
      m1 <- num(d$mean_tx); s1 <- num(d$sd_tx); n1 <- num(d$n_tx); m2 <- num(d$mean_ctrl); s2 <- num(d$sd_ctrl); n2 <- num(d$n_ctrl)
      ok <- is.finite(m1) & is.finite(s1) & is.finite(n1) & is.finite(m2) & is.finite(s2) & is.finite(n2) & n1 > 1 & n2 > 1
      if (sum(ok) < 2) return(list(k = sum(ok)))
      m <- meta::metacont(n1[ok], m1[ok], s1[ok], n2[ok], m2[ok], s2[ok], studlab = d$study_id[ok], sm = "MD", common = FALSE, random = TRUE, method.tau = "REML", method.random.ci = "HK", adhoc.hakn.ci = "se", warn = FALSE)
      ratio <- FALSE; nn <- sum(n1[ok] + n2[ok])
    } else return(list(k = nrow(d), other = TRUE))
    f <- if (ratio) exp else identity
    list(k = sum(ok), sm = m$sm, est = f(m$TE.random), lo = f(m$lower.random), hi = f(m$upper.random), i2 = 100 * m$I2, n = nn, ratio = ratio,
         st = data.frame(lab = m$studlab, te = f(m$TE), lo = f(m$lower), hi = f(m$upper), stringsAsFactors = FALSE))
  }, error = function(e) list(k = nrow(d), error = TRUE))
}

# a little forest plot (inline SVG) for a Results card
ov_mini_forest <- function(p) {
  st <- utils::head(p$st, 6); if (!nrow(st)) return(NULL)
  tr <- if (isTRUE(p$ratio)) log else identity; null <- if (isTRUE(p$ratio)) 1 else 0
  v <- tr(c(st$lo, st$hi, p$lo, p$hi, null)); v <- v[is.finite(v)]; lo <- min(v); hi <- max(v); if (hi - lo < 1e-9) { lo <- lo - 1; hi <- hi + 1 }
  X <- function(x) 10 + 280 * (tr(x) - lo) / (hi - lo)
  rows <- vapply(seq_len(nrow(st)), function(i) { y <- 12 + (i - 1) * 13
    sprintf('<line x1="%.1f" x2="%.1f" y1="%d" y2="%d" stroke="#52606D" stroke-width="2"/><rect x="%.1f" y="%d" width="7" height="7" fill="#1E3A5F"/>', X(st$lo[i]), X(st$hi[i]), y, y, X(st$te[i]) - 3.5, y - 3) }, "")
  yd <- 12 + nrow(st) * 13 + 4
  HTML(sprintf('<svg class="ow-fp" viewBox="0 0 300 %d" role="img" aria-label="Small forest plot"><line x1="%.1f" x2="%.1f" y1="0" y2="%d" stroke="#7A8896" stroke-dasharray="3 3"/>%s<polygon points="%.1f,%d %.1f,%d %.1f,%d %.1f,%d" fill="#B01E32"/></svg>',
    yd + 12, X(null), X(null), yd + 12, paste(rows, collapse = ""), X(p$lo), yd, X(p$est), yd - 6, X(p$hi), yd, X(p$est), yd + 6))
}

ov_fmt <- function(x) { if (!is.finite(x)) return("–"); format(round(x, 2), nsmall = 2) }

# ---------------------------------------------------------------- the server
ov_server <- function(input, output, session, ctx) {
  S <- ctx$S; cn <- ctx$cn; active <- ctx$active; my_dec <- ctx$my_dec; me <- ctx$me; cur <- ctx$cur; stage <- ctx$stage; stamp <- ctx$stamp
  `%||%` <- function(a, b) if (is.null(a) || (length(a) == 1 && is.na(a))) b else a
  n_shown <- reactiveVal(40L)

  # ---- where the person was working, so the banner button can take them back
  observeEvent(input$mode, { m <- input$mode
    if (identical(stage(), "project") && m %in% c("screen", "collect", "forest", "dig", "review", "grade", "conv", "km", "evidence")) S$last <- modifyList(S$last, list(mode = m, t = stamp())) }, ignoreInit = TRUE)
  observeEvent(input$scr_tabs, { if (identical(input$mode, "screen") && identical(stage(), "project")) S$last <- modifyList(S$last, list(tab = input$scr_tabs)) }, ignoreInit = TRUE)
  observeEvent(cur(), { if (identical(input$mode, "screen") && identical(stage(), "project") && !is.na(cur())) S$last <- modifyList(S$last, list(rid = cur(), t = stamp())) }, ignoreInit = TRUE)

  # studies whose risk of bias is fully assessed in Risk of bias (read from that tab's summary)
  rb_done_rows <- function() { rows <- if (is.function(ctx$reg$rb_rows)) tryCatch(ctx$reg$rb_rows(), error = function(e) list()) else list(); Filter(function(r) !is.na(r$overall), rows) }
  rb_any_done <- function() length(rb_done_rows()) > 0
  rb_done_names <- function() tolower(trimws(vapply(rb_done_rows(), `[[`, "", "name")))

  st <- reactive({
    c <- cn(); a <- active(); n <- nrow(a); md <- my_dec(); md <- md[names(md) %in% a$id]
    other <- setdiff(S$reviewers, c(me(), "(resolved)")); no <- nrow(S$outcomes); ma <- c$ma_ids
    drows <- if (length(ma) && nrow(S$data)) S$data[S$data$id %in% ma, , drop = FALSE] else S$data[0, , drop = FALSE]
    rows_in <- if (nrow(drows)) length(unique(drows$id[rowSums(!is.na(drows[, intersect(c("a", "b", "c", "d", "e", "f"), names(drows)), drop = FALSE])) > 0])) else 0L   # studies with numbers (not study x outcome rows)
    pend_ft <- c$ft[["pending"]] + c$ft[["conflict"]]
    qfill <- any(nzchar(trimws(unlist(S$q[c("p", "i", "c", "o")]))))
    ch <- S$chars; chars_n <- if (length(ma) && nrow(ch)) sum(ch$id %in% ma & apply(ch[, intersect(names(CHAR_FIELDS), names(ch)), drop = FALSE], 1, function(r) any(nzchar(trimws(r))))) else 0L
    list(c = c, a = a, n = n, done = length(md), md = md, other = other, no = no, ma = ma, rows_in = rows_in, pend_ft = pend_ft, has = nrow(S$sources) > 0,
         ta_done = n > 0 && length(md) == n && c$ta[["conflict"]] == 0, ft_done = c$to_full_text > 0 && pend_ft == 0,
         qfill = qfill, chars_n = chars_n, rob = rb_any_done(), pros = nzchar(trimws(S$prospero %||% "")))
  })
  ma_df <- reactive({
    ids <- st()$ma; if (!length(ids)) return(data.frame(id = integer(), study = character(), stringsAsFactors = FALSE))
    a <- S$records[match(ids, S$records$id), ]
    nm <- vapply(seq_along(ids), function(i) { r <- S$ft[S$ft$id == ids[i], ]; if (nrow(r) && nzchar(r$study[1])) r$study[1] else scr_default_study(a$authors[i], a$year[i]) }, "")
    data.frame(id = ids, study = nm, stringsAsFactors = FALSE)
  })
  checklist <- reactive({ s <- st(); c <- s$c
    it <- function(label, state, sub = NULL) list(label = label, state = state, sub = sub)
    list(
      it("Review question stated", if (s$qfill) "y" else "n", if (s$qfill) "From the PICOT" else "Fill in the PICOT in Protocol"),
      it("Sources and search dates", if (s$has) "y" else "n", if (s$has) sprintf("%d %s imported", nrow(S$sources), if (nrow(S$sources) == 1) "source" else "sources")),
      it("Duplicates removed", if (s$has && c$pending_groups == 0) "y" else if (s$has) "p" else "n", if (s$has) if (c$pending_groups) sprintf("%d groups still to review", c$pending_groups) else sprintf("%d removed", c$removed)),
      it("Selection process", if (s$ta_done) "y" else if (s$done > 0) "p" else "n", if (s$n) sprintf("%s of %s screened", format(s$done, big.mark = ","), format(s$n, big.mark = ","))),
      it("Flow diagram (PRISMA)", if (s$ta_done && s$ft_done) "y" else if (s$has) "p" else "n", "Draws itself as you go"),
      it("Study characteristics", if (length(s$ma) && s$chars_n >= length(s$ma)) "y" else if (s$chars_n > 0) "p" else "n", if (length(s$ma)) sprintf("%d of %d studies", s$chars_n, length(s$ma))),
      it("Risk of bias", if (s$rob) "y" else "n"),
      { ng <- ov_grade_rated(S$grade)
        it("Results and certainty of evidence", if (s$no > 0 && s$rows_in >= 2 && ng >= s$no) "y" else if (s$rows_in > 0) "p" else "n",
           if (s$no > 0) sprintf("%d of %d outcomes rated with GRADE", min(ng, s$no), s$no)) })
  })

  # ---- the dark side menu: a done mark and a short count for each stage
  observe({
    req(identical(ctx$stage(), "project"))
    s <- st(); c <- s$c; left <- s$n - s$done
    evd <- tryCatch(S$ev_st, error = function(e) NULL)
    done <- list(
      protocol = isTRUE(tryCatch(ctx$pr$done(), error = function(e) FALSE)),
      search = isTRUE(tryCatch(ctx$sr$done(), error = function(e) FALSE)),
      screen = s$has && c$pending_groups == 0 && s$ta_done && s$ft_done,
      collect = length(s$ma) > 0 && s$rows_in >= length(s$ma),
      review = isTRUE(s$rob),
      forest = s$no > 0 && s$rows_in >= 2 && nzchar(S$fp %||% ""),
      grade = ov_grade_rated(S$grade) > 0,   # done once an outcome is rated (read from the project, so it holds after a reload)
      evidence = !is.null(evd) && nrow(evd) > 0 && all(evd$confirmed %in% TRUE),
      write = wr_done(S$wr))
    first_open <- setdiff(names(done)[!unlist(done)], if (s$has) c("protocol", "search"))[1]   # a review already screening is not sent back to steps 1 and 2
    mk <- function(id, badge = "") list(badge = badge, st = if (isTRUE(done[[id]])) "done" else if (identical(first_open, id)) "cur" else "")
    items <- list(overview = list(badge = "", st = ""), protocol = mk("protocol"), search = mk("search", { n <- length(tryCatch(ctx$sr$runs(), error = function(e) list())); if (n) sprintf("%d %s", n, if (n == 1) "run" else "runs") else "" }),
      screen = mk("screen", if (!s$has) "" else if (left > 0) sprintf("%s left", format(left, big.mark = ",")) else ""),
      collect = mk("collect", ""),
      review = mk("review"), forest = mk("forest"), code = list(badge = "", st = ""), grade = mk("grade"), evidence = mk("evidence"), write = mk("write"))
    session$sendCustomMessage("side_state", list(items = items, user = ctx$user()$name %||% "", project = S$name))
  })

  # ---- the header, Today, Plan, Team (people), Progress (steps) and the outcomes still to define
  ov2_server(input, output, session, ctx, st, checklist, rb_done_rows)

  # ---- the "next step" bar: the same answer on every tab, so nobody has to remember what comes after
  next_step <- reactive({
    s <- st(); c <- s$c
    go <- function(txt, mode, tab = NULL, btn = NULL, id = "") list(txt = txt, mode = mode, tab = tab, btn = btn %||% txt, id = id)
    # before anything is imported: the protocol, then the search (a review that started without them is never sent back)
    if (!s$has && !isTRUE(tryCatch(ctx$pr$done(), error = function(e) FALSE))) return(go("Write the protocol", "protocol", id = "protocol"))
    if (!s$has && !isTRUE(tryCatch(ctx$sr$done(), error = function(e) FALSE))) return(go("Build and run the search", "search", id = "search"))
    if (!s$has) return(go("Import your records", "screen", "import", id = "import"))
    if (c$pending_groups > 0) return(go(sprintf("Review %d duplicate %s", c$pending_groups, if (c$pending_groups == 1) "group" else "groups"), "screen", "dups", id = "dups"))
    if (s$n - s$done > 0 || c$ta[["conflict"]] > 0) return(go(if (s$n - s$done > 0) sprintf("Screen %s more %s", format(s$n - s$done, big.mark = ","), if (s$n - s$done == 1) "record" else "records") else sprintf("Resolve %d %s", c$ta[["conflict"]], if (c$ta[["conflict"]] == 1) "conflict" else "conflicts"), "screen", "ta", id = "ta"))
    if (c$to_full_text > 0 && s$pend_ft > 0) return(go(sprintf("Read %d full %s", s$pend_ft, if (s$pend_ft == 1) "text" else "texts"), "screen", "ft", id = "ft"))
    if (length(s$ma) == 0) return(go("Include studies in the meta-analysis", "screen", "ft", id = "incl"))
    if (s$no == 0) return(go("Define the first outcome", "collect", id = "outcome"))
    if (s$rows_in < length(s$ma)) return(go(sprintf("Fill in the numbers (%d of %d studies)", s$rows_in, length(s$ma)), "collect", id = "numbers"))
    if (!nzchar(S$fp %||% "")) return(go("Run the forest plot", "forest", id = "forest"))
    if (!s$rob) return(go("Assess the risk of bias", "review", id = "rob"))
    ev <- S$ev_st; if (nrow(ev) && any(!(ev$confirmed %in% TRUE))) return(go(sprintf("Check the study cards (%d of %d confirmed)", sum(ev$confirmed %in% TRUE), nrow(ev)), "evidence", id = "cards"))
    if (!wr_done(S$wr)) return(go("Write the manuscript", "write", id = "write"))
    go("Run the manuscript check", "write", btn = "Open the manuscript check", id = "check")
  })
  # The bar is not always on: it appears only when a step has just been finished, offers the one that comes next, and goes away
  # as soon as you open that step (or close it).
  NB_ORDER <- c("protocol", "search", "import", "dups", "ta", "ft", "incl", "outcome", "numbers", "forest", "rob", "cards", "write", "check")
  nb_prev <- new.env(); nb_prev$id <- NULL
  nb_offer <- reactiveVal(FALSE)
  at_step <- function(ns) { m <- input$mode %||% ""; identical(ns$mode, m) && (is.null(ns$tab) || !identical(m, "screen") || identical(ns$tab, input$scr_tabs %||% "ta")) }
  observe({
    ns <- next_step(); id <- ns$id
    isolate({
      old <- nb_prev$id; nb_prev$id <- id
      fresh <- !is.null(ctx$loaded_at) && as.numeric(difftime(Sys.time(), ctx$loaded_at(), units = "secs")) < 6
      if (is.null(old) || fresh || !identical(ctx$stage(), "project")) { nb_offer(FALSE); return() }
      if (identical(old, id)) return()
      nb_offer(match(id, NB_ORDER) > match(old, NB_ORDER) && !at_step(ns))
    })
  })
  observe({ input$mode; input$scr_tabs; if (isolate(nb_offer()) && at_step(isolate(next_step()))) nb_offer(FALSE) })
  observe({ if (!identical(ctx$stage(), "project")) nb_offer(FALSE) })
  observeEvent(input$nb_close, nb_offer(FALSE))
  output$next_bar <- renderUI({
    if (!isTRUE(nb_offer())) return(NULL)
    ns <- next_step()
    div(class = "nextbar", span(class = "nb-k", "Step done"), span(class = "nb-t", "Next: ", ns$txt),
      tags$button(type = "button", class = "nb-go", onclick = ov_go(ns$mode, ns$tab), HTML("Go &rarr;")),
      tags$button(type = "button", class = "nb-x", `aria-label` = "Close", title = "Close", onclick = "Shiny.setInputValue('nb_close', Math.random(), {priority:'event'})", HTML("&times;")))
  })

  # ---------------------------------------------------------------- STUDIES
  output$ov_funnel <- renderUI({
    s <- st(); c <- s$c; idn <- max(c$identified, 1)
    row <- function(lab, v, col = "#1E3A5F") div(class = "ow-fr", span(lab), div(if (v > 0) tags$i(style = sprintf("width:%.1f%%;background:%s", max(2, 100 * v / idn), col)) else tags$i(class = "e")), tags$b(format(v, big.mark = ",")))
    k <- table(factor(s$md, c("include", "maybe", "exclude")))
    div(class = "ow-twocol",
      div(class = "ow-card", tags$h2("How many studies survive each step"), p(class = "ow-sub", "The funnel narrows as records are screened out."),
        row("Identified", c$identified), row("After duplicates", s$n, "#2C4C75"), row("Screened by you", s$done, "#3A5068"), row("To full text", c$to_full_text, "#F2B84B"), row("In the review", c$ft[["include"]], "#0E7C6B"), row("In the meta-analysis", c$ma_n, "#0E7C6B")),
      div(class = "ow-card ow-dec", tags$h2("By decision"),
        div(class = "ow-seg", if (k[["include"]] > 0) tags$i(style = sprintf("width:%.1f%%;background:#0E7C6B", 100 * k[["include"]] / max(s$n, 1))), if (k[["maybe"]] > 0) tags$i(style = sprintf("width:%.1f%%;background:#F2B84B", 100 * k[["maybe"]] / max(s$n, 1))), if (k[["exclude"]] > 0) tags$i(style = sprintf("width:%.1f%%;background:#B01E32", 100 * k[["exclude"]] / max(s$n, 1)))),
        div(class = "ow-kv4", div(tags$b(class = "g", k[["include"]]), span("Included")), div(tags$b(class = "a", k[["maybe"]]), span("Maybe")), div(tags$b(class = "r", k[["exclude"]]), span("Excluded")), div(tags$b(s$n - s$done), span("Not screened")))))
  })
  matrix_rows <- reactive({
    s <- st(); a <- s$a; if (!nrow(a)) return(a[0, , drop = FALSE])
    md <- s$md; sc <- ifelse(a$id %in% as.integer(names(md)), unname(md[as.character(a$id)]), "")
    ftids <- s$c$included_ids; pooled_ids <- integer()
    mdf <- ma_df()
    for (i in seq_len(nrow(S$outcomes))) { d <- dc_export(S$outcomes[i, ], S$data, mdf, S$records, S$chars); if (!is.null(d)) pooled_ids <- union(pooled_ids, mdf$id[mdf$study %in% d$study_id]) }
    nm <- vapply(seq_len(nrow(a)), function(i) { r <- S$ft[S$ft$id == a$id[i], ]; if (nrow(r) && nzchar(r$study[1])) r$study[1] else scr_default_study(a$authors[i], a$year[i]) }, "")
    robn <- rb_done_names()
    fts <- S$dec[S$dec$stage == "ft" & nzchar(S$dec$decision), , drop = FALSE]
    fstat <- scr_status(a$id[a$id %in% s$c$included_ids | a$id %in% fts$id | sc %in% c("include", "maybe")], S$dec, "ft", S$reviewers, ctx$n_rev())
    data.frame(id = a$id, name = nm, year = a$year, sc = sc,
      ft = ifelse(!(sc %in% c("include", "maybe")), "nil", ifelse(a$id %in% names(fstat) & fstat[as.character(a$id)] == "include", "ok", ifelse(a$id %in% names(fstat) & fstat[as.character(a$id)] == "exclude", "no", "todo"))),
      data = ifelse(a$id %in% pooled_ids, "ok", ifelse(a$id %in% s$ma, "todo", "nil")),
      bias = ifelse(tolower(nm) %in% robn, "ok", ifelse(a$id %in% s$ma, "todo", "nil")),
      ana = ifelse(a$id %in% pooled_ids, "ok", ifelse(a$id %in% s$ma, "todo", "nil")), stringsAsFactors = FALSE)
  })
    # the list opens on the included studies once there are some, because that is what you come to check after screening
  ov_def <- function() { d <- matrix_rows(); if (nrow(d) && any(d$sc == "include")) "include" else "all" }
  observeEvent(input$ov_filter, { n_shown(40L) })
  observeEvent(input$ov_q, { n_shown(40L) })
  observeEvent(input$ov_more, n_shown(n_shown() + 40L))
  output$ov_pills <- renderUI({
    d <- matrix_rows(); f <- input$ov_filter %||% ov_def()
    cnt <- c(all = nrow(d), screen = sum(d$sc == ""), include = sum(d$sc == "include"), maybe = sum(d$sc == "maybe"), exclude = sum(d$sc == "exclude"))
    lab <- c(all = "All", screen = "To screen", include = "Included", maybe = "Maybe", exclude = "Excluded")
    div(class = "ow-pills", lapply(names(lab), function(k) tags$button(type = "button", class = paste("ow-pill", if (identical(f, k)) "on"), onclick = ov_inp("ov_filter", sprintf("'%s'", k)), sprintf("%s %d", lab[[k]], cnt[[k]]))))
  })
  output$ov_matrix <- renderUI({
    d <- matrix_rows(); f <- input$ov_filter %||% ov_def(); q <- tolower(trimws(input$ov_q %||% ""))
    if (f == "screen") d <- d[d$sc == "", , drop = FALSE] else if (f != "all") d <- d[d$sc == f, , drop = FALSE]
    if (nzchar(q)) d <- d[grepl(q, tolower(paste(d$name, d$year)), fixed = TRUE), , drop = FALSE]
    if (!nrow(d)) return(div(class = "ow-card ow-empty", if (!nrow(active())) "Import your records in Screening and every study appears here." else "No study matches this filter."))
    tot <- nrow(d); d <- utils::head(d, n_shown())
    dot <- function(x, what) { cls <- switch(x, ok = "ok", may = "may", no = "no", todo = "todo", nil = "nil"); if (cls == "nil") span(class = "ow-nil", `aria-label` = "not reached yet") else span(class = paste("ow-d", cls), role = "img", `aria-label` = paste(what, x)) }
    sdot <- function(x) switch(x, include = "ok", maybe = "may", exclude = "no", "todo")
    div(class = "ow-card ow-mx",
      div(class = "ow-mrow ow-mh", div("Study"), div("Year"), div("Screening"), div("Full text"), div("Data"), div("Bias"), div("Analysis")),
      lapply(seq_len(nrow(d)), function(i) { r <- d[i, ]
        tags$button(type = "button", class = "ow-mrow ow-mr", onclick = ov_go("screen", "ta", NULL, "all", r$id), div(tags$b(r$name)), div(r$year), div(dot(sdot(r$sc), "Screening")), div(dot(r$ft, "Full text")), div(dot(r$data, "Data")), div(dot(r$bias, "Bias")), div(dot(r$ana, "Analysis"))) }),
      if (tot > nrow(d)) div(class = "ow-more", sprintf("+ %d more · 40 per page", tot - nrow(d)), tags$button(type = "button", class = "ow-lnk", onclick = ov_inp("ov_more", "Math.random()"), "Show 40 more")),
      div(class = "ow-legend", span(span(class = "ow-d ok"), "Done / included"), span(span(class = "ow-d may"), "Maybe"), span(span(class = "ow-d no"), "Excluded"), span(span(class = "ow-d todo"), "To do"), span(span(class = "ow-nil"), "Not reached yet")),
      div(class = "ow-hint", "Click a row to open that study in Screening."))
  })

  # ---------------------------------------------------------------- RESULTS
  output$ov_results <- renderUI({
    s <- st(); o <- S$outcomes
    cards <- lapply(seq_len(nrow(o)), function(i) { oc <- o[i, ]
      d <- dc_export(oc, S$data, ma_df(), S$records, S$chars); p <- ov_pool_saved(oc, S, ma_df(), d)
      open <- ov_inp("fp_pick", sprintf("{oid:%d,r:Math.random()}", oc$oid)); head <- div(class = "ow-ch", tags$b(oc$name), span(class = "ow-ty", c(dich = "Dichotomous", cont = "Continuous", gen = "Ready-made effect", prop = "Proportion")[[oc$type]]))
      if (isTRUE(p$k >= 2) && !is.null(p$est)) div(class = "ow-card", head, div(class = "ow-est", sprintf("%s %s", p$sm, ov_fmt(p$est))), div(class = "ow-sub", sprintf("95%% CI %s to %s · %s%s", ov_fmt(p$lo), ov_fmt(p$hi), p$model %||% "random effects", if (p$k == 2) " · only 2 studies, read with caution" else "")), ov_mini_forest(p),
        div(class = "ow-ms", span(sprintf("%d in the meta-analysis", p$k)), span(sprintf("I² = %.0f%%", p$i2)), span(sprintf("n = %s", format(p$n, big.mark = ",")))), tags$button(type = "button", class = "ow-lnk b", onclick = paste0(open, "; ", ov_go("forest")), "Open forest plot"))
      else if (isTRUE(p$other) && p$k >= 2) div(class = "ow-card", head, div(class = "ow-sub", sprintf("%d studies with data. The pooled result is on the forest plot.", p$k)), tags$button(type = "button", class = "ow-lnk b", onclick = paste0(open, "; ", ov_go("forest")), "Open forest plot"))
      else div(class = "ow-card", head, div(class = "ow-sub", sprintf("%d %s with complete numbers. At least 2 are needed to pool.", p$k, if (p$k == 1) "study" else "studies")), tags$button(type = "button", class = "ow-lnk b", onclick = ov_go("collect"), "Open Data collection")) })
    div(class = "ow-res", div(class = "ow-hint", "One card per outcome, filled from the forest plot once data is collected."),
      div(class = "ow-grid3", cards, div(class = "ow-card ow-add3", tags$b("Add an outcome"), div(class = "ow-sub", "Define it in Data collection. It appears here with its pooled result."), tags$button(type = "button", class = "ow-go sm", onclick = ov_go("collect"), "Go to Data collection"))),
      div(class = "ow-card", tags$b(class = "ow-h3", "More analyses"), div(class = "ow-chips",
        tags$button(type = "button", onclick = ov_go("km"), "Time-to-event"), tags$button(type = "button", onclick = ov_go("forest", "loo"), "Leave-one-out"), tags$button(type = "button", onclick = ov_go("forest", "funnel"), "Publication bias"), tags$button(type = "button", onclick = ov_go("forest", "forest"), "Subgroups"))))
  })

  # the tabs of the Overview are switched in the browser: their light outputs render even while hidden, so a tab never stays blank
  for (o in c("ov_activity", "ov_check", "ov_export", "ov_funnel", "ov_matrix", "ov_pace", "ov_question", "ov_results", "ov_search", "ov_team", "ov_today", "ov_plan", "ov_people", "ov_load", "ov_steps", "ov_oc_todo"))
    local({ oo <- o; session$onFlushed(function() try(outputOptions(output, oo, suspendWhenHidden = FALSE), silent = TRUE), once = TRUE) })
  # ---------------------------------------------------------------- TEAM & PLAN
  output$ov_team <- renderUI({
    s <- st(); a <- s$a; c <- s$c
    kap <- if (length(s$other)) ov_kappa(S$dec, a$id, me(), s$other[1]) else NA
    div(class = "ow-card", tags$h2("Agreement"),
      div(class = "ow-kv2", div(tags$b(if (length(s$other)) c$ta[["conflict"]] else "–"), span("conflicts")), div(tags$b(if (is.na(kap)) "–" else format(round(kap, 2), nsmall = 2)), span("agreement (kappa)"))),
      if (!length(s$other)) div(class = "ow-txt", "Needs a second reviewer's decisions on the same records."),
      tags$button(type = "button", class = "ow-btn", onclick = paste0(ov_go("screen", "import"), ";setTimeout(function(){$('#scr_merge').click()},700)"), "Add a colleague's decisions"))
  })
  output$ov_pace <- renderUI({
    s <- st(); g <- S$goal; gi <- scr_goal_info(S$dec, me(), g); left <- s$n - s$done
    dl <- if (nzchar(S$deadline %||% "")) as.Date(S$deadline) else NA
    div(class = "ow-card", tags$h2("Pace"),
      if (g > 0) tagList(div(class = "ow-big", tags$b(gi$today), span(sprintf("of %d today", g))), div(class = "ow-bar big", tags$i(class = "crim", style = sprintf("width:%d%%", min(100, round(100 * gi$today / g))))),
        div(class = "ow-txt", if (left > 0) sprintf("%d records left. About %d %s at this pace.", left, ceiling(left / g), if (ceiling(left / g) == 1) "day" else "days") else "Everything is screened.", if (gi$streak > 0) sprintf(" Streak: %d %s.", gi$streak, if (gi$streak == 1) "day" else "days")))
      else div(class = "ow-txt", "No daily goal yet."),
      tags$button(type = "button", class = "ow-lnk b", onclick = paste0(ov_go("screen", "ta"), ";setTimeout(function(){$('.scr-set').attr('open',true);$('#scr_goal').focus()},900)"), if (g > 0) "Change goal" else "Set a daily goal"),
      div(class = "ow-dl", tags$b("Deadline"), tags$input(type = "text", class = "ow-date", value = if (is.na(dl)) "" else format(dl, "%d %b %Y"), placeholder = "e.g. 30 Jan 2027", `aria-label` = "Final date", onchange = ov_inp("ov_deadline", "this.value")),
        div(class = "ow-st", if (is.na(dl)) "With a date, Ponderis tells you how many records a day you need." else if (left > 0 && dl >= Sys.Date()) sprintf("You need %d records a day to finish on time.", ceiling(left / max(as.integer(dl - Sys.Date()), 1))) else "")))
  })
  observeEvent(input$ov_deadline, { v <- pm_parse_date(input$ov_deadline); S$deadline <- if (is.na(v)) "" else v
    if (is.na(v) && nzchar(trimws(input$ov_deadline %||% ""))) showNotification("Write the date as 30 Jan 2027.", type = "warning") })
  output$ov_question <- renderUI({
    q <- S$q; row <- function(k, lab) { v <- trimws(q[[k]] %||% ""); tagList(span(lab), if (nzchar(v)) span(v) else span(class = "mut", "Not filled in")) }
    div(class = "ow-card", div(class = "ow-hd", tags$h2("Review question"), tags$button(type = "button", class = "ow-lnk b", onclick = ov_go("screen", "import"), "Edit")),
      div(class = "ow-kv", row("p", "Population"), row("i", "Intervention"), row("c", "Comparator"), { v <- trimws(q[["o"]] %||% ""); oc <- trimws(as.character(S$outcomes$name %||% character(0))); oc <- oc[nzchar(oc)]
          tagList(span(if (!nzchar(v) && length(oc) > 1) "Outcomes" else "Outcome"), if (nzchar(v)) span(v) else if (length(oc)) span(paste(oc, collapse = ", "), span(class = "mut", " (from Data collection)")) else span(class = "mut", "Not filled in")) }, row("t", "Time or design"),
        span("PROSPERO"), tags$input(type = "text", class = "ow-txtin", value = S$prospero %||% "", placeholder = "CRD number", `aria-label` = "PROSPERO number", onchange = ov_inp("ov_prospero", "this.value"))))
  })
  observeEvent(input$ov_prospero, { S$prospero <- substr(trimws(input$ov_prospero %||% ""), 1, 40) })
  output$ov_search <- renderUI({
    src <- S$sources; sd <- S$sdates
    div(class = "ow-card", tags$h2("Searches"),
      div(class = "ow-srow ow-sh", span("Source"), span("Searched"), span("Records")),
      if (!nrow(src)) div(class = "ow-st", "Sources appear here when you import records in Screening."),
      lapply(seq_len(nrow(src)), function(i) div(class = "ow-srow", span(src$name[i]), tags$input(type = "text", class = "ow-date sm", value = pm_date_out(sd[[src$name[i]]] %||% ""), placeholder = "e.g. 3 Nov 2026", `aria-label` = paste("Date searched for", src$name[i]), onchange = ov_inp("ov_sdate", sprintf("{n:'%s',v:this.value}", gsub("'", "", src$name[i])))), span(format(src$n[i], big.mark = ",")))),
      div(class = "ow-srow tot", span("Total"), span(), span(format(sum(src$n), big.mark = ","))))
  })
  observeEvent(input$ov_sdate, { nm <- as.character(input$ov_sdate$n); v <- pm_parse_date(as.character(input$ov_sdate$v)); S$sdates[[nm]] <- if (is.na(v)) NULL else v })
  output$ov_activity <- renderUI({
    dc <- scr_day_counts(S$dec, me()); days <- Sys.Date() - 55:0; v <- vapply(format(days), function(d) if (is.na(dc[d])) 0L else as.integer(dc[d]), 1L)
    mx <- max(c(v, 1)); gi <- scr_goal_info(S$dec, me(), S$goal)
    lvl <- function(x) if (x == 0) "" else if (x <= mx / 3) "l1" else if (x <= 2 * mx / 3) "l2" else "l3"
    div(class = "ow-card", div(class = "ow-hd", tags$h2("Activity, last 8 weeks"), span(class = "ow-st", "Darker = more records screened that day")),
      div(class = "ow-cal", lapply(seq_along(days), function(i) tags$i(class = paste(lvl(v[i]), if (i == length(days)) "today"), title = sprintf("%s: %d", format(days[i], "%d %b"), v[i])))),
      div(class = "ow-txt", sprintf("Today is the last square. Streak: %d %s.", gi$streak, if (gi$streak == 1) "day" else "days")))
  })

  # ---------------------------------------------------------------- REPORTING
  output$ov_check <- renderUI({
    ck <- checklist(); k <- sum(vapply(ck, function(z) z$state == "y", TRUE))
    div(class = "ow-card", div(class = "ow-hd", tags$h2("Reporting checklist"), span(class = "ow-st", sprintf("%d of 8 ready", k))),
      lapply(ck, function(z) div(class = "ow-ck", span(class = paste("ow-b", z$state), if (z$state == "y") HTML("&#10003;")), div(tags$b(z$label), if (!is.null(z$sub)) div(class = "ow-st", z$sub)))))
  })
  output$ov_prisma <- renderUI({
    s <- st(); c <- s$c; ex <- c$ta[["exclude"]]
    bx <- function(n, t, cls = "") div(class = paste("ow-bx", cls), tags$b(format(n, big.mark = ",")), t)
    div(class = "ow-card ow-pr", div(class = "ow-hd", tags$h2("PRISMA flow so far"), tags$button(type = "button", class = "ow-lnk b", onclick = ov_go("screen", "prisma"), "Open")),
      bx(c$identified, " records identified", "w70"), div(class = "ow-ln"),
      div(class = "ow-brow", bx(s$n, " after duplicates", "w46"), bx(c$removed, " duplicates removed", "w34 d")), div(class = "ow-ln"),
      div(class = "ow-brow", bx(s$done, " screened", "w46"), bx(ex, " excluded", "w34 d")), div(class = "ow-ln"),
      bx(c$to_full_text, " to full text", "w46 amb"), div(class = "ow-ln"),
      bx(c$ft[["include"]], " in the review", if (c$ft[["include"]] > 0) "w46" else "w46 d"))
  })
  output$ov_export <- renderUI({
    row <- function(lab, btn, js) div(class = "ow-ex", span(lab), tags$button(type = "button", onclick = js, btn))
    div(class = "ow-card", tags$h2("Export"),
      row("PRISMA flow diagram", "Open diagram", ov_go("screen", "prisma")),
      row("Screening decisions", "Download CSV", "document.getElementById('scr_csv').click()"),
      row("Study characteristics table", "Open table", ov_go("collect")),
      row("Whole project", "Download the project file", "document.getElementById('scr_save').click()"))
  })
}
