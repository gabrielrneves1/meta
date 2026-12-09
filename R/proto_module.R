# Step 1, Protocol: the form (drawn by www/proto.js from PR_SECTIONS), its saves, the PICOT shared with Screening,
# the copies of the protocol, the .docx and Markdown exports in the fields of PROSPERO, and the drafts the AI may suggest.

proto_ui <- function() {
  div(class = "pr-page",
    uiOutput("proto_bar"),
    div(class = "pr-grid",
      tags$nav(class = "pr-nav", `aria-label` = "Sections of the protocol", id = "proto_nav"),
      div(class = "pr-main", id = "proto_root", div(class = "pr-loading", "Opening the protocol…"))),
    div(class = "imp-hidden", downloadButton("proto_docx", "Protocol (.docx)"), downloadButton("proto_md", "Protocol (Markdown)")))
}

proto_server <- function(input, output, session, ctx) {
  S <- ctx$S; ai <- ctx$ai
  who <- function() { u <- tryCatch(ctx$user()$name, error = function(e) NULL); if (length(u) == 1 && nzchar(u %||% "")) u else ctx$me() }
  P <- reactive(pr_parse(S$proto))
  cur <- reactive(pr_cur(P()))
  save <- function(p) S$proto <- pr_json(p)
  ver <- reactiveVal(0L)   # changes made here (a copy, a draft accepted): the form is drawn again
  busy <- reactiveVal(FALSE); err <- reactiveVal("")
  spec <- pr_spec_json()

  # the registration number of PROSPERO is also the one of Overview and Writing (S$prospero)
  prefill <- function(it) {
    if (!nzchar(pr_txt(it$f$reg_id)) && nzchar(trimws(S$prospero %||% ""))) { it$f$reg_id <- trimws(S$prospero); if (identical(pr_txt(it$f$reg_status), "Not registered")) it$f$reg_status <- "Registered" }
    if (!nzchar(pr_txt(it$f$contact))) it$f$contact <- who()
    if (!nzchar(pr_txt(it$f$title_work)) && !identical(S$name, "Untitled review")) it$f$title_work <- S$name
    it }
  send_load <- function() {
    it <- prefill(isolate(cur()))
    session$sendCustomMessage("proto_load", list(spec = spec, item = it, q = isolate(S$q)[c("p", "i", "c", "o", "t")], items = lapply(isolate(P())$items, function(z) list(id = z$id, name = z$name)), cur = isolate(P())$cur,
      sug = it$sug %||% list(), ai = !is.null(ai) && isTRUE(isolate(ai$ready()))))
  }
  observeEvent(list(input$mode, S$project_id, ver()), { if (identical(input$mode, "protocol")) send_load() })
  # the PICOT typed in Screening shows here too
  observeEvent(S$q, { if (identical(isolate(input$mode), "protocol")) session$sendCustomMessage("proto_picot", isolate(S$q)[c("p", "i", "c", "o", "t")]) }, ignoreInit = TRUE)

  observeEvent(input$proto_set, {
    x <- input$proto_set; k <- as.character(x$k %||% ""); v <- x$v
    if (startsWith(k, "q.")) {   # a PICOT part: it is the PICOT of Screening
      qk <- sub("^q\\.", "", k); if (!qk %in% c("p", "i", "c", "o", "t")) return()
      val <- trimws(as.character(v %||% "")); qq <- S$q; qq[[qk]] <- val; S$q <- qq; updateTextInput(session, paste0("q_", qk), value = val)
    }
    p <- P(); it <- prefill(pr_cur(p))
    if (startsWith(k, "f.")) it$f[[sub("^f\\.", "", k)]] <- v
    else if (startsWith(k, "rows.")) it$rows[[sub("^rows\\.", "", k)]] <- if (is.null(v)) list() else v
    it$at <- sr_now(); it$by <- who()
    save(pr_set_cur(p, it))
    f <- it$f
    if (identical(k, "f.reg_id") || identical(k, "f.reg_where")) if (identical(pr_txt(f$reg_where), "PROSPERO") && nzchar(pr_txt(f$reg_id))) S$prospero <- pr_txt(f$reg_id)
    # the exclusion criteria become reasons to exclude a full text in Screening (added, never taken away)
    if (identical(k, "rows.excl")) { ex <- vapply(pr_rows_ok(it$rows$excl, "what"), function(z) substr(pr_txt(z$what), 1, 80), ""); if (length(ex)) S$reasons <- unique(c(S$reasons, ex)) }
    session$sendCustomMessage("proto_meta", list(at = sr_day(it$at), time = substr(it$at, 12, 16), by = it$by, done = pr_done(it, S$q)))
  })

  output$proto_bar <- renderUI({
    p <- P(); it <- cur(); q <- S$q; done <- pr_done(it, q); ready <- !is.null(ai) && isTRUE(ai$ready())
    div(class = "pr-bar",
      div(class = "pr-bar-l",
        if (length(p$items) > 1) tags$select(class = "pr-pick", `aria-label` = "Protocol", onchange = "Shiny.setInputValue('proto_pick', this.value, {priority:'event'})",
          lapply(p$items, function(z) tags$option(value = z$id, selected = if (identical(z$id, p$cur)) NA else NULL, z$name))),
        span(class = paste("pr-state", if (done) "ok"), if (done) "Ready: question, PICOT and criteria filled in" else "Needs the question, the PICOT (population, intervention, outcome) and one inclusion criterion"),
        span(class = "pr-when", id = "proto_when", if (nzchar(it$at %||% "")) sprintf("Last edited on %s at %s by %s", sr_day(it$at), substr(it$at, 12, 16), it$by %||% "") else "Not edited yet")),
      div(class = "pr-bar-r",
        tags$button(type = "button", class = "sq-ghost ai-look", disabled = if (busy()) NA else NULL, title = if (ready) "The AI drafts the question, the criteria, the outcomes and the methods from your title and PICOT. Each draft is a suggestion: you accept, edit or discard it." else if (is.null(ai)) "The AI is not available." else ai$reason(),
          onclick = if (ready) "Shiny.setInputValue('proto_ai', Math.random(), {priority:'event'})" else "document.getElementById('ai_open') && document.getElementById('ai_open').click()",
          if (busy()) tagList(span(class = "pm-spin", `aria-hidden` = "true"), "Drafting…") else "Suggest drafts"),
        tags$button(type = "button", class = "sq-ghost", onclick = "Shiny.setInputValue('proto_dup', Math.random(), {priority:'event'})", title = "Keep this protocol as it is and work on a copy", "Duplicate"),
        tags$button(type = "button", class = "sq-ghost", onclick = "document.getElementById('proto_md').click()", "Markdown"),
        tags$button(type = "button", class = "sq-ghost", onclick = "document.getElementById('proto_docx').click()", ".docx")),
      if (nzchar(err())) div(class = "notice warn pr-err", err()))
  })

  observeEvent(input$proto_pick, { p <- P(); if (input$proto_pick %in% vapply(p$items, `[[`, "", "id")) { p$cur <- input$proto_pick; save(p); ver(ver() + 1L) } })
  observeEvent(input$proto_dup, {
    p <- P(); it <- prefill(pr_cur(p)); nw <- it; nw$id <- paste0("p", format(Sys.time(), "%H%M%S"), sample(100:999, 1)); nw$name <- sprintf("Copy of %s (%s)", sub(" \\(.*\\)$", "", it$name), sr_day(sr_now())); nw$at <- sr_now(); nw$by <- who()
    p$items[[length(p$items) + 1]] <- nw; p$cur <- nw$id; save(p); ver(ver() + 1L)
    showNotification(sprintf("Copy made: you are now working on \"%s\". The original stays as it was; pick it in the list at the top.", nw$name), duration = 8)
  })
  observeEvent(input$proto_rename, { nm <- trimws(as.character(input$proto_rename$v %||% "")); if (!nzchar(nm)) return(); p <- P(); it <- pr_cur(p); it$name <- substr(nm, 1, 80); save(pr_set_cur(p, it)); ver(ver() + 1L) })

  fname <- function(ext) paste0("protocol-", gsub("[^A-Za-z0-9]+", "-", tolower(substr(S$name, 1, 40))), "-", format(Sys.Date(), "%Y-%m-%d"), ext)
  output$proto_docx <- downloadHandler(function() fname(".docx"), function(file) pr_docx(file, prefill(cur()), S$q, S$name))
  output$proto_md <- downloadHandler(function() fname(".md"), function(file) writeLines(pr_markdown(prefill(cur()), S$q, S$name), file, useBytes = TRUE))
  outputOptions(output, "proto_docx", suspendWhenHidden = FALSE); outputOptions(output, "proto_md", suspendWhenHidden = FALSE)

  # ---- the drafts of the AI: kept as suggestions next to each field, never written into the protocol without a click
  observeEvent(input$proto_sug_drop, { k <- as.character(input$proto_sug_drop$k %||% ""); p <- P(); it <- pr_cur(p); it$sug[[k]] <- NULL; if (!length(it$sug)) it$sug <- list(); save(pr_set_cur(p, it)) })
  observeEvent(input$proto_ai, {
    if (busy() || is.null(ai) || !isTRUE(ai$ready())) return()
    busy(TRUE); err("")
    it <- prefill(cur()); q <- S$q; key <- ai$key(); model <- ai$model()
    session$onFlushed(function() isolate({
      str <- list(type = "string"); rowsch <- function(ks) list(type = "array", items = list(type = "object", additionalProperties = FALSE, required = as.list(ks), properties = stats::setNames(rep(list(str), length(ks)), ks)))
      sch <- list(type = "object", additionalProperties = FALSE, required = list("question", "condition", "incl", "excl", "prim", "sec", "m_screen", "m_extract", "m_rob", "m_synth", "m_sub", "keywords"),
        properties = list(question = str, condition = str, incl = rowsch(c("what", "why")), excl = rowsch(c("what", "why")), prim = rowsch(c("name", "def", "measure", "time")), sec = rowsch(c("name", "def", "measure", "time")),
          m_screen = str, m_extract = str, m_rob = str, m_synth = str, m_sub = str, keywords = str))
      sys <- paste0("You help a reviewer draft the protocol of a systematic review in the fields of the PROSPERO registration form. ",
        "Write in plain English, in the future tense, in the style of a protocol, following the Cochrane Handbook and PRISMA-P. ",
        "Use only what the reviewer gave: never invent a registration number, a date, a funder, a database count or a result. ",
        "Where the reviewer must decide something you do not know, write it in square brackets, for example [two reviewers]. ",
        "Criteria: one per item, each with a short reason. Outcomes: name, a definition, the measure of effect (for example, risk ratio) and the time of follow-up, with [ ] when unknown. Return only JSON that follows the schema.")
      usr <- paste0("Title: ", pr_txt(it$f$title_work), "\nPopulation: ", q$p %||% "", "\nIntervention or exposure: ", q$i %||% "", "\nComparator: ", q$c %||% "", "\nOutcomes: ", q$o %||% "", "\nTypes of study: ", q$t %||% "",
        "\nRisk of bias tools chosen: ", pr_txt(it$f$m_rob_tool), "\nMeta-analysis model chosen: ", pr_txt(it$f$m_model), "\n\nDraft the fields.")
      r <- tryCatch(ai_call(key, model, sys, list(ai_text_block(usr)), sch, max_tokens = 6000, effort = "medium"), error = function(e) list(ok = FALSE, message = conditionMessage(e)))
      busy(FALSE)
      if (!is.null(r$usage)) ai$record_usage(r$usage, model)
      if (!isTRUE(r$ok)) { err(as.character(r$message %||% "The AI could not draft the protocol. Try again.")); return() }
      p <- P(); cu <- pr_cur(p); sg <- list()
      for (k in c("question", "condition", "m_screen", "m_extract", "m_rob", "m_synth", "m_sub", "keywords")) { v <- trimws(as.character(r$data[[k]] %||% "")); if (nzchar(v)) sg[[paste0("f.", k)]] <- v }
      for (k in c("incl", "excl", "prim", "sec")) { v <- r$data[[k]]; if (length(v)) sg[[paste0("rows.", k)]] <- v }
      cu$sug <- sg; save(pr_set_cur(p, cu)); ver(ver() + 1L)
      showNotification(sprintf("%d drafts are shown under their fields. Nothing changes until you accept one.", length(sg)), duration = 8)
    }), once = TRUE)
  })

  # for Overview and the side menu
  list(done = reactive(pr_done(cur(), S$q)), started = reactive(pr_started(cur(), S$q)))
}
