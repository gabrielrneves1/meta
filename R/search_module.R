# Step 2, Search strategy: the concept blocks (drawn by www/search.js), the string of each database with its translation table,
# the searches the app can run (PubMed, OpenAlex, Europe PMC), the import of the others, and the runs that record what was done.
# A version used in a run is never edited again: a change makes the next version.

srch_ui <- function() {
  tab <- function(id, lab) tags$button(type = "button", role = "tab", class = "sr-tab", `data-srtab` = id, lab)
  div(class = "sr-page",
    uiOutput("sr_head"),
    div(class = "sr-tabs", role = "tablist", `aria-label` = "Search strategy", tab("build", "1. Blocks"), tab("dbs", "2. Databases"), tab("sent", "3. Sentinel articles"), tab("log", "4. Search log")),
    div(class = "sr-pane", `data-srpane` = "build",
      div(class = "sr-build-grid",
        div(id = "sr_root", class = "sr-root", div(class = "pr-loading", "Opening the strategy…")),
        tags$aside(class = "sr-side", div(class = "sr-card", tags$strong("PubMed string"), div(id = "sr_preview", class = "sr-str"), div(id = "sr_counts", class = "sr-counts")),
          div(class = "sr-card", tags$strong("Checks"), div(id = "sr_checks", class = "sr-checks")),
          div(class = "sr-card", id = "sr_assoc_card", tags$strong("Associated MeSH headings"), div(id = "sr_assoc", class = "sr-assoc"))))),
    div(class = "sr-pane", `data-srpane` = "dbs", uiOutput("sr_dbs")),
    div(class = "sr-pane", `data-srpane` = "sent", uiOutput("sr_sent")),
    div(class = "sr-pane", `data-srpane` = "log", uiOutput("sr_log")),
    div(class = "imp-hidden", fileInput("sr_file", NULL, accept = c(".ris", ".nbib", ".bib", ".csv", ".tsv", ".txt", ".enw")),
      downloadButton("sr_dl_xlsx", "Search log (Excel)"), downloadButton("sr_dl_docx", "Search appendix (.docx)"), downloadButton("sr_dl_txt", "Strings (.txt)"), downloadButton("sr_dl_one", "String (.txt)")))
}

srch_server <- function(input, output, session, ctx, add_records, dedup_run) {
  S <- ctx$S; ai <- ctx$ai
  who <- function() { u <- tryCatch(ctx$user()$name, error = function(e) NULL); if (length(u) == 1 && nzchar(u %||% "")) u else ctx$me() }
  R <- reactive(sr_parse(S$srch))
  save <- function(s) S$srch <- sr_json(s)
  ver <- reactiveVal(0L)
  proto_it <- reactive(pr_cur(pr_parse(S$proto)))
  lim_live <- reactive(sr_limits_from_proto(proto_it()))
  # a version used in a run keeps the limits it was run with
  lim_of <- function(v) if (!is.null(v$limits)) v$limits else isolate(lim_live())
  dbs_shown <- reactive({ s <- R(); d <- as.character(unlist(proto_it()$f$s_dbs)); d <- intersect(c(d, vapply(s$runs, `[[`, "", "db"), unlist(s$extra_dbs)), SR_DB_IDS); if (!length(d)) SR_DEFAULT_DBS else SR_DB_IDS[SR_DB_IDS %in% d] })
  mesh_cache <- new.env()
  pending <- reactiveVal(NULL)   # a count found in a database, waiting for the person to import it
  busy <- reactiveVal(""); err <- reactiveVal("")

  # the whole strategy, built from the PICOT: every concept with its MeSH heading, entry terms, acronyms, truncations and the
  # synonyms confirmed in Screening; then the headings most used in the records it finds, offered as associations
  build <- function(s, freq = TRUE) {
    v <- s$versions[[s$cur]]
    r <- withProgress(message = "Building the strategy from the PICOT", value = 0, {
      b <- sr_autobuild(isolate(S$q), progress = function(f) setProgress(0.75 * f, detail = "Looking up MeSH headings and synonyms"))
      v$blocks <- b$blocks; v$at <- sr_now(); v$by <- who(); v$edits <- list()
      a <- if (freq) { setProgress(0.85, detail = "Finding the headings of the records it finds"); tryCatch(sr_mesh_frequency(v), error = function(e) list()) } else list()
      an <- sr_anchor_assoc(v, a); notes <- b$notes
      if (length(an$added)) notes <- c(notes, sprintf("Added from the MeSH headings most used in the records found, because they name a concept of a block: %s.", paste(an$added, collapse = "; ")))
      list(v = an$v, notes = notes, assoc = an$assoc) })
    s$versions[[s$cur]] <- r$v; s$build_notes <- as.list(r$notes); s$assoc <- r$assoc; s
  }
  seed <- function(s) {
    v <- s$versions[[s$cur]]; if (sr_has_terms(v) || sr_locked(s, v$v) || length(s$versions) > 1) return(s)
    if (!any(nzchar(trimws(unlist(S$q[c("p", "i")]))))) return(s)
    build(s)
  }
  view <- function(s = isolate(R())) {
    v <- s$versions[[s$cur]]; b <- sr_build(v, "pubmed", lim_of(v)); str <- sr_string(v, "pubmed", lim_of(v))
    list(segs = b$segs, str = str, edited = !is.null(v$edits$pubmed) && nzchar(v$edits$pubmed$text %||% ""), checks = sr_checks(v, "pubmed", str),
         counts = lapply(SR_BLOCKS, function(x) list(b = x$id, label = x$label, n = length(Filter(sr_term_ok, v$blocks[[x$id]]$terms)))))
  }
  send_load <- function(build_now = TRUE) {
    s <- isolate(R()); if (build_now && !sr_has_terms(s$versions[[s$cur]]) && !length(s$runs)) { s <- seed(s); if (sr_has_terms(s$versions[[s$cur]])) save(s) }
    v <- s$versions[[s$cur]]
    session$sendCustomMessage("sr_load", list(blocks = SR_BLOCKS, fields = as.list(SR_FIELDS), kinds = as.list(SR_KINDS), v = v, locked = sr_locked(s, v$v), latest = s$cur == length(s$versions),
      notes = s$build_notes %||% list(), assoc = s$assoc %||% list(),
      sug = s$sug %||% list(), view = view(s), ai = !is.null(ai) && isTRUE(isolate(ai$ready()))))
  }
  # the strategy is built from the PICOT only when the person opens this step, never when another review is opened while it is on screen
  observeEvent(input$mode, { if (identical(input$mode, "search")) send_load() })
  observeEvent(list(S$project_id, ver()), { if (identical(isolate(input$mode), "search")) send_load(build_now = FALSE) }, ignoreInit = TRUE)

  # ---- the person edits the blocks (only the working version, never a used one)
  observeEvent(input$sr_set, {
    s <- R(); v <- s$versions[[s$cur]]
    if (sr_locked(s, v$v) || s$cur != length(s$versions)) { showNotification(sprintf("v%d was used in a search and cannot change. Press \"Edit as a new version\".", v$v), type = "warning"); ver(ver() + 1L); return() }
    x <- input$sr_set
    norm <- function(ts) lapply(ts %||% list(), function(t) sr_term(as.character(t$text %||% ""), as.character(t$kind %||% "free"), as.character(t$field %||% "tiab"), as.character(unlist(t$syn)), as.character(t$mesh %||% ""), as.character(t$emtree %||% ""), as.character(t$decs %||% "")))
    for (b in SR_BLOCKS) v$blocks[[b$id]]$terms <- norm(x$blocks[[b$id]]$terms)
    v$not <- norm(x$not); v$at <- sr_now(); v$by <- who()
    s$versions[[s$cur]] <- v; save(s)
    session$sendCustomMessage("sr_view", view(s))
    # a heading is only suggested: the person confirms it next to the term
    for (b in c(SR_BLOCKS, list(list(id = "not")))) { ts <- if (b$id == "not") v$not else v$blocks[[b$id]]$terms
      for (j in seq_along(ts)) { t <- ts[[j]]; w <- trimws(t$text); if (nchar(w) < 4 || nzchar(t$mesh %||% "")) next
        k <- tolower(w); if (exists(k, envir = mesh_cache, inherits = FALSE)) m <- get(k, envir = mesh_cache) else { m <- tryCatch(sr_mesh_lookup(w), error = function(e) NULL); assign(k, m, envir = mesh_cache) }
        if (!is.null(m) && nzchar(m$heading %||% "")) session$sendCustomMessage("sr_mesh", list(b = b$id, j = j, text = w, heading = m$heading, terms = as.list(utils::head(m$terms, 8)))) } }
  })
  do_build <- function() { s <- R(); v <- s$versions[[s$cur]]; if (sr_locked(s, v$v) || s$cur != length(s$versions)) return(); removeModal(); s <- build(s); save(s); ver(ver() + 1L) }
  observeEvent(input$sr_build, {
    s <- R(); v <- s$versions[[s$cur]]; if (sr_locked(s, v$v) || s$cur != length(s$versions)) return()
    if (!any(nzchar(trimws(unlist(S$q[c("p", "i")]))))) { showNotification("Fill in the population and the intervention of the PICOT first (Protocol, section 2).", type = "warning", duration = 8); return() }
    if (!sr_has_terms(v)) return(do_build())
    showModal(modalDialog(title = sprintf("Build v%d again from the PICOT?", v$v), easyClose = TRUE,
      p("The terms of the blocks are replaced by a full strategy built from the PICOT. The NOT block and the earlier versions stay as they are."),
      footer = tagList(modalButton("Cancel"), tags$button(type = "button", class = "btn btn-primary", onclick = "Shiny.setInputValue('sr_build_go', Math.random(), {priority:'event'})", "Build it again"))))
  })
  observeEvent(input$sr_build_go, do_build())
  observeEvent(input$sr_freq, {
    s <- R(); v <- s$versions[[s$cur]]
    a <- withProgress(message = "Reading the records this strategy finds", value = 0.3, tryCatch(sr_mesh_frequency(v), error = function(e) { showNotification(conditionMessage(e), type = "error"); NULL }))
    if (is.null(a)) return(); s$assoc <- a; save(s); ver(ver() + 1L)
    if (!length(a)) showNotification("No heading is used often enough in these records to suggest.", duration = 6)
  })
  observeEvent(input$sr_assoc_drop, { s <- R(); h <- as.character(input$sr_assoc_drop$h %||% ""); s$assoc <- Filter(function(z) !identical(z$heading, h), s$assoc %||% list()); save(s) })
  observeEvent(input$sr_newver, { s <- R(); s <- sr_new_version(s, who()); save(s); ver(ver() + 1L)
    showNotification(sprintf("v%d made from v%d. The earlier version stays as it was used.", s$versions[[s$cur]]$v, s$versions[[s$cur - 1L]]$v), duration = 6) })
  observeEvent(input$sr_pickver, { s <- R(); j <- match(as.integer(input$sr_pickver), vapply(s$versions, function(x) as.integer(x$v), 1L)); if (!is.na(j)) { s$cur <- j; save(s); ver(ver() + 1L) } })

  output$sr_head <- renderUI({
    s <- R(); v <- s$versions[[s$cur]]; lk <- sr_locked(s, v$v); latest <- s$cur == length(s$versions); ready <- !is.null(ai) && isTRUE(ai$ready())
    runs_v <- Filter(function(r) identical(as.integer(r$v), as.integer(v$v)), s$runs)
    div(class = "sr-head",
      div(class = "sr-vers", span(class = "sr-k", "VERSION"),
        lapply(s$versions, function(x) { l <- sr_locked(s, x$v); tags$button(type = "button", class = paste("sr-v", if (identical(x$v, v$v)) "on", if (l) "lk"), title = if (l) "Used in a search: it can be read, not changed" else "The working version",
          onclick = sprintf("Shiny.setInputValue('sr_pickver', %d, {priority:'event'})", as.integer(x$v)), sprintf("v%d", as.integer(x$v)), if (l) HTML(' <svg width="11" height="11" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="2.4" aria-hidden="true"><rect x="5" y="11" width="14" height="10" rx="2"/><path d="M8 11V7a4 4 0 0 1 8 0v4"/></svg>')) })),
      div(class = "sr-vstate",
        if (lk) tagList(tags$b(sprintf("v%d is locked.", v$v)), span(sprintf(" It was used in %d %s, so it stays exactly as it was run.", length(runs_v), if (length(runs_v) == 1) "search" else "searches")),
          if (latest) tags$button(type = "button", class = "sq-next sr-mini", onclick = "Shiny.setInputValue('sr_newver', Math.random(), {priority:'event'})", sprintf("Edit as a new version (v%d)", length(s$versions) + 1L)) else span(class = "sr-note", " To change it, open the latest version."))
        else if (!latest) span("An earlier draft.") else tagList(tags$b(sprintf("v%d, working version.", v$v)), span(sprintf(" Last change on %s%s.", sr_day(v$at), if (nzchar(v$by %||% "")) paste(" by", v$by) else "")))),
      div(class = "sr-head-r",
        if (!lk && latest) tags$button(type = "button", class = "sq-next sr-mini", title = "Builds every block from your PICOT: MeSH headings and their entry terms, acronyms, truncated forms and the synonyms confirmed in Screening, then lists the MeSH headings most used in the records it finds.",
          onclick = "Shiny.setInputValue('sr_build', Math.random(), {priority:'event'})", if (sr_has_terms(v)) "Build the full strategy again" else "Build the full strategy"),
        if (!lk && latest && sr_has_terms(v)) tags$button(type = "button", class = "sq-ghost", title = "Reads the 200 most relevant PubMed records of this version and lists the MeSH headings they use most that are not in the strategy yet.",
          onclick = "Shiny.setInputValue('sr_freq', Math.random(), {priority:'event'})", "Find associated headings"),
        if (!lk && latest) tags$button(type = "button", class = "sq-ghost ai-look", disabled = if (nzchar(busy())) NA else NULL,
          title = if (ready) "The AI suggests terms, synonyms and MeSH headings for each block, from your title and PICOT. Each one waits for you to accept, edit or discard it." else if (is.null(ai)) "The AI is not available." else ai$reason(),
          onclick = if (ready) "Shiny.setInputValue('sr_ai', Math.random(), {priority:'event'})" else "document.getElementById('ai_open') && document.getElementById('ai_open').click()",
          if (identical(busy(), "ai")) tagList(span(class = "pm-spin", `aria-hidden` = "true"), "Suggesting…") else "Suggest terms")),
      if (nzchar(err())) div(class = "notice warn", err()))
  })

  # ---- the databases: one card each
  str_of <- function(v, db) sr_string(v, db, lim_of(v))
  output$sr_dbs <- renderUI({
    s <- R(); v <- s$versions[[s$cur]]; lk <- sr_locked(s, v$v); latest <- s$cur == length(s$versions); pd <- pending()
    if (!sr_has_terms(v)) return(div(class = "sr-empty", tags$b("No terms yet."), " Fill in the blocks first: each database gets its string from the same blocks."))
    others <- setdiff(SR_DB_IDS, dbs_shown())
    tagList(
      div(class = "sr-intro", "Each string is written from the same blocks, in the syntax of the database. The databases come from section 7 of the Protocol.",
        if (length(others)) tags$select(class = "sr-adddb", onchange = "if(this.value){Shiny.setInputValue('sr_adddb', this.value, {priority:'event'}); this.value='';}", tags$option(value = "", "+ Add a database"), lapply(others, function(d) tags$option(value = d, SR_DBS[[d]]$name)))),
      lapply(dbs_shown(), function(db) {
        D <- SR_DBS[[db]]; b <- sr_build(v, db, lim_of(v)); ed <- v$edits[[db]]; edited <- !is.null(ed) && nzchar(ed$text %||% ""); str <- if (edited) ed$text else b$str
        ck <- Filter(function(z) !grepl("block is empty|empty term|more than once|no heading confirmed|NOT removes", z$msg), sr_checks(v, db, str))
        runs <- Filter(function(r) identical(r$db, db), s$runs)
        enc <- utils::URLencode(if (identical(db, "openalex")) str else str, reserved = TRUE); link <- if (grepl("%s", D$url, fixed = TRUE)) sprintf(D$url, enc) else D$url
        tr <- sr_translation(v, db)
        div(class = "sr-db", id = paste0("srdb_", db),
          div(class = "sr-db-h", tags$h3(D$name), span(class = "sr-plat", D$platform, if (nzchar(D$vocab)) paste0(" · ", D$vocab) else " · no thesaurus"),
            span(class = paste("sr-how", if (D$run) "run"), if (D$run) "Runs in Ponderis" else "String + import of the results file")),
          if (length(runs)) div(class = "sr-badges", lapply(rev(runs), function(r) span(class = paste("sr-badge", r$status), title = r$query, sr_run_label(r)))),
          if (edited) div(class = "sr-edited", tags$b("Edited by hand"), sprintf(" on %s by %s. The blocks no longer write this string.", sr_day(ed$at), ed$by %||% ""), if (!lk && latest) tags$button(type = "button", class = "sr-lnk", onclick = sprintf("Shiny.setInputValue('sr_reset', {db:'%s', r:Math.random()}, {priority:'event'})", db), "Go back to the generated string")),
          div(class = "sr-str sr-str-db", if (edited) str else tagList(lapply(seq_along(b$segs), function(i) { z <- b$segs[[i]]; tagList(if (i > 1) span(class = "sr-op", if (z$b == "not") " NOT " else if (z$b == "lim" && startsWith(z$t, "NOT ")) " " else " AND "), span(class = paste0("sr-seg b-", z$b), z$t)) }))),
          if (!lk && latest) tags$details(class = "sr-editbox", tags$summary(if (edited) "Edit the string" else "Edit by hand"),
            tags$textarea(class = "sr-ta", rows = 5, `data-db` = db, str), div(class = "sr-row", tags$button(type = "button", class = "sq-ghost", onclick = sprintf("Shiny.setInputValue('sr_edit', {db:'%s', v: this.closest('details').querySelector('textarea').value, r:Math.random()}, {priority:'event'})", db), "Keep this string"),
              span(class = "sr-note", "Only this database changes. The other strings and the blocks stay as they are."))),
          if (identical(db, "openalex") && nzchar(sr_openalex_filter(lim_of(v)))) div(class = "sr-note", "Filters sent with it: ", tags$code(sr_openalex_filter(lim_of(v)))),
          if (length(b$notes)) div(class = "sr-notes", lapply(b$notes, function(n) div(n))),
          if (length(ck)) div(class = "sr-checks", lapply(ck, function(z) div(class = paste("sr-ck", z$level), z$msg))),
          div(class = "sr-row",
            tags$button(type = "button", class = "sq-ghost", onclick = sprintf("srCopy(%s, this)", jsonlite::toJSON(str, auto_unbox = TRUE)), "Copy string"),
            tags$a(class = "sq-ghost", href = link, target = "_blank", rel = "noopener", title = if (grepl("%s", D$url, fixed = TRUE)) "Opens the database with this search" else "Opens the advanced search page of the database: paste the string there", sprintf("Open %s ↗", D$name)),
            tags$button(type = "button", class = "sq-ghost", onclick = sprintf("Shiny.setInputValue('sr_one', '%s', {priority:'event'}); setTimeout(function(){document.getElementById('sr_dl_one').click()}, 300)", db), "Download (.txt)"),
            if (length(tr)) tags$details(class = "sr-tr", tags$summary(sprintf("Translation table (%d %s)", length(tr), if (length(tr) == 1) "term" else "terms")),
              tags$table(class = "sr-trt", tags$thead(tags$tr(tags$th("Block"), tags$th("Term"), tags$th("PubMed"), tags$th(D$name), tags$th("What changed"))),
                tags$tbody(lapply(tr, function(z) tags$tr(tags$td(z$block), tags$td(z$term), tags$td(tags$code(z$pubmed)), tags$td(tags$code(z$here)), tags$td(z$note))))))),
          if (!is.null(ed) && length(ed$hist)) tags$details(class = "sr-tr", tags$summary(sprintf("Edit history (%d)", length(ed$hist))), lapply(rev(ed$hist), function(h) div(class = "sr-hist", tags$small(sprintf("%s · %s", sr_day(h$at), h$by %||% "")), tags$code(h$text)))),
          div(class = "sr-run",
            if (!is.null(pd) && identical(pd$db, db)) div(class = "sr-pend",
              tags$b(sprintf("%s found %s records.", D$name, sr_n(pd$n))), if (nzchar(pd$translation %||% "")) div(class = "sr-note", "PubMed read the string as: ", tags$code(pd$translation)),
              if (isTRUE(pd$n > SR_CAP)) div(class = "sr-ck warn", sprintf("The API gives at most the first %s records of a search, so %s records would not be imported. Narrow the search (for example, by years) and run it in parts, or export from the database and import the file.", sr_n(SR_CAP), sr_n(pd$n - SR_CAP))),
              div(class = "sr-row", if (isTRUE(pd$n > 0)) tags$button(type = "button", class = "sq-next", onclick = sprintf("this.disabled=true;Shiny.setInputValue('sr_import', {db:'%s', r:Math.random()}, {priority:'event'})", db), sprintf("Import %s records into Screening", sr_n(min(pd$n, SR_CAP)))),
                tags$button(type = "button", class = "sr-lnk", onclick = "Shiny.setInputValue('sr_cancel', Math.random(), {priority:'event'})", "Cancel")),
              div(class = "sr-note", sprintf("Importing marks v%d as used: it is locked, and the run is recorded with the date, the string and the numbers.", v$v)))
            else if (D$run) tags$button(type = "button", class = "sq-next", disabled = if (nzchar(busy())) NA else NULL, onclick = sprintf("Shiny.setInputValue('sr_count', {db:'%s', r:Math.random()}, {priority:'event'})", db),
              if (identical(busy(), db)) tagList(span(class = "pm-spin", `aria-hidden` = "true"), "Searching…") else sprintf("Run in %s", D$name)),
            if (!D$run) tagList(tags$button(type = "button", class = "sq-next", onclick = sprintf("Shiny.setInputValue('sr_file_db', '%s', {priority:'event'}); document.querySelector('#sr_file').value=''; document.getElementById('sr_file').click()", db), "Import the results file"),
              span(class = "sr-note", sprintf("Run the string in %s, export the results (RIS, PubMed, BibTeX, EndNote or CSV) and import the file here.", D$name))),
            tags$button(type = "button", class = "sr-lnk", onclick = sprintf("Shiny.setInputValue('sr_mark', {db:'%s', r:Math.random()}, {priority:'event'})", db), "Mark as used without importing")))
      }))
  })
  observeEvent(input$sr_adddb, { s <- R(); s$extra_dbs <- as.list(unique(c(unlist(s$extra_dbs), input$sr_adddb))); save(s) })
  observeEvent(input$sr_edit, { x <- input$sr_edit; s <- R(); v <- s$versions[[s$cur]]; if (sr_locked(s, v$v)) return(); db <- x$db; txt <- trimws(as.character(x$v %||% ""))
    gen <- sr_build(v, db, lim_of(v))$str; old <- v$edits[[db]] %||% list(text = "", hist = list())
    if (identical(txt, gen) || !nzchar(txt)) txt <- ""
    if (identical(txt, old$text %||% "")) return()
    h <- old$hist %||% list(); h[[length(h) + 1]] <- list(text = if (nzchar(old$text %||% "")) old$text else gen, at = sr_now(), by = who())
    v$edits[[db]] <- list(text = txt, at = sr_now(), by = who(), hist = h); s$versions[[s$cur]] <- v; save(s)
    if (identical(db, "pubmed")) session$sendCustomMessage("sr_view", view(s)) })
  observeEvent(input$sr_reset, { x <- input$sr_reset; s <- R(); v <- s$versions[[s$cur]]; if (sr_locked(s, v$v)) return(); old <- v$edits[[x$db]]; if (is.null(old)) return()
    h <- old$hist %||% list(); h[[length(h) + 1]] <- list(text = old$text, at = sr_now(), by = who()); v$edits[[x$db]] <- list(text = "", at = sr_now(), by = who(), hist = h); s$versions[[s$cur]] <- v; save(s)
    if (identical(x$db, "pubmed")) session$sendCustomMessage("sr_view", view(s)) })

  # ---- running: first the count, then the import (the person sees the number before anything enters Screening)
  observeEvent(input$sr_count, {
    db <- input$sr_count$db; s <- R(); v <- s$versions[[s$cur]]; str <- str_of(v, db); err("")
    bad <- Filter(function(z) z$level == "err", sr_checks(v, db, str)); if (length(bad)) { showNotification(bad[[1]]$msg, type = "error", duration = 8); return() }
    busy(db)
    session$onFlushed(function() isolate({
      r <- tryCatch(switch(db, pubmed = sr_pubmed_count(str), openalex = sr_openalex(str, sr_openalex_filter(lim_of(v)), count_only = TRUE), europepmc = sr_europepmc(str, count_only = TRUE)), error = function(e) list(error = conditionMessage(e)))
      busy("")
      if (!is.null(r$error) || is.null(r$n) || is.na(r$n)) { err(sprintf("%s: %s", SR_DBS[[db]]$name, r$error %||% "the search could not be run. Check the string.")); return() }
      pending(list(db = db, n = r$n, translation = r$translation %||% "", str = str, v = v$v))
    }), once = TRUE)
  })
  observeEvent(input$sr_cancel, pending(NULL))
  record_run <- function(db, status, hits, imported, file = "", source = "", query = NULL) {
    s <- R(); v <- s$versions[[s$cur]]; lim <- lim_of(v)
    if (is.null(v$limits)) { v$limits <- lim; s$versions[[s$cur]] <- v }   # the limits are frozen with the version
    lp <- sr_limit_parts(lim, db); filt <- paste(c(if (identical(db, "openalex")) sr_openalex_filter(lim), lp$str, lp$notes), collapse = "; "); filt <- sub("^; ", "", filt)
    run <- list(id = paste0("r", format(Sys.time(), "%Y%m%d%H%M%S"), sample(10:99, 1)), v = v$v, db = db, platform = SR_DBS[[db]]$platform, query = query %||% str_of(v, db), filters = filt,
      at = sr_now(), by = who(), hits = if (is.null(hits) || is.na(hits)) NA_integer_ else as.integer(hits), imported = if (is.null(imported) || is.na(imported)) NA_integer_ else as.integer(imported), file = file, status = status, source = source)
    s$runs[[length(s$runs) + 1]] <- run; save(s); ver(ver() + 1L); run
  }
  # the records go to Screening as one database, with the date of the run as its search date and the exact string as its search
  to_screening <- function(d, db, file, query) {
    nm <- SR_DBS[[db]]$name; nm <- as.character(add_records(d, nm, "Database", file))
    S$sdates[[nm]] <- format(Sys.Date(), "%Y-%m-%d")
    m <- S$smeta[[nm]] %||% list(at = "", str = ""); m$str <- query; S$smeta[[nm]] <- m
    dedup_run(); nm
  }
  observeEvent(input$sr_import, {
    pd <- pending(); db <- input$sr_import$db; if (is.null(pd) || !identical(pd$db, db)) return()
    s <- R(); v <- s$versions[[s$cur]]; if (!identical(as.integer(v$v), as.integer(pd$v)) || !identical(str_of(v, db), pd$str)) { pending(NULL); showNotification("The string changed after the count. Run it again.", type = "warning"); return() }
    n <- min(pd$n, SR_CAP); err("")
    d <- withProgress(message = sprintf("Importing from %s", SR_DBS[[db]]$name), value = 0, tryCatch(switch(db,
      pubmed = { setProgress(0.05, detail = "Finding the records"); ids <- sr_pubmed_ids(pd$str, n); sr_pubmed_fetch(ids, function(f) setProgress(0.1 + 0.85 * f, detail = "Reading the records")) },
      openalex = sr_openalex(pd$str, sr_openalex_filter(lim_of(v)), cap = n, progress = function(f) setProgress(f))$records,
      europepmc = sr_europepmc(pd$str, cap = n, progress = function(f) setProgress(f))$records), error = function(e) structure(list(), msg = conditionMessage(e))))
    pending(NULL)
    if (!is.data.frame(d)) { err(sprintf("%s: %s Nothing was imported and v%d is still open.", SR_DBS[[db]]$name, attr(d, "msg") %||% "the import stopped.", v$v)); return() }
    fl <- sprintf("%s search v%d, run in Ponderis on %s", SR_DBS[[db]]$name, v$v, sr_day(sr_now()))
    nm <- if (nrow(d)) to_screening(d, db, fl, pd$str) else ""
    r <- record_run(db, "app", pd$n, nrow(d), file = fl, source = nm, query = pd$str)
    showNotification(paste0(sr_run_label(r), ". ", if (nrow(d)) "The records are in Screening, with the duplicates found." else "No records to import."), duration = 10)
  })
  # a file exported from a database that the app cannot search
  file_db <- reactiveVal("")
  observeEvent(input$sr_file_db, file_db(input$sr_file_db))
  file_rows <- reactiveVal(NULL)
  observeEvent(input$sr_file, {
    f <- input$sr_file; db <- file_db(); req(f, nzchar(db))
    d <- tryCatch(scr_read_file(f$datapath, f$name), error = function(e) { showNotification(conditionMessage(e), type = "error", duration = 10); NULL }); if (is.null(d)) return()
    file_rows(list(d = d, name = f$name, db = db))
    showModal(modalDialog(title = sprintf("Import the results of %s", SR_DBS[[db]]$name), easyClose = TRUE,
      p(sprintf("%s has %s records.", f$name, sr_n(nrow(d)))),
      numericInput("sr_file_hits", sprintf("Number of results %s showed for the search (optional)", SR_DBS[[db]]$name), value = NA, min = 0, width = "100%"),
      div(class = "sr-note", "Type it as the database showed it. Left empty, the log says it was not reported: Ponderis never guesses it."),
      footer = tagList(modalButton("Cancel"), actionButton("sr_file_go", "Import and mark as used", class = "btn-primary"))))
  })
  observeEvent(input$sr_file_go, {
    x <- file_rows(); req(x); removeModal(); s <- R(); v <- s$versions[[s$cur]]
    hits <- suppressWarnings(as.integer(input$sr_file_hits)); if (length(hits) != 1 || is.na(hits)) hits <- NA_integer_   # not typed: recorded as not reported, never taken from the file
    q <- str_of(v, x$db); nm <- to_screening(x$d, x$db, x$name, q)
    r <- record_run(x$db, "imported", hits, nrow(x$d), file = x$name, source = nm, query = q); file_rows(NULL)
    showNotification(paste0(sr_run_label(r), ". The records are in Screening."), duration = 10)
  })
  observeEvent(input$sr_mark, {
    db <- input$sr_mark$db
    showModal(modalDialog(title = sprintf("Mark the %s string as used", SR_DBS[[db]]$name), easyClose = TRUE,
      p("The run is recorded with today's date and the exact string, as a string only: no records are imported and no number of results is recorded. The version is locked."),
      footer = tagList(modalButton("Cancel"), tags$button(type = "button", class = "btn btn-primary", onclick = sprintf("Shiny.setInputValue('sr_mark_go', {db:'%s', r:Math.random()}, {priority:'event'})", db), "Mark as used"))))
  })
  observeEvent(input$sr_mark_go, { removeModal(); r <- record_run(input$sr_mark_go$db, "string", NA, NA); showNotification(sr_run_label(r), duration = 8) })

  # ---- the suggestions of the AI for the blocks (each term waits for Accept, Edit or Discard)
  observeEvent(input$sr_ai, {
    if (nzchar(busy()) || is.null(ai) || !isTRUE(ai$ready())) return()
    busy("ai"); err(""); q <- S$q; it <- proto_it(); key <- ai$key(); model <- ai$model()
    session$onFlushed(function() isolate({
      term <- list(type = "object", additionalProperties = FALSE, required = list("text", "syn", "mesh", "field"), properties = list(text = list(type = "string"), syn = list(type = "array", items = list(type = "string")), mesh = list(type = "string"), field = list(type = "string", enum = list("tiab", "ti", "all"))))
      arr <- list(type = "array", items = term); ids <- vapply(SR_BLOCKS, `[[`, "", "id")
      sch <- list(type = "object", additionalProperties = FALSE, required = as.list(ids), properties = stats::setNames(rep(list(arr), length(ids)), ids))
      sys <- paste0("You help an information specialist build the search strategy of a systematic review, one block per concept. ",
        "For each block give the main terms, each with its synonyms, spelling variants and abbreviations (use * truncation where it helps), the field (tiab for most) and the exact MeSH heading when one exists (empty if you are not sure). ",
        "Never add a broader or narrower concept, another intervention or an outcome the reviewer did not ask for. Leave the comparator and outcome blocks empty unless the reviewer asked for them; ",
        "for the study design block suggest the words of the Cochrane highly sensitive search strategy for randomized trials only if the reviewer includes only randomized trials. Return only JSON that follows the schema.")
      usr <- paste0("Title: ", pr_txt(it$f$title_work), "\nPopulation: ", q$p %||% "", "\nIntervention or exposure: ", q$i %||% "", "\nComparator: ", q$c %||% "", "\nOutcomes: ", q$o %||% "", "\nTypes of study: ", q$t %||% "", "\n\nSuggest the blocks.")
      r <- tryCatch(ai_call(key, model, sys, list(ai_text_block(usr)), sch, max_tokens = 6000, effort = "medium"), error = function(e) list(ok = FALSE, message = conditionMessage(e)))
      busy(""); if (!is.null(r$usage)) ai$record_usage(r$usage, model)
      if (!isTRUE(r$ok)) { err(as.character(r$message %||% "The AI could not suggest terms. Try again.")); return() }
      s <- R(); sg <- list(); n <- 0L
      for (b in ids) { L <- lapply(r$data[[b]] %||% list(), function(t) list(text = trimws(as.character(t$text %||% "")), syn = as.list(trimws(as.character(unlist(t$syn)))), mesh = trimws(as.character(t$mesh %||% "")), field = as.character(t$field %||% "tiab")))
        L <- Filter(function(t) nzchar(t$text), L); if (length(L)) { sg[[b]] <- L; n <- n + length(L) } }
      s$sug <- sg; save(s); ver(ver() + 1L)
      showNotification(sprintf("%d terms suggested, shown in each block. Nothing is added until you accept it. A MeSH heading from the AI still needs your check.", n), duration = 8)
    }), once = TRUE)
  })
  observeEvent(input$sr_sug_drop, { x <- input$sr_sug_drop; s <- R(); L <- s$sug[[x$b]] %||% list(); j <- as.integer(x$j); if (!is.na(j) && j >= 1 && j <= length(L)) L[[j]] <- NULL; s$sug[[x$b]] <- if (length(L)) L else NULL; if (!length(s$sug)) s$sug <- list(); save(s) })

  # ---- sentinel articles: studies that must be found; tested in PubMed against the working version
  output$sr_sent <- renderUI({
    s <- R(); v <- s$versions[[s$cur]]; res <- s$sent_res; n <- length(s$sentinels)
    stl <- function(id) { if (is.null(res)) return(NULL); for (z in res$rows) if (identical(z$id, id)) return(z); NULL }
    tagList(
      div(class = "sr-intro", tags$b("Sentinel articles"), " are 3 to 5 studies you already know must be included. If the PubMed string finds all of them, that is evidence that it is sensitive enough. Without this test, Ponderis does not call a search sensitive."),
      div(class = "sr-sent-add",
        textInput("sr_s_title", "Title or short name", width = "100%", placeholder = "Smith 2019, exercise therapy for chronic low back pain"),
        textInput("sr_s_pmid", "PMID", width = "100%", placeholder = "31234567"), textInput("sr_s_doi", "DOI", width = "100%", placeholder = "10.1001/jama.2019.1234"),
        tags$button(type = "button", class = "sq-ghost", onclick = "Shiny.setInputValue('sr_s_add', Math.random(), {priority:'event'})", "Add")),
      if (n) div(class = "sr-sent-list", lapply(s$sentinels, function(z) { r <- stl(z$id)
        div(class = paste("sr-sent", if (!is.null(r)) r$status),
          span(class = "st", if (is.null(r)) "Not tested" else switch(r$status, found = "✓ Found", missing = "✗ Missed", "? Not in PubMed")),
          div(class = "t", tags$b(if (nzchar(z$title %||% "")) z$title else if (nzchar(z$pmid %||% "")) paste("PMID", z$pmid) else z$doi), tags$small(paste(c(if (nzchar(z$pmid %||% "")) paste("PMID", z$pmid), if (nzchar(z$doi %||% "")) z$doi), collapse = " · ")),
            if (!is.null(r) && nzchar(r$msg %||% "")) div(class = "sr-note", r$msg)),
          tags$button(type = "button", class = "x", title = "Remove", onclick = sprintf("Shiny.setInputValue('sr_s_del', '%s', {priority:'event'})", z$id), HTML("&times;"))) })),
      div(class = "sr-row",
        tags$button(type = "button", class = "sq-next", disabled = if (!n || nzchar(busy()) || !sr_has_terms(v)) NA else NULL, onclick = "Shiny.setInputValue('sr_s_test', Math.random(), {priority:'event'})",
          if (identical(busy(), "sent")) tagList(span(class = "pm-spin", `aria-hidden` = "true"), "Testing in PubMed…") else sprintf("Test v%d in PubMed", v$v)),
        if (n > 0 && n < 3) span(class = "sr-note", "Add at least 3 for a meaningful test.")),
      if (!is.null(res)) { nf <- sum(vapply(res$rows, function(z) identical(z$status, "found"), TRUE)); nt <- sum(vapply(res$rows, function(z) z$status %in% c("found", "missing"), TRUE))
        div(class = paste("sr-sent-res", if (nt && nf == nt) "ok" else "warn"), tags$b(sprintf("v%s on %s: %d of %d sentinel articles found in PubMed.", res$v, sr_day(res$at), nf, nt)),
          if (nt && nf < nt) span(" The block named under each missed article is where to add terms.") else if (nt) span(" The PubMed string finds every article you know must be included.")) })
  })
  observeEvent(input$sr_s_add, {
    t <- trimws(input$sr_s_title %||% ""); pm <- gsub("[^0-9]", "", input$sr_s_pmid %||% ""); doi <- trimws(input$sr_s_doi %||% "")
    if (!nzchar(pm) && !nzchar(doi) && nchar(t) < 15) { showNotification("Give a PMID, a DOI or the full title.", type = "warning"); return() }
    s <- R(); s$sentinels[[length(s$sentinels) + 1]] <- list(id = paste0("s", format(Sys.time(), "%H%M%S"), sample(10:99, 1)), title = t, pmid = pm, doi = doi); save(s)
    for (k in c("sr_s_title", "sr_s_pmid", "sr_s_doi")) updateTextInput(session, k, value = "")
  })
  observeEvent(input$sr_s_del, { s <- R(); s$sentinels <- Filter(function(z) !identical(z$id, input$sr_s_del), s$sentinels); save(s) })
  observeEvent(input$sr_s_test, {
    if (nzchar(busy())) return(); busy("sent")
    session$onFlushed(function() isolate({
      s <- R(); v <- s$versions[[s$cur]]
      rows <- tryCatch(sr_sentinel_test(v, s$sentinels, lim_of(v)), error = function(e) { err(conditionMessage(e)); NULL })
      busy(""); if (is.null(rows)) return()
      s <- R(); s$sent_res <- list(at = sr_now(), v = v$v, rows = rows); save(s)
    }), once = TRUE)
  })

  # ---- the log of every run, and the files
  output$sr_log <- renderUI({
    s <- R(); L <- sr_log_df(s)
    tagList(
      div(class = "sr-intro", "Every search marked as used, as it was run: the exact string, the date, the limits and the numbers. A run is never changed; running a database again adds a new line."),
      if (!nrow(L)) div(class = "sr-empty", "No search has been marked as used yet.") else
      tags$table(class = "sr-log", tags$thead(tags$tr(tags$th("Database"), tags$th("Date"), tags$th("Version"), tags$th("Status"), tags$th("Hits"), tags$th("Imported"), tags$th("By"), tags$th("String"))),
        tags$tbody(lapply(rev(s$runs), function(r) tags$tr(tags$td(SR_DBS[[r$db]]$name %||% r$db), tags$td(sprintf("%s %s", sr_day(r$at), substr(r$at, 12, 16))), tags$td(paste0("v", r$v)), tags$td(SR_STATUS[[r$status]]),
          tags$td(class = "n", if (is.na(r$hits %||% NA)) "–" else sr_n(r$hits)), tags$td(class = "n", if (is.na(r$imported %||% NA)) "–" else sr_n(r$imported)), tags$td(r$by %||% ""),
          tags$td(tags$details(tags$summary("Show"), tags$code(r$query), if (nzchar(r$filters %||% "")) div(class = "sr-note", "Limits: ", r$filters), if (nzchar(r$file %||% "")) div(class = "sr-note", "Source: ", r$file))))))),
      div(class = "sr-row",
        tags$button(type = "button", class = "sq-ghost", onclick = "document.getElementById('sr_dl_xlsx').click()", "Search log (Excel)"),
        tags$button(type = "button", class = "sq-ghost", onclick = "document.getElementById('sr_dl_docx').click()", "Appendix of searches (.docx)"),
        tags$button(type = "button", class = "sq-ghost", onclick = "document.getElementById('sr_dl_txt').click()", "All strings (.txt)"),
        if (nrow(L)) tags$button(type = "button", class = "sq-next", onclick = "Shiny.setInputValue('wr_supp_pick', {id:'search', on:true, r:Math.random()}, {priority:'event'}); Shiny.setInputValue('sr_to_write', Math.random(), {priority:'event'})", "Add the search table to the manuscript")))
  })
  observeEvent(input$sr_to_write, showNotification("The table of searches is now a supplement item in Writing, built from the runs marked as used. Methods cites it.", duration = 8))
  fname <- function(what, ext) paste0(what, "-", gsub("[^A-Za-z0-9]+", "-", tolower(substr(S$name, 1, 40))), "-", format(Sys.Date(), "%Y-%m-%d"), ext)
  output$sr_dl_xlsx <- downloadHandler(function() fname("search-log", ".xlsx"), function(file) sr_xlsx(R(), file))
  output$sr_dl_docx <- downloadHandler(function() fname("search-appendix", ".docx"), function(file) sr_docx(R(), file))
  all_txt <- function(s, dbs) { v <- s$versions[[s$cur]]; paste(vapply(dbs, function(db) sprintf("%s (%s), v%d\n%s\n", SR_DBS[[db]]$name, SR_DBS[[db]]$platform, v$v, str_of(v, db)), ""), collapse = "\n") }
  output$sr_dl_txt <- downloadHandler(function() fname("search-strings", ".txt"), function(file) { s <- R()
    used <- if (length(s$runs)) paste0("\n\nSEARCHES AS RUN\n\n", paste(vapply(s$runs, function(r) sprintf("%s, %s, v%s (%s)\n%s\n", SR_DBS[[r$db]]$name, r$at, r$v, SR_STATUS[[r$status]], r$query), ""), collapse = "\n")) else ""
    writeLines(paste0("SEARCH STRINGS, VERSION ", s$versions[[s$cur]]$v, "\n\n", all_txt(s, dbs_shown()), used), file, useBytes = TRUE) })
  output$sr_dl_one <- downloadHandler(function() fname(paste0("search-", input$sr_one %||% "pubmed"), ".txt"), function(file) writeLines(all_txt(R(), input$sr_one %||% "pubmed"), file, useBytes = TRUE))
  for (k in c("sr_dl_xlsx", "sr_dl_docx", "sr_dl_txt", "sr_dl_one")) outputOptions(output, k, suspendWhenHidden = FALSE)
  # the four tabs are shown and hidden in the page itself: their contents are kept current even while hidden, so a tab never opens stale or empty
  for (k in c("sr_dbs", "sr_sent", "sr_log")) outputOptions(output, k, suspendWhenHidden = FALSE)

  list(done = reactive(length(R()$runs) > 0), started = reactive({ s <- R(); length(s$runs) > 0 || length(s$versions) > 1 || sr_has_terms(s$versions[[s$cur]]) }), runs = reactive(R()$runs))
}
