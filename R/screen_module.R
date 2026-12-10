# "Screening" mode: import the records of each database, remove duplicates, screen titles and abstracts with one or two reviewers.
# Everything that happens here is counted, and the counts feed the PRISMA diagram in "Risk of bias".

SCR_REASONS <- c("Wrong population", "Wrong intervention", "Wrong comparator", "Wrong outcome", "Wrong study design", "Not original research", "Not in the languages of the review")
SCR_PAGE <- 40
QFIELDS <- list(
  p = list(label = "Population", help = "who the studies must include", ph = "chronic total occlusion, CTO, coronary artery disease"),
  i = list(label = "Intervention", help = "what is being tested", ph = "percutaneous coronary intervention, PCI"),
  c = list(label = "Comparator", help = "what it is compared with", ph = "coronary artery bypass, CABG, medical therapy"),
  o = list(label = "Outcome", help = "what is measured", ph = "mortality, MACCE, myocardial infarction"),
  t = list(label = "Time or design", help = "follow-up, study types you accept", ph = "randomized, randomised, trial, cohort"),
  x = list(label = "Not in the PICOT", help = "study types or populations to leave out", ph = "case report, review, editorial, animal, pediatric"),
  k = list(label = "Other words to highlight", help = "anything else that helps you decide", ph = "propensity, long-term"))
# The words of one PICOT part that are looked for in the titles and abstracts. A part is often a sentence
# ("Neonates and infants (< 1 year) undergoing aortic surgery"), which never appears as such: it is cut into its key terms
# ("neonate", "infant", "aortic surgery"), acronyms in brackets are kept ("TBP"), and the last word loses a plural s so
# "complications" also finds "complication" and "neonates" finds "neonatal". Words are matched at the start of a word.
Q_STOP <- c("and", "or", "the", "of", "in", "on", "at", "by", "with", "without", "for", "to", "from", "a", "an", "vs", "versus", "undergoing", "underwent",
            "patients", "patient", "receiving", "received", "treated", "who", "than", "less", "more", "year", "years", "old", "aged", "age", "time", "early",
            "late", "use", "using", "used", "study", "studies", "based", "any", "all", "other", "after", "before", "during", "versus", "plus", "only")
q_stem <- function(w) { n <- nchar(w); if (n >= 6 && grepl("[^siu]s$", w)) sub("s$", "", w) else w }
# British and American spelling are the same word: randomised / randomized, organisation / organization
# a hyphen and a space count as the same ("double-arterial" finds "double arterial"), and so do British and American -ise/-ize
q_rx <- function(z) gsub("(\\\\-| )", "[- ]?", gsub("i[sz](?=e|ation|ing)", "i[sz]", gsub("([][{}()+*^$|\\\\?.-])", "\\\\\\1", tolower(z)), perl = TRUE))
q_nz <- function(x) gsub("iz(e|ation|ing)", "is\\1", x)
q_words <- function(q, k) unique(c(q_terms(q[[k]]), unlist(lapply(q_syn(q, k), q_terms))))
q_terms <- function(x) {
  x <- as.character(x %||% ""); if (!length(x) || !nzchar(trimws(x))) return(character())
  out <- character()
  for (ch in trimws(strsplit(x, "[,;\n]")[[1]])) {
    acr <- gsub("[()]", "", regmatches(ch, gregexpr("\\([A-Z][A-Za-z0-9-]{1,9}\\)", ch))[[1]])
    words <- strsplit(gsub("\\([^)]*\\)", " ", ch), "[[:space:]/]+")[[1]]; words <- words[nzchar(words)]
    run <- character()
    flush <- function() { if (length(run)) { r <- tolower(run); r[length(r)] <- q_stem(r[length(r)]); ph <- paste(r, collapse = " "); if (nchar(ph) >= 3) out <<- c(out, ph) }; run <<- character() }
    for (w in words) { if (tolower(gsub("[^A-Za-z-]", "", w)) %in% Q_STOP || !grepl("[A-Za-z]", w)) flush() else run <- c(run, gsub("^[^A-Za-z0-9]+|[^A-Za-z0-9-]+$", "", w)) }
    flush()
    out <- c(out, acr[nchar(acr) >= 2])
  }
  unique(out[nchar(out) >= 2])
}
# is a term in a (lower-case) text, at the start of a word?
q_in <- function(txt, z) grepl(paste0("(?<![a-z0-9])", q_rx(z)), txt, perl = TRUE)

scr_js <- function(input, value) sprintf("Shiny.setInputValue('%s', %s, {priority: 'event'})", input, value)

scr_ui <- function() {
  div(class = "review screen pm-screen",
    uiOutput("scr_head"),
    div(id = "pm_pop", class = "pm-pop", style = "display:none", onclick = "event.stopPropagation()",
      div(class = "pm-pop-h", tags$b("Screening settings"), tags$button(type = "button", class = "pm-pop-x", `aria-label` = "Close", onclick = "$('#pm_pop').hide()", HTML("&times;"))),
      textInput("scr_me", "I am reviewing as", "Reviewer 1", width = "100%"),
      radioButtons("scr_nrev", "Reviewers per record", c("One" = 1, "Two" = 2), inline = TRUE),
      checkboxInput("scr_blind", "Blind mode: hide what the other reviewer decided", TRUE),
      numericInput("scr_goal", "Daily goal (records to screen per day)", NA, min = 0, max = 5000, step = 5, width = "100%"),

      checkboxInput("scr_pdfs", "Keep the PDFs in the project file", TRUE),
      div(class = "pm-pop-files",
        tags$button(type = "button", onclick = "document.getElementById('scr_save').click()", "Download the project file"),
        tags$button(type = "button", onclick = "document.getElementById('scr_csv').click()", "Export CSV"),
        tags$button(type = "button", onclick = "$('#scr_open').click()", "Open a project file"),
        tags$button(type = "button", onclick = "$('#scr_merge').click()", "Add a colleague's decisions"))),
    div(class = "imp-hidden",
      fileInput("scr_files", NULL, multiple = TRUE, buttonLabel = "Choose files", placeholder = "RIS, PubMed, BibTeX, CSV", accept = c(".ris", ".nbib", ".bib", ".csv", ".tsv", ".txt", ".enw")),
      fileInput("scr_open", NULL, accept = c(".json", "application/json"), buttonLabel = "Open project", placeholder = "No project chosen"),
      fileInput("scr_merge", NULL, accept = c(".json", "application/json")), downloadButton("scr_save", "Save"), downloadButton("scr_csv", "Records (CSV)")),
    navset_hidden(id = "scr_tabs",
      nav_panel_hidden("import", scr_import_ui()),
      nav_panel_hidden("dups", div(class = "pm-page", uiOutput("scr_dups_ui"))),
      nav_panel_hidden("ta", scr_ta_ui()),
      nav_panel_hidden("ft", ft_panel_ui()),
      nav_panel_hidden("prisma", pm_prisma_ui())))
}

# ---- Import
scr_import_ui <- function() {
  badge <- function(l, bg, fg) span(style = sprintf("flex:0 0 auto;width:22px;height:22px;border-radius:6px;background:%s;color:%s;font-weight:700;font-size:13px;display:inline-flex;align-items:center;justify-content:center;box-shadow:inset 0 -2px 0 %s", bg, fg, fg), l)
  cols <- list(p = c("P", "#D6E6FA", "#14406F"), i = c("I", "#CDEDE6", "#0B4F44"), c = c("C", "#FDE6B0", "#5C3B00"), o = c("O", "#E5DAF7", "#3F2478"), t = c("T", "#DCE3EB", "#26384A"))
  field <- function(k) tags$label(style = "display:flex;flex-direction:column;gap:4px;font-size:14px;font-weight:700;color:#33424F",
    span(style = "display:flex;align-items:center;gap:8px", badge(cols[[k]][1], cols[[k]][2], cols[[k]][3]), QFIELDS[[k]]$label),
    textInput(paste0("q_", k), NULL, width = "100%", placeholder = QFIELDS[[k]]$ph), uiOutput(paste0("scr_syn_", k)))
  div(class = "pm-page",
    div(style = "display:flex;flex-wrap:wrap;gap:24px;padding:28px 32px 40px;align-items:flex-start",
      div(style = "flex:3 1 600px;min-width:0;display:flex;flex-direction:column;gap:20px", uiOutput("scr_imp_left", style = "display:flex;flex-direction:column;gap:20px")),
      tags$aside(style = "flex:1 1 340px;min-width:0;display:flex;flex-direction:column;gap:16px",
        tags$section(style = paste0(PM_CARD, ";padding:20px;display:flex;flex-direction:column;gap:14px"),
          div(style = "display:flex;align-items:baseline;gap:8px", tags$strong(style = "font-size:17px;flex:1", "Your review question"), span(style = "font-size:13px;color:#52606D", "PICOT")),
          div(style = "font-size:14px;line-height:1.5;color:#33424F", HTML("The AI reads every abstract against this and highlights what matches. Anything you list under &ldquo;Leave out&rdquo; shows in red.")),
          uiOutput("scr_syn_ai"),
          lapply(c("p", "i", "c", "o", "t"), field),
          tags$label(style = "display:flex;flex-direction:column;gap:4px;font-size:14px;font-weight:700;color:#B01E32",
            span(style = "display:flex;align-items:center;gap:8px", badge("!", "#F7D4DA", "#5E0C19"), "Leave out"),
            textInput("q_x", NULL, width = "100%", placeholder = QFIELDS$x$ph))),

        tags$button(type = "button", style = paste0(PM_PRI, ";width:100%"), onclick = pm_go("dups"), HTML("Continue to Duplicates &rarr;")))))
}

# ---- Title & abstract
scr_ta_ui <- function() {
  div(class = "pm-page pm-ta",
    uiOutput("scr_empty"),
    conditionalPanel("output.scr_has_records", class = "pm-ta-cp",
      div(style = "padding:12px 32px 0;display:flex;flex-direction:column;gap:8px;flex:0 0 auto",
        div(class = "scr-tarow", uiOutput("scr_ftabs"), uiOutput("scr_aictl"))),
      uiOutput("scr_alldone"),
      div(class = "pm-ta-body", id = "scr_main",
        tags$section(class = "pm-list pm-list-open",
          div(style = "display:flex;align-items:center;gap:8px;padding:8px 10px 0 14px", tags$strong(style = "font-size:14px", "Records"), uiOutput("scr_nrec", inline = TRUE),
            tags$button(type = "button", `aria-label` = "Hide the list", title = "Hide the list", class = "pm-listbtn", style = "margin-left:auto", onclick = "$('.pm-ta').addClass('list-closed')", pm_dchev("left"))),
          div(style = "padding:8px 14px 12px;border-bottom:1px solid #E6EBF0;display:flex;flex-direction:column;gap:8px",
            tags$label(style = "display:flex;flex-direction:column;gap:3px;font-size:12px;color:#52606D", "Search", textInput("scr_search", NULL, placeholder = "Title, abstract, authors", width = "100%")),
            uiOutput("scr_tagdd_list"),
            selectInput("scr_sort", NULL, c("Original order" = "orig", "Most likely to be included first" = "rel", "Least likely to be included first" = "rel_low", "Title A → Z" = "title_asc", "Title Z → A" = "title_desc", "Author A → Z" = "au_asc", "Author Z → A" = "au_desc", "Year, newest first" = "year_desc", "Year, oldest first" = "year_asc"), width = "100%"),
            tags$details(class = "pm-filt",
              tags$summary(HTML('<svg width="15" height="15" viewBox="0 0 24 24" fill="none" stroke="#1E3A5F" stroke-width="2" stroke-linecap="round" stroke-linejoin="round" aria-hidden="true"><path d="M3 5h18l-7 8v6l-4 2v-8z"></path></svg>'), "Filters", span(class = "hint", HTML("year, database, reason &middot; &#9662;"))),
              div(class = "pm-filt-body",
                div(class = "scr-yrs", numericInput("scr_y1", "Published from", NA, min = 1800, max = 2100, step = 1, width = "100%"), numericInput("scr_y2", "to", NA, min = 1800, max = 2100, step = 1, width = "100%")),
                selectInput("scr_f_src", "Database", c("All databases" = ""), width = "100%"),
                selectInput("scr_f_reason", "Reason for excluding", c("Any reason" = ""), width = "100%"),
                selectInput("scr_f_ai", "AI fit with your PICOT", c("Any" = "", "Likely fits (70% or more)" = "hi", "Unsure (40 to 69%)" = "mid", "Unlikely (under 40%)" = "lo", "Not read by the AI" = "none"), width = "100%"),
                selectInput("scr_f_type", "Kind of study", c("Any" = "", stats::setNames(setdiff(TA_TYPE_IDS, "other"), TA_TYPE_LABEL[setdiff(TA_TYPE_IDS, "other")])), width = "100%")))),
          uiOutput("scr_list")),
        tags$section(class = "pm-list pm-list-closed",
          tags$button(type = "button", `aria-label` = "Show the list", title = "Show the list", class = "pm-listbtn", onclick = "$('.pm-ta').removeClass('list-closed')", pm_dchev("right")),
          uiOutput("scr_nrec_v", inline = TRUE)),
        tags$section(class = "pm-abs-col",
          # the card with the abstract takes the free height and scrolls inside; the decision buttons stay at the bottom, always in the same place
          div(id = "pm_scroll", style = "flex:1 1 0;min-height:0;display:flex;flex-direction:column",
            uiOutput("scr_top", style = "flex:1 1 0;min-height:0;display:flex;flex-direction:column;gap:12px"))),
        # the two cards that used to sit under the buttons: the PICOT check and the notes
        tags$section(class = "pm-ta-side", uiOutput("scr_side", class = "pm-ta-side-in")))))
}

scr_server <- function(input, output, session, raw = NULL, detect_msg = NULL, ai = NULL, rb_prefill = NULL, fit = NULL, figs = NULL) {
  wr_api <- NULL
  S <- reactiveValues(project_id = paste0(format(Sys.time(), "%Y%m%d%H%M%S"), "-", sample(1000:9999, 1)), n_rev = 1L, reviewers = character(),
                      tags = character(), reasons = SCR_REASONS, sources = data.frame(name = character(), type = character(), file = character(), n = integer(), stringsAsFactors = FALSE),
                      records = scr_empty_records(), dec = scr_dec_blank(), next_id = 1L,
                      ft = ft_blank(), outcomes = dc_blank_outcomes(), data = dc_blank_data(), chars = dc_blank_chars(), tcols = dc_default_cols(), hl = list(), q = list(), name = "Untitled review", desc = "", goal = 0L,
                      last = list(), tasks = ov_blank_tasks(), deadline = "", prospero = "", sdates = list(), smeta = list(),
                      ev_st = ev_blank_studies(), ev_notes = ev_blank_notes(), ev_cells = ev_blank_cells(), ev_draft = list(), ev_ai = list(), ftai = list(), taai = list(), mk = list(), rb = rb_blank(), rb_ov_target = "", wr = "", wrs = "", fp = "", cfig = "", grade = "", proto = "", srch = "")
  cur <- reactiveVal(NA_integer_)
  page <- reactiveVal(1L)
  me <- reactive({ x <- trimws(input$scr_me %||% ""); if (nzchar(x)) x else "Reviewer 1" })
  n_rev <- reactive(as.integer(input$scr_nrev %||% S$n_rev))
  active <- reactive({ r <- S$records; r[is.na(r$state) | r$state != "removed", , drop = FALSE] })
  output$scr_has_records <- reactive(nrow(S$records) > 0); outputOptions(output, "scr_has_records", suspendWhenHidden = FALSE)
  now <- function() format(Sys.time(), "%Y-%m-%d %H:%M:%S")

  cn <- reactive(scr_counts(S$sources, S$records, S$dec, n_rev(), S$reviewers, S$ft))

  # PDFs live in a folder of this session; they are put into the project file when it is saved
  pdf_dir <- file.path(tempdir(), paste0("pdf_", session$token)); dir.create(pdf_dir, showWarnings = FALSE)
  pdf_prefix <- paste0("scrpdf", gsub("[^A-Za-z0-9]", "", session$token)); shiny::addResourcePath(pdf_prefix, pdf_dir)
  session$onSessionEnded(function() {
    # Save what is on screen before the PDFs are removed, so closing the tab right after a decision loses nothing
    # nobody is left to see a notification here, so a failure goes to the server log
    shiny::isolate(if (identical(stage(), "project") && !is.null(cur_file()))
      tryCatch(write_project(), error = function(e) save_log("closing the tab", conditionMessage(e))))
    unlink(pdf_dir, recursive = TRUE)
  })
  pdf_path <- function(id) file.path(pdf_dir, paste0(id, ".pdf"))
  pdf_url <- function(id) paste0(pdf_prefix, "/", id, ".pdf")

  # ---------------------------------------------------------------- the flow strip, always visible
  output$scr_flow <- renderUI({
    c <- cn(); if (!nrow(S$sources)) return(NULL)
    box <- function(n, what, cls = "", sub = NULL) div(class = paste("scr-box", cls), tags$b(format(n, big.mark = ",")), span(what), if (!is.null(sub)) tags$small(sub))
    pend <- c$ta[["pending"]] + c$ta[["conflict"]]
    div(class = "scr-flow",
      box(c$identified, "records identified", sub = paste0(nrow(S$sources), if (nrow(S$sources) == 1) " source" else " sources")),
      box(c$removed, "duplicates removed", sub = if (c$pending_groups) sprintf("%d groups to review", c$pending_groups)),
      box(c$screened, "records screened", sub = if (pend) sprintf("%d still to decide", pend)),
      box(c$ta[["exclude"]], "excluded", "exc"),
      box(c$to_full_text, "go to full text", "inc", sub = if (c$ta[["maybe"]]) sprintf("%d of them maybe", c$ta[["maybe"]])),
      if (c$to_full_text > 0) box(c$ft[["exclude"]], "excluded after reading", "exc", sub = if (c$not_retrieved) sprintf("%d not found", c$not_retrieved)),
      if (c$to_full_text > 0) box(c$ft[["include"]], "studies included", "inc", sub = if (c$ft[["pending"]] + c$ft[["conflict"]]) sprintf("%d still to read", c$ft[["pending"]] + c$ft[["conflict"]])),
      tags$button(type = "button", class = "scr-prisma", `data-go` = "review", "Open the PRISMA diagram →"))
  })

  # ---------------------------------------------------------------- import
  output$scr_file_names <- renderUI({
    f <- input$scr_files; if (is.null(f)) return(NULL)
    if (all(f$datapath %in% files_added())) return(NULL)   # these files are in the project already: the box closes
    tags$section(style = paste0(PM_CARD, ";padding:18px 22px;display:flex;flex-direction:column;gap:12px"),
      tags$strong(style = "font-size:16px", "Name each file"),
      lapply(seq_len(nrow(f)), function(i) div(style = "display:grid;grid-template-columns:minmax(0,1fr) minmax(0,1.1fr) 150px 150px;gap:12px;align-items:end",
        div(style = "font-size:14px;color:#0F1B27;overflow:hidden;text-overflow:ellipsis;white-space:nowrap", f$name[i]),
        textInput(paste0("scr_nm_", i), "Name shown in PRISMA", tools::file_path_sans_ext(f$name[i]), width = "100%", placeholder = "PubMed"),
        selectInput(paste0("scr_ty_", i), "Kind of source", c("Database", "Register", "Other source"), selected = kind_def(), width = "100%"),
        textInput(paste0("scr_dt_", i), "Search date", format(Sys.Date(), "%d %b %Y"), width = "100%", placeholder = "03 Nov 2026"))),
      div(style = "background:#EAF1FA;border-radius:12px;padding:10px 14px;font-size:14px;line-height:1.5;color:#1E3A5F", tags$strong("Several files from one database? "), "Give them exactly the same name, here or in the Sources list. They are joined into one database and their records are added up in PRISMA."),
      div(style = "font-size:14px;line-height:1.5;color:#33424F", "The name you type here is the one that appears in the first box of the PRISMA diagram, next to its number of records. Write it the way you want it to appear (for example, PubMed or Embase). The search date is the day you ran the search in that database: it is today until you change it, and PRISMA needs it."),
      tags$div(actionButton("scr_add", "Add to the project", style = PM_PRI)))
  })

  # A file whose name is exactly the name of a source already in the project is another export of the same database:
  # its records join that source, the counts add up and PRISMA shows one database.
  add_records <- function(d, name, type, file) {
    nm <- name
    d$id <- seq.int(S$next_id, length.out = nrow(d)); d$source <- nm; d$grp <- NA_integer_; d$state <- NA_character_; d$why <- NA_character_
    S$next_id <- S$next_id + nrow(d)
    S$records <- rbind(S$records, d[, names(S$records)])
    j <- match(nm, S$sources$name)
    if (!is.na(j)) {
      src <- S$sources; src$n[j] <- src$n[j] + nrow(d); src$file[j] <- paste(src$file[j], file, sep = " + "); S$sources <- src
      attr(nm, "joined") <- TRUE
    } else {
      S$sources <- rbind(S$sources, data.frame(name = nm, type = type, file = file, n = nrow(d), stringsAsFactors = FALSE))
      S$smeta[[nm]] <- list(at = format(Sys.time(), "%d %b %Y, %H:%M"), str = "")
    }
    nm
  }

  dedup_run <- function() { z <- scr_dedup(S$records); if (z$n) S$records <- z$r; z$n }


  observeEvent(input$scr_add, {
    f <- input$scr_files; req(f); added <- 0L; msgs <- character()
    if (all(f$datapath %in% files_added())) return()   # a second click never adds the same files twice
    files_added(union(files_added(), f$datapath))
    for (i in seq_len(nrow(f))) {
      nm <- trimws(input[[paste0("scr_nm_", i)]] %||% ""); if (!nzchar(nm)) nm <- tools::file_path_sans_ext(f$name[i])
      nm <- gsub("[,\n]", " ", nm)
      ty <- input[[paste0("scr_ty_", i)]] %||% "Database"
      d <- tryCatch(scr_read_file(f$datapath[i], f$name[i]), error = function(e) { showNotification(conditionMessage(e), type = "error", duration = 10); NULL })
      if (is.null(d)) next
      nm <- add_records(d, nm, ty, f$name[i]); added <- added + nrow(d); joined <- isTRUE(attr(nm, "joined")); nm <- as.character(nm)
      dtxt <- trimws(input[[paste0("scr_dt_", i)]] %||% "")
      # a file joined to a database already in the project keeps that database's search date, unless it had none
      if (nzchar(dtxt) && !(joined && nzchar(S$sdates[[nm]] %||% ""))) { dd <- pm_parse_date(dtxt); if (is.na(dd)) showNotification(sprintf("The date of %s was not understood. Write it like 03 Nov 2026 in the Sources list.", nm), type = "warning", duration = 8) else S$sdates[[nm]] <- dd }
      msgs <- c(msgs, if (joined) sprintf("%s: %d records added to the %s already in the project (one database, %s records)", nm, nrow(d), nm, pm_fmt(S$sources$n[match(nm, S$sources$name)])) else sprintf("%s: %d records", nm, nrow(d)))
    }
    if (added) {
      ng <- dedup_run()
      showNotification(paste(c(msgs, if (ng) sprintf("%d groups of possible duplicates were found. Review them in the Duplicates tab.", ng) else "No duplicates found."), collapse = "\n"), duration = 8)
      shinyjs_reset_files()
      if (ng) nav_select("scr_tabs", "dups")
    }
  })
  shinyjs_reset_files <- function() session$sendCustomMessage("scr_reset_files", list())
  files_added <- reactiveVal(character())   # the uploads already added (their temporary paths), so their naming box closes

  observeEvent(input$scr_example, {
    ex <- scr_example_ris()
    for (nm in names(ex)) { f <- tempfile(fileext = ".ris"); writeLines(ex[[nm]], f); add_records(scr_read_file(f, "example.ris"), c(A = "Example database A", B = "Example database B")[[nm]], "Database", "example.ris") }
    ng <- dedup_run()
    showNotification(sprintf("Example records added (invented, for trying the screening). %d groups of possible duplicates were found.", ng), duration = 8)
    nav_select("scr_tabs", "dups")
  })

  output$scr_numbers <- renderUI(NULL)
  output$forest_head_sub <- renderText({ n <- nrow(S$outcomes); if (n == 1) "1 outcome" else if (n) sprintf("%d outcomes", n) else "No outcomes yet" })
  kind_def <- reactiveVal("Database")
  observeEvent(input$scr_kind_def, kind_def(input$scr_kind_def))
  # a project with nothing imported always starts at Import (also after switching or creating a project while another step was open)
  observeEvent(list(input$mode, nrow(S$sources), S$project_id %||% S$name), { if (nrow(S$sources) == 0L && !identical(input$scr_tabs, "import")) nav_select("scr_tabs", "import") }, ignoreInit = FALSE)
  # Screening opens at the first step that is not finished: Import, then Duplicates, then Title & abstract, then Full text, then PRISMA
  scr_first_open <- function() {
    if (!nrow(S$sources)) return("import")
    c <- tryCatch(cn(), error = function(e) NULL); if (is.null(c)) return("import")
    n <- function(t, k) sum(as.integer(t[intersect(k, names(t))]))
    if (isTRUE(c$pending_groups > 0)) return("dups")
    if (n(c$ta, c("pending", "conflict")) > 0) return("ta")
    if (n(c$ft, c("pending", "conflict")) > 0) return("ft")
    "prisma"
  }
  observeEvent(input$mode, { if (identical(input$mode, "screen")) nav_select("scr_tabs", scr_first_open()) }, ignoreInit = TRUE)
  observeEvent(input$scr_goto, { g <- input$scr_goto; if (identical(g, "auto")) g <- scr_first_open(); if (g %in% c("import", "dups", "ta", "ft", "prisma")) nav_select("scr_tabs", g) })

  imp_view <- reactiveVal("sources"); observeEvent(input$scr_imp_view, imp_view(input$scr_imp_view))
  observeEvent(input$scr_sdate, {
    n <- input$scr_sdate$n; v <- trimws(input$scr_sdate$v %||% ""); if (!(n %in% S$sources$name)) return()
    if (!nzchar(v)) { S$sdates[[n]] <- NULL; return() }
    d <- pm_parse_date(v)
    if (is.na(d)) { showNotification("Write the date like 03 Nov 2026.", type = "warning"); S$sdates <- S$sdates; return() }
    S$sdates[[n]] <- d
  })
  observeEvent(input$scr_sstr, { n <- input$scr_sstr$n; if (!(n %in% S$sources$name)) return(); m <- S$smeta[[n]] %||% list(at = "", str = ""); m$str <- trimws(input$scr_sstr$v %||% ""); S$smeta[[n]] <- m })

  output$scr_imp_left <- renderUI({
    s <- S$sources; r <- S$records; view <- imp_view()
    head <- div(style = "display:flex;flex-direction:column;gap:6px",
      tags$h1(style = "margin:0;font-family:Literata,serif;font-weight:600;font-size:30px;line-height:1.2", "Bring in your records"),
      div(style = "font-size:16px;color:#33424F;max-width:760px;line-height:1.5", "Add the file from each database, write the date you ran each search, and say what you are looking for."))
    UP <- HTML('<svg width="30" height="30" viewBox="0 0 24 24" fill="none" stroke="#1E3A5F" stroke-width="1.8" stroke-linecap="round" stroke-linejoin="round" aria-hidden="true"><path d="M12 16V4M7 9l5-5 5 5M4 20h16"></path></svg>')
    drop <- tags$section(class = "pm-drop", style = "border:2px dashed #C5CFDA;border-radius:16px;background:#fff;padding:18px 22px;display:flex;align-items:center;gap:16px;flex-wrap:wrap", UP,
      div(style = "flex:1 1 260px;display:flex;flex-direction:column;gap:2px", tags$strong(style = "font-size:16px", "Drop a file here"), span(style = "font-size:14px;color:#33424F", "RIS, CSV, PubMed, Embase or EndNote exports. Name the database when asked.")),
      tags$button(type = "button", style = PM_OUT, onclick = "Shiny.setInputValue('scr_kind_def','Database',{priority:'event'}); $('#scr_files').click()", "Choose files"),
      tags$button(type = "button", style = PM_OUT, onclick = "Shiny.setInputValue('scr_kind_def','Other source',{priority:'event'}); $('#scr_files').click()", "Add other methods"))
    if (!nrow(s)) return(tagList(head, uiOutput("scr_file_names"), drop,
      div(style = "font-size:14px;line-height:1.5;color:#33424F;max-width:760px", "Export the results of each search from its database and add the files here. The app counts the records of each source for the PRISMA diagram, finds the duplicates and lets you screen titles and abstracts, alone or with a colleague."),
      actionLink("scr_example", "Try it with example records")))
    miss_abs <- !nzchar(r$abstract); miss_doi <- !nzchar(r$doi) & !nzchar(r$pmid); attn <- r[miss_abs | miss_doi, , drop = FALSE]
    nodate <- s$name[!vapply(s$name, function(n) nzchar(S$sdates[[n]] %||% ""), TRUE)]
    n_attn <- length(nodate) + (sum(miss_abs) > 0) + (sum(miss_doi) > 0)
    tabb <- function(v, lab, n, warn = FALSE) { on <- view == v
      tags$button(type = "button", onclick = scr_js("scr_imp_view", sprintf("'%s'", v)),
        style = sprintf("border:0;background:%s;border-radius:10px;padding:9px 14px;font-family:inherit;font-size:15px;font-weight:%d;color:#0F1B27;cursor:pointer;box-shadow:%s", if (on) "#fff" else "transparent", if (on) 700 else 400, if (on) "0 1px 2px rgba(15,27,39,.15)" else "none"),
        lab, span(style = sprintf("font-size:13px;color:%s;background:%s;border-radius:999px;padding:1px 8px;margin-left:4px", if (on) "#fff" else if (warn && n > 0) "#7A4F00" else "#33424F", if (on) "#0F1B27" else if (warn && n > 0) "#FDF1D6" else "#E6EBF0"), n)) }
    tabs <- div(style = "display:flex;align-items:center;gap:4px;flex-wrap:wrap;background:#E9EDF2;padding:4px;border-radius:14px;align-self:flex-start", tabb("sources", "Sources", nrow(s)), tabb("attn", "Needs attention", n_attn, TRUE))
    GRID <- "display:grid;grid-template-columns:minmax(0,1.3fr) minmax(0,1.1fr) 80px 170px 100px;gap:12px;"
    q <- function(x) as.character(jsonlite::toJSON(x, auto_unbox = TRUE))
    body <- if (view == "sources") tagList(
      tags$section(style = paste0(PM_CARD, ";overflow:hidden"),
        div(class = "imp-grid", style = paste0(GRID, "padding:12px 20px;background:#F3F5F8;font-size:12px;letter-spacing:.8px;font-weight:700;color:#52606D"), span("SOURCE"), span("FILE"), span(style = "text-align:right", "RECORDS"), span("SEARCH DATE"), span()),
        lapply(seq_len(nrow(s)), function(i) { nm <- s$name[i]; sd <- S$sdates[[nm]] %||% ""; miss <- !nzchar(sd); me <- S$smeta[[nm]] %||% list(at = "", str = ""); has_str <- nzchar(me$str %||% "")
          div(class = "imp-grid", style = paste0(GRID, "align-items:center;padding:14px 20px;border-bottom:1px solid #EDF0F4;"),
            div(style = "display:flex;flex-direction:column;gap:4px",
              tags$label(style = "display:flex;flex-direction:column;gap:3px;font-size:12px;color:#52606D", "Name shown in PRISMA",
                tags$input(type = "text", value = nm, style = "padding:9px 11px;border:1.5px solid #C5CFDA;border-radius:10px;font-size:16px;font-weight:700;font-family:inherit;box-sizing:border-box;width:100%",
                  onchange = sprintf("Shiny.setInputValue('scr_rename', {old: %s, v: this.value}, {priority: 'event'})", q(nm)))),
              if (!has_str) tags$button(type = "button", style = "align-self:flex-start;border:0;background:transparent;padding:0;font-family:inherit;font-size:13px;color:#1E3A5F;text-decoration:underline;cursor:pointer",
                onclick = "var t=$(this).next(); $(this).hide(); t.show().focus()", "Add the search string"),
              tags$textarea(rows = 2, placeholder = "Paste the search string you ran in this database", style = paste0("display:", if (has_str) "block" else "none", ";padding:8px 10px;border:1.5px solid #C5CFDA;border-radius:10px;font-size:13px;font-family:inherit;box-sizing:border-box;width:100%;resize:vertical"),
                onchange = sprintf("Shiny.setInputValue('scr_sstr', {n: %s, v: this.value}, {priority: 'event'})", q(nm)), me$str %||% "")),
            div(style = "display:flex;flex-direction:column;gap:2px;min-width:0", lapply(strsplit(s$file[i], " + ", fixed = TRUE)[[1]], function(fl) span(style = "font-size:14px;color:#0F1B27;overflow:hidden;text-overflow:ellipsis;white-space:nowrap", fl)),
              if (grepl(" + ", s$file[i], fixed = TRUE)) span(style = "font-size:12px;font-weight:700;color:#1E3A5F", sprintf("%d files joined as one database", length(strsplit(s$file[i], " + ", fixed = TRUE)[[1]]))),
              if (nzchar(me$at %||% "")) span(style = "font-size:13px;color:#52606D", paste("Imported", scr_en_date(me$at)))),
            span(style = "font-size:16px;font-weight:700;text-align:right", pm_fmt(s$n[i])),
            if (miss) tags$label(style = "display:flex;flex-direction:column;gap:3px;font-size:12px;color:#7A4F00;font-weight:700", "Searched on (missing)",
                tags$input(type = "text", placeholder = "DD MMM YYYY", style = "width:150px;padding:8px 10px;border:2px solid #B7791F;background:#FFF8E6;border-radius:10px;font-size:15px;font-family:inherit;box-sizing:border-box", onchange = sprintf("Shiny.setInputValue('scr_sdate', {n: %s, v: this.value}, {priority: 'event'})", q(nm))))
            else tags$label(style = "display:flex;flex-direction:column;gap:3px;font-size:12px;color:#52606D", "Searched on",
                tags$input(type = "text", value = pm_date_out(sd), placeholder = "DD MMM YYYY", style = "width:150px;padding:9px 11px;border:1.5px solid #C5CFDA;border-radius:10px;font-size:15px;font-family:inherit;box-sizing:border-box", onchange = sprintf("Shiny.setInputValue('scr_sdate', {n: %s, v: this.value}, {priority: 'event'})", q(nm)))),
            tags$button(type = "button", style = "justify-self:end;border:1.5px solid #E3A8B1;background:#fff;color:#B01E32;border-radius:10px;padding:8px 12px;font-family:inherit;font-size:14px;font-weight:700;cursor:pointer",
              onclick = sprintf("if (confirm(%s)) Shiny.setInputValue('scr_rm', %s, {priority: 'event'})", q(sprintf("Remove %s and its %s records from the project%s? This cannot be undone.", nm, pm_fmt(s$n[i]), if (grepl(" + ", s$file[i], fixed = TRUE)) sprintf(" (all %d files of this database)", length(strsplit(s$file[i], " + ", fixed = TRUE)[[1]])) else "")), q(nm)), "Remove")) }),
        div(class = "imp-grid", style = paste0(GRID, "padding:12px 20px;background:#F3F5F8;font-size:15px"), tags$strong("Records identified"), span(), tags$strong(style = "text-align:right", pm_fmt(sum(s$n))), span(), span())),
      div(style = "font-size:14px;line-height:1.5;color:#33424F", "The name you type here is the one PRISMA uses in the flow diagram. ", tags$strong(style = "color:#B01E32", "Remove"), " deletes that source (every file joined in it) and all its records from the project, and asks you to confirm first."),
      div(style = "background:#EAF1FA;border-radius:14px;padding:12px 16px;font-size:14px;line-height:1.5;color:#1E3A5F", tags$strong("More than one file from the same database? "),
        "Give them exactly the same name (for example PubMed, with the same capitals and spaces). They become one database: their records are added up and PRISMA shows it once. Records that appear in both files are found in Duplicates.",
        { key <- tolower(gsub("\\s+", "", s$name)); near <- unique(s$name[key %in% key[duplicated(key)]])
          if (length(near)) tagList(tags$br(), tags$strong(style = "color:#7A4F00", "Look: "), span(style = "color:#7A4F00", sprintf("%s look like the same database but the names differ (capitals or spaces), so PRISMA shows them separately. Make the names identical to join them.", paste(near, collapse = " and ")))) }),
      if (length(nodate)) div(style = "background:#FDF1D6;border-radius:14px;padding:12px 16px;font-size:14px;line-height:1.5;color:#4A3200", tags$strong("Look. "),
        sprintf("%s %s no search date yet. PRISMA asks for the date of every search, and it goes into your Methods.", paste(nodate, collapse = ", "), if (length(nodate) == 1) "has" else "have")))
    else tagList(
      if (length(nodate)) div(style = paste0(PM_CARD, ";padding:16px 20px;display:flex;flex-direction:column;gap:8px"), tags$strong("Search dates"),
        lapply(nodate, function(n) div(style = "font-size:14px;background:#FDF1D6;border-radius:10px;padding:8px 12px;color:#4A3200", sprintf("%s has no search date. Add it in the Sources tab.", n)))),
      if (!nrow(attn)) div(style = paste0(PM_CARD, ";padding:16px 20px;font-size:14px;color:#33424F"), "Every record has an abstract and a DOI or PubMed ID.")
      else tags$section(style = paste0(PM_CARD, ";overflow:hidden"),
        div(style = "display:grid;grid-template-columns:minmax(0,2fr) minmax(0,1fr) 70px 120px;gap:12px;padding:12px 20px;background:#F3F5F8;font-size:12px;letter-spacing:.8px;font-weight:700;color:#52606D", span("RECORD"), span("SOURCE"), span("YEAR"), span("MISSING")),
        lapply(utils::head(seq_len(nrow(attn)), 100), function(i) { m <- c(if (!nzchar(attn$abstract[i])) "Abstract", if (!nzchar(attn$doi[i]) && !nzchar(attn$pmid[i])) "DOI")
          div(style = "display:grid;grid-template-columns:minmax(0,2fr) minmax(0,1fr) 70px 120px;gap:12px;padding:10px 20px;border-bottom:1px solid #EDF0F4;font-size:14px", tags$strong(attn$title[i]), span(attn$source[i]), span(attn$year[i]), span(style = "color:#7A4F00", paste(m, collapse = ", "))) }),
        if (nrow(attn) > 100) div(style = "padding:10px 20px;font-size:13px;color:#52606D", sprintf("Showing 100 of %s records.", pm_fmt(nrow(attn))))))
    tagList(head, uiOutput("scr_file_names"), tabs, body, drop)
  })

  observeEvent(input$scr_rename, {
    old <- input$scr_rename$old; nw <- trimws(input$scr_rename$v %||% ""); i <- match(old, S$sources$name)
    if (is.na(i) || !nzchar(nw) || identical(nw, old)) return()
    j <- match(nw, S$sources$name)
    if (!is.na(j)) {
      # the same name as another source: they are the same database, so the two become one (records added up, one line in PRISMA)
      src <- S$sources; n_old <- src$n[i]
      src$n[j] <- src$n[j] + src$n[i]; src$file[j] <- paste(src$file[j], src$file[i], sep = " + "); S$sources <- src[-i, , drop = FALSE]
      r <- S$records; r$source[r$source == old] <- nw; S$records <- r
      d_old <- S$sdates[[old]] %||% ""; d_new <- S$sdates[[nw]] %||% ""
      if (!nzchar(d_new) && nzchar(d_old)) S$sdates[[nw]] <- d_old
      S$sdates[[old]] <- NULL
      m_old <- S$smeta[[old]] %||% list(at = "", str = ""); m_new <- S$smeta[[nw]] %||% list(at = "", str = "")
      if (nzchar(m_old$str %||% "") && !identical(trimws(m_old$str), trimws(m_new$str %||% ""))) m_new$str <- paste(c(if (nzchar(m_new$str %||% "")) m_new$str, m_old$str), collapse = "\n")
      S$smeta[[nw]] <- m_new; S$smeta[[old]] <- NULL
      showNotification(sprintf("%s and %s are now one database: %s records in PRISMA.%s", old, nw, pm_fmt(src$n[j]),
        if (nzchar(d_old) && nzchar(d_new) && !identical(d_old, d_new)) sprintf(" The two files had different search dates; %s kept %s. Change it if the latest search was another day.", nw, pm_date_out(d_new)) else ""), type = "message", duration = 8)
      return()
    }
    S$sources$name[i] <- nw; r <- S$records; r$source[r$source == old] <- nw; S$records <- r
    if (!is.null(S$sdates[[old]])) { S$sdates[[nw]] <- S$sdates[[old]]; S$sdates[[old]] <- NULL }
    if (!is.null(S$smeta[[old]])) { S$smeta[[nw]] <- S$smeta[[old]]; S$smeta[[old]] <- NULL }
  })

  observeEvent(input$scr_rm, {
    nm <- input$scr_rm; ids <- S$records$id[S$records$source == nm]; gs <- unique(S$records$grp[S$records$source == nm]); gs <- gs[!is.na(gs)]
    S$records <- S$records[S$records$source != nm, , drop = FALSE]
    S$dec <- S$dec[!(S$dec$id %in% ids), , drop = FALSE]
    S$sources <- S$sources[S$sources$name != nm, , drop = FALSE]; S$sdates[[nm]] <- NULL; S$smeta[[nm]] <- NULL
    r <- S$records; hit <- r$grp %in% gs
    r$grp[hit] <- NA; r$state[hit & r$state != "cleared"] <- NA; r$why[hit] <- NA; S$records <- r
    dedup_run()
  })

  # ---------------------------------------------------------------- duplicates
  dup_view <- reactiveVal("auto"); dup_cur <- reactiveVal(NA_integer_); undo_stack <- reactiveVal(list()); dup_pg <- reactiveVal(1L)
  observeEvent(input$scr_dup_view, { dup_view(input$scr_dup_view); dup_cur(NA_integer_); dup_pg(1L) })
  observeEvent(input$dup_pick, { dup_cur(input$dup_pick); session$sendCustomMessage("dup_scroll_cmp", list()) })
  observeEvent(input$dup_lpg, { n <- max(1L, ceiling(length(dup_list_view()) / DUP_PAGE)); dup_lpg(as.integer(min(n, max(1L, dup_lpg() + input$dup_lpg$d)))) })
  dup_open <- reactiveVal(NA_integer_)   # the identical group opened for comparison in step 1
  # the list of groups beside the comparison: search, order and pages of 10, as in Title & abstract
  DUP_PAGE <- 10L
  dup_q <- reactiveVal(""); dup_sort <- reactiveVal("sim_desc"); dup_lpg <- reactiveVal(1L)
  observeEvent(input$dup_q, { dup_q(trimws(input$dup_q %||% "")); dup_lpg(1L) })
  observeEvent(input$dup_sort, { dup_sort(input$dup_sort); dup_lpg(1L) })
  observeEvent(input$scr_dup_view, { dup_q(""); dup_lpg(1L) }, priority = 1)
  dup_list_view <- reactive({
    gs <- dup_list_gs(); r <- S$records; d <- dup_sets(); if (!length(gs)) return(gs)
    m1 <- r[match(gs, r$grp), , drop = FALSE]
    q <- tolower(dup_q()); if (nzchar(q)) { hit <- vapply(gs, function(k) { x <- r[r$grp %in% k, , drop = FALSE]; any(grepl(q, tolower(paste(x$title, x$authors, x$journal, x$doi)), fixed = TRUE)) }, TRUE); gs <- gs[hit]; m1 <- m1[hit, , drop = FALSE] }
    if (!length(gs)) return(gs)
    sm <- d$sims[as.character(gs)]; sm[is.na(sm)] <- vapply(gs[is.na(sm)], function(k) grp_sim(r[r$grp %in% k, , drop = FALSE]), 1L)
    yr <- suppressWarnings(as.integer(m1$year)); tt <- tolower(m1$title)
    o <- switch(dup_sort(), sim_asc = order(sm, gs), title_asc = order(tt, gs), title_desc = order(tt, gs, decreasing = TRUE), year_desc = order(-yr, gs), year_asc = order(yr, gs), order(-sm, gs))
    gs[o]
  })
  observeEvent(input$dup_open, { g <- as.integer(input$dup_open$g); dup_open(if (identical(dup_open(), g)) NA_integer_ else g) })
  observeEvent(input$dup_pgd, { n <- max(1L, ceiling(length(dup_sets()$sure) / 10L)); dup_pg(as.integer(min(n, max(1L, dup_pg() + input$dup_pgd$d)))) })
  # each undo step keeps the records as they were and the group the decision was about, so undoing reopens that group
  push_undo <- function(g = NA_integer_) undo_stack(c(list(list(rec = S$records, g = as.integer(g %||% NA))), utils::head(undo_stack(), 19)))
  observeEvent(input$dup_rescan, { push_undo(); n <- dedup_run()
    showNotification(if (n) sprintf("%d %s of duplicates found or completed. Your earlier decisions stay as they were.", n, if (n == 1) "group" else "groups") else "No new duplicates found.", duration = 6) })
  observeEvent(input$dup_undo_last, { u <- undo_stack(); if (!length(u)) return()
    S$records <- u[[1]]$rec; g <- u[[1]]$g; undo_stack(u[-1])
    if (length(g) == 1 && !is.na(g)) {
      v <- isolate(dup_vw())
      if (v == "sure") { dup_open(g); session$sendCustomMessage("dup_scroll", list()) } else { dup_cur(g); session$sendCustomMessage("dup_scroll_cmp", list()) }
    }
    showNotification("Last choice undone.", duration = 3) })

  # how alike the titles of a group are (the lowest pair), in percent
  grp_sim <- function(m) { t <- tolower(trimws(m$title)); if (length(t) < 2) return(100L); d <- utils::adist(t); L <- outer(nchar(t), nchar(t), pmax); L[L == 0] <- 1; as.integer(floor(100 * min((1 - d / L)[upper.tri(d)]))) }
  dup_sets <- reactive({
    r <- S$records; why_of <- function(g) r$why[match(g, r$grp)]
    pend <- sort(unique(r$grp[r$state %in% "pending"])); merged <- sort(unique(r$grp[r$state %in% c("kept", "removed")]))   # a merged group stays merged when a new copy waits in it
    # Identical: every field the same (title, authors, year, journal, DOI, abstract; capitals and punctuation aside, PubMed ID left out).
    # Anything else that matched (same DOI but another abstract, a similar title...) is a possible duplicate, for the reviewer to compare.
    same <- function(g, st) { m <- r[r$grp %in% g & r$state %in% st, , drop = FALSE]; nrow(m) >= 2 && !length(dup_diff_fields(m, strict = TRUE)) }
    ident <- vapply(pend, function(g) same(g, c("pending", "kept")), TRUE); sure <- pend[ident]; poss <- pend[!ident]
    mer_sim <- merged[!vapply(merged, function(g) same(g, c("kept", "removed")), TRUE)]
    sims <- vapply(c(poss, mer_sim), function(g) grp_sim(r[r$grp == g & !is.na(r$grp), , drop = FALSE]), 1L); names(sims) <- c(poss, mer_sim)
    poss <- poss[order(-sims[as.character(poss)], poss)]
    mer_sim <- mer_sim[order(-sims[as.character(mer_sim)], mer_sim)]
    cl <- r[r$state %in% "cleared", , drop = FALSE]
    list(pending = pend, sure = sure, possible = poss, merged = merged, merged_sim = mer_sim, sims = sims, cleared = cl[is.na(cl$grp), , drop = FALSE],
         cleared_g = sort(unique(cl$grp[!is.na(cl$grp)])), why = why_of)
  })
  dup_vw <- reactive({ v <- dup_view(); if (v == "auto") { d <- dup_sets(); if (length(d$sure)) "sure" else "possible" } else v })
  dup_gs <- reactive({ d <- dup_sets(); v <- dup_vw(); if (v == "cleared") d$cleared_g else d[[v]] })
  dup_list_gs <- reactive(dup_gs())   # each tab lists only its own groups (Possible duplicates: the ones still to decide)
  dup_g <- reactive({ gs <- dup_list_gs(); g <- dup_cur(); if (length(gs) && !(g %in% gs)) { d <- dup_sets(); if (dup_vw() == "possible" && length(d$possible)) d$possible[1] else gs[1] } else if (length(gs)) g else NA_integer_ })

  dup_tabs <- function(view, d) {
    tab <- function(v, lab, n) { on <- view == v
      tags$button(type = "button", onclick = scr_js("scr_dup_view", sprintf("'%s'", v)),
        style = sprintf("border:0;background:%s;border-radius:10px;padding:9px 14px;font-family:inherit;font-size:15px;font-weight:%d;color:#0F1B27;cursor:pointer;box-shadow:%s", if (on) "#fff" else "transparent", if (on) 700 else 400, if (on) "0 1px 2px rgba(15,27,39,.15)" else "none"),
        lab, span(style = sprintf("font-size:13px;color:%s;background:%s;border-radius:999px;padding:1px 8px;margin-left:4px", if (on) "#fff" else "#33424F", if (on) "#0F1B27" else "#E6EBF0"), if (is.character(n)) n else pm_fmt(n))) }
    div(style = "display:flex;align-items:center;gap:4px;flex-wrap:wrap;background:#E9EDF2;padding:4px;border-radius:14px",
      tab("sure", "1 · Identical", if (!length(d$sure)) "done" else length(d$sure)), tab("possible", "2 · Possible duplicates", length(d$possible)),
      tab("merged", "Merged", length(d$merged)), tab("cleared", "Not duplicates", length(d$cleared_g) + nrow(d$cleared)))
  }
  dup_title <- function(h, sub) div(style = "display:flex;flex-direction:column;gap:6px", tags$h1(style = "margin:0;font-family:Literata,serif;font-weight:600;font-size:30px;line-height:1.2", h),
    div(style = "font-size:16px;color:#33424F;max-width:760px;line-height:1.5", sub))
  MATCH <- c("Same DOI" = "DOI", "Same PubMed ID" = "PubMed ID", "Same title" = "Title, year, first author", "Similar title" = "Similar title")

  # ---- the records of one group side by side, every field, with what differs highlighted
  # Words are compared ignoring capitals and punctuation: a word missing from the other record is marked in amber,
  # a word that differs only in capitals or punctuation is underlined.
  dup_norm <- function(w) gsub("[^a-z0-9]", "", tolower(w))
  dup_mark <- function(txt, others) {
    if (!nzchar(txt)) return(span(style = "color:#8A97A5;font-style:italic", "none"))
    w <- strsplit(txt, "\\s+")[[1]]; ot <- unlist(strsplit(others, "\\s+")); otn <- dup_norm(ot)
    tagList(lapply(seq_along(w), function(i) tagList(
      if (w[i] %in% ot) w[i]
      else if (nzchar(dup_norm(w[i])) && dup_norm(w[i]) %in% otn) span(class = "dup-minor", title = "Differs only in capitals or punctuation", w[i])
      else tags$mark(class = "dup-diff", w[i]),
      if (i < length(w)) " ")))
  }
  # the fields whose content differs between the records of a group (capitals, punctuation and an empty field do not count)
  # strict: an empty field against a filled one counts as a difference, and the PubMed ID is left out (only PubMed records have one)
  dup_diff_fields <- function(m, strict = FALSE) {
    f <- c(title = "title", authors = "authors", year = "year", journal = "journal", doi = "DOI", pmid = "PubMed ID", abstract = "abstract")
    if (strict) f <- f[names(f) != "pmid"]
    d <- vapply(names(f), function(k) { v <- trimws(as.character(m[[k]])); v[is.na(v)] <- ""; v <- dup_norm(v); if (!strict) v <- v[nzchar(v)]; length(unique(v)) > 1 }, TRUE)
    unname(f[d])
  }
  dup_cmp_table <- function(m, sug = NA, compact = FALSE) {
    nrec <- nrow(m); LB <- LETTERS[seq_len(nrec)]
    GC <- sprintf("display:grid;grid-template-columns:%s repeat(%d,minmax(0,1fr));", if (compact) "88px" else "96px", nrec)
    no <- function(x) if (nzchar(x)) x else ""
    fields <- list(list("TITLE", "title", TRUE), list("AUTHORS", "authors", TRUE), list("YEAR", "year", FALSE), list("JOURNAL", "journal", TRUE),
                   list("DOI", "doi", FALSE), list("PUBMED ID", "pmid", FALSE), list("ABSTRACT", "abstract", TRUE), list("FROM", "source", FALSE))
    vals <- lapply(fields, function(f) vapply(seq_len(nrec), function(i) trimws(as.character(m[[f[[2]]]][i] %||% "")), ""))
    # the same once capitals, punctuation and spaces are ignored? Then it only "differs in form"
    kind <- vapply(seq_along(fields), function(j) { v <- vals[[j]]; if (fields[[j]][[2]] == "source") return("info")
      if (length(unique(v)) == 1) "same" else if (length(unique(dup_norm(v))) == 1) "form" else if (any(!nzchar(v))) "missing" else "diff" }, "")
    names(kind) <- vapply(fields, `[[`, "", 2)
    lab <- c(title = "title", authors = "authors", year = "year", journal = "journal", doi = "DOI", pmid = "PubMed ID", abstract = "abstract")
    dif <- lab[names(kind)[kind == "diff"]]; mis <- lab[names(kind)[kind == "missing"]]; frm <- lab[names(kind)[kind == "form"]]; nd <- length(dif) + length(mis)
    verdict <- if (!nd && !length(frm)) div(class = "dup-verdict same", tags$b("\u2713 The records are identical"), span("in every field, apart from the database they came from."))
      else div(class = paste("dup-verdict", if (length(dif)) "diff" else if (length(mis)) "miss" else "form"),
        tags$b(if (nd) sprintf("Different in %d %s: %s", nd, if (nd == 1) "field" else "fields", paste(c(dif, mis), collapse = ", ")) else "Same content, different form"),
        if (length(dif)) span("The amber words are not in the other record. Read them before you merge."),
        if (length(mis)) span(sprintf("Missing in one of the records: %s. A record without it is not a different study.", paste(mis, collapse = ", "))),
        if (length(frm)) span(sprintf("Only capitals, punctuation or spaces differ in: %s.", paste(frm, collapse = ", "))))
    head <- div(style = paste0(GC, "border-bottom:1px solid #E6EBF0"), span(),
      lapply(seq_len(nrec), function(i) { x <- m[i, ]; st <- x$state
        div(style = "padding:12px 14px;border-left:1px solid #E6EBF0;display:flex;flex-direction:column;gap:2px", tags$strong(style = "font-size:15px", paste("Record", LB[i])), span(style = "font-size:13px;color:#52606D", x$source),
          if (st %in% "kept") span(class = "dup-tag keep", "Kept")
          else if (st %in% "removed") span(class = "dup-tag rm", "Removed")
          else if (!is.na(sug) && x$id == sug) span(class = "dup-tag keep", "Suggested to keep")) }))
    rows <- lapply(seq_along(fields), function(j) { v <- vals[[j]]; k <- kind[[j]]; key <- fields[[j]][[2]]
      cell <- function(i) {
        if (key == "abstract") { if (!nzchar(v[i])) return(span(style = "color:#8A97A5;font-style:italic", "none"))
          return(div(class = "dup-abs", if (k %in% c("diff", "form", "missing")) dup_mark(v[i], v[-i]) else v[i])) }
        if (!nzchar(v[i])) return(span(style = "color:#8A97A5;font-style:italic", "none"))
        if (k == "same" || k == "info") return(v[i])
        if (isTRUE(fields[[j]][[3]])) dup_mark(v[i], v[-i]) else if (v[i] %in% v[-i]) v[i] else tags$mark(class = "dup-diff", v[i]) }
      div(class = paste("dup-row", k), style = paste0(GC, if (j < length(fields)) "border-bottom:1px solid #EDF0F4;", "font-size:", if (compact) "14px" else "15px", ";line-height:1.45"),
        span(style = "padding:10px 12px;font-size:12px;letter-spacing:.8px;font-weight:700;color:#52606D", fields[[j]][[1]],
          span(class = paste("dup-k", k), switch(k, same = "same", form = "same text, other form", missing = "missing in one", diff = "differs", info = ""))),
        lapply(seq_len(nrec), function(i) div(style = "padding:10px 14px;border-left:1px solid #EDF0F4;min-width:0;overflow-wrap:anywhere", cell(i)))) })
    tagList(verdict, head, rows)
  }

  output$scr_dups_ui <- renderUI({
    r <- S$records
    if (!nrow(r)) return(div(style = "padding:28px 32px", div(class = "empty guided-lite", tags$h3("Nothing to check yet"), p("Add your files in the Import step first."))))
    d <- dup_sets(); view <- dup_vw(); g <- dup_g(); c0 <- cn()
    WRAP <- "display:flex;flex-direction:column;gap:18px;padding:28px 32px 40px"
    dup_rescan_btn <- tags$button(type = "button", style = paste0(PM_OUT, ";padding:9px 14px;font-size:14px"), title = "Compare every record again, including the ones imported later", onclick = scr_js("dup_rescan", "Math.random()"), "Look for duplicates again")
    undo <- tags$button(type = "button", style = paste0(PM_OUT, ";padding:9px 14px;font-size:14px"), disabled = if (!length(undo_stack())) NA, onclick = scr_js("dup_undo_last", "Math.random()"), "Undo")
    title <- if (view == "possible" || view == "merged") dup_title(if (view == "merged") "Merged groups" else "Possible duplicates", if (view == "merged") "Everything you merged. Open a group to undo it." else "These are not identical, but look alike. Start with the most similar and work down. You decide each one.")
             else dup_title(if (view == "cleared") "Not duplicates" else "Remove the duplicates", if (view == "cleared") "The groups you marked as not duplicates. Open one to compare the records again; if it is a duplicate after all, send it back." else "Start with the records that are exactly the same. Then look at the ones that only look alike.")
    tabs <- div(style = "display:flex;align-items:center;gap:12px;flex-wrap:wrap", dup_tabs(view, d),
      if (view == "possible") div(style = "margin-left:auto;display:flex;align-items:center;gap:10px;flex-wrap:wrap", span(style = "font-size:14px;color:#33424F", "Most similar first. Skip any group you are unsure about."), dup_rescan_btn)
      else div(style = "margin-left:auto;display:flex;align-items:center;gap:10px", span(style = "font-size:14px;color:#33424F", "You can skip any step and come back later."), dup_rescan_btn))
    # records marked "not duplicates" before the app kept their pairs: a simple list
    legacy <- if (view == "cleared" && nrow(d$cleared)) tags$section(style = paste0(PM_CARD, ";overflow:hidden"),
      div(style = "padding:12px 20px;border-bottom:1px solid #E6EBF0;font-size:14px;color:#33424F", tags$strong("Marked earlier, without their pair"), " · the group they were compared with was not kept"),
      lapply(seq_len(nrow(d$cleared)), function(i) div(style = "padding:12px 20px;border-bottom:1px solid #EDF0F4;font-size:15px", tags$strong(d$cleared$title[i]), span(style = "color:#52606D;font-size:13px", paste(" ", paste(c(d$cleared$year[i], d$cleared$source[i]), collapse = " · "))))))
    if (view == "cleared" && !length(d$cleared_g)) return(div(style = WRAP, title, tabs, if (is.null(legacy)) div(style = paste0(PM_CARD, ";padding:18px 22px;font-size:15px;color:#33424F"), "No group has been marked as not duplicates.") else legacy))
    # ---- step 1: the identical ones, in one click
    if (view == "sure") {
      ns <- length(d$sure); pg <- min(dup_pg(), max(1L, ceiling(ns / 10L))); idx <- if (ns) d$sure[((pg - 1) * 10 + 1):min(ns, pg * 10)] else integer()
      to_rm <- if (ns) sum(vapply(d$sure, function(k) { st <- r$state[r$grp == k & !is.na(r$grp)]; sum(st %in% "pending") - if (any(st %in% "kept")) 0L else 1L }, 1L)) else 0L
      GR <- "display:grid;grid-template-columns:minmax(0,2.4fr) minmax(0,1.2fr) 60px minmax(0,1.3fr) 130px;gap:12px;"
      left <- if (!ns) tags$section(style = "background:#E1F3EF;border:1px solid #A9DACF;border-radius:16px;padding:18px 22px;display:flex;flex-direction:column;gap:3px",
          tags$strong(style = "font-family:Literata,serif;font-weight:600;font-size:22px;color:#0B4F44", if (c0$removed) "The identical records are merged" else "No identical records found"),
          span(style = "font-size:14px;line-height:1.5;color:#0B4F44", "Go to step 2 to look at records that only look alike, or skip to Title & abstract."))
        else tagList(
        tags$section(style = "background:#E1F3EF;border:1px solid #A9DACF;border-radius:16px;padding:18px 22px;display:flex;align-items:center;gap:18px;flex-wrap:wrap",
          { ndf <- sum(vapply(d$sure, function(k) length(dup_diff_fields(r[r$grp == k & !is.na(r$grp), , drop = FALSE])) > 0, TRUE))
          div(style = "flex:1 1 360px;display:flex;flex-direction:column;gap:3px", tags$strong(style = "font-family:Literata,serif;font-weight:600;font-size:22px;color:#0B4F44",
              if (!ndf) sprintf("%s %s 100%% identical", pm_fmt(ns), if (ns == 1) "group is" else "groups are") else sprintf("%s %s the same study", pm_fmt(ns), if (ns == 1) "group is" else "groups are")),
            span(style = "font-size:14px;line-height:1.5;color:#0B4F44", "Same DOI, or the same title, year and first author. Merging keeps one record per group and remembers every database it came from."),
            if (ndf) span(style = "font-size:14px;line-height:1.5;color:#7A4F00;font-weight:700", sprintf("%d of them %s in some field (marked below). Click Compare to see what differs before you merge.", ndf, if (ndf == 1) "differs" else "differ"))) },
          tags$button(type = "button", style = "border:0;background:#0E7C6B;color:#fff;border-radius:12px;padding:14px 24px;font-family:inherit;font-size:16px;font-weight:700;cursor:pointer", onclick = scr_js("dup_all", "'exact'"), sprintf("Merge all %s", pm_fmt(ns)))),
        tags$section(style = paste0(PM_CARD, ";overflow:clip"),
          div(style = "display:flex;align-items:center;gap:10px;padding:12px 20px;border-bottom:1px solid #E6EBF0", tags$strong(style = "font-size:15px;flex:1", "Or look at them one by one"), span(style = "font-size:13px;color:#52606D", "Mark the ones that are not duplicates before you merge.")),
          div(style = paste0(GR, "padding:12px 20px;background:#F3F5F8;font-size:12px;letter-spacing:.8px;font-weight:700;color:#52606D"), span("TITLE"), span("FOUND IN"), span("YEAR"), span("MATCHED ON"), span()),
          lapply(seq_along(idx), function(j) { k <- idx[j]; m <- r[r$grp == k & !is.na(r$grp), , drop = FALSE]; op <- identical(dup_open(), as.integer(k))
            tagList(
            div(class = paste("dup-srow", if (op) "on"), style = paste0(GR, "align-items:center;padding:12px 20px;font-size:15px;cursor:pointer;", if (j < length(idx) || op) "border-bottom:1px solid #EDF0F4;"),
              onclick = sprintf("if (!event.target.closest('button')) %s", scr_js("dup_open", sprintf("{g: %d, r: Math.random()}", k))), title = "Compare the records of this group",
              tags$strong(style = "font-weight:700;overflow:hidden;text-overflow:ellipsis;white-space:nowrap", span(class = "dup-car", if (op) "\u25BE" else "\u25B8"), " ", m$title[1]), span(style = "color:#33424F;overflow:hidden;text-overflow:ellipsis;white-space:nowrap", paste(unique(m$source), collapse = ", ")), span(m$year[1]),
              { df <- dup_diff_fields(m)
                span(style = "color:#33424F;display:flex;flex-direction:column;gap:3px", MATCH[[d$why(k)]] %||% d$why(k),
                  if (length(df)) span(class = "dup-pill diff", title = paste("Differs in:", paste(df, collapse = ", ")), sprintf("Differs in %d", length(df))) else span(class = "dup-pill same", "Identical"),
                  if (any(m$state %in% "kept")) span(class = "dup-pill new", title = "This study was merged before. Only the new copy waits for your decision; the earlier merge stays.", "New copy of a merged study")) },
              div(style = "display:flex;flex-direction:column;align-items:flex-end;gap:2px",
                tags$button(type = "button", style = "border:0;background:transparent;font-family:inherit;font-size:14px;color:#1E3A5F;font-weight:700;cursor:pointer;text-align:right", onclick = scr_js("dup_open", sprintf("{g: %d, r: Math.random()}", k)), if (op) "Close" else "Compare"),
                tags$button(type = "button", style = "border:0;background:transparent;font-family:inherit;font-size:13px;color:#1E3A5F;text-decoration:underline;cursor:pointer;text-align:right", onclick = scr_js("dup_notall", sprintf("{g: %d}", k)), "Not duplicates"))),
            if (op) div(class = "dup-inline", dup_cmp_table(m, scr_suggest_keep(m), compact = TRUE),
              div(class = "dup-actbar", style = "display:flex;gap:10px;flex-wrap:wrap;padding:12px 14px;border-top:1px solid #E6EBF0;background:#F7F9FB",
                tags$button(type = "button", style = paste0(PM_PRI, ";padding:9px 16px;font-size:14px"), onclick = scr_js("dup_merge", sprintf("{g: %d}", k)), "Merge this group"),
                tags$button(type = "button", style = paste0(PM_OUT, ";padding:9px 16px;font-size:14px"), onclick = scr_js("dup_notall", sprintf("{g: %d}", k)), "Not duplicates"),
                tags$button(type = "button", class = "dup-undo", disabled = if (!length(undo_stack())) NA, title = "Undo the last choice", onclick = scr_js("dup_undo_last", "Math.random()"), HTML("&#8630; Undo last choice"))))) }),
          div(style = "display:flex;align-items:center;justify-content:space-between;padding:10px 20px;font-size:14px;color:#33424F;border-top:1px solid #E6EBF0",
            tags$button(type = "button", style = "border:0;background:transparent;font-family:inherit;font-size:14px;color:#1E3A5F;font-weight:700;cursor:pointer", onclick = scr_js("dup_pgd", "{d: -1}"), "‹ Previous"),
            span(sprintf("%d–%d of %s", (pg - 1) * 10 + 1, min(ns, pg * 10), pm_fmt(ns))),
            tags$button(type = "button", style = "border:0;background:transparent;font-family:inherit;font-size:14px;color:#1E3A5F;font-weight:700;cursor:pointer", onclick = scr_js("dup_pgd", "{d: 1}"), "Next ›"))))
      row <- function(a, b, top = FALSE) div(style = paste0("display:flex;justify-content:space-between;", if (top) "border-top:1px solid #EDF0F4;padding-top:8px"), span(a), tags$strong(b))
      np <- length(d$possible)
      aside <- tagList(
        tags$section(style = paste0(PM_CARD, ";padding:18px 20px;display:flex;flex-direction:column;gap:10px;font-size:15px"), tags$strong(style = "font-size:16px", "What changes"),
          row("Identified", pm_fmt(c0$identified)), row("Identical, removed", pm_fmt(c0$removed + to_rm)), row("Left", pm_fmt(c0$identified - c0$removed - to_rm), TRUE)),
        tags$section(style = paste0(PM_CARD, ";padding:18px 20px;display:flex;flex-direction:column;gap:8px"), tags$strong(style = "font-size:16px", "Next: possible duplicates"),
          span(style = "font-size:14px;line-height:1.5;color:#33424F", if (np) sprintf("%d %s look alike but are not identical. They come most similar first.", np, if (np == 1) "group" else "groups") else "No groups look alike but are not identical."),
          tags$button(type = "button", style = paste0(PM_PRI, ";width:100%"), onclick = scr_js("scr_dup_view", "'possible'"), HTML("Go to step 2 &rarr;")),
          tags$button(type = "button", style = "border:0;background:transparent;font-family:inherit;font-size:14px;color:#1E3A5F;text-decoration:underline;cursor:pointer", onclick = pm_go("ta"), "Skip duplicates and go to Title & abstract")))
      return(div(style = WRAP, title, tabs, div(style = "display:flex;flex-wrap:wrap;gap:20px;align-items:flex-start",
        div(style = "flex:3 1 640px;min-width:0;display:flex;flex-direction:column;gap:16px", left), tags$aside(style = "flex:1 1 290px;min-width:0;display:flex;flex-direction:column;gap:16px", aside))))
    }
    # ---- step 2 and the merged groups: two records side by side
    gs <- dup_list_gs()
    if (!length(gs) || is.na(g)) return(div(style = WRAP, title, tabs, div(style = paste0(PM_CARD, ";padding:18px 22px;font-size:15px;color:#33424F"),
      if (view == "merged") "Nothing has been merged yet." else "No groups left to review."),
      div(tags$button(type = "button", style = PM_PRI, onclick = pm_go("ta"), HTML("Continue to Title &amp; abstract &rarr;")))))
    m <- r[r$grp == g & !is.na(r$grp), , drop = FALSE]; sug <- scr_suggest_keep(m[m$state != "removed" | is.na(m$state), , drop = FALSE]); mergedg <- any(m$state %in% "kept") && !any(m$state %in% "pending")
    sim <- d$sims[as.character(g)]; if (is.na(sim)) sim <- grp_sim(m)
    nrec <- nrow(m)
    GC <- sprintf("display:grid;grid-template-columns:96px repeat(%d,minmax(0,1fr));", nrec)
    cmp <- tags$section(class = "dup-cmp", style = paste0("flex:3 1 600px;min-width:0;", PM_CARD, ";overflow:clip"),
      div(style = "display:flex;align-items:center;gap:12px;flex-wrap:wrap;padding:14px 18px;background:#F3F5F8;border-bottom:1px solid #E6EBF0",
        span(style = "font-size:14px;color:#33424F", sprintf("Group %d of %d · %s", match(g, gs), length(gs), if (view == "merged") "merged" else if (view == "cleared") "marked not duplicates" else "sorted by similarity")),
        span(style = "font-size:14px;font-weight:700;background:#FDF1D6;color:#7A4F00;border-radius:999px;padding:4px 12px", sprintf("%d%% similar", sim)),
        span(style = "font-size:14px;color:#1B2A38", switch(d$why(g), "Same DOI" = "Same DOI.", "Same PubMed ID" = "Same PubMed ID.", "Same title" = "Same title, same year and first author.", "Very similar title, and the year is the same or one apart."))),
      dup_cmp_table(m, sug),
      if (!mergedg && view != "cleared") div(style = paste0(GC, "border-top:1px solid #E6EBF0"), span(), lapply(seq_len(nrec), function(i) div(style = "padding:12px 14px;border-left:1px solid #E6EBF0",
        tags$button(type = "button", style = paste0(PM_OUT, ";padding:9px 14px;font-size:14px"), onclick = scr_js("dup_keep", sprintf("{g: %d, id: %d}", g, m$id[i])), "Keep only this one"),
        if (nrec > 2) tags$button(type = "button", style = "display:block;margin-top:6px;border:0;background:transparent;padding:0;font-family:inherit;font-size:13px;color:#1E3A5F;text-decoration:underline;cursor:pointer", onclick = scr_js("dup_not", sprintf("{g: %d, id: %d}", g, m$id[i])), "Take out of group")))),
      div(class = "dup-actbar", style = "display:flex;align-items:center;gap:10px;flex-wrap:wrap;padding:16px 18px;border-top:1px solid #E6EBF0;background:#F3F5F8",
        if (view == "cleared") tags$button(type = "button", style = paste0(PM_PRI, ";padding:11px 20px"), onclick = scr_js("dup_reopen", sprintf("{g: %d, r: Math.random()}", g)), "These are duplicates after all")
        else if (!mergedg) tagList(
          tags$button(type = "button", class = "dup-merge", style = paste0(PM_PRI, ";padding:11px 20px"), onclick = scr_js("dup_merge", sprintf("{g: %d}", g)), "Merge this group ", span(style = "opacity:.8;font-weight:400", "(K)")),
          tags$button(type = "button", class = "dup-nd", style = paste0(PM_OUT, ";padding:10px 18px"), onclick = scr_js("dup_notall", sprintf("{g: %d}", g)), "Not duplicates ", span(style = "opacity:.7;font-weight:400", "(N)")))
        else tags$button(type = "button", style = paste0(PM_OUT, ";padding:10px 18px"), onclick = scr_js("dup_undo", sprintf("{g: %d}", g)), "Undo this merge"),
        tags$button(type = "button", class = "dup-undo", disabled = if (!length(undo_stack())) NA, title = "Undo the last choice", onclick = scr_js("dup_undo_last", "Math.random()"), HTML("&#8630; Undo last choice"))))
    lv <- dup_list_view(); nl <- length(lv); npg <- max(1L, ceiling(nl / DUP_PAGE)); pg <- min(dup_lpg(), npg)
    shown <- if (nl) lv[((pg - 1) * DUP_PAGE + 1):min(nl, pg * DUP_PAGE)] else integer()
    so <- c("Most similar first" = "sim_desc", "Least similar first" = "sim_asc", "Title A \u2192 Z" = "title_asc", "Title Z \u2192 A" = "title_desc", "Newest first" = "year_desc", "Oldest first" = "year_asc")
    pgbtn <- function(lbl, dd, off) tags$button(type = "button", class = "dup-pgb", disabled = if (off) NA, onclick = sprintf("Shiny.setInputValue('dup_lpg', {d: %d, r: Math.random()}, {priority: 'event'})", dd), HTML(lbl))
    lst <- tags$section(class = "dup-glist", style = paste0(PM_CARD, ";overflow:hidden"), id = "dup_list",
      div(class = "dup-lhead", div(style = "display:flex;align-items:center;gap:8px", tags$strong(style = "font-size:15px", if (view == "merged") "Merged groups" else if (view == "cleared") "Marked not duplicates" else "Groups"), span(class = "dup-ln", pm_fmt(length(gs)))),
        tags$input(type = "search", class = "dup-q", value = dup_q(), placeholder = "Search title, authors, DOI", `aria-label` = "Search the groups",
          onchange = "Shiny.setInputValue('dup_q', this.value, {priority: 'event'})", onkeydown = "event.stopPropagation(); if (event.key === 'Enter') Shiny.setInputValue('dup_q', this.value, {priority: 'event'})"),
        tags$select(class = "dup-sort", `aria-label` = "Order of the groups", onchange = "Shiny.setInputValue('dup_sort', this.value, {priority: 'event'})",
          lapply(names(so), function(nm) tags$option(value = so[[nm]], selected = if (identical(dup_sort(), so[[nm]])) NA, nm)))),
      if (!nl) div(style = "padding:14px;font-size:14px;color:#52606D", "No group matches your search."),
      div(class = "dup-gitems", lapply(shown, function(k) { mk2 <- r[r$grp == k & !is.na(r$grp), , drop = FALSE]; done <- if (view == "cleared") TRUE else any(mk2$state %in% c("kept", "removed")); on <- k == g; sm <- d$sims[as.character(k)]; if (is.na(sm)) sm <- grp_sim(mk2)
        tags$button(type = "button", class = paste("dup-item", if (on) "on"), onclick = scr_js("dup_pick", k),
          style = paste0("display:flex;align-items:center;gap:12px;text-align:left;width:100%;padding:11px 14px;border:0;border-bottom:1px solid #EDF0F4;font-family:inherit;cursor:pointer;", if (on) "background:#FFF8E6;box-shadow:inset 3px 0 0 #F2B84B;" else "background:#fff;"),
          span(style = paste0("flex:0 0 auto;width:22px;height:22px;border-radius:50%;font-size:13px;font-weight:700;display:flex;align-items:center;justify-content:center;box-sizing:border-box;",
            if (done) "background:#0E7C6B;color:#fff" else if (on) "background:#F2B84B" else "border:2px solid #C5CFDA"), if (done) "\u2713"),
          span(style = "display:flex;flex-direction:column;gap:1px;min-width:0;flex:1", span(style = "font-size:12px;color:#52606D", if (view == "cleared") (if (on) "Looking at this one" else "Not duplicates") else if (done) "Merged" else if (on) "Looking at this one" else "To review"),
            span(style = "font-size:14px;font-weight:700;white-space:nowrap;overflow:hidden;text-overflow:ellipsis", mk2$title[1])),
          span(style = "font-size:14px;font-weight:700;color:#7A4F00", paste0(sm, "%"))) })),
      if (nl > DUP_PAGE) div(class = "dup-pager", pgbtn("&lsaquo; Previous", -1L, pg <= 1), span(sprintf("%d\u2013%d of %s", (pg - 1) * DUP_PAGE + 1, min(nl, pg * DUP_PAGE), pm_fmt(nl))), pgbtn("Next &rsaquo;", 1L, pg >= npg)))
    div(style = WRAP, title, tabs, div(style = "display:flex;flex-wrap:wrap;gap:20px;align-items:flex-start", cmp,
      tags$aside(class = "dup-gaside", style = "flex:1 1 290px;min-width:0;display:flex;flex-direction:column;gap:16px", lst,
        if (view == "possible") tags$button(type = "button", style = paste0(PM_PRI, ";width:100%"), onclick = pm_go("ta"), HTML("Continue to Title &amp; abstract &rarr;")))),
      legacy)
  })

  # the record a group keeps: the one kept in an earlier merge, otherwise the suggested one
  keep_of <- function(m) { k <- m$id[m$state %in% "kept"]; if (length(k)) k[1] else scr_suggest_keep(m[!(m$state %in% "removed"), , drop = FALSE]) }
  merge_group <- function(g, keep) {
    r <- S$records; ix <- which(r$grp == g & !is.na(r$grp)); if (!length(ix)) return()
    push_undo(g); r$state[ix] <- ifelse(r$id[ix] == keep, "kept", "removed"); S$records <- r
    # a screening decision taken on a copy that is now removed goes to the record kept, when that one has none for the same step and reviewer
    d <- S$dec; gone <- r$id[ix][r$state[ix] %in% "removed"]
    mv <- d[d$id %in% gone & nzchar(d$decision), , drop = FALSE]
    if (nrow(mv)) { mv <- mv[order(mv$time, decreasing = TRUE), , drop = FALSE]; mv <- mv[!duplicated(paste(mv$stage, mv$reviewer)), , drop = FALSE]
      have <- paste(d$stage, d$reviewer)[d$id == keep & nzchar(d$decision)]; mv <- mv[!(paste(mv$stage, mv$reviewer) %in% have), , drop = FALSE]
      if (nrow(mv)) { mv$id <- keep; S$dec <- rbind(d, mv) } }
  }
  # After a decision the next group opens by itself (step 1: the next row; step 2: the next group to review), so nobody has to click to open each one
  dup_advance <- function(g, act) {
    v <- isolate(dup_vw()); before <- isolate(if (v == "sure") dup_sets()$sure else dup_sets()$possible)
    act()
    after <- isolate(if (v == "sure") dup_sets()$sure else dup_sets()$possible)
    if (g %in% after || !length(after)) { if (!length(after) && v == "sure") dup_open(NA_integer_); return(invisible()) }
    i <- match(g, before); nx <- if (is.na(i)) after[1] else { later <- before[-seq_len(i)]; c(later[later %in% after], after)[1] }
    if (v == "sure") { dup_open(as.integer(nx)); dup_pg(as.integer(ceiling(match(nx, after) / 10L))); session$sendCustomMessage("dup_scroll", list()) }
    else { dup_cur(nx); lv <- isolate(dup_list_view()); i2 <- match(nx, lv); if (!is.na(i2)) dup_lpg(as.integer(ceiling(i2 / DUP_PAGE))); session$sendCustomMessage("dup_scroll_cmp", list()) }
  }
  observeEvent(input$dup_keep, dup_advance(input$dup_keep$g, function() merge_group(input$dup_keep$g, input$dup_keep$id)))
  observeEvent(input$dup_merge, dup_advance(input$dup_merge$g, function() { r <- S$records; m <- r[r$grp == input$dup_merge$g & !is.na(r$grp), , drop = FALSE]; merge_group(input$dup_merge$g, keep_of(m)) }))
  observeEvent(input$dup_undo, { push_undo(input$dup_undo$g); r <- S$records; ix <- which(r$grp == input$dup_undo$g & !is.na(r$grp)); r$state[ix] <- "pending"; S$records <- r; dup_view("auto") })
  observeEvent(input$dup_notall, dup_advance(input$dup_notall$g, function() {
    push_undo(input$dup_notall$g); r <- S$records; ix <- which(r$grp == input$dup_notall$g & !is.na(r$grp))
    # in a group merged before, only the new records waiting for a decision leave it; the earlier merge stays
    if (any(r$state[ix] %in% c("kept", "removed"))) ix <- ix[r$state[ix] %in% "pending"]
    r$state[ix] <- "cleared"; S$records <- r }))   # the group is kept, so the pair can be compared again in Not duplicates
  # Not duplicates: "these are duplicates after all" sends the pair back to be decided
  observeEvent(input$dup_reopen, { push_undo(input$dup_reopen$g); r <- S$records; g <- input$dup_reopen$g; ix <- which(r$grp == g & !is.na(r$grp) & r$state %in% "cleared")
    if (!length(ix)) return(); r$state[ix] <- "pending"; S$records <- r; dup_view("auto"); showNotification("The group is back with the duplicates to decide.", duration = 4) })
  observeEvent(input$dup_all, {
    push_undo(); r <- S$records; pend <- sort(unique(r$grp[r$state %in% "pending"])); n <- 0L; ss <- isolate(dup_sets()$sure)
    for (g in pend) {
      if (input$dup_all == "exact" && !(g %in% ss)) next
      m <- r[r$grp == g & !is.na(r$grp), , drop = FALSE]; ix <- which(r$grp == g & !is.na(r$grp)); k <- keep_of(m)
      r$state[ix] <- ifelse(r$id[ix] == k, "kept", "removed"); n <- n + 1L }
    S$records <- r; showNotification(sprintf("%d groups merged.", n))
  })
  observeEvent(input$dup_not, {
    push_undo(input$dup_not$g); r <- S$records; g <- input$dup_not$g; id <- input$dup_not$id; i <- match(id, r$id); was <- r$state[i]
    r$state[i] <- "cleared"
    rest <- which(r$grp == g & !is.na(r$grp) & !(r$state %in% "cleared"))
    if (length(rest) < 2) r$state[rest] <- ifelse(r$state[rest] %in% c("kept", "removed"), r$state[rest], "cleared")
    else if (identical(was, "kept")) r$state[rest] <- "pending"
    S$records <- r
  })

  # ---------------------------------------------------------------- title & abstract
  output$scr_empty <- renderUI(if (!nrow(S$records)) div(class = "empty guided-lite", tags$h3("No records yet"), p("Add the files from your searches in the Import tab, then come back here to screen them.")))
  observeEvent(input$scr_nrev, S$n_rev <- as.integer(input$scr_nrev))

  my_dec <- reactive({ d <- S$dec[S$dec$stage == "ta" & S$dec$reviewer == me() & nzchar(S$dec$decision), , drop = FALSE]; stats::setNames(d$decision, d$id) })
  verdict <- reactive(scr_status(active()$id, S$dec, "ta", S$reviewers, n_rev()))

  # ---- the dark side menu: the four steps with what is done in each, and the reviewers
  # ---------------------------------------------------------------- site -> Basecamp (hub) -> project
  PROJ_ROOT <- file.path(getwd(), "projects")
  user <- reactiveVal(NULL); stage <- reactiveVal("site"); cur_file <- reactiveVal(NULL); hub_ver <- reactiveVal(0L); loaded_at <- reactiveVal(Sys.time())
  # the folder of the account (R/auth.R); the guest has the shared "guest" folder of the example
  user_dir <- function() { u <- user(); d <- file.path(PROJ_ROOT, u$dir %||% auth_slug(u$email)); dir.create(d, recursive = TRUE, showWarnings = FALSE); d }
  stamp <- function() format(Sys.time(), "%Y-%m-%dT%H:%M:%S", tz = "UTC")
  output$stage <- reactive(stage()); outputOptions(output, "stage", suspendWhenHidden = FALSE)
  observe({ session$sendCustomMessage("stage", list(stage = stage(), user = user()$name %||% "", project = S$name)) })

  # the PDFs of a review live in a folder beside its file (<review>_pdfs/<id>.pdf): saving the review no longer rewrites them each time
  pdf_folder <- function(f) file.path(dirname(f), paste0(sub("\\.json$", "", basename(f)), "_pdfs"))
  pdf_ids_now <- function() { ids <- c(S$ft$id[nzchar(S$ft$pdf)], EV_PDF_BASE + S$ev_st$eid[S$ev_st$kind == "added"]); ids[file.exists(vapply(ids, pdf_path, ""))] }
  pdfs_sync <- function(f) {
    fd <- pdf_folder(f); dir.create(fd, showWarnings = FALSE)
    for (i in pdf_ids_now()) { src <- pdf_path(i); dst <- file.path(fd, paste0(i, ".pdf"))
      if (!file.exists(dst) || file.size(dst) != file.size(src) || isTRUE(file.mtime(src) > file.mtime(dst))) { if (!file.copy(src, dst, overwrite = TRUE)) return(FALSE) } }
    TRUE
  }
  write_project <- function() {
    f <- cur_file(); if (is.null(f)) return(invisible())
    # a review deleted from Basecamp (in this or another tab) is never written back
    if (!file.exists(f) && length(Sys.glob(file.path(dirname(f), ".deleted", paste0(sub("\\.json$", "", basename(f)), "__*.json"))))) { cur_file(NULL); return(invisible()) }
    # written to a temporary file first and then put in place, so a stop in the middle of a save never leaves a broken project
    in_dir <- isTRUE(input$scr_pdfs %||% TRUE) && isTRUE(tryCatch(pdfs_sync(f), error = function(e) FALSE))
    tmp <- paste0(f, ".tmp"); writeLines(as.character(scr_project_to_json(as_list(with_pdfs = !in_dir))), tmp, useBytes = TRUE)
    if (!file.rename(tmp, f)) { copied <- file.copy(tmp, f, overwrite = TRUE); unlink(tmp); if (!isTRUE(copied)) stop("the project file could not be replaced (disk full, or no permission to write in ", dirname(f), ")") }
    a <- active(); md <- my_dec(); md <- md[names(md) %in% a$id]
    meta <- list(id = S$project_id, name = S$name, desc = S$desc, updated = stamp(), records = nrow(a), decided = length(md),
                 included = sum(md == "include"), outcomes = nrow(S$outcomes), ft = sum(S$dec$stage == "ft" & S$dec$decision == "include"))
    writeLines(as.character(jsonlite::toJSON(meta, auto_unbox = TRUE)), sub("\\.json$", ".meta.json", f), useBytes = TRUE)
  }
  # other modes (Writing's Save button) can write the project to disk at once
  # Every save goes through save_now(). A failed save used to be dropped (tryCatch(..., error = function(e) NULL)), so the
  # person could keep working for hours on a review that was no longer written to disk. Now the error goes to the server
  # log and to a notification that stays until a later save works, and the Save button shows "Not saved".
  save_err <- reactiveVal(NULL)
  save_log <- function(where, msg) message(sprintf("[%s] Ponderis: saving the review failed (%s), file %s: %s",
    format(Sys.time(), "%Y-%m-%d %H:%M:%S"), where, basename(isolate(cur_file()) %||% "?"), msg))
  save_now <- function(where) {
    r <- tryCatch({ write_project(); TRUE }, error = function(e) e)
    if (isTRUE(r)) {
      if (!is.null(isolate(save_err()))) { save_err(NULL); removeNotification("save_err", session)
        showNotification("Your review is saved again.", type = "message", duration = 5, session = session) }
      return(TRUE)
    }
    msg <- conditionMessage(r); save_log(where, msg); save_err(msg)
    showNotification(id = "save_err", duration = NULL, type = "error", session = session,
      tagList(tags$b("Your review could not be saved."), " The server could not write the file (the disk may be full or read-only). ",
              "Your work is still on screen: do not close this tab. Press Save to try again, or download the project file (Screening, Save project).",
              tags$div(class = "aside", paste("Details:", msg))))
    session$sendCustomMessage("ph_saved", list(ok = FALSE, t = format(Sys.time(), "%H:%M")))
    FALSE
  }
  # read-only view of the account and save state, for tests/test_auth.R (testServer cannot see inside this function)
  session$userData$scr_state <- function() isolate(list(user = user(), stage = stage(), file = cur_file(), save_err = save_err()))
  # other modes (Writing's Save button) can write the project to disk at once
  session$userData$save_project <- function() { if (is.null(cur_file())) stop("no project open"); if (!save_now("Writing")) stop(isolate(save_err())); TRUE }
  # the Save of the head line of every page (Writing sends its text first and answers itself)
  observeEvent(input$ph_save, { ok <- !is.null(cur_file()) && save_now("Save button")
    session$sendCustomMessage("ph_saved", list(ok = ok, t = format(Sys.time(), "%H:%M"))) })
  snap <- debounce(reactive({ list(S$records, S$sources, S$dec, S$ft, S$outcomes, S$data, S$chars, S$tcols, S$tags, S$reasons, S$hl, S$q, S$name, S$desc, S$reviewers, S$goal, S$last, S$tasks, S$deadline, S$prospero, S$sdates, S$smeta, S$ev_st, S$ev_notes, S$ev_cells, S$ev_draft, S$ev_ai, S$ftai, S$taai, S$mk, S$rb, S$wr, S$wrs, S$fp, S$cfig, S$grade, S$proto, S$srch); runif(1) }), 2000)
  observeEvent(snap(), {
    if (identical(stage(), "project") && !is.null(cur_file()) && as.numeric(difftime(Sys.time(), loaded_at(), units = "secs")) > 4) save_now("autosave")
  }, ignoreInit = TRUE)

  to_stage <- function(st, mode) { stage(st); updateRadioButtons(session, "mode", selected = mode) }
  # a failed save keeps the person in the review (leaving would lose what is on screen); the notification says why
  go_hub <- function() { if (!is.null(cur_file()) && !save_now("leaving the review")) return(invisible(FALSE)); cur_file(NULL); hub_ver(hub_ver() + 1L); to_stage("hub", "hub") }

  observeEvent(input$login_go, {
    x <- input$login_go; em <- auth_norm_email(x$email)
    fail <- function(msg) { showNotification(msg, type = "warning", session = session); session$sendCustomMessage("login_fail", list(msg = msg)) }
    if (auth_locked(em)) return(fail("Too many attempts with this email. Wait a minute and try again."))
    r <- tryCatch(if (identical(x$kind, "up")) auth_signup(PROJ_ROOT, em, x$name, x$pass) else auth_login(PROJ_ROOT, em, x$pass),
                  error = function(e) { message("[", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "] Ponderis: login error: ", conditionMessage(e))
                    list(ok = FALSE, error = "The login could not be completed on the server. Try again in a moment.") })
    if (!identical(x$kind, "up")) auth_note(em, isTRUE(r$ok))
    if (!isTRUE(r$ok)) return(fail(r$error))
    user(r$user); hub_ver(hub_ver() + 1L); to_stage("hub", "hub")
  })
  observeEvent(c(input$home_example, input$home_example2), {
    user(list(name = "Guest", email = "guest", dir = "guest"))
    if (!length(list.files(user_dir(), pattern = "\\.meta\\.json$"))) {
      new_project("Example review (made-up data)", "Invented records to try the screening, the data collection and the forest plot.")
      ex <- scr_example_ris()
      for (nm in names(ex)) { f <- tempfile(fileext = ".ris"); writeLines(ex[[nm]], f); add_records(scr_read_file(f, "example.ris"), c(A = "Example database A", B = "Example database B")[[nm]], "Database", "example.ris") }
      dedup_run(); save_now("creating the example review")
    }
    go_hub()
  }, ignoreInit = TRUE)
  observeEvent(input$logout, { if (!is.null(cur_file()) && !save_now("log out")) return(); cur_file(NULL); user(NULL); to_stage("site", "home") })
  observeEvent(input$to_hub, { if (identical(stage(), "project")) go_hub() })

  new_project <- function(name, desc, q = list()) {
    p <- scr_project_from_json('{"app":"Ponderis screening","version":2}')
    p$project_id <- paste0(format(Sys.time(), "%Y%m%d%H%M%S"), "-", sample(1000:9999, 1)); p$name <- name; p$desc <- desc
    for (k in names(q)) if (k %in% names(QFIELDS)) p$q[[k]] <- trimws(as.character(q[[k]] %||% ""))
    apply_project(p); loaded_at(Sys.time())
    cur_file(file.path(user_dir(), paste0(p$project_id, ".json"))); save_now("creating the review")
  }
  observeEvent(input$hub_create, {
    nm <- trimws(input$hub_create$name %||% ""); if (!nzchar(nm)) nm <- "Untitled review"
    new_project(nm, trimws(input$hub_create$desc %||% ""), input$hub_create$q %||% list()); to_stage("project", "overview")
  })
  observeEvent(input$hub_open, {
    id <- gsub("[^0-9A-Za-z-]", "", input$hub_open$id %||% ""); f <- file.path(user_dir(), paste0(id, ".json")); req(nzchar(id), file.exists(f))
    p <- tryCatch(scr_project_from_json(paste(readLines(f, warn = FALSE, encoding = "UTF-8"), collapse = "\n")), error = function(e) { showNotification(conditionMessage(e), type = "error"); NULL })
    if (is.null(p)) return()
    apply_project(p, f); loaded_at(Sys.time()); cur_file(f); to_stage("project", "overview")
  })
  del_id <- reactiveVal(NULL)
  observeEvent(input$hub_del, {
    id <- gsub("[^0-9A-Za-z-]", "", input$hub_del$id %||% ""); del_id(id)
    r <- Filter(function(z) identical(z$id, id), tryCatch(bc_reviews(), error = function(e) list()))
    r <- if (length(r)) r[[1]] else NULL
    nm <- if (is.null(r)) "this review" else r$name
    showModal(modalDialog(title = sprintf("Delete \u201C%s\u201D?", nm),
      div(class = "bc-delm",
        p("The review leaves your Basecamp with everything in it:"),
        if (!is.null(r)) tags$ul(tags$li(sprintf("%s records and their screening decisions", format(r$n, big.mark = ","))), tags$li(sprintf("%d included studies, %d with data", r$included, r$with_n)), tags$li("risk of bias, GRADE, Evidence and the Writing draft")),
        p(class = "bc-delm-w", "You cannot open it again from Ponderis. Download the project file first (Save project, in Screening) if you may need it."),
        tags$label(class = "bc-delm-c", tags$input(type = "checkbox", id = "hub_del_sure", onchange = "document.getElementById('hub_del_ok').disabled = !this.checked;"), " I understand, delete this review")),
      footer = tagList(modalButton("Keep it"), tags$button(id = "hub_del_ok", type = "button", class = "btn btn-danger action-button", disabled = NA, "Delete review")), easyClose = TRUE))
  })
  observeEvent(input$hub_del_ok, {
    id <- del_id(); req(nzchar(id)); removeModal()
    # the files go to a .deleted folder (out of Basecamp) instead of being destroyed at once, so a mistake can still be undone by hand
    dd <- file.path(user_dir(), ".deleted"); dir.create(dd, showWarnings = FALSE)
    stamp_ <- format(Sys.time(), "%Y%m%d%H%M%S")
    for (ext in c(".json", ".meta.json", "_pdfs")) { f <- file.path(user_dir(), paste0(id, ext)); if (file.exists(f)) file.rename(f, file.path(dd, paste0(id, "__", stamp_, ext))) }
    if (identical(cur_file(), file.path(user_dir(), paste0(id, ".json")))) cur_file(NULL)
    showNotification("Review deleted.", type = "message"); hub_ver(hub_ver() + 1L)
  })
  observeEvent(input$ov_rename, {
    showModal(modalDialog(title = "Rename this review", textInput("ov_name_in", "Name", S$name, width = "100%"), textInput("ov_desc_in", "One line about the question", S$desc, width = "100%"),
      footer = tagList(modalButton("Cancel"), actionButton("ov_name_ok", "Save", class = "btn-primary")), easyClose = TRUE))
  })
  observeEvent(input$ov_name_ok, { nm <- trimws(input$ov_name_in %||% ""); if (nzchar(nm)) S$name <- nm; S$desc <- trimws(input$ov_desc_in %||% ""); removeModal() })

  output$hub_who <- renderUI(if (!is.null(user())) div(class = "hub-who", span(class = "av you", toupper(substr(user()$name, 1, 2))), div(tags$b(user()$name), span(user()$email))))
  # ---------------------------------------------------------------- Basecamp (R/basecamp.R): every review read from its file
  bc_reviews <- reactive({
    hub_ver(); req(user())
    fs <- list.files(user_dir(), pattern = "\\.json$", full.names = TRUE); fs <- fs[!grepl("\\.meta\\.json$", fs)]
    L <- lapply(fs, function(f) tryCatch({
      p <- scr_project_from_json(paste(readLines(f, warn = FALSE, encoding = "UTF-8"), collapse = "\n"))
      s <- bc_summary(p, f); s$updated <- file.mtime(f)
      st <- tryCatch(jsonlite::fromJSON(p$q$setup_json %||% "{}"), error = function(e) list())
      dl <- c(search = st$d_screen, screen = st$d_screen, ft = st$d_data, data = st$d_data, analysis = st$d_analysis, bias = st$d_analysis, grade = st$d_analysis, write = st$d_write)
      s$tasks <- lapply(s$tasks, function(t) { d <- dl[[t$step]] %||% ""; if (!isTRUE(t$today) && !isTRUE(t$own) && nzchar(d %||% "")) t$due <- d; t })
      s$invites <- if (length(st$team)) st$team else list()
      s }, error = function(e) NULL))
    L <- Filter(Negate(is.null), L)
    L[order(vapply(L, function(s) as.numeric(s$updated), 0), decreasing = TRUE)]
  })
  bc_when <- function(t) time_ago(format(t, "%Y-%m-%dT%H:%M:%S", tz = "UTC"))
  bc_all_tasks <- reactive({
    L <- bc_reviews(); out <- list()
    for (r in L) for (t in r$tasks) out[[length(out) + 1]] <- c(t, list(rid = r$id, rname = r$name, me = r$me))
    out
  })
  bc_bucket <- function(t) { if (isTRUE(t$today) || identical(t$due, "today")) return("today")
    d <- if (nzchar(t$due %||% "")) tryCatch(as.Date(t$due), error = function(e) NA) else NA; if (is.na(d)) return("later"); k <- as.integer(d - Sys.Date()); if (k <= 0) "today" else if (k <= 7) "week" else "later" }
  bc_task_card <- function(t) div(class = "bc-tk",
    div(class = "bc-tk-t", t$text),
    div(class = "bc-tk-meta", span(class = "bc-tk-rev", t$rname), span(class = "bc-tk-step", BC_STEPS[[t$step]] %||% t$step)),
    div(class = "bc-tk-foot", bc_due(t$due %||% "", isTRUE(t$today)), bc_av(user()$name %||% t$me, TRUE),
      tags$button(type = "button", class = "bc-go", onclick = bc_go_js(t$rid, t$step), sprintf("Go to %s →", tolower(BC_STEPS[[t$step]] %||% "the review")))))

  output$bc_task_n <- renderUI({ n <- sum(vapply(bc_all_tasks(), function(t) bc_bucket(t) == "today", TRUE)); if (n) span(class = "bc-badge", n) })

  bc_del_btn <- function(id, small = FALSE) tags$button(type = "button", class = paste("bc-btn bc-btn-del", if (small) "sm"), title = "Delete this review",
    onclick = scr_js("hub_del", sprintf("{id: '%s', r: Math.random()}", id)), "Delete")
  output$bc_home <- renderUI({
    L <- bc_reviews(); u <- user()
    head <- div(class = "bc-head", div(span(class = "bc-eyebrow", "Basecamp"), tags$h2(sprintf("Hello, %s", u$name))))
    newcard <- tags$button(type = "button", class = "bc-card bc-mini bc-mini-new", `data-bc` = "new", span(class = "bc-plus", "+"), tags$b("Start a new review"), span("A short set-up so the AI reads your papers the way you would"))
    if (!length(L)) return(tagList(head, div(class = "bc-empty", tags$h3("No reviews yet"), p("Set up your first review. It takes a few minutes and tells the AI what to look for."), tags$button(type = "button", class = "bc-btn bc-btn-p", `data-bc` = "new", "Set up a review →"))))
    r <- L[[1]]; tk <- r$tasks[seq_len(min(4, length(r$tasks)))]
    hero <- div(class = "bc-card bc-hero",
      div(span(class = "bc-pill p-blue", sprintf("%s · step %d of 8", BC_STEPS[[r$cur]], match(r$cur, names(BC_STEPS)))),
        tags$h3(r$name), div(class = "bc-sub", paste("Last edited", bc_when(r$updated))),
        div(class = "bc-big", div(tags$b(format(r$n, big.mark = ",")), span("records")), div(tags$b(r$included), span("included")), div(tags$b(sprintf("%d / %d", r$with_n, r$ma)), span("studies with data"))),
        bc_steps_ui(r),
        div(class = "bc-actions", tags$button(type = "button", class = "bc-btn bc-btn-n", onclick = bc_go_js(r$id, r$cur), "Continue →"), tags$button(type = "button", class = "bc-btn bc-btn-o", onclick = bc_open_js(r$id), "Overview"),
          bc_del_btn(r$id))),
      div(tags$b(class = "bc-h4", "Next in this review"),
        if (length(tk)) div(class = "bc-tlist", lapply(tk, function(t) div(class = "bc-trow2", span(t$text), bc_due(t$due %||% "", isTRUE(t$today)), tags$button(type = "button", class = "bc-go sm", onclick = bc_go_js(r$id, t$step), "Go →"))))
        else p(class = "bc-sub", "Nothing waiting. Open the review to keep going."),
        if (nzchar(r$deadline)) div(class = "bc-pill p-amber", style = "margin-top:12px", paste("Review due", tryCatch(format(as.Date(r$deadline), "%b %d"), error = function(e) r$deadline)))))
    others <- L[-1]
    tagList(head, span(class = "bc-eyebrow", "Continue where you left off"), hero,
      div(class = "bc-grid3", lapply(others, function(o) div(class = "bc-card bc-mini", tags$h4(o$name, if (o$practice) span(class = "bc-pill p-grey", "practice")), bc_steps_ui(o, FALSE),
        div(class = "bc-sub", sprintf("%s · %s", BC_STEPS[[o$cur]], if (length(o$tasks)) o$tasks[[1]]$text else "nothing waiting")),
        div(class = "bc-mini-act", tags$button(type = "button", class = "bc-btn bc-btn-o sm", onclick = bc_go_js(o$id, o$cur), "Open"), bc_del_btn(o$id, TRUE)))), newcard))
  })

  output$bc_all <- renderUI({
    L <- bc_reviews()
    tagList(div(class = "bc-head", div(span(class = "bc-eyebrow", "All reviews"), tags$h2("Every review you are part of")), tags$button(type = "button", class = "bc-btn bc-btn-p", `data-bc` = "new", "+ New review")),
      if (!length(L)) div(class = "bc-empty", p("No reviews yet.")) else div(class = "bc-card bc-tbl",
        div(class = "bc-tr th", span("Review"), span("Step"), span("Progress"), span("Team"), span("Due"), span("Edited"), span("")),
        lapply(L, function(r) div(class = "bc-tr",
          span(tags$b(r$name), tags$small(if (r$practice) "Practice · made-up data" else if (nzchar(r$type)) r$type else if (nzchar(r$desc)) substr(r$desc, 1, 80) else "")),
          span(class = "bc-pill p-blue", BC_STEPS[[r$cur]]), bc_steps_ui(r, FALSE),
          span(class = "bc-team", lapply(r$reviewers[seq_len(min(4, length(r$reviewers)))], function(x) if (identical(x, r$me)) bc_av(user()$name, TRUE) else bc_av(x))),
          if (nzchar(r$deadline)) bc_due(r$deadline) else span(class = "bc-sub", "No date"), span(class = "bc-sub", bc_when(r$updated)),
          span(class = "bc-row-act", tags$button(type = "button", class = "bc-btn bc-btn-o sm", onclick = bc_open_js(r$id), "Open"),
            tags$button(type = "button", class = "bc-del", title = "Delete this review", `aria-label` = "Delete this review", onclick = scr_js("hub_del", sprintf("{id: '%s', r: Math.random()}", r$id)), "×"))))))
  })

  output$bc_tasks <- renderUI({
    T <- bc_all_tasks(); b <- vapply(T, bc_bucket, "")
    col <- function(k, title) { x <- T[b == k]
      div(class = "bc-tcol", tags$h4(class = "bc-tg", title, span(class = paste("bc-pill", if (k == "today") "p-red" else "p-grey"), length(x))),
        if (length(x)) lapply(x, bc_task_card) else div(class = "bc-tnone", "Nothing here")) }
    tagList(div(class = "bc-head", div(span(class = "bc-eyebrow", "My tasks"), tags$h2("What is on your plate")), span(class = "bc-sub", "Tasks come from where each review stands, plus the ones you add in its Overview.")),
      if (!length(T)) div(class = "bc-empty", p("No tasks. Each review lists its next steps here as it moves along.")) else
      div(class = "bc-tcols", col("today", "Today"), col("week", "This week"), col("later", "Later")))
  })

  output$bc_team <- renderUI({
    L <- bc_reviews(); u <- user()
    people <- list()
    for (r in L) { for (x in r$reviewers) { k <- if (identical(x, r$me)) u$name else x; people[[k]] <- c(people[[k]], sprintf("%s · %s", r$name, if (identical(x, r$me)) "you" else "reviewer")) }
      iv <- r$invites; if (is.data.frame(iv)) iv <- lapply(seq_len(nrow(iv)), function(j) as.list(iv[j, , drop = FALSE]))
      for (v in iv) { if (!is.list(v)) next; k <- trimws(as.character(v$name %||% "")); if (!length(k) || is.na(k) || !nzchar(k)) k <- trimws(as.character(v$email %||% "")); if (length(k) && !is.na(k) && nzchar(k)) people[[k]] <- c(people[[k]], sprintf("%s · %s", r$name, as.character(v$role %||% "colleague"))) } }
    tagList(div(class = "bc-head", div(span(class = "bc-eyebrow", "Team"), tags$h2("People in your reviews")), span(class = "bc-sub", "Add colleagues when you set up a review, or in Screening.")),
      div(class = "bc-card bc-tbl", div(class = "bc-tr bc-tr3 th", span("Person"), span("Reviews and roles"), span("")),
        lapply(names(people), function(k) div(class = "bc-tr bc-tr3", span(class = "bc-pp", bc_av(k, identical(k, u$name)), tags$b(if (identical(k, u$name)) paste(k, "(you)") else k)),
          span(lapply(unique(people[[k]]), function(z) span(class = "bc-pill p-grey", z))), span()))))
  })

  # the Basecamp views are switched in the browser, so they render even while hidden
  for (o in c("bc_task_n", "bc_home", "bc_all", "bc_tasks", "bc_team", "bc_plan")) local({ oo <- o; session$onFlushed(function() try(outputOptions(output, oo, suspendWhenHidden = FALSE), silent = TRUE), once = TRUE) })

  output$bc_plan <- renderUI({
    L <- bc_reviews()
    tagList(div(class = "bc-head", div(span(class = "bc-eyebrow", "Plans"), tags$h2("Your plan")),
        div(class = "bc-seg", tags$button(type = "button", class = "on", `data-pt` = "use", "This month"), tags$button(type = "button", `data-pt` = "sub", "Manage my subscription"))),
      div(class = "bc-psub on", `data-psub` = "use", div(class = "bc-pgrid",
        div(class = "bc-card bc-pcard", span(class = "bc-pill p-blue", "Current plan"), tags$h3("Demo"), p(class = "bc-sub", "Every feature is open while Ponderis is in its demo release."),
          tags$a(class = "bc-btn bc-btn-p", href = "site/plans.html", target = "_blank", rel = "noopener", "See the plans")),
        div(class = "bc-card bc-ucard", tags$b(class = "bc-h4", "In use"),
          div(class = "bc-ul", span("Active reviews"), tags$b(length(L))),
          div(class = "bc-ul", span("Records across your reviews"), tags$b(format(sum(vapply(L, function(r) r$n, 0)), big.mark = ","))),
          p(class = "bc-sub", "Limits for projects, AI screening and PDF readings start with the paid plans.")))),
      div(class = "bc-psub", `data-psub` = "sub", div(class = "bc-card bc-scard",
        tags$b(class = "bc-h4", "Subscription"),
        div(class = "bc-srow", span("Plan"), span(tags$b("Demo"), " · free"), tags$a(class = "bc-btn bc-btn-o sm", href = "site/plans.html", target = "_blank", rel = "noopener", "Change plan")),
        div(class = "bc-srow", span("Billing"), span("Starts with the online release"), span()),
        div(class = "bc-srow", span("Payment method"), span("None yet"), span()),
        div(class = "bc-srow", span("Invoices"), span("None yet"), span()),
        div(class = "bc-cancel", div(tags$b("Cancel the subscription"), span("Nothing to cancel during the demo. When plans start, canceling moves you to Free and keeps every project and file.")))))
  )})

  # a task's Go: open the review, then its step
  observeEvent(input$hub_go, {
    id <- gsub("[^0-9A-Za-z-]", "", input$hub_go$id %||% ""); f <- file.path(user_dir(), paste0(id, ".json")); req(nzchar(id), file.exists(f))
    p <- tryCatch(scr_project_from_json(paste(readLines(f, warn = FALSE, encoding = "UTF-8"), collapse = "\n")), error = function(e) { showNotification(conditionMessage(e), type = "error"); NULL })
    if (is.null(p)) return()
    apply_project(p, f); loaded_at(Sys.time()); cur_file(f)
    m <- input$hub_go$mode %||% "overview"; if (!m %in% c("overview", "screen", "collect", "forest", "dig", "review", "grade", "evidence", "write")) m <- "overview"
    to_stage("project", m); session$sendCustomMessage("bc_go", list(mode = m, tab = gsub("[^a-z]", "", input$hub_go$tab %||% "")))
  })

  # the set-up of a new review: the PICOT goes where Screening reads it; the rest is kept for the AI and for the dates of the tasks
  observeEvent(input$bc_create, {
    x <- input$bc_create; tx <- function(v, n = 2000) substr(trimws(paste(unlist(v), collapse = ", ")), 1, n)
    nm <- tx(x$name, 200); if (!nzchar(nm)) nm <- "Untitled review"
    st <- lapply(x$setup %||% list(), function(v) if (is.list(v)) v else tx(v))
    oc <- Filter(function(o) nzchar(trimws(o$name %||% "")), x$setup$outcomes %||% list())
    st$outcomes <- lapply(oc, function(o) list(name = tx(o$name, 200), role = tx(o$role, 20), type = tx(o$type, 30)))
    st$team <- Filter(function(t) grepl("^[^@ ]+@[^@ ]+$", trimws(t$email %||% "")), lapply(x$setup$team %||% list(), function(t) list(email = tx(t$email, 200), role = tx(t$role, 60))))
    q <- list(p = tx(x$q$p), i = tx(x$q$i), c = tx(x$q$c), o = tx(vapply(st$outcomes, function(o) o$name, "")),
              t = tx(Filter(nzchar, c(st$time %||% "", unlist(st$designs %||% character(0))))), x = tx(x$q$x), k = tx(x$q$k))
    new_project(nm, tx(x$question, 600), q)
    qq <- S$q; qq$setup_json <- as.character(jsonlite::toJSON(st, auto_unbox = TRUE)); qq$brief <- bc_brief(st); qq$review_type <- tx(st$type, 60); S$q <- qq
    S$prospero <- tx(x$prospero, 60)
    ds <- suppressWarnings(as.Date(unlist(st[c("d_screen", "d_data", "d_analysis", "d_write")]))); ds <- ds[!is.na(ds)]
    if (length(ds)) S$deadline <- format(max(ds))
    g <- suppressWarnings(as.integer(x$goal)); if (!is.na(g) && g > 0 && g <= 100000) { S$goal <- g; updateNumericInput(session, "scr_goal", value = g) }
    save_now("saving the set-up of the review"); to_stage("project", "overview")
  })

  # the five steps with what is done in each (the strip and the drop-down in the header)
  pm_st <- reactive({
    c <- cn(); a <- tryCatch(active(), error = function(e) NULL); n <- if (is.null(a)) 0L else nrow(a); md <- my_dec(); md <- md[names(md) %in% a$id]
    left <- n - length(md); pend_ft <- c$ft[["pending"]] + c$ft[["conflict"]]; has <- nrow(S$sources) > 0; ft_done <- c$to_full_text > 0 && pend_ft == 0
    list(import = list(sub = if (has) sprintf("%d %s", nrow(S$sources), if (nrow(S$sources) == 1) "source" else "sources") else "Add your files", done = has),
         dups = list(sub = if (c$pending_groups) sprintf("%d groups to review", c$pending_groups) else if (c$removed) sprintf("%s merged", pm_fmt(c$removed)) else "Nothing to review", done = has && c$pending_groups == 0),
         ta = list(sub = if (n) sprintf("%s left", pm_fmt(left)) else "Waiting for records", done = n > 0 && left == 0 && c$ta[["conflict"]] == 0),
         ft = list(sub = if (c$to_full_text) sprintf("%s to read", pm_fmt(pend_ft)) else "Nothing to read yet", done = ft_done),
         prisma = list(sub = "diagram", done = ft_done && c$ft[["include"]] > 0))
  })
  output$scr_head <- renderUI({
    act <- input$scr_tabs %||% "import"; st <- pm_st()
    right <- if (act == "ta") uiOutput("scr_hd_ta", inline = TRUE) else if (act == "ft") uiOutput("scr_hd_ft", inline = TRUE)
      else NULL
    tags$header(class = "pm-head pm-head2", pm_steps_bar(act, st), div(class = "pm-head-r", right, pm_gear()))
  })
  output$scr_hd_ta <- renderUI(NULL)

  # records kept for the Discussion section: good papers that do not enter the analysis. It is a tag, so it never changes the include/exclude counts.
  disc_ids <- reactive({ d <- S$dec; d <- d[d$stage == "ta" & d$reviewer %in% c(me(), "(resolved)") & grepl("(^|\\|)Discussion($|\\|)", d$tags), , drop = FALSE]; unique(d$id) })
  output$scr_ftabs <- renderUI({
    a <- active(); md <- my_dec(); md <- md[names(md) %in% a$id]; v <- verdict()
    blind <- isTRUE(input$scr_blind %||% TRUE) && n_rev() > 1
    f0 <- input$scr_filter %||% "screen"; if (f0 == "undecided") f0 <- "screen"
    k <- table(factor(md, c("include", "maybe", "exclude")))
    tabs <- list(list("screen", "Screen", nrow(a) - length(md), ""), list("all", "All", nrow(a), ""),
                 list("include", "Included", k[["include"]], "inc"), list("maybe", "Maybe", k[["maybe"]], "may"),
                 list("exclude", "Excluded", k[["exclude"]], "exc"), list("discussion", "Discussion", sum(disc_ids() %in% a$id), ""),
                 list("conflict", "Conflicts", if (blind) 0L else sum(v %in% "conflict"), "exc"))
    div(class = "scr-ftabs-w", div(class = "scr-ftabs p-tabs",
      lapply(Filter(function(t) !(t[[1]] == "conflict" && t[[3]] == 0 && !identical(f0, "conflict")), tabs), function(t) { on <- identical(f0, t[[1]])
        tags$button(type = "button", class = paste("p-tab", if (on) "on"), onclick = scr_js("scr_filter", sprintf("'%s'", t[[1]])), t[[2]], span(class = paste("c", t[[4]]), pm_fmt(t[[3]]))) })))
  })
  output$scr_hd_ta <- renderUI({
    a <- active(); n <- nrow(a); md <- my_dec(); done <- sum(names(md) %in% a$id); gi <- goal_info(); g <- S$goal
    blind <- isTRUE(input$scr_blind %||% TRUE); nr <- n_rev()
    div(style = "display:flex;align-items:center;gap:12px",
      if (nr > 1) span(style = "display:inline-flex;align-items:center;gap:8px;font-size:14px;color:#33424F;background:#F3F5F8;border-radius:999px;padding:6px 12px",
        HTML('<svg width="14" height="14" viewBox="0 0 24 24" fill="none" stroke="#33424F" stroke-width="2" stroke-linecap="round" stroke-linejoin="round" aria-hidden="true"><path d="M3 3l18 18M10.6 6.1A10 10 0 0 1 22 12a14 14 0 0 1-3 4M6.6 6.6A14 14 0 0 0 2 12s4 7 10 7a9.7 9.7 0 0 0 4-.9"></path></svg>'),
        sprintf("%s · you are %s of %d", if (blind) "Blind mode" else "Colleague visible", me(), nr)),
      if (g > 0) span(style = "font-size:14px;color:#33424F;background:#F3F5F8;border-radius:999px;padding:6px 12px", title = "Your daily goal", sprintf("Today %d / %d", gi$today, g)),
      pm_prog(done, n, "screened"))
  })
  output$scr_aibar <- renderUI({
    a <- active(); n <- nrow(a); na <- sum(nzchar(a$abstract)); q <- qin(); has_q <- any(vapply(c("p", "i", "c", "o", "t", "x"), function(k) length(q_words(q, k)) > 0, TRUE))
    ico <- HTML('<svg width="18" height="18" viewBox="0 0 24 24" fill="none" stroke="#1E3A5F" stroke-width="1.8" stroke-linecap="round" stroke-linejoin="round" aria-hidden="true"><path d="M12 3l1.8 5.2L19 10l-5.2 1.8L12 17l-1.8-5.2L5 10l5.2-1.8z"></path></svg>')
    bar <- function(frac) div(style = "width:160px;height:6px;background:#C5D3E3;border-radius:999px;overflow:hidden", div(style = sprintf("width:%.1f%%;height:100%%;background:#1E3A5F", 100 * min(1, frac))))
    btn <- function(lbl, act) tags$button(type = "button", style = "margin-left:auto;border:1.5px solid #1E3A5F;background:#fff;color:#1E3A5F;border-radius:10px;padding:3px 12px;font-family:inherit;font-size:13px;font-weight:700;cursor:pointer", onclick = scr_js("scr_ai_go", sprintf("{a: '%s', r: Math.random()}", act)), lbl)
    nd <- ta_n_done(); busy <- ta_state$busy || length(ta_state$queue) > 0
    body <- if (!has_q) list(span(tags$strong("PICOT reading"), " · Write your review question in Import and every abstract is read against it here."), bar(0), tags$button(type = "button", style = "margin-left:auto;border:1.5px solid #1E3A5F;background:#fff;color:#1E3A5F;border-radius:10px;padding:3px 12px;font-family:inherit;font-size:13px;font-weight:700;cursor:pointer", onclick = pm_go("import"), "Add your PICOT"))
      else if (!ta_ai_ready()) list(span(tags$strong("PICOT reading"), " · Words are highlighted and the study type is shown. ", tags$strong("AI triage is off: "), if (is.null(ai)) "not available." else paste0(ai$reason(), if (nd > 0) sprintf(" The AI reading done earlier (%s of %s abstracts) is still shown; new records are read once it is on again.", pm_fmt(nd), pm_fmt(n)) else " Once it is on, the AI reads every abstract against your PICOT.")), bar(if (n) nd / n else 0))
      else if (busy) list(span(tags$strong("AI reading"), sprintf(" · %s of %s abstracts triaged against your PICOT. It estimates, you decide.", pm_fmt(nd), pm_fmt(n))), bar(if (n) nd / n else 0), btn("Stop", "stop"))
      else if (nzchar(ta_state$err)) list(span(tags$strong("AI triage stopped"), " · ", ta_state$err), bar(if (n) nd / n else 0), btn("Try again", "retry"))
      else if (isTRUE(ta_stale())) list(span(tags$strong("PICOT changed"), " · The AI read these abstracts against your earlier PICOT."), bar(if (n) nd / n else 0), btn("Read again", "again"))
      else if (n && nd >= n) list(span(tags$strong("AI triage"), sprintf(" · All %s abstracts read against your PICOT. It estimates, you decide.", pm_fmt(n))), bar(1), btn("Read again", "again"))
      else list(span(tags$strong("AI triage"), if (nd) sprintf(" · %s of %s abstracts read so far.", pm_fmt(nd), pm_fmt(n)) else " · The AI has not read the abstracts yet. You can start it here or in Import."), bar(if (n) nd / n else 0), btn(if (nd) "Read the rest" else "Read all with AI", "start"))
    div(style = "display:flex;align-items:center;gap:14px;flex-wrap:wrap;background:#E6EDF5;border-radius:10px;padding:5px 14px;font-size:13px;color:#14293F", ico, body,
      if (n - na > 0) span(title = "These are judged on the title alone", sprintf("%s without an abstract", pm_fmt(n - na))))
  })
  output$scr_nrec <- renderUI(span(style = "font-size:13px;color:#52606D", pm_fmt(length(ids()))))
  output$scr_nrec_v <- renderUI(span(style = "writing-mode:vertical-rl;font-size:13px;font-weight:700;color:#33424F;letter-spacing:.3px", sprintf("Records · %s", pm_fmt(length(ids())))))
  outputOptions(output, "scr_nrec_v", suspendWhenHidden = FALSE)
  observeEvent(input$scr_goal, { g <- suppressWarnings(as.integer(input$scr_goal)); S$goal <- if (is.na(g) || g < 0) 0L else g }, ignoreNULL = FALSE, ignoreInit = TRUE)
  goal_info <- reactive(scr_goal_info(S$dec, me(), S$goal))
  observe({ updateSelectInput(session, "scr_f_src", choices = c("All databases" = "", stats::setNames(S$sources$name, S$sources$name)), selected = isolate(input$scr_f_src) %||% "") })
  observe({ d <- S$dec[S$dec$stage == "ta" & S$dec$reviewer == me() & S$dec$decision == "exclude" & nzchar(S$dec$reason), , drop = FALSE]; rs <- sort(unique(d$reason))
    updateSelectInput(session, "scr_f_reason", choices = c("Any reason" = "", stats::setNames(rs, rs)), selected = isolate(input$scr_f_reason) %||% "") })

  # Screen by tag: a visible row of tag chips with counts. Click one to see only the records that carry it (combines with the tabs and the search); click it again to clear.
  tag_sel <- reactiveVal("")
  observeEvent(input$scr_tag_pick, { v <- as.character(input$scr_tag_pick$tag %||% ""); tag_sel(if (identical(tag_sel(), v)) "" else v) })
  observe({ if (nzchar(tag_sel()) && !(tag_sel() %in% S$tags)) tag_sel("") })
  # One dropdown "Tags": opens the list of tags with how many records carry each; pick one to see only those records.
  tag_dd <- function() {
    tg <- S$tags
    tc <- scr_tag_counts(S$dec[S$dec$id %in% active()$id, ], "ta", me()); cur <- tag_sel()
    pick <- function(z) sprintf("Shiny.setInputValue('scr_tag_pick', {tag: %s, r: Math.random()}, {priority: 'event'}); this.closest('details').removeAttribute('open')", jsonlite::toJSON(z, auto_unbox = TRUE))
    items <- if (!length(tg)) div(class = "scr-tagmenu-e", "No tags yet. Add tags while you decide and they show up here.") else tagList(
      lapply(tg, function(z) { n <- if (z %in% names(tc)) tc[[z]] else 0L
        tags$button(type = "button", class = paste("scr-tagitem", if (identical(cur, z)) "on"), onclick = pick(z),
          span(class = "ck", if (identical(cur, z)) HTML("&#10003;") else ""), span(class = "nm", z), span(class = "ct", n)) }),
      if (nzchar(cur)) tags$button(type = "button", class = "scr-tagitem clr", onclick = pick(cur), "Show all records"))
    tags$details(class = paste("scr-tagdd", if (nzchar(cur)) "has"),
      tags$summary(span(class = "ic", HTML("&#9873;")), if (nzchar(cur)) tagList("Tag: ", tags$b(cur)) else "Tags", span(class = "car", HTML("&#9662;"))),
      div(class = "scr-tagmenu", items))
  }
  output$scr_tagdd_top <- renderUI(tag_dd())
  output$scr_tagdd_list <- renderUI(tag_dd())

  pin <- reactiveVal(NA_integer_)
  hits <- function(txt, words) { w <- q_terms(words); if (!length(w)) return(0L); sum(vapply(w, function(z) q_in(txt, z), TRUE)) }
  rel_score <- reactive({ a <- active(); ki <- kw_in(); ko <- kw_out(); txt <- tolower(paste(a$title, a$abstract)); z <- S$taai
    sc <- vapply(seq_along(txt), function(i) { j <- z[[as.character(a$id[i])]]; pr <- if (is.null(j)) NULL else ta_item_from_json(j)$prob
      if (!is.null(pr)) 1000 + as.numeric(pr) else as.numeric(hits(txt[i], ki) - 2 * hits(txt[i], ko)) }, 1)
    stats::setNames(sc, a$id) })
  ids <- reactive({
    a <- active(); f <- input$scr_filter %||% "screen"; md <- my_dec(); v <- verdict()
    keep <- rep(TRUE, nrow(a))
    if (f %in% c("undecided", "screen")) keep <- !(as.character(a$id) %in% names(md))
    else if (f %in% c("include", "maybe", "exclude")) keep <- md[as.character(a$id)] %in% f & !is.na(md[as.character(a$id)])
    else if (f == "conflict") keep <- v[as.character(a$id)] %in% "conflict"
    else if (f == "discussion") keep <- a$id %in% disc_ids()
    q <- trimws(input$scr_search %||% "")
    if (nzchar(q)) { hay <- tolower(paste(a$title, a$abstract, a$authors)); keep <- keep & grepl(tolower(q), hay, fixed = TRUE) }
    yr <- suppressWarnings(as.integer(sub(".*?((18|19|20)[0-9]{2}).*", "\\1", as.character(a$year), perl = TRUE)))
    y1 <- input$scr_y1; y2 <- input$scr_y2
    if (isTRUE(is.finite(y1))) keep <- keep & !is.na(yr) & yr >= y1
    if (isTRUE(is.finite(y2))) keep <- keep & !is.na(yr) & yr <= y2
    src <- input$scr_f_src %||% ""; if (nzchar(src)) keep <- keep & a$source == src
    rs <- input$scr_f_reason %||% ""; if (nzchar(rs)) { d <- S$dec[S$dec$stage == "ta" & S$dec$reviewer == me() & S$dec$reason == rs, , drop = FALSE]; keep <- keep & a$id %in% d$id }
    fa <- input$scr_f_ai %||% ""
    if (nzchar(fa)) { pr <- vapply(a$id, function(i) { j <- S$taai[[as.character(i)]]; v <- if (is.null(j)) NULL else ta_item_from_json(j)$prob; if (is.null(v)) NA_real_ else as.numeric(v) }, 1)
      keep <- keep & switch(fa, hi = !is.na(pr) & pr >= 70, mid = !is.na(pr) & pr >= 40 & pr < 70, lo = !is.na(pr) & pr < 40, none = is.na(pr), TRUE) }
    ft <- input$scr_f_type %||% ""
    if (nzchar(ft)) keep <- keep & vapply(seq_len(nrow(a)), function(i) identical(ta_info(a[i, ])$type, ft), TRUE)
    tg <- tag_sel()
    if (nzchar(tg)) { d <- S$dec[S$dec$stage == "ta" & S$dec$reviewer == me() & grepl(tg, S$dec$tags, fixed = TRUE), ]; keep <- keep & a$id %in% d$id }
    keep <- keep | (a$id %in% pin())
    out <- a[keep, , drop = FALSE]
    srt <- input$scr_sort %||% "orig"   # NULL until the browser sends the select (and in testServer)
    if (srt %in% c("rel", "rel_low")) { sc <- rel_score(); sg <- if (identical(srt, "rel")) -1 else 1; out <- out[order(sg * sc[as.character(out$id)], out$id), , drop = FALSE] } else out <- scr_sorted(out, srt)
    out$id
  })

  observeEvent(list(input$scr_filter, input$scr_search, tag_sel(), input$scr_sort, input$scr_y1, input$scr_y2, input$scr_f_src, input$scr_f_reason, input$scr_f_ai, input$scr_f_type), page(1L), ignoreInit = TRUE)
  observe({ i <- ids(); if (!length(i)) { cur(NA_integer_); return() }; if (is.na(cur()) || !(cur() %in% i)) isolate({ cur(i[1]) }) })
  observeEvent(cur(), { i <- isolate(ids()); p <- match(cur(), i); if (!is.na(p)) page(as.integer(ceiling(p / SCR_PAGE))); if (!identical(isolate(pin()), cur())) pin(NA_integer_) }, ignoreNULL = TRUE)
  observeEvent(input$scr_pick, cur(as.integer(input$scr_pick)))
  observeEvent(input$scr_pg, { n <- max(1L, ceiling(length(ids()) / SCR_PAGE)); page(as.integer(min(n, max(1L, page() + input$scr_pg$d)))) })

  # every record screened and the "Screen" list is empty: one card says so, with the counts and the next step
  output$scr_alldone <- renderUI({
    a <- active(); md <- my_dec(); md <- md[names(md) %in% a$id]; f0 <- input$scr_filter %||% "screen"
    if (!nrow(a) || !(f0 %in% c("screen", "undecided")) || length(md) < nrow(a)) return(NULL)
    k <- table(factor(md, c("include", "maybe", "exclude"))); nd <- sum(disc_ids() %in% a$id)
    num <- function(v, lab) div(class = "scr-ad-n", tags$b(pm_fmt(v)), span(lab))
    div(class = "scr-alldone", div(class = "scr-ad-card",
      tags$h2(sprintf("All %s records screened", pm_fmt(nrow(a)))),
      div(class = "scr-ad-nums", num(k[["include"]], "included"), num(k[["maybe"]], "maybe"), num(k[["exclude"]], "excluded")),
      if (nd > 0) p(class = "scr-ad-p", sprintf("%s of these records %s marked for discussion (a mark on top of the decision, not a fourth group).", pm_fmt(nd), if (nd == 1) "is" else "are")),
      p(class = "scr-ad-p", if (k[["maybe"]] + nd > 0) "Settle the records marked Maybe or for discussion, then read the included ones in full." else "The included records go on to the full-text reading."),
      div(class = "scr-ad-btns",
        tags$button(type = "button", class = "btn btn-primary", onclick = "ovGo('screen','ft')", HTML("Go to Full text &rarr;")),
        tags$button(type = "button", class = "btn btn-outline-primary", onclick = scr_js("scr_filter", "'all'"), "See all records"))))
  })
  output$scr_list <- renderUI({
    i <- ids(); a <- active(); md <- my_dec(); n <- length(i)
    if (!n) return(div(style = "padding:16px;font-size:14px;color:#52606D", "No records match this filter."))
    p <- min(page(), max(1L, ceiling(n / SCR_PAGE))); s <- (p - 1) * SCR_PAGE + 1; e <- min(n, p * SCR_PAGE); sel <- i[s:e]
    rr <- a[match(sel, a$id), ]; ko <- kw_out(); disc <- disc_ids(); v <- verdict(); blind <- isTRUE(input$scr_blind %||% TRUE) && n_rev() > 1
    CIR <- "flex:0 0 auto;width:22px;height:22px;border-radius:50%;box-sizing:border-box;display:flex;align-items:center;justify-content:center;font-size:13px;font-weight:700;"
    rows <- lapply(seq_len(nrow(rr)), function(k) { x <- rr[k, ]; d <- md[as.character(x$id)]; dd <- if (is.na(d)) "" else d; on <- identical(cur(), x$id)
      cf <- !blind && identical(unname(v[as.character(x$id)]), "conflict")
      cs <- if (cf) paste0(CIR, "background:#FBE7EA;color:#B01E32;border:2px solid #EDB4BC") else switch(dd, include = paste0(CIR, "background:#0E7C6B;color:#fff"), maybe = paste0(CIR, "background:#FDF1D6;color:#7A4F00"),
        exclude = paste0(CIR, "background:#E6EBF0;color:#52606D"), if (on) paste0(CIR, "background:#F2B84B;color:#0F1B27") else paste0(CIR, "background:#fff;color:#52606D;border:2px solid #C5CFDA"))
      ch <- if (cf) "≠" else switch(dd, include = "✓", maybe = "?", exclude = "×", "")
      pc <- hits(tolower(paste(x$title, x$abstract)), ko) > 0; info <- ta_info(x); pr <- info$item$prob
      au <- paste(c(sub("[;,].*", "", x$authors), x$year)[nzchar(c(sub("[;,].*", "", x$authors), x$year))], collapse = " · ")
      div(class = "pm-row", onclick = scr_js("scr_pick", x$id), style = paste0("display:flex;align-items:center;gap:10px;padding:11px 16px;border-bottom:1px solid #EDF0F4;cursor:pointer;", if (on) "background:#FFF8E6;box-shadow:inset 3px 0 0 #F2B84B;"),
        span(style = cs, ch),
        span(style = "display:flex;flex-direction:column;gap:3px;min-width:0;flex:1 1 auto", span(style = "font-size:14px;font-weight:700;white-space:nowrap;overflow:hidden;text-overflow:ellipsis", x$title),
          span(style = "display:flex;align-items:center;gap:6px;min-width:0;font-size:13px;color:#52606D", span(style = "overflow:hidden;text-overflow:ellipsis;white-space:nowrap;min-width:0", au), ta_type_chip(info))),
        span(style = "flex:0 0 auto;display:flex;flex-direction:column;align-items:flex-end;gap:3px",
          if (!is.null(pr)) ta_prob_chip(pr),
          if (x$id %in% disc) span(style = "font-size:12px;font-weight:700;color:#6B4FA3", title = "In the Discussion list", "D"),
          if (pc) span(style = "font-size:12px;font-weight:700;color:#B01E32", `aria-label` = "possible conflict with PICOT", title = "Words you asked to leave out appear in this record", "!"))) })
    div(rows, div(style = "display:flex;align-items:center;justify-content:space-between;padding:10px 16px;font-size:14px;color:#33424F",
      tags$button(type = "button", style = "border:0;background:transparent;font-family:inherit;font-size:14px;color:#1E3A5F;font-weight:700;cursor:pointer", onclick = scr_js("scr_pg", "{d: -1}"), "‹ Previous"),
      span(sprintf("%s–%s of %s", pm_fmt(s), pm_fmt(e), pm_fmt(n))),
      tags$button(type = "button", style = "border:0;background:transparent;font-family:inherit;font-size:14px;color:#1E3A5F;font-weight:700;cursor:pointer", onclick = scr_js("scr_pg", "{d: 1}"), "Next ›")))
  })

  qraw <- debounce(reactive({ lapply(setNames(names(QFIELDS), names(QFIELDS)), function(k) input[[paste0("q_", k)]] %||% "") }), 600)
  # the boxes update their own fields only: the rest of the question (set-up, synonyms) stays
  observe({ z <- qraw(); S$q <- utils::modifyList(isolate(S$q) %||% list(), z) })
  # the question as everything reads it: the boxes plus the synonyms confirmed for each part
  qin <- reactive({ z <- qraw(); sq <- S$q; for (k in c("p", "i", "c", "o", "t")) z[[paste0("syn_", k)]] <- as.character(sq[[paste0("syn_", k)]] %||% ""); z })
  kw_in <- reactive({ q <- qin(); paste(c(unlist(q[c("p", "i", "c", "o", "t", "k")]), unlist(lapply(c("p", "i", "c", "o", "t"), function(k) q_syn(q, k)))), collapse = ",") })
  kw_out <- reactive(qin()$x %||% "")
  # ---- synonyms of each PICOT part: suggested by the AI (from the PICOT and the search strings), kept only when the reviewer confirms
  syn_get <- function(k, what = "syn") { v <- as.character(S$q[[paste0(what, "_", k)]] %||% ""); z <- trimws(strsplit(v, "|", fixed = TRUE)[[1]]); unique(z[nzchar(z)]) }
  syn_set <- function(k, terms, what = "syn") { qq <- S$q; qq[[paste0(what, "_", k)]] <- paste(unique(terms[nzchar(terms)]), collapse = "|"); S$q <- qq }
  syn_busy <- reactiveVal(FALSE); syn_err <- reactiveVal(""); syn_runner <- NULL
  syn_meta <- reactive(tryCatch(jsonlite::fromJSON(S$q$syn_meta %||% "{}", simplifyVector = FALSE), error = function(e) list()))
  syn_m <- function(t) { m <- syn_meta()[[tolower(t)]]; if (is.list(m)) m else list() }
  syn_n <- function(t) { v <- unname(syn_counts()[tolower(t)]); if (!length(v) || is.na(v[1])) 0L else as.integer(v[1]) }
  # in how many of the review's records each listed or suggested term appears (title or abstract)
  syn_counts <- reactive({ a <- active(); txt <- tolower(paste(a$title, a$abstract)); tt <- unique(tolower(unlist(lapply(c("p", "i", "c", "o", "t"), function(k) c(syn_get(k), syn_get(k, "sug"))))))
    if (!length(tt) || !length(txt)) return(integer())
    stats::setNames(vapply(tt, function(z) sum(grepl(paste0("(?<![a-z0-9])", q_rx(z)), txt, perl = TRUE)), 0L), tt) })
  for (k0 in c("p", "i", "c", "o", "t")) local({ k <- k0
    output[[paste0("scr_syn_", k)]] <- renderUI({
      nk <- function(x) gsub("[^a-z0-9]", "", tolower(x))
      have <- syn_get(k); sug <- syn_get(k, "sug"); sug <- sug[!(nk(sug) %in% nk(c(have, syn_get(k, "no"))))]; main <- trimws(as.character(qin()[[k]] %||% ""))
      if (!nzchar(main) && !length(have)) return(NULL)
      # the best supported first: used in the review's records, then in PubMed
      if (length(sug)) { sc <- vapply(sug, function(t) syn_n(t) * 1e6 + as.numeric(syn_m(t)$pm %||% 0), 0); sug <- sug[order(-sc)] }
      js <- function(inp, t) scr_js(inp, sprintf("{k: '%s', t: %s, r: Math.random()}", k, as.character(jsonlite::toJSON(t, auto_unbox = TRUE))))
      div(class = "syn-row",
        span(class = "syn-lab", "Also written as"),
        lapply(have, function(t) span(class = "syn-chip", title = sprintf("In %d of your records", syn_n(t)), t, span(class = "n", syn_n(t)), tags$button(type = "button", class = "x", title = "Remove", `aria-label` = paste("Remove", t), onclick = js("syn_rm", t), HTML("&times;")))),
        lapply(sug, function(t) { n <- syn_n(t); m <- syn_m(t); pm <- suppressWarnings(as.integer(m$pm %||% NA)); kd <- as.character(m$kind %||% "")
          weak <- n == 0 && !is.na(pm) && pm == 0
          tip <- paste0(if (nzchar(m$why %||% "")) paste0(m$why, "\n") else "", sprintf("In %d of your records", n), if (!is.na(pm)) sprintf(" \u00b7 %s PubMed articles use it", format(pm, big.mark = ",")) else "", "\n+ keeps it, \u00d7 drops it.")
          span(class = paste("syn-chip sug", if (weak) "none"), title = tip,
            if (nzchar(kd)) span(class = paste("kd", kd), unname(SYN_KINDS[kd] %||% kd)),
            tags$button(type = "button", class = "add", onclick = js("syn_acc", t), paste("+", t)),
            span(class = "n", title = "Your records", n), if (!is.na(pm)) span(class = "pm", title = "PubMed articles", if (pm >= 1000) sprintf("%.1fk", pm / 1000) else pm),
            tags$button(type = "button", class = "x", `aria-label` = paste("Drop", t), onclick = js("syn_no", t), HTML("&times;"))) }),
        if (length(sug) > 1) tags$button(type = "button", class = "syn-all", onclick = js("syn_acc_all", ""), sprintf("Keep all %d", length(sug))),
        tags$input(type = "text", class = "syn-in", placeholder = "+ add a term", `aria-label` = paste("Add a synonym for", QFIELDS[[k]]$label),
          onkeydown = sprintf("if(event.key==='Enter'){event.preventDefault(); if($.trim(this.value)) Shiny.setInputValue('syn_add', {k: '%s', t: this.value, r: Math.random()}, {priority:'event'}); this.value='';}", k)))
    }) })
  observeEvent(input$syn_add, { k <- input$syn_add$k; t <- substr(trimws(as.character(input$syn_add$t)), 1, 80); req(k %in% c("p", "i", "c", "o", "t"), nzchar(t)); syn_set(k, c(syn_get(k), unlist(strsplit(t, "\\s*[;|]\\s*")))) })
  observeEvent(input$syn_rm, { k <- input$syn_rm$k; req(k %in% c("p", "i", "c", "o", "t")); t <- as.character(input$syn_rm$t); syn_set(k, setdiff(syn_get(k), t)); syn_set(k, c(syn_get(k, "no"), t), "no") })
  observeEvent(input$syn_acc, { k <- input$syn_acc$k; req(k %in% c("p", "i", "c", "o", "t")); syn_set(k, c(syn_get(k), as.character(input$syn_acc$t))) })
  observeEvent(input$syn_acc_all, { k <- input$syn_acc_all$k; req(k %in% c("p", "i", "c", "o", "t")); nk <- function(x) gsub("[^a-z0-9]", "", tolower(x)); sg <- syn_get(k, "sug")
    syn_set(k, c(syn_get(k), sg[!(nk(sg) %in% nk(c(syn_get(k), syn_get(k, "no"))))])) })
  observeEvent(input$syn_no, { k <- input$syn_no$k; req(k %in% c("p", "i", "c", "o", "t")); syn_set(k, c(syn_get(k, "no"), as.character(input$syn_no$t)), "no") })
  output$scr_syn_ai <- renderUI({
    q <- qin(); has <- any(nzchar(trimws(vapply(c("p", "i", "c", "o", "t"), function(k) as.character(q[[k]] %||% ""), ""))))
    if (!has) return(NULL)
    nk <- function(x) gsub("[^a-z0-9]", "", tolower(x)); nsug <- sum(vapply(c("p", "i", "c", "o", "t"), function(k) sum(!(nk(syn_get(k, "sug")) %in% nk(c(syn_get(k), syn_get(k, "no"))))), 0L))
    ready <- !is.null(ai) && isTRUE(ai$ready())
    div(class = "syn-ai",
      if (syn_busy()) span(class = "syn-ai-st", span(class = "pm-spin", `aria-hidden` = "true"), "Looking for synonyms\u2026")
      else tags$button(type = "button", class = "syn-ai-btn", title = if (ready) "The AI lists the synonyms, abbreviations and other names authors use for each part, from your PICOT and your search strings. You keep only the ones you agree with." else if (is.null(ai)) "The AI is not available." else ai$reason(),
        onclick = if (ready) scr_js("syn_ai", "Math.random()") else "document.getElementById('ai_open') && document.getElementById('ai_open').click()",
        HTML('<svg width="14" height="14" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round" stroke-linejoin="round" aria-hidden="true"><path d="M12 3l1.8 5.2L19 10l-5.2 1.8L12 17l-1.8-5.2L5 10l5.2-1.8z"></path></svg>'),
        if (nsug + sum(vapply(c("p", "i", "c", "o", "t"), function(k) length(syn_get(k)), 0L)) > 0) "Suggest more synonyms" else "Suggest synonyms"),
      if (!syn_busy()) span(class = "syn-ai-st", if (nzchar(syn_err())) span(style = "color:#8A1C2B", syn_err()) else if (nsug) sprintf("%d suggestions below. Gray number: your records that use it; blue: PubMed articles. Hover a name for why.", nsug) else "Other names authors use, so a paper that says them still counts."))
  })
  syn_get_runner <- function() {
    r <- getOption("ponderis.ai_runner")
    if (identical(r, "sync")) return(function(job, done) done(syn_run_job(job, transport = getOption("ponderis.ai_transport", ai_http_transport))))
    if (is.function(r)) return(r)
    if (is.null(syn_runner)) { dir <- normalizePath("."); waiting <- list()
      task <- ExtendedTask$new(function(job) mirai::mirai({ source(file.path(dir, "R", "helpers.R")); source(file.path(dir, "R", "ai_client.R")); syn_run_job(job) }, job = job, dir = dir))
      observeEvent(task$status(), { st <- task$status(); if (!st %in% c("success", "error") || !length(waiting)) return(); cb <- waiting[[1]]; waiting <<- waiting[-1]; cb(tryCatch(task$result(), error = function(e) NULL)) })
      syn_runner <<- function(job, done) { waiting[[length(waiting) + 1]] <<- done; task$invoke(job) } }
    syn_runner
  }
  observeEvent(input$syn_ai, {
    if (syn_busy() || is.null(ai) || !ai$ready()) return()
    q <- isolate(qin()); sm <- S$smeta; searches <- unlist(lapply(names(sm), function(n) { v <- trimws(as.character(sm[[n]]$str %||% "")); if (nzchar(v)) sprintf("%s: %s", n, v) else NULL }))
    # the records themselves: those kept at title and abstract first (title and the start of the abstract), then other titles
    a <- active(); md <- my_dec(); keep <- a$id %in% as.integer(names(md)[md %in% c("include", "maybe")])
    k1 <- which(keep); k2 <- which(!keep); k2 <- k2[order(-nchar(a$abstract[k2]))]
    recs <- c(vapply(utils::head(k1, 60), function(i) sprintf("- %s. %s", a$title[i], substr(gsub("[[:space:]]+", " ", a$abstract[i]), 1, 500)), ""),
              vapply(utils::head(k2, 200), function(i) sprintf("- %s", a$title[i]), ""))
    job <- list(q = q, searches = searches, records = recs, key = ai$key(), model = ai$model()); syn_busy(TRUE); syn_err("")
    syn_get_runner()(job, function(r) {
      syn_busy(FALSE)
      if (is.null(r)) r <- list(ok = FALSE, message = "The background worker stopped. Try again.")
      if (isTRUE(r$called)) ai$record_usage(r$usage, job$model)
      if (!isTRUE(r$ok)) { syn_err(as.character(r$message %||% "The AI could not suggest synonyms.")); return() }
      qq <- isolate(S$q); meta <- tryCatch(jsonlite::fromJSON(qq$syn_meta %||% "{}", simplifyVector = FALSE), error = function(e) list()); if (!is.list(meta)) meta <- list()
      for (k in names(r$terms)) { its <- r$terms[[k]]; tt <- vapply(its, `[[`, "", "term")
        old <- trimws(strsplit(as.character(qq[[paste0("sug_", k)]] %||% ""), "|", fixed = TRUE)[[1]]); qq[[paste0("sug_", k)]] <- paste(unique(c(old[nzchar(old)], tt)), collapse = "|")
        for (it in its) meta[[tolower(it$term)]] <- list(kind = it$kind, why = it$why, pm = if (is.na(it$pm %||% NA)) NULL else it$pm) }
      qq$syn_meta <- as.character(jsonlite::toJSON(meta, auto_unbox = TRUE, null = "null")); S$q <- qq
    })
  })
  QCLS <- c(p = "kw-p", i = "kw-i", c = "kw-c", o = "kw-o", t = "kw-t", k = "kw-k", x = "kw-out")
  highlight <- function(txt, q, extra = NULL) {
    h <- htmltools::htmlEscape(gsub("[[:space:]]+", " ", txt))
    tb <- do.call(rbind, lapply(names(QCLS), function(k) { w <- q_words(q, k); if (length(w)) data.frame(w = tolower(htmltools::htmlEscape(w)), cls = QCLS[[k]], stringsAsFactors = FALSE) }))
    # the words that tell the study type (case report, meta-analysis, ...) get their own outline
    if (!is.null(extra) && length(extra$w)) tb <- rbind(tb, data.frame(w = tolower(htmltools::htmlEscape(extra$w)), cls = extra$cls, stringsAsFactors = FALSE))
    if (is.null(tb) || !nrow(tb)) return(HTML(h))
    tb <- tb[!duplicated(tb$w), , drop = FALSE]; tb <- tb[order(-nchar(tb$w)), , drop = FALSE]
    esc <- vapply(tb$w, q_rx, "")
    m <- gregexpr(paste0("(?<![A-Za-z0-9])(", paste(esc, collapse = "|"), ")[A-Za-z]*"), h, ignore.case = TRUE, perl = TRUE)
    regmatches(h, m) <- lapply(regmatches(h, m), function(z) vapply(z, function(y) { yl <- gsub("[- ]", "", q_nz(tolower(y))); j <- which(startsWith(yl, gsub("[- ]", "", q_nz(tb$w)))); cl <- if (length(j)) tb$cls[j[1]] else tb$cls[1]; sprintf("<span class=\"%s\"%s>%s</span>", cl, if (identical(cl, "kw-out")) sprintf(" title=\"Your protocol says to leave out: %s\"", y) else "", y) }, ""))
    HTML(h)
  }

  # ---- study type and the AI triage of every abstract
  ta_state <- reactiveValues(queue = list(), busy = FALSE, err = "", tried = character(), stop = FALSE, t0 = NULL, n0 = 0L, total = 0L)
  ta_runner <- NULL
  ta_ai_ready <- function() !is.null(ai) && isTRUE(ai$ready())
  ta_has_q <- reactive({ q <- qin(); any(nzchar(trimws(vapply(c("p", "i", "c", "o", "t"), function(k) as.character(q[[k]] %||% ""), ""))))})
  ta_qkey <- reactive({ q <- qin(); paste(vapply(c("p", "i", "c", "o", "t", "x"), function(k) paste0(trimws(as.character(q[[k]] %||% "")), if (k != "x") q_syn_line(q, k) else ""), ""), collapse = "\u001f") })
  ta_item <- function(id) ta_item_from_json(S$taai[[as.character(id)]])
  ta_info <- function(x) {
    lt <- ta_local_type(x$title, x$abstract); it <- ta_item(x$id)
    # once the AI has read the record its type wins, and "unclear" (not sure) shows no type at all
    ty <- if (!is.null(it)) it$type %||% "unclear" else lt$type
    ph <- if (identical(ty, lt$type)) lt$phrase else character()
    list(type = ty, phrase = ph, out = ta_type_is_out(ty, ph, kw_out()), item = it)
  }
  ta_prob_chip <- function(p) { col <- if (p >= 70) c("#0E7C6B", "#E1F3EF") else if (p >= 40) c("#7A4F00", "#FDF1D6") else c("#7A1626", "#FBE7EA")
    span(style = sprintf("flex:0 0 auto;font-size:12px;font-weight:700;color:%s;background:%s;border-radius:999px;padding:2px 8px", col[1], col[2]), title = "AI estimate that this record fits your PICOT", paste0(p, "%")) }
  # the words to outline in the abstract: the ones that tell the study type, and what the AI found for each part of the PICOT
  ta_marks <- function(info) {
    w <- character(); cl <- character()
    if (length(info$phrase)) { w <- info$phrase; cl <- rep(if (info$out) "kw-tyout" else "kw-ty", length(w)) }
    for (k in c("p", "i", "c", "o", "t")) { z <- info$item$parts[[k]]$qt %||% ""; if (nzchar(z)) { w <- c(w, z); cl <- c(cl, paste0("kw-", k)) } }
    if (length(w)) list(w = w, cls = cl) else NULL
  }
  ta_type_chip <- function(info) if (!identical(info$type, "unclear")) span(style = ta_chip_style(info$type, info$out), title = if (info$out) "A kind of study you asked to leave out" else "Kind of study", if (info$out) "! ", TA_TYPE_LABEL[[info$type]])
  # the AI reads the records still to screen; the ones already decided only when asked ("all")
  ta_all <- reactiveVal(FALSE)
  ta_todo <- reactive({ a <- active(); md <- my_dec(); a$id[!(as.character(a$id) %in% names(md))] })
  ta_pending <- reactive({ a <- active(); ids <- if (isTRUE(ta_all())) a$id else ta_todo(); ids[!(as.character(ids) %in% names(S$taai)) & !(as.character(ids) %in% ta_state$tried)] })
  # what a reading costs, at the prices the app uses (about 800 tokens in and 280 out per abstract, measured on real runs)
  ta_cost <- function(k) { pr <- AI_PRICES[[TA_MODEL]] %||% c(2, 10); v <- k * (800 * pr[1] + 280 * pr[2]) / 1e6; if (v < 0.01) "under $0.01" else sprintf("about $%.2f", v) }
  ta_n_done <- reactive({ a <- active(); sum(as.character(a$id) %in% names(S$taai)) })
  ta_norm <- function(x) gsub("\\s*([<>=%])\\s*", "\\1", gsub("\\s+", " ", trimws(gsub("[^a-z0-9<>=% ]+", " ", tolower(x)))))
  ta_changed <- reactive({ k <- S$taai[["_q"]]; if (is.null(k) || length(S$taai) < 2) return(character())
    old <- strsplit(as.character(k), "\u001f", fixed = TRUE)[[1]]; cur <- strsplit(ta_qkey(), "\u001f", fixed = TRUE)[[1]]; nm <- c("p", "i", "c", "o", "t", "x")
    length(old) <- length(cur) <- 6; old[is.na(old)] <- ""; cur[is.na(cur)] <- ""
    nm[ta_norm(old) != ta_norm(cur)] })
  ta_stale <- reactive(length(ta_changed()) > 0)
  ta_get_runner <- function() {
    r <- getOption("ponderis.ai_runner")
    if (identical(r, "sync")) return(function(job, done) done(ta_run_job(job, transport = getOption("ponderis.ai_transport", ai_http_transport))))
    if (is.function(r)) return(r)
    if (is.null(ta_runner)) ta_runner <<- ta_runner_mirai()
    ta_runner
  }
  ta_pump <- function() {
    q <- isolate(ta_state$queue); if (!length(q) || isolate(ta_state$busy)) return(invisible())
    ids_ <- q[[1]]; ta_state$queue <- q[-1]
    a <- isolate(active()); a <- a[match(ids_, a$id), , drop = FALSE]; a <- a[!is.na(a$id), , drop = FALSE]
    if (!nrow(a)) return(ta_pump())
    ta_state$busy <- TRUE
    qq <- isolate(qin()); key <- isolate(ta_qkey())
    job <- list(recs = data.frame(id = a$id, title = a$title, abstract = a$abstract, stringsAsFactors = FALSE), q = lapply(qq[c("p", "i", "c", "o", "t", "x", "syn_p", "syn_i", "syn_c", "syn_o", "syn_t")], function(z) as.character(z %||% "")), key = isolate(ai$key()), model = TA_MODEL)
    ta_get_runner()(job, function(r) {
      if (is.null(r)) r <- list(ok = FALSE, message = "The background worker stopped unexpectedly. Try again.", called = FALSE)
      if (isTRUE(r$called) && !is.null(r$usage)) ai$record_usage(r$usage, job$model)
      if (isTRUE(r$ok) && identical(isolate(ta_qkey()), key)) {
        z <- isolate(S$taai); z[["_q"]] <- key
        for (nm in names(r$results)) z[[nm]] <- ta_item_to_json(r$results[[nm]])
        S$taai <- z
      } else if (!isTRUE(r$ok)) { ta_state$err <- as.character(r$message %||% "The AI could not read these abstracts."); ta_state$queue <- list() }
      ta_state$busy <- FALSE
      if (isTRUE(r$ok) && !identical(isolate(input$scr_sort), "rel")) updateSelectInput(session, "scr_sort", selected = "rel")   # most likely to be included first, from the first answers on
      ta_pump()
    })
  }
  ta_start <- function(ids_) {
    ids_ <- ids_[!is.na(ids_)]; if (!length(ids_) || !ta_ai_ready()) return(invisible())
    z <- isolate(S$taai); z[["_q"]] <- isolate(ta_qkey()); S$taai <- z
    ta_state$tried <- union(isolate(ta_state$tried), as.character(ids_)); ta_state$stop <- FALSE; ta_state$err <- ""
    if (!isTRUE(isolate(ta_state$busy)) && !length(isolate(ta_state$queue))) { ta_state$t0 <- Sys.time(); ta_state$n0 <- isolate(ta_n_done()); ta_state$total <- length(ids_) } else ta_state$total <- isolate(ta_state$total) + length(ids_)
    ta_state$queue <- c(isolate(ta_state$queue), split(ids_, ceiling(seq_along(ids_) / TA_BATCH)))
    ta_pump()
  }
  # a project the AI has already read opens with the records most likely to be included first
  observeEvent(list(S$project_id, input$mode), {
    if (identical(input$mode, "screen") && isolate(ta_n_done()) > 0 && !identical(isolate(input$scr_sort), "rel")) updateSelectInput(session, "scr_sort", selected = "rel")
  }, ignoreInit = TRUE)
  observeEvent(input$scr_ai_go, {
    act <- input$scr_ai_go$a
    if (identical(act, "stop")) { ta_state$queue <- list(); ta_state$stop <- TRUE; return() }
    if (identical(act, "all")) ta_all(TRUE)
    if (identical(act, "again")) { ids <- as.character(if (isTRUE(ta_all())) isolate(active())$id else ta_todo()); z <- S$taai; z[ids] <- NULL; z[["_q"]] <- NULL; S$taai <- z; ta_state$tried <- character() }
    if (identical(act, "retry")) ta_state$tried <- setdiff(ta_state$tried, setdiff(as.character(isolate(active())$id), names(S$taai)))
    ta_state$err <- ""; ta_state$stop <- FALSE
    ta_start(ta_pending())
  })

  # ---- Title & abstract, top right: the AI analysis of every abstract (chance of fitting, PICOT highlighted, study type, what to leave out),
  # with its progress and the time left
  output$scr_aictl <- renderUI({
    a <- active(); n <- nrow(a); nd <- ta_n_done(); ready <- ta_ai_ready(); has_q <- ta_has_q()
    busy <- ta_state$busy || length(ta_state$queue) > 0; ch <- ta_changed(); stale <- length(ch) > 0; left <- max(0L, n - nd)
    if (busy) invalidateLater(3000)
    ico <- HTML('<svg width="16" height="16" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="1.9" stroke-linecap="round" stroke-linejoin="round" aria-hidden="true"><path d="M12 3l1.8 5.2L19 10l-5.2 1.8L12 17l-1.8-5.2L5 10l5.2-1.8z"></path></svg>')
    tip <- "The AI reads every title and abstract against your PICOT: the chance that the record fits, the parts of the PICOT highlighted in the text, the study type (only when it is sure) and what you asked to leave out. It estimates, you decide."
    # the button never leaves the row. When the AI cannot run it still shows, and a click says what is missing
    js_go <- function(act) scr_js("scr_ai_go", sprintf("{a: '%s', r: Math.random()}", act))
    js <- function(act) if (!has_q) paste0(pm_go("import"), "; return false;") else if (!ready) "document.getElementById('ai_open') && document.getElementById('ai_open').click()" else js_go(act)
    why <- if (!has_q) "Write your PICOT in Import first." else if (!ready) (if (is.null(ai)) "The AI is not available." else ai$reason()) else tip
    btn <- function(lbl, act, cls = "") tags$button(type = "button", class = paste("scr-aibtn", cls, if (!has_q || !ready) "need"), title = why, onclick = js(act), ico, lbl)
    note <- function(...) span(class = "scr-ainote", ...)
    parts <- c(p = "Population", i = "Intervention", c = "Comparator", o = "Outcomes", t = "Time or design", x = "Leave out")
    if (busy) {
      tot <- max(1L, ta_state$total); done_run <- max(0L, nd - ta_state$n0)
      el <- if (!is.null(ta_state$t0)) as.numeric(difftime(Sys.time(), ta_state$t0, units = "secs")) else 0
      eta <- if (done_run > 0) el / done_run * max(0, tot - done_run) else NA_real_
      fmt_t <- function(s) if (!is.finite(s)) "estimating the time\u2026" else if (s < 60) "less than a minute left" else if (s < 3600) sprintf("about %d min left", ceiling(s / 60)) else sprintf("about %.1f h left", s / 3600)
      return(div(class = "scr-aictl run", div(class = "scr-aihd", span(class = "pm-spin", `aria-hidden` = "true"), tags$b(sprintf("Analyzing %s of %s", pm_fmt(min(done_run, tot)), pm_fmt(tot))),
          tags$button(type = "button", class = "scr-aistop", onclick = js_go("stop"), "Stop")),
        div(class = "scr-aibar run", div(style = sprintf("width:%.1f%%", 100 * min(1, done_run / tot)))), div(class = "scr-aisub", fmt_t(eta), " \u00b7 you can keep screening")))
    }
    body <- if (nzchar(ta_state$err) && ready) tagList(note(class = "scr-ainote err", title = ta_state$err, "The last run stopped"), btn("Try again", "retry"))
      else if (stale && nd > 0) tagList(note(class = "scr-ainote warn", title = sprintf("Changed since the AI read the abstracts: %s. The highlights and the chances still follow the old PICOT.", paste(parts[ch], collapse = ", ")),
          span(class = "dot"), tags$b("PICOT changed"), span(class = "lt", lapply(names(parts), function(k) span(class = if (k %in% ch) "on", if (k == "x") "\u2205" else toupper(k))))), btn("Analyze again", "again"))
      else { td <- as.character(ta_todo()); ntd <- length(td); dtd <- sum(td %in% names(S$taai)); ltd <- ntd - dtd
        if (ltd <= 0) tagList(note(class = "scr-ainote ok", if (ntd) sprintf("\u2713 All %s to screen analyzed", pm_fmt(ntd)) else "\u2713 Nothing left to screen"),
          if (n > nd) tags$button(type = "button", class = "scr-ailnk2", title = sprintf("Also the %s records you already decided", pm_fmt(n - nd)), onclick = js_go("all"), "Decided too"),
          btn("Analyze again", "again", "ghost"))
        else if (dtd > 0) tagList(note(sprintf("%s of %s to screen analyzed", pm_fmt(dtd), pm_fmt(ntd))), btn(sprintf("Analyze the other %s", pm_fmt(ltd)), "start"))
        else btn(sprintf("Analyze %s to screen", pm_fmt(ltd)), "start") }
    div(class = "scr-aictl", body)
  })

  # ---- Import: the button that makes the AI read every abstract against the PICOT (needs the databases and the PICOT)
  output$scr_imp_ai <- renderUI({
    a <- active(); n <- nrow(a); has_src <- nrow(S$sources) > 0; has_q <- ta_has_q(); ready <- ta_ai_ready(); nd <- ta_n_done()
    busy <- ta_state$busy || length(ta_state$queue) > 0; done <- n > 0 && nd >= n && !isTRUE(ta_stale())
    why <- if (!has_src) "Add at least one database first." else if (!has_q) "Write your PICOT above first." else if (!ready) (if (is.null(ai)) "The AI is not available." else ai$reason()) else ""
    can <- !nzchar(why)
    # the analysis is started in Title & abstract (top right): here the buttons lead there
    act <- function(lbl, a_) tags$button(type = "button", style = paste0(PM_PRI, ";width:100%"), onclick = pm_go("ta"), "Open Title & abstract to analyze")
    tags$section(style = paste0(PM_CARD, ";padding:20px;display:flex;flex-direction:column;gap:12px"),
      div(style = "display:flex;align-items:center;gap:8px", HTML('<svg width="18" height="18" viewBox="0 0 24 24" fill="none" stroke="#1E3A5F" stroke-width="1.8" stroke-linecap="round" stroke-linejoin="round" aria-hidden="true"><path d="M12 3l1.8 5.2L19 10l-5.2 1.8L12 17l-1.8-5.2L5 10l5.2-1.8z"></path></svg>'), tags$strong(style = "font-size:17px", "AI reading of the abstracts")),
      div(style = "font-size:14px;line-height:1.5;color:#33424F", "The AI reads every abstract against your PICOT, highlights what matches in each one, names the kind of study when it is sure and puts the most compatible records first. It estimates, you decide. Start it in Title & abstract, top right, where you also see its progress."),
      if (busy) div(style = "display:flex;flex-direction:column;gap:10px",
        div(style = "display:flex;align-items:center;gap:10px;font-size:15px;font-weight:700;color:#14293F", span(class = "pm-spin", `aria-hidden` = "true"), sprintf("Reading abstracts · %s of %s", pm_fmt(nd), pm_fmt(n))),
        div(style = "height:8px;background:#C5D3E3;border-radius:999px;overflow:hidden", div(style = sprintf("width:%.1f%%;height:100%%;background:#1E3A5F;transition:width .4s", if (n) 100 * nd / n else 0))),
        div(style = "font-size:13px;color:#52606D", "You can keep working. It goes on in the background."),
        tags$button(type = "button", style = paste0(PM_OUT, ";padding:8px 14px"), onclick = scr_js("scr_ai_go", "{a: 'stop', r: Math.random()}"), "Stop"))
      else if (nzchar(ta_state$err)) tagList(div(style = "background:#FBE7EA;border-radius:10px;padding:10px 12px;font-size:14px;color:#5E0C19", ta_state$err), act("Try again", "retry"))
      else if (done) tagList(div(style = "display:flex;gap:10px;font-size:14px;line-height:1.45;color:#0B4F44", span(style = "font-weight:700", `aria-hidden` = "true", HTML("&#10003;")), span(sprintf("All %s abstracts were read. Open Title & abstract: the most compatible come first.", pm_fmt(n)))),
        tags$button(type = "button", style = paste0(PM_OUT, ";width:100%"), onclick = scr_js("scr_ai_go", "{a: 'again', r: Math.random()}"), "Read again"))
      else tagList(if (isTRUE(ta_stale())) div(style = "font-size:14px;color:#7A4F00;background:#FDF1D6;border-radius:10px;padding:8px 12px", "Your PICOT changed since the last reading."),
        if (can) act(if (isTRUE(ta_stale())) "Read again with the new PICOT" else if (nd) "Read the rest with AI" else "Read the abstracts with AI", if (isTRUE(ta_stale())) "again" else "start")
        else tagList(tags$button(type = "button", disabled = NA, style = paste0(PM_PRI, ";width:100%;opacity:.45;cursor:not-allowed"), "Read the abstracts with AI"), div(style = "font-size:13px;color:#52606D;line-height:1.4", why))))
  })
  side_tab <- reactiveVal("picot")
  observeEvent(input$scr_side_tab, side_tab(input$scr_side_tab))
  # ---- the record on the left: the card with the abstract stays in place, the decision and the notes scroll below it
  rv <- reactiveValues(reason = "", tags = character(), note = "")
  observeEvent(cur(), {
    id <- cur(); if (is.na(id)) return()
    d <- isolate(S$dec[S$dec$id == id & S$dec$stage == "ta" & S$dec$reviewer == me(), , drop = FALSE])
    rv$reason <- if (nrow(d)) d$reason[1] else ""; rv$note <- if (nrow(d)) d$note[1] else ""
    rv$tags <- if (nrow(d) && nzchar(d$tags[1])) setdiff(strsplit(d$tags[1], "\\|")[[1]], "Discussion") else character()
    session$sendCustomMessage("pm_scroll_top", list())
  }, ignoreNULL = TRUE)
  cur_rec <- reactive({ id <- cur(); if (is.na(id)) return(NULL); a <- active(); x <- a[match(id, a$id), ]; if (is.na(x$id)) NULL else x })
  mine_row <- function(id) { d <- S$dec[S$dec$id == id & S$dec$stage == "ta" & S$dec$reviewer == me(), , drop = FALSE]; if (nrow(d)) d[1, ] else NULL }
  dec_now <- function() { m <- mine_row(cur()); if (is.null(m)) "" else m$decision }
  qj <- function(x) as.character(jsonlite::toJSON(x, auto_unbox = TRUE))
  pm_badge <- function(k, size = 20) { z <- PM_COL[[k]]; span(style = sprintf("flex:0 0 auto;width:%dpx;height:%dpx;border-radius:6px;background:%s;color:%s;font-weight:700;font-size:13px;display:inline-flex;align-items:center;justify-content:center;box-shadow:inset 0 -2px 0 %s", size, size, z[2], z[3], z[3]), z[1]) }
  CARD <- paste0(PM_CARD, ";")

  output$scr_top <- renderUI({
    x <- cur_rec(); if (is.null(x)) return(div(style = paste0(CARD, "padding:22px;font-size:15px;color:#33424F"), "Choose a record in the list."))
    id <- x$id; d <- S$dec[S$dec$id == id & S$dec$stage == "ta", , drop = FALSE]; mine <- d[d$reviewer == me(), , drop = FALSE]
    v <- verdict()[as.character(id)]; others <- d[d$reviewer != me() & d$reviewer != "(resolved)" & nzchar(d$decision), , drop = FALSE]
    blind <- isTRUE(input$scr_blind %||% TRUE) && n_rev() > 1; conflict <- identical(unname(v), "conflict") && !blind
    dec <- if (nrow(mine) && nzchar(mine$decision)) mine$decision else ""; inDisc <- nrow(mine) > 0 && grepl("(^|\\|)Discussion($|\\|)", mine$tags[1])
    q <- qin(); lab <- function(z) c(include = "Included", maybe = "Maybe", exclude = "Excluded")[[z]]; info <- ta_info(x)
    jn <- pm_journal(x$journal); meta <- paste(c(sprintf("Record %s", pm_fmt(id)), jn, x$year)[nzchar(c("x", jn, x$year))], collapse = " · ")
    leg <- function(k, txt) span(style = "display:inline-flex;align-items:center;gap:6px;font-size:13px;color:#33424F", pm_badge(k), txt)
    abs <- if (nzchar(x$abstract)) highlight(x$abstract, q, ta_marks(info)) else tags$em("This record has no abstract.")
    btn <- function(idn, labl, key, col, dark, sel, click = NULL) tags$button(id = idn, type = "button", class = if (is.null(click)) "action-button", onclick = click,
      style = paste0("display:flex;flex-direction:column;align-items:center;justify-content:center;gap:2px;padding:10px 12px;border-radius:12px;cursor:pointer;font-family:inherit;min-height:60px;background:", col, ";color:#fff;border:2px solid ", col, ";", if (sel) paste0("box-shadow:0 0 0 3px #fff,0 0 0 5px ", dark, ";") else "opacity:.92;"),
      span(style = "font-size:18px;font-weight:700", paste0(if (sel) "✓ " else "", labl)), span(style = "font-size:13px;opacity:.85", paste("Press", key)))
    tagList(
      tags$article(style = paste0(CARD, "padding:14px 22px;display:flex;flex-direction:column;gap:8px;flex:1 1 0;min-height:0;overflow-y:auto"),
        div(style = "display:flex;align-items:center;gap:10px;flex-wrap:wrap;font-size:14px;color:#52606D;padding-top:2px", span(meta),
          tags$button(id = "scr_discbtn", type = "button", title = "Keep this paper for the Discussion section (press D)", onclick = scr_js("scr_disc_toggle", "Math.random()"),
            style = paste0("margin-left:auto;display:inline-flex;align-items:center;gap:8px;border-radius:10px;padding:6px 12px;cursor:pointer;font-family:inherit;font-size:14px;font-weight:700;border:2px solid #6B4FA3;", if (inDisc) "background:#6B4FA3;color:#fff" else "background:#EFEAF8;color:#4A2F86"),
            if (inDisc) "✓ Discussion" else "Discussion", span(style = "font-size:12px;font-weight:400;opacity:.8", "D"))),
        tags$h1(style = "margin:0;font-family:Literata,serif;font-weight:600;font-size:22px;line-height:1.3", highlight(x$title, q, ta_marks(info))),   # the PICOT is marked in the title too
        div(style = "font-size:15px;color:#33424F", x$authors),
        div(style = "font-size:13px;color:#52606D", paste("From", x$source), if (nzchar(x$doi)) tagList(" · ", tags$a(href = paste0("https://doi.org/", x$doi), target = "_blank", rel = "noopener", style = "color:#1E3A5F", paste("DOI", x$doi))), if (nzchar(x$pmid)) paste(" · PMID", x$pmid)),
        if (!identical(info$type, "unclear") || !is.null(info$item)) div(style = "display:flex;align-items:center;gap:8px;flex-wrap:wrap",
          if (!identical(info$type, "unclear")) tags$span(style = "font-size:14px;color:#52606D;display:inline-flex;align-items:center;gap:8px", "Study type", ta_type_chip(info)),
          if (!is.null(info$item)) div(style = "flex:1 1 220px;display:flex;align-items:center;gap:10px;background:#F3F5F8;border-radius:10px;padding:6px 12px;font-size:14px;color:#1B2A38", span(style = "flex:0 0 auto;font-size:12px;font-weight:700;color:#1E3A5F", "AI"),
            if (!is.null(info$item$prob)) ta_prob_chip(info$item$prob), span(info$item$sum))),
        div(style = "display:flex;gap:16px;align-items:center;flex-wrap:wrap;padding:10px 0;border-top:1px solid #EDF0F4;border-bottom:1px solid #EDF0F4",
          leg("p", "Population"), leg("i", "Intervention"), leg("c", "Comparator"), leg("o", "Outcome"), leg("t", "Time or design"),
          span(style = "display:inline-flex;align-items:center;gap:6px;font-size:13px;color:#33424F", span(class = "kw-ty", style = "font-size:12px", "Aa"), "Study type"),
          span(style = "display:inline-flex;align-items:center;gap:6px;font-size:13px;color:#33424F", span(style = "width:20px;height:20px;border-radius:6px;background:#F7D4DA;color:#5E0C19;font-weight:700;font-size:12px;display:inline-flex;align-items:center;justify-content:center", "!"), "Conflicts with your PICOT")),
        tags$p(style = "margin:0;padding-right:8px;font-size:18px;line-height:1.6;color:#1B2A38", abs)),
      ta_nav_row(),
      div(style = paste0(CARD, "flex:0 0 auto;padding:12px 16px;display:flex;flex-direction:column;gap:10px"),
        if (conflict) div(style = "background:#FDF1D6;border-radius:10px;padding:8px 12px;font-size:14px;color:#4A3200", "The reviewers disagree on this record. Pressing a button below settles it for the whole team."),
        if (!blind && nrow(others)) div(style = "display:flex;gap:8px;flex-wrap:wrap", lapply(seq_len(nrow(others)), function(i) span(style = "font-size:13px;background:#E6EDF5;color:#14293F;border-radius:999px;padding:3px 10px", others$reviewer[i], " ", tags$b(lab(others$decision[i]))))),
        div(style = "display:grid;grid-template-columns:repeat(3,minmax(0,1fr));gap:12px",
          btn("scr_inc", "Include", "I", "#0E7C6B", "#0B5E51", identical(dec, "include")), btn("scr_may", "Maybe", "M", "#B7791F", "#8A5A12", identical(dec, "maybe")),
          btn("scr_exc", "Exclude", "E", "#B01E32", "#861726", identical(dec, "exclude")))))
  })
  # keys, Save without deciding and Previous / Next scroll away with the page (only the abstract and the three decision buttons stay put)
  ta_nav_row <- function() div(style = "display:flex;align-items:center;gap:12px;flex-wrap:wrap;font-size:14px;color:#52606D;padding:0 2px",
    span("Keys: I include, M maybe, E exclude, D discussion, U undo, ← → move. Saved as you go."),
    tags$button(type = "button", style = "border:0;background:transparent;font-family:inherit;font-size:14px;color:#1E3A5F;text-decoration:underline;cursor:pointer", onclick = scr_js("scr_save_only", "Math.random()"), "Save without deciding"),
    span(style = "margin-left:auto;display:flex;gap:8px",
      tags$button(id = "scr_undobtn", type = "button", class = "dup-undo ta-undo", disabled = if (!length(ta_undo())) NA, title = "Undo the last decision (U)", onclick = scr_js("scr_undo", "Math.random()"), HTML("&#8630; Undo last decision")),
      tags$button(type = "button", style = paste0(PM_OUT, ";padding:9px 14px;font-size:14px"), onclick = scr_js("scr_step", "{d: -1}"), HTML("&larr; Previous")),
      tags$button(type = "button", style = paste0(PM_PRI, ";padding:9px 16px;font-size:14px"), onclick = scr_js("scr_step", "{d: 1}"), HTML("Next record &rarr;"))))

  output$scr_side <- renderUI({
    x <- cur_rec(); if (is.null(x)) return(NULL)
    mine <- mine_row(x$id); dec <- if (!is.null(mine)) mine$decision else ""
    q <- qin(); txt <- tolower(paste(x$title, x$abstract)); blind <- isTRUE(input$scr_blind %||% TRUE) && n_rev() > 1
    reason <- rv$reason; tg <- rv$tags; note <- isolate(rv$note)
    reasons <- div(style = "display:flex;flex-direction:column;gap:10px;padding-bottom:14px;border-bottom:1px solid #EDF0F4",
      div(style = "font-size:14px;font-weight:700;color:#33424F", if (identical(dec, "exclude")) "Reason for excluding" else "Exclude with a reason", span(style = "display:block;font-weight:400;font-size:13px;color:#52606D", if (identical(dec, "exclude")) "Optional. It is kept with the decision." else "One click excludes this record and moves on.")),
      div(style = "display:flex;flex-wrap:wrap;gap:8px", lapply(S$reasons, function(r) { on <- identical(reason, r)
          tags$button(type = "button", onclick = scr_js("scr_reason_pick", qj(r)), style = paste0("padding:9px 14px;border-radius:999px;font-family:inherit;font-size:14px;cursor:pointer;", if (on) "background:#1E3A5F;color:#fff;border:1.5px solid #1E3A5F;font-weight:700" else "background:#fff;color:#1B2A38;border:1.5px solid #C5CFDA"), r) }),
        tags$button(type = "button", style = "padding:9px 14px;border-radius:999px;font-family:inherit;font-size:14px;cursor:pointer;background:#fff;color:#1E3A5F;border:1.5px dashed #9FB2C5;font-weight:700", onclick = "$('#pm_addr').css('display','flex').find('input').focus(); $(this).hide()", "+ Add reason")),
      div(id = "pm_addr", style = "display:none;gap:8px;align-items:center;flex-wrap:wrap",
        tags$input(type = "text", placeholder = "Write the reason, for example: conference abstract only", style = "flex:1 1 280px;padding:9px 11px;border:1.5px solid #C5CFDA;border-radius:10px;font-size:15px;font-family:inherit;box-sizing:border-box",
          onkeydown = "if(event.key==='Enter'){event.preventDefault();$('#pm_addr button.add').click();}"),
        tags$button(type = "button", class = "add", style = "border:0;background:#1E3A5F;color:#fff;border-radius:10px;padding:10px 16px;font-family:inherit;font-size:14px;font-weight:700;cursor:pointer", onclick = "var v=$('#pm_addr input').val(); if($.trim(v)) Shiny.setInputValue('scr_reason_add', v, {priority:'event'})", "Add"),
        tags$button(type = "button", style = "border:0;background:transparent;color:#1E3A5F;font-family:inherit;font-size:14px;text-decoration:underline;cursor:pointer", onclick = "$('#pm_addr').hide().find('input').val('')", "Cancel")))
    ph <- picot_hits(txt, q); LABEL <- c(p = "POPULATION", i = "INTERVENTION", c = "COMPARATOR", o = "OUTCOME", t = "TIME / DESIGN")
    info <- ta_info(x); it <- info$item
    prow <- function(k) { set <- length(q_words(q, k)) > 0; h <- ph[[k]]; kok <- length(h) > 0; pt <- it$parts[[k]]
      chip <- function(txt, fg, bg) span(style = sprintf("font-size:12px;font-weight:700;color:%s;background:%s;border-radius:999px;padding:2px 9px;white-space:nowrap", fg, bg), txt)
      ch <- if (!is.null(pt)) { z <- ta_status_chip(pt$st); chip(z[[1]], z[[2]], z[[3]]) } else if (!set) chip("Not set", "#6B7B8B", "#F3F5F8") else if (kok) chip("Words found", "#0E7C6B", "#E1F3EF") else chip("Not found", "#7A4F00", "#FDF1D6")
      bad <- if (!is.null(pt)) pt$st %in% c("partial", "no") else (set && !kok)
      div(style = paste0("display:flex;flex-direction:column;gap:4px;padding:10px 12px;border-radius:12px;", if (bad) "background:#FFF8E6;border:1px solid #EBCB8B" else "background:#F8FAFC;border:1px solid #E6EBF0"),
        div(style = "display:flex;align-items:center;gap:8px;font-size:12px;font-weight:700;color:#33424F", pm_badge(k, 20), LABEL[[k]], span(style = "margin-left:auto", ch)),
        if (!is.null(pt) && nzchar(pt$tx)) div(style = "font-size:14px;line-height:1.35;color:#1B2A38", pt$tx),
        div(style = "font-size:13px;line-height:1.35;color:#52606D", if (!set) "Not set in Import" else if (kok) paste("Your words found:", paste(utils::head(h, 3), collapse = ", ")) else "None of your words are in the abstract")) }
    ko <- q_terms(q$x); out_h <- ko[vapply(ko, function(z) q_in(txt, z), TRUE)]
    typ <- div(style = paste0("display:flex;flex-direction:column;gap:5px;padding:10px 12px;border-radius:12px;", if (info$out) "background:#FDF1F3;border:1px solid #EDB4BC" else "background:#F8FAFC;border:1px solid #E6EBF0"),
      div(style = "display:flex;align-items:center;gap:8px;font-size:12px;font-weight:700;color:#33424F", "STUDY TYPE", span(style = "margin-left:auto", if (!identical(info$type, "unclear")) ta_type_chip(info) else span(style = "font-size:12px;color:#6B7B8B", "Not stated"))),
      if (info$out) div(style = "font-size:13px;color:#7A1626;font-weight:700", "You asked to leave this kind of study out."),
      div(style = "font-size:13px;line-height:1.35;color:#52606D", if (length(info$phrase)) HTML(sprintf("Found in the text: &ldquo;%s&rdquo;", htmltools::htmlEscape(info$phrase[1]))) else if (!is.null(it) && !identical(info$type, "unclear")) "Read by the AI, which is sure of it." else if (!is.null(it)) "The AI is not sure of the design, so none is shown. Read the abstract." else "No design words found in the title or abstract."))
    aihead <- if (!is.null(it)) div(style = "display:flex;align-items:center;gap:8px;background:#E6EDF5;border-radius:10px;padding:8px 12px;font-size:13px;color:#14293F", span(style = "font-weight:700", "AI"), if (!is.null(it$prob)) ta_prob_chip(it$prob), span(it$sum))
      else div(style = "font-size:13px;color:#52606D;line-height:1.4;padding:2px 2px", if (!ta_ai_ready()) "AI triage is off: this check uses your words only." else if (!ta_has_q()) "Write your PICOT in Import and the AI reads this abstract against it." else "The AI has not read this abstract yet.")
    picot <- tagList(aihead, typ, lapply(c("p", "i", "c", "o", "t"), prow),
      if (length(out_h)) div(style = "background:#FBE7EA;border-radius:12px;padding:11px 14px;font-size:14px;line-height:1.5;color:#5E0C19", tags$strong("Possible conflict. "),
        HTML(sprintf("The abstract mentions &ldquo;%s&rdquo;, and your protocol says to leave it out.", paste(htmltools::htmlEscape(utils::head(out_h, 3)), collapse = "&rdquo;, &ldquo;")))))
    other <- setdiff(S$reviewers, c(me(), "(resolved)"))
    notes <- div(style = "display:flex;flex-direction:column;gap:14px",
      div(style = "display:flex;align-items:center;gap:8px;flex-wrap:wrap", span(style = "font-size:14px;font-weight:700;color:#33424F", "Tags"),
        pm_tag_chips(setdiff(union(S$tags, tg), "Discussion"), tg, "scr_tag_add", "scr_tag_rm"),
        tags$button(type = "button", style = "border:1.5px dashed #9FB2C5;background:#fff;color:#1E3A5F;border-radius:999px;padding:4px 12px;font-family:inherit;font-size:14px;cursor:pointer", onclick = "$(this).hide().next().css('display','inline-flex').find('input').focus()", "+ New tag"),
        # the new tag is confirmed with the Add button or Enter; Esc or the cross closes the box
        span(class = "tag-new", style = "display:none;gap:6px;align-items:center", tags$input(type = "text", list = "pm_taglist", placeholder = "New tag", style = "padding:5px 10px;border:1.5px solid #C5CFDA;border-radius:999px;font-size:14px;font-family:inherit;width:170px",
            oninput = "$(this).siblings('.tag-ok').prop('disabled', !$.trim(this.value));",
            onkeydown = "event.stopPropagation(); if(event.key==='Enter'){event.preventDefault(); var v=this.value; if($.trim(v)) Shiny.setInputValue('scr_tag_add', v, {priority:'event'});} else if(event.key==='Escape'){ $(this).parent().hide().prev().show(); }"),
          tags$button(type = "button", class = "tag-ok", disabled = NA, title = "Add this tag (Enter)", onclick = "var v=$(this).siblings('input').val(); if($.trim(v)) Shiny.setInputValue('scr_tag_add', v, {priority:'event'});", "Add"),
          tags$button(type = "button", class = "tag-x", title = "Cancel (Esc)", `aria-label` = "Cancel", onclick = "$(this).parent().hide().prev().show();", HTML("&times;")),
          tags$datalist(id = "pm_taglist", lapply(setdiff(S$tags, c(tg, "Discussion")), function(z) tags$option(value = z))))),
      tags$label(style = "display:flex;flex-direction:column;gap:4px;font-size:14px;font-weight:700;color:#33424F", span("Comment ", span(style = "font-weight:400;color:#52606D", "(optional)")),
        tags$textarea(rows = 2, placeholder = "A note for yourself or for your co-reviewer", style = "padding:9px 11px;border:1.5px solid #C5CFDA;border-radius:10px;font-size:15px;font-family:inherit;box-sizing:border-box;width:100%;resize:vertical",
          onchange = "Shiny.setInputValue('scr_note_set', this.value, {priority:'event'})", note)),
      if (n_rev() > 1 && blind) div(style = "display:flex;align-items:center;gap:8px;font-size:13px;color:#52606D;border-top:1px solid #EDF0F4;padding-top:12px",
        HTML('<svg width="14" height="14" viewBox="0 0 24 24" fill="none" stroke="#52606D" stroke-width="2" stroke-linecap="round" stroke-linejoin="round" aria-hidden="true"><rect x="5" y="11" width="14" height="9" rx="2"></rect><path d="M8 11V8a4 4 0 0 1 8 0v3"></path></svg>'),
        HTML(sprintf("%s&rsquo;s decision stays hidden until you both finish.", htmltools::htmlEscape(if (length(other)) other[1] else "Your colleague")))))
    tabbtn <- function(id, lbl) { on <- identical(side_tab(), id)
      tags$button(type = "button", role = "tab", `aria-selected` = tolower(as.character(on)), onclick = scr_js("scr_side_tab", sprintf("'%s'", id)),
        style = sprintf("flex:1 1 0;border:0;border-radius:9px;padding:8px 10px;font-family:inherit;font-size:14px;font-weight:%d;color:#0F1B27;background:%s;cursor:pointer;box-shadow:%s", if (on) 700 else 400, if (on) "#fff" else "transparent", if (on) "0 1px 3px rgba(15,27,39,.18)" else "none"), lbl) }
    tagList(div(role = "tablist", style = "flex:0 0 auto;display:flex;gap:4px;background:#E9EDF2;padding:4px;border-radius:12px;margin:12px 12px 0", tabbtn("picot", "PICOT check"), tabbtn("notes", "Notes")),
      div(style = "flex:1 1 0;min-height:0;overflow-y:auto;padding:12px;display:flex;flex-direction:column;gap:10px", if (identical(side_tab(), "notes")) tagList(reasons, notes) else picot))
  })
  picot_hits <- function(txt, q) lapply(stats::setNames(c("p", "i", "c", "o", "t"), c("p", "i", "c", "o", "t")), function(k) { w <- q_words(q, k); if (!length(w)) return(character()); w[vapply(w, function(z) q_in(txt, z), TRUE)] })

  save_dec <- function(decision) {
    id <- cur(); req(!is.na(id))
    resolved <- identical(unname(verdict()[as.character(id)]), "conflict") && !(isTRUE(input$scr_blind %||% TRUE) && n_rev() > 1)
    tg <- rv$tags; rs <- trimws(rv$reason %||% ""); m <- mine_row(id)
    if (!is.null(m) && grepl("(^|\\|)Discussion($|\\|)", m$tags)) tg <- c(tg, "Discussion")
    row <- data.frame(id = id, reviewer = if (resolved) "(resolved)" else me(), stage = "ta", decision = decision, reason = if (identical(decision, "exclude")) rs else "",
                      tags = paste(tg, collapse = "|"), note = rv$note %||% "", time = now(), stringsAsFactors = FALSE)
    S$dec <- scr_merge_decisions(S$dec, row)
    if (length(setdiff(tg, "Discussion"))) S$tags <- union(S$tags, setdiff(tg, "Discussion"))
    if (nzchar(rs) && identical(decision, "exclude")) S$reasons <- union(S$reasons, rs)
    if (!resolved) S$reviewers <- union(S$reviewers, me())
  }
  advance_from <- function(before, p) { after <- isolate(ids())
    if (cur() %in% after) { if (!is.na(p) && p < length(after)) cur(after[min(p + 1L, length(after))]) } else if (length(after)) cur(after[min(p, length(after))]) }
  # Undo last decision: the decisions as they were before each Include / Maybe / Exclude / reason (20 steps)
  ta_undo <- reactiveVal(list())
  push_ta_undo <- function() { id <- cur(); if (is.na(id)) return(); ta_undo(c(list(list(dec = S$dec, id = id)), utils::head(ta_undo(), 19))) }
  observeEvent(input$scr_undo, { u <- ta_undo(); if (!length(u)) return(); S$dec <- u[[1]]$dec; ta_undo(u[-1]); pin(u[[1]]$id); cur(u[[1]]$id)
    showNotification("Last decision undone.", duration = 2) })
  decide <- function(dc) { push_ta_undo(); before <- ids(); p <- match(cur(), before); save_dec(dc)
    pin(NA_integer_); advance_from(before, p) }
  observeEvent(input$scr_inc, decide("include"))
  observeEvent(input$scr_may, decide("maybe"))
  observeEvent(input$scr_exc, decide("exclude"))
  pick_reason <- function(r) { id <- cur(); req(!is.na(id)); r <- trimws(r); req(nzchar(r)); was_exc <- identical(dec_now(), "exclude"); before <- ids(); p <- match(id, before)
    push_ta_undo(); rv$reason <- r; save_dec("exclude"); if (!was_exc) { pin(NA_integer_); advance_from(before, p) } }
  observeEvent(input$scr_reason_pick, pick_reason(input$scr_reason_pick))
  observeEvent(input$scr_reason_add, { r <- trimws(input$scr_reason_add); req(nzchar(r)); S$reasons <- union(S$reasons, r); pick_reason(r) })
  observeEvent(input$scr_tag_add, { z <- trimws(input$scr_tag_add); req(nzchar(z), !identical(z, "Discussion")); rv$tags <- union(rv$tags, z); save_dec(dec_now()) })
  observeEvent(input$scr_tag_rm, { rv$tags <- setdiff(rv$tags, input$scr_tag_rm); save_dec(dec_now()) })
  observeEvent(input$scr_note_set, { rv$note <- input$scr_note_set %||% ""; save_dec(dec_now()) })
  observeEvent(input$scr_save_only, { save_dec(dec_now()); showNotification("Saved.", duration = 2) })
  # One click puts the paper in (or takes it out of) the Discussion list. It keeps the include/exclude decision and the tags untouched.
  observeEvent(input$scr_disc_toggle, {
    id <- cur(); req(!is.na(id))
    d <- S$dec[S$dec$id == id & S$dec$stage == "ta" & S$dec$reviewer == me(), , drop = FALSE]
    tg <- if (nrow(d) && nzchar(d$tags[1])) strsplit(d$tags[1], "\\|")[[1]] else character()
    on <- "Discussion" %in% tg; tg <- if (on) setdiff(tg, "Discussion") else c(tg, "Discussion")
    row <- data.frame(id = id, reviewer = me(), stage = "ta", decision = if (nrow(d)) d$decision[1] else "", reason = if (nrow(d)) d$reason[1] else "",
                      tags = paste(tg, collapse = "|"), note = if (nrow(d)) d$note[1] else "", time = now(), stringsAsFactors = FALSE)
    S$dec <- scr_merge_decisions(S$dec, row); S$reviewers <- union(S$reviewers, me())
    showNotification(if (on) "Taken out of the Discussion list." else "Added to the Discussion list.", duration = 2)
  })
  observeEvent(input$scr_step, { i <- ids(); p <- match(cur(), i); if (!is.na(p)) cur(i[max(1L, min(length(i), p + input$scr_step$d))]) })

  # ---------------------------------------------------------------- the PRISMA diagram is filled from here
  observe({
    s <- S$sources; if (!nrow(s)) return()
    c <- cn(); db <- s[s$type == "Database", ]; ot <- s[s$type != "Database", ]
    updateTextAreaInput(session, "pr_dbs", value = paste(sprintf("%s, %d", db$name, db$n), collapse = "\n"))
    updateNumericInput(session, "pr_other", value = if (nrow(ot)) sum(ot$n) else NA)
    updateTextInput(session, "pr_other_name", value = if (nrow(ot)) paste(ot$name, collapse = ", ") else "")
    updateNumericInput(session, "pr_dup", value = c$removed)
    updateNumericInput(session, "pr_excl", value = c$ta[["exclude"]])
    if (c$to_full_text > 0) {
      updateNumericInput(session, "pr_ma", value = if (c$ft[["include"]] > 0) c$ma_n else NA)
      updateNumericInput(session, "pr_nr", value = c$not_retrieved)
      { rs <- c$ft_reasons[c$ft_reasons > 0]; lines <- sprintf("%s, %d", gsub(",", " ", names(rs)), rs); miss <- as.integer(c$ft[["exclude"]]) - sum(rs); if (miss > 0) lines <- c(lines, sprintf("No reason given, %d", miss)); updateTextAreaInput(session, "pr_reasons", value = paste(lines, collapse = "\n")) }
    }
  })
  output$pr_screen_note <- renderUI({
    if (!nrow(S$sources)) return(NULL)
    c <- cn(); open <- c$ta[["pending"]] + c$ta[["conflict"]] + c$pending_groups + c$ft[["pending"]] + c$ft[["conflict"]]
    div(class = "notice info", span("The databases, the duplicates removed, the records excluded at title and abstract, the reports not found and the reasons for excluding after reading come from the ", tags$a(href = "#", `data-go` = "screen", "Screening tab"),
        " and update on their own.", if (open) sprintf(" Screening is not finished: %d items are still open.", open)))
  })

  # ---------------------------------------------------------------- saving, opening, sharing
  pdfs_b64 <- function() {
    if (!isTRUE(input$scr_pdfs %||% TRUE)) return(list())
    ids <- c(S$ft$id[nzchar(S$ft$pdf)], EV_PDF_BASE + S$ev_st$eid[S$ev_st$kind == "added"]); ids <- ids[file.exists(vapply(ids, pdf_path, ""))]
    stats::setNames(lapply(ids, function(i) jsonlite::base64_enc(readBin(pdf_path(i), "raw", file.size(pdf_path(i))))), as.character(ids))
  }
  as_list <- function(with_pdfs = TRUE) list(project_id = S$project_id, n_rev = n_rev(), reviewers = S$reviewers, tags = S$tags, reasons = S$reasons, sources = S$sources, records = S$records, dec = S$dec,
                             ft = S$ft, outcomes = S$outcomes, data = S$data, chars = S$chars, tcols = S$tcols, pdfs = if (with_pdfs) pdfs_b64() else list(), hl = S$hl, q = S$q, name = S$name, desc = S$desc, goal = S$goal,
                             last = S$last, tasks = S$tasks, deadline = S$deadline, prospero = S$prospero, sdates = S$sdates, smeta = S$smeta,
                             ev_st = S$ev_st, ev_notes = S$ev_notes, ev_cells = S$ev_cells, ev_draft = S$ev_draft, ev_ai = S$ev_ai, ftai = S$ftai, taai = S$taai, mk = S$mk, rb = S$rb, wr = S$wr, wrs = S$wrs, fp = S$fp, cfig = S$cfig, grade = S$grade, proto = S$proto, srch = S$srch)
  output$scr_save <- downloadHandler(function() paste0("ponderis-screening-", format(Sys.Date(), "%Y-%m-%d"), ".json"), function(file) writeLines(as.character(scr_project_to_json(as_list())), file, useBytes = TRUE))
  outputOptions(output, "scr_save", suspendWhenHidden = FALSE)
  apply_project <- function(p, f = NULL) {
    S$project_id <- p$project_id; S$reviewers <- p$reviewers; S$tags <- p$tags; S$reasons <- unique(c(SCR_REASONS, p$reasons)); S$sources <- p$sources; S$records <- p$records; S$dec <- p$dec
    S$ft <- p$ft; S$outcomes <- p$outcomes; S$data <- p$data; S$chars <- p$chars; S$tcols <- p$tcols; S$hl <- p$hl; if (!is.null(p$q$t)) p$q$t <- gsub("Randomized", "Randomized", gsub("randomized", "randomized", p$q$t, fixed = TRUE), fixed = TRUE); S$q <- p$q; for (k in names(QFIELDS)) updateTextInput(session, paste0("q_", k), value = p$q[[k]] %||% ""); session$sendCustomMessage("pv_reset", list())
    for (old in list.files(pdf_dir, full.names = TRUE)) unlink(old)   # (not "f": that is the review's file)
    for (nm in names(p$pdfs)) writeBin(jsonlite::base64_dec(p$pdfs[[nm]]), pdf_path(as.integer(nm)))
    got <- as.integer(names(p$pdfs))
    if (!is.null(f) && dir.exists(pdf_folder(f))) for (g in list.files(pdf_folder(f), "^[0-9]+\\.pdf$", full.names = TRUE)) { i <- as.integer(sub("\\.pdf$", "", basename(g))); if (file.copy(g, pdf_path(i), overwrite = TRUE)) got <- union(got, i) }
    S$ft$pdf[S$ft$id %in% got & !nzchar(S$ft$pdf)] <- "1"
    S$ft$pdf[nzchar(S$ft$pdf) & !(S$ft$id %in% got)] <- ""
    S$next_id <- as.integer(max(c(0L, p$records$id)) + 1L); S$n_rev <- p$n_rev
    updateRadioButtons(session, "scr_nrev", selected = p$n_rev); cur(NA_integer_)
    S$name <- if (nzchar(p$name %||% "")) p$name else "Untitled review"; S$desc <- p$desc %||% ""
    S$goal <- if (is.na(p$goal %||% NA)) 0L else as.integer(p$goal); updateNumericInput(session, "scr_goal", value = if (S$goal > 0) S$goal else NA)
    S$last <- p$last; S$tasks <- p$tasks; S$deadline <- p$deadline; S$prospero <- p$prospero; S$sdates <- p$sdates; S$smeta <- p$smeta
    S$ev_st <- p$ev_st; S$ev_notes <- p$ev_notes; S$ev_cells <- p$ev_cells; S$ev_draft <- p$ev_draft; S$ev_ai <- p$ev_ai; S$ftai <- p$ftai; S$taai <- p$taai; S$mk <- p$mk; S$rb <- p$rb
    if (!is.null(wr_api)) wr_api$apply(p) else { S$wr <- p$writing %||% ""; S$wrs <- p$writing_supp %||% "" }
    S$fp <- p$forest %||% ""; S$cfig <- p$cfig %||% ""; S$grade <- p$grade %||% ""; S$proto <- p$protocol %||% ""; S$srch <- p$search %||% ""
    if (is.function(ctx$reg$fp_restore)) ctx$reg$fp_restore(S$fp)
    if (nrow(S$ev_st)) S$ev_st$pdf <- ifelse(S$ev_st$kind == "added" & file.exists(pdf_path(EV_PDF_BASE + S$ev_st$eid)), "1", S$ev_st$pdf)
  }
  observeEvent(input$scr_open, {
    f <- input$scr_open; req(f)
    p <- tryCatch(scr_project_from_json(paste(readLines(f$datapath, warn = FALSE, encoding = "UTF-8"), collapse = "\n")), error = function(e) { showNotification(conditionMessage(e), type = "error"); NULL })
    if (is.null(p)) return()
    apply_project(p)
    showNotification(sprintf("Project opened: %d records, %d sources.", nrow(p$records), nrow(p$sources)))
  })
  observeEvent(input$scr_merge, {
    f <- input$scr_merge; req(f)
    p <- tryCatch(scr_project_from_json(paste(readLines(f$datapath, warn = FALSE, encoding = "UTF-8"), collapse = "\n")), error = function(e) { showNotification(conditionMessage(e), type = "error"); NULL })
    if (is.null(p)) return()
    if (!identical(p$project_id, S$project_id)) { showNotification("That file comes from a different project. Your colleague has to work on a copy of your project file.", type = "error", duration = 10); return() }
    before <- nrow(S$dec); S$dec <- scr_merge_decisions(S$dec, p$dec)
    S$reviewers <- union(S$reviewers, p$reviewers); S$tags <- union(S$tags, p$tags); S$reasons <- union(S$reasons, p$reasons)
    if (length(S$reviewers) > 1) updateRadioButtons(session, "scr_nrev", selected = 2)
    showNotification(sprintf("Added %d decisions from %s.", nrow(S$dec) - before + sum(p$dec$reviewer %in% S$dec$reviewer), paste(setdiff(unique(p$dec$reviewer), me()), collapse = ", ")))
  })
  output$scr_csv <- downloadHandler(function() paste0("ponderis-screening-", format(Sys.Date(), "%Y-%m-%d"), ".csv"), function(file) {
    r <- S$records; v <- scr_status(r$id, S$dec, "ta", S$reviewers, n_rev())
    dd <- S$dec[S$dec$stage == "ta" & nzchar(S$dec$decision), ]
    by <- tapply(paste0(dd$reviewer, ": ", dd$decision, ifelse(nzchar(dd$reason), paste0(" (", dd$reason, ")"), "")), dd$id, paste, collapse = " | ")
    tg <- tapply(dd$tags[nzchar(dd$tags)], dd$id[nzchar(dd$tags)], function(z) paste(unique(unlist(strsplit(z, "\\|"))), collapse = "; "))
    out <- data.frame(id = r$id, source = r$source, title = r$title, authors = r$authors, year = r$year, journal = r$journal, doi = r$doi, pmid = r$pmid,
                      duplicate = ifelse(r$state %in% "removed", "removed", ""), title_abstract = ifelse(r$state %in% "removed", "", unname(v)),
                      decisions = unname(by[as.character(r$id)]), tags = unname(tg[as.character(r$id)]), stringsAsFactors = FALSE)
    out[is.na(out)] <- ""; utils::write.csv(out, file, row.names = FALSE, fileEncoding = "UTF-8")
  })
  outputOptions(output, "scr_csv", suspendWhenHidden = FALSE)

  # highlights drawn in the PDF viewer (kept as JSON per record; the viewer is never redrawn when they change)
  observeEvent(input$pdf_hl, { h <- input$pdf_hl; req(h$id); l <- S$hl; l[[as.character(h$id)]] <- as.character(h$hl); S$hl <- l })

  ctx <- list(S = S, me = me, n_rev = n_rev, now = now, active = active, cn = cn, blind = reactive(isTRUE(input$scr_blind %||% TRUE)),
              pdf_path = pdf_path, pdf_url = pdf_url, loaded_at = loaded_at, user = user, raw = raw, detect_msg = detect_msg, cur = cur, stage = stage, stamp = stamp, my_dec = my_dec, ai = ai, reg = new.env())
  # steps 1 and 2: the protocol and the search strategy (projects made before them open with both not started)
  ctx$pr <- proto_server(input, output, session, ctx)
  ctx$sr <- srch_server(input, output, session, ctx, add_records, dedup_run)
  ov_server(input, output, session, ctx)
  ft_server(input, output, session, ctx)
  pm_prisma_server(input, output, session, ctx)
  dc_server(input, output, session, ctx)
  if (!is.null(ai)) ev_server(input, output, session, ctx, ai)
  if (!is.null(rb_prefill)) rb_server(input, output, session, ctx, rb_prefill)
  if (!is.null(fit)) wr_api <- wr_server(input, output, session, ctx, fit, if (is.null(figs)) new.env() else figs, ai)

  invisible(list(S = S, counts = cn))
}
