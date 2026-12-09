# Ponderis: upload a CSV, pick an analysis, get a publication-ready forest plot.
# Run locally with:  shiny::runApp()
# Needs: shiny, bslib, DT, meta (>= 8.0), svglite, ragg

library(shiny)
library(bslib)
library(DT)
library(meta)

# every date the app writes is in English, whatever the language of the computer
invisible(Sys.setlocale("LC_TIME", "C"))

options(shiny.maxRequestSize = 300 * 1024^2)  # 300 MB: PDFs of the studies and screening projects that carry them; CSV and Kaplan-Meier project files stop at MAX_FILE_BYTES (5 MB)

# every step page opens the same way: where you are, what the page is for, in one line (sketches/design-guide.html)
# the head of every step: where you are, and the one Save of the app (Ctrl or Cmd + S does the same)
page_head <- function(step, name, line) div(class = "page-head", span(class = "ph-eyebrow", title = line, step), span(class = "ph-sep", "\u00b7"), tags$h1(class = "ph-eyebrow ph-name", title = line, name),
  span(class = "ph-fill"), span(class = "ph-when", ""),
  tags$button(type = "button", class = "ph-save", onclick = "phSave()", title = "Save the project now (Ctrl or Cmd + S). It also saves by itself as you work.",
    HTML('<svg width="16" height="16" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round" stroke-linejoin="round" aria-hidden="true"><path d="M5 3h11l3 3v15H5z"/><path d="M8 3v6h8V3"/><path d="M8 21v-7h8v7"/></svg>'), span(class = "lbl", "Save")))

app_theme <- bs_theme(
  version = 5, bg = "#ECEFF2", fg = "#0F1B27", primary = "#1E3A5F",
  base_font = font_google("Atkinson Hyperlegible", local = FALSE),
  heading_font = font_google("Literata", local = FALSE),
  "border-radius" = "3px", "font-size-base" = "0.94rem"
)

ui <- fluidPage(
  theme = app_theme,
  title = "Ponderis",
  tags$head(
    tags$link(rel = "icon", type = "image/svg+xml", href = "favicon.svg"),
    tags$link(rel = "stylesheet", href = paste0("style.css?v=", as.integer(file.mtime("www/style.css")))),
    tags$script(src = paste0("digitizer.js?v=", as.integer(file.mtime("www/digitizer.js")))),
    tags$script(src = paste0("figs.js?v=", as.integer(file.mtime("www/figs.js")))),
    tags$script(src = "hints.js"),
    tags$script(src = paste0("ui.js?v=", as.integer(file.mtime("www/ui.js")))),
    tags$link(rel = "stylesheet", href = "pdfjs/pdf_viewer.css"),
    tags$script(src = "pdfjs/pdf.min.js"),
    tags$script(src = paste0("pdfview.js?v=", as.integer(file.mtime("www/pdfview.js")))),
    tags$script(src = paste0("screen.js?v=", as.integer(file.mtime("www/screen.js")))),
    tags$script(src = paste0("side.js?v=", as.integer(file.mtime("www/side.js")))),
    tags$script(src = "collect.js"),
    tags$script(src = paste0("evidence.js?v=", as.integer(file.mtime("www/evidence.js")))),
    tags$script(src = paste0("rb.js?v=", as.integer(file.mtime("www/rb.js")))),
    tags$script(src = paste0("grade.js?v=", as.integer(file.mtime("www/grade.js")))),
    tags$script(src = paste0("write.js?v=", as.integer(file.mtime("www/write.js")))),
    tags$script(src = paste0("proto.js?v=", as.integer(file.mtime("www/proto.js")))),
    tags$script(src = paste0("search.js?v=", as.integer(file.mtime("www/search.js")))),
    tags$script(src = paste0("home.js?v=", as.integer(file.mtime("www/home.js")))),
    tags$script(HTML("$(document).on('click', '.subnav-btn, .rs-btn[data-mode]', function(){ $('input[name=mode][value=' + $(this).data('mode') + ']').click(); });")),
    tags$meta(name = "viewport", content = "width=device-width, initial-scale=1")
  ),

  # the Ponderis loader: first thing in the body, in manual mode; loader-glue.js finishes it when the app is
  # ready, and shows it again after a login or "Explore without an account" until Basecamp is ready
  tags$script(HTML("window.PONDERIS_LOADER_MANUAL = true; window.PONDERIS_LOADER_THEME = 'dark';")),
  tags$script(src = paste0("ponderis-loader.js?v=", as.integer(file.mtime("www/ponderis-loader.js")))),
  tags$script(src = paste0("loader-glue.js?v=", as.integer(file.mtime("www/loader-glue.js")))),

  div(class = "app-shell", app_side_ui(), div(class = "app-main",

  tags$header(class = "topbar",
    tags$a(class = "brand", href = "#", `data-go` = "home", `aria-label` = "Ponderis, home", ponderis_mark(), span("Ponderis")),
    conditionalPanel("output.stage == 'project'", div(class = "mode-bar",
      radioButtons("mode", NULL, inline = TRUE, selected = "home",
        choiceValues = c("home", "hub", "overview", "protocol", "search", "screen", "collect", "forest", "dig", "review", "grade", "evidence", "write", "km", "code"),
        choiceNames = list(
          HTML('<i>Home</i>'), HTML('<i>Basecamp</i>'),
          HTML('<i class="tt" data-tip="Where your review stands: what is done, what is missing and how far your colleague got.">Overview</i>'),
          HTML('<i class="tt" data-tip="The protocol of the review in the fields of PROSPERO: the question, the PICOT, the criteria, the outcomes and the methods. Export it to .docx or Markdown.">Protocol</i>'),
          HTML('<i class="tt" data-tip="Build the search in concept blocks, get the string of each database, run PubMed, OpenAlex and Europe PMC here, and keep a record of every search run.">Search strategy</i>'),
          HTML('<i class="tt" data-tip="Import your searches, remove duplicates and screen titles and abstracts. The PRISMA numbers fill in as you go.">Screening</i>'),
          HTML('<i class="tt" data-tip="Read each included study beside its PDF and type the outcomes. Every outcome becomes a table for the Forest plot, with the converter built in.">Data collection</i>'),
          HTML('<i class="tt" data-tip="Pool studies from a CSV: forest plot, subgroups, leave-one-out, influence, funnel plot and meta-regression.">Forest plot</i>'),
          HTML('<i class="tt" data-tip="Digitize curves from published figures, then pool them into one Kaplan-Meier analysis.">Time-to-event</i>'),
          HTML('<i class="tt" data-tip="Risk of bias of each included study (RoB 2, ROBINS-I, Newcastle-Ottawa), with the traffic-light figure.">Risk of bias</i>'),
          HTML('<i class="tt" data-tip="How certain you are of the evidence for each outcome (GRADE), with the Summary of findings table.">GRADE</i>'),
          HTML('<i class="tt" data-tip="A card for each study, written by AI from its PDF and checked against the text, compared with your pooled result by outcome. Export to .docx and Excel.">Evidence</i>'),
          HTML('<i class="tt" data-tip="Write the manuscript here: the journal format, Methods and Results text linked to your analysis, figures, the supplement and a check for errors.">Writing</i>'),
          HTML('km'), HTML('<i class="tt" data-tip="Everything a reviewer may ask for: the settings and software behind each result, the tables, and the code that repeats every analysis.">Audit trail</i>'))))),
    div(class = "top-acct",
      div(class = "crumb", tags$button(type = "button", class = "crumb-hub", id = "crumb_hub", "Basecamp"), span(class = "crumb-sep", "\u203a"), span(class = "crumb-proj", id = "crumb_proj", ""), span(class = "crumb-sep crumb-sep2", "/"), tags$b(class = "crumb-sec", id = "crumb_sec", "")),
      tags$button(type = "button", class = "btn-login", `data-login-focus` = "", "Log in"),
      div(class = "who", span(class = "av you", id = "who_av", ""), span(class = "who-n", id = "who_n", ""), tags$button(type = "button", class = "btn-logout", id = "btn_logout", "Log out")))
  ),

  conditionalPanel("input.mode == 'home'", home_ui()),
  conditionalPanel("input.mode == 'hub'", hub_ui()),
  conditionalPanel("output.stage == 'project' && ['protocol','search','screen','collect','forest','dig','review','grade','evidence','write'].indexOf(input.mode) >= 0", uiOutput("next_bar")),
  conditionalPanel("input.mode == 'overview'", overview_ui()),

  conditionalPanel("['forest','dig','km'].indexOf(input.mode) >= 0", page_head("Step 6 of 9", "Analysis", "The forest plot of each outcome, with its heterogeneity, sensitivity analyses, subgroups and small-study effects.")),
  analysis_bar_ui(),

  conditionalPanel("input.mode == 'forest'", {
    # ------------------------------ Controls ------------------------------
    fp_controls <- div(class = "controls ctl-a",
      conditionalPanel("output.has_data", div(class = "ra-card", uiOutput("fp_result"))),
      div(class = "ctl-tabs", role = "tablist", `aria-label` = "Settings",
        tags$button(type = "button", role = "tab", class = "ctl-tab", `data-step` = "data", "Data"),
        tags$button(type = "button", role = "tab", class = "ctl-tab", `data-step` = "analysis", "Analysis"),
        tags$button(type = "button", role = "tab", class = "ctl-tab", `data-step` = "plot", "Plot")),

      step("Data", open = TRUE,
        div(class = "ctl-h", "Your studies"),
        selectInput("type", "What do your studies report?", choices = TYPE_CHOICES, width = "100%"),
        # inside a review the numbers come from Data collection: no file, no example data
        conditionalPanel("output.an_in_project", div(class = "aside", "The numbers come from Data collection.", tags$button(type = "button", class = "btn btn-link btn-sm p-0", onclick = "ovGo('collect')", "Open Data collection"))),
        conditionalPanel("!output.an_in_project",
        fileInput("csv", "Your CSV file", accept = c(".csv", ".txt", "text/csv"),
                  buttonLabel = "Choose file", placeholder = "No file yet", width = "100%"),
        actionLink("load_example", "Load example data instead")),
        uiOutput("detect_note"),
        uiOutput("data_sum", style = "display:none"),
        uiOutput("mapping"),
        conditionalPanel("!output.an_in_project", adv_box("Blank template",
          radioButtons("tpl_sep", "CSV separator",
            choices = c("Comma (,)" = ",", "Semicolon (;), for Excel in Brazil and Europe" = ";"),
            selected = ","),
          downloadButton("dl_template", "Blank template (CSV)", class = "btn-outline-primary btn-sm"),
          div(class = "aside", "Fill in one row per study. Columns marked year and subgroup are optional.")))
      ),

      step("Analysis",
        div(class = "ctl-h", "Measure and model"),
        uiOutput("measure_ui"),
        selectInput("model", "Model",
          c("Random effects (recommended)" = "random", "Common effect" = "common", "Both" = "both"),
          width = "100%"),
        conditionalPanel("input.model != 'common'",
          div(class = "ctl-h ctl-h2", "Uncertainty"),
          checkboxInput("hk", HTML("<b>Hartung-Knapp adjustment</b><span class='ck-help'>Wider, safer interval with few studies</span>"), TRUE),
          checkboxInput("pi", HTML("<b>Show prediction interval</b><span class='ck-help'>Where a new study would fall (recommended with random effects)</span>"), TRUE)),
        adv_box(span("More options ", span(class = "adv-sub", "(\u03c4\u00b2 method, pooling, zero cells)")),
          uiOutput("method_ui"),
          conditionalPanel("input.model != 'common'",
            selectInput("tau", "Between-study variance estimator",
              c("REML" = "REML", "DerSimonian-Laird" = "DL", "Paule-Mandel" = "PM"), width = "100%")),
          div(class = "aside", "The defaults suit most reviews. Change them only for a reason you can state in the methods."))
      ),

      step("Plot", open = FALSE,
        div(class = "ctl-h", "Look"),
        selectInput("layout", "Style",
          c("Default" = "meta", "RevMan 5" = "RevMan5", "JAMA" = "JAMA", "BMJ" = "BMJ"), width = "100%"),
        selectInput("sort", "Order studies by",
          c("As in the file" = "none", "Year, oldest first" = "year_asc", "Year, newest first" = "year_desc", "Study name, A to Z" = "name_asc", "Study name, Z to A" = "name_desc", "Effect size" = "effect", "Weight" = "weight"),
          width = "100%"),
        selectInput("sq_col", "Color of the squares",
          c("Black" = "#000000", "Dark gray" = "#555555", "Blue" = "#0000FF", "Red" = "#D62728", "Green" = "#2E8B3E", "Orange" = "#E8710A"), width = "100%"),
        div(class = "ctl-h ctl-h2", "Text"),
        textInput("plot_title", "Title above the plot", "", width = "100%", placeholder = "The name of the outcome"),
        conditionalPanel("input.type == 'dich' || input.type == 'cont'",
          fluidRow(
            column(6, textInput("arm_e", "Treatment arm name", "Treatment")),
            column(6, textInput("arm_c", "Control arm name", "Control")))
        ),
        fluidRow(
          column(6, textInput("label_left", "Left of the line", "Favors treatment")),
          column(6, textInput("label_right", "Right of the line", "Favors control"))
        ),
        div(class = "aside", "Swap the two labels if higher values are better for your outcome."),
        div(class = "ctl-h ctl-h2", "Show"),
        checkboxInput("weights", "Show study weights", TRUE),
        checkboxInput("het", "Show heterogeneity (I\u00b2, \u03c4\u00b2)", TRUE),
        checkboxInput("overall_p", "Show test for overall effect", TRUE),
        adv_box("More plot options",
          textInput("smlab", "Heading above the plot (optional)", "", width = "100%"))
      ),

      div(class = "ctl-foot",
        actionLink("reset_ctl", "Reset to defaults"),
        span("Updates as you change"))
    )

    # ------------------------------ Results -------------------------------
    fp_tabs <- an_split(
        navset_underline(id = "tabs",
          nav_panel("Forest plot", value = "forest",
            div(class = "sheet", imageOutput("forest_plot", width = "100%", height = "auto")),
            howto_box("forest", uiOutput("hw_forest_guide"), uiOutput("hw_forest")),
            div(class = "downloads",
              span("Download"),
              downloadButton("dl_png", "PNG (300 dpi)", class = "btn-outline-primary btn-sm"),
              downloadButton("dl_tiff", "TIFF (300 dpi)", class = "btn-outline-primary btn-sm"),
              downloadButton("dl_pdf", "PDF", class = "btn-outline-primary btn-sm"),
              downloadButton("dl_svg", "SVG", class = "btn-outline-primary btn-sm")
            )
          ),
          extra_tabs_ui()[[2]],
          nav_panel("Leave-one-out", value = "loo",
            p(class = "aside", "The pooled result with each study removed in turn."),
            div(class = "sheet", imageOutput("loo_plot", width = "100%", height = "auto")),
            howto_box("loo", guide_loo(), uiOutput("hw_loo")),
            div(class = "downloads", span("Download"),
              downloadButton("dl_loo_png", "PNG (300 dpi)", class = "btn-outline-primary btn-sm"),
              downloadButton("dl_loo_pdf", "PDF", class = "btn-outline-primary btn-sm"),
              downloadButton("dl_loo_svg", "SVG", class = "btn-outline-primary btn-sm"))
          ),
          extra_tabs_ui()[[3]],
          nav_panel("Funnel and bias", value = "funnel",
            div(class = "inline-opts",
              selectInput("bias", "Bias test", c("Recommended for your data" = "auto", "Egger" = "Egger", "Harbord (binary, odds ratio)" = "Harbord", "Peters (binary data)" = "Peters", "Begg" = "Begg", "Thompson-Sharp" = "Thompson"), width = "240px"),
              checkboxInput("trimfill", "Add trim-and-fill", FALSE)
            ),
            uiOutput("funnel_note"),
            div(class = "sheet narrow", plotOutput("funnel_plot", width = "560px", height = "auto")),
            howto_box("funnel", guide_funnel(), uiOutput("hw_funnel")),
            div(class = "downloads", span("Download"),
              downloadButton("dl_funnel_png", "PNG (300 dpi)", class = "btn-outline-primary btn-sm"),
              downloadButton("dl_funnel_pdf", "PDF", class = "btn-outline-primary btn-sm"),
              downloadButton("dl_funnel_svg", "SVG", class = "btn-outline-primary btn-sm")),
            uiOutput("bias_line")
          ),
          extra_tabs_ui()[[1]],
          nav_panel("Data", value = "data",
            p(class = "aside", "The file as read. Rows with missing values are skipped in the analysis."),
            DTOutput("data_tbl")
          )
        ))

    an_page(
      lead = uiOutput("fp_outcomes"),
      nav = conditionalPanel("output.has_data", fp_tabs$nav),
      strip = uiOutput("an_strip_f", class = "an-strip"),
      main = tagList(
        uiOutput("ai_review"),
        conditionalPanel("!output.has_data && output.an_in_project", uiOutput("an_project_empty")),
        conditionalPanel("!output.has_data && !output.an_in_project",
          guided_empty("Your forest plot will appear here",
            "Pool the results of several studies in three steps. Everything is checked as you go, and the figure is ready for a manuscript.",
            list(list("Choose the data type", "Events and totals, means and SDs, a ready-made effect such as a hazard ratio, or a single proportion."),
                 list("Upload your CSV", "One row per study. Need the right columns? Open Blank template in the Data step on the right."),
                 list("Read the result", "A forest plot with a plain-language reading of your numbers, plus leave-one-out, funnel plot and more.")),
            preview = forest_preview_svg(), button_id = "load_example2", note = "Made-up numbers, just to see how it works.")
        ),
        conditionalPanel("output.has_data",
          uiOutput("notices"),
          fp_tabs$pane,
          results_bar("dl_all", "Figures, results text, script and data in one file"))),
      controls = fp_controls)
  }),

  conditionalPanel("input.mode == 'km'", km_page_ui()),

  conditionalPanel("input.mode == 'dig'", dig_page_ui()),

  conditionalPanel("input.mode == 'code'", code_page_ui()),

  conditionalPanel("input.mode == 'protocol'", page_head("Step 1 of 9", "Protocol", "The question, the PICOT, the criteria, the outcomes and the methods, in the fields of the PROSPERO form. Nothing is sent to PROSPERO."), proto_ui()),

  conditionalPanel("input.mode == 'search'", page_head("Step 2 of 9", "Search strategy", "Build the search in blocks, translate it for each database, run it or import its results, and keep the record of every search."), srch_ui()),

  conditionalPanel("input.mode == 'screen'", page_head("Step 3 of 9", "Screening", "Import the searches, remove duplicates, screen titles and abstracts, then the full texts."), scr_ui()),

  conditionalPanel("input.mode == 'collect'", page_head("Step 4 of 9", "Data collection", "Pick a study, fill in each outcome and its characteristics, and point to the page of the PDF each number comes from."), dc_ui()),

  conditionalPanel("input.mode == 'review'", page_head("Step 5 of 9", "Risk of bias", "Answer the signaling questions of each study; the judgment of each domain follows the official algorithm of the tool."), review_ui()),

  conditionalPanel("input.mode == 'grade'", page_head("Step 7 of 9", "GRADE", "For each outcome, decide whether risk of bias, inconsistency, indirectness, imprecision or publication bias lower your confidence."), grade_page_ui()),

  conditionalPanel("input.mode == 'evidence'", page_head("Step 8 of 9", "Evidence", "What each study found, grouped by outcome, and the arguments for the Discussion."), ev_ui()),

  conditionalPanel("input.mode == 'write'", page_head("Step 9 of 9", "Writing", "Plan the paper, write it section by section, add the figures, and format it for the journal."), write_ui())
)))

# --------------------------------------------------------------------------

server <- function(input, output, session) {

  raw <- reactiveVal(NULL)
  detect_msg <- reactiveVal("")
  ai <- ai_server(input, output, session)

  km_server(input, output, session, forest_raw = raw, forest_note = detect_msg)
  conv_server(input, output, session, forest_raw = raw, forest_note = detect_msg)

  output$has_data <- reactive(!is.null(raw()))
  outputOptions(output, "has_data", suspendWhenHidden = FALSE)
  # once the data are in, the two first steps fold away and leave their choices as a one-line summary
  observeEvent(!is.null(raw()), {
    ids <- "data"
    session$sendCustomMessage(if (!is.null(raw())) "steps_done" else "steps_open", ids)
  }, ignoreInit = TRUE)

  # ---- Template download ----
  output$dl_template <- downloadHandler(
    filename = function() paste0("template_", input$type, ".csv"),
    content = function(file) write_template(file, pick(input$type, names(SPEC)), pick(input$tpl_sep, c(",", ";")))
  )

  # ---- Loading data ----
  observeEvent(input$csv, {
    f <- input$csv
    res <- tryCatch(read_user_csv(f$datapath), error = function(e) e)
    if (inherits(res, "error")) {
      raw(NULL); detect_msg("")
      showNotification(paste("Could not read the file.", conditionMessage(res)), type = "error", duration = 10)
      return()
    }
    res$name <- f$name
    raw(res)
    dt <- detect_type(names(res$data))
    if (is.na(dt)) {
      detect_msg("Could not tell the data type from the column names. Choose it in step 1 and match the columns below.")
    } else {
      updateSelectInput(session, "type", selected = dt)
      detect_msg(paste0("Detected: ", SPEC[[dt]]$title, "."))
    }
  })

  load_example <- function() {
    type <- pick(input$type, names(SPEC))
    d <- example_data(type)
    d[] <- lapply(d, as.character)
    raw(list(data = d, sep = ",", enc = "UTF-8", name = paste0("example_", type, ".csv")))
    detect_msg("Example data (made-up numbers for illustration, not real studies).")
  }
  observeEvent(input$load_example, load_example())
  observeEvent(input$load_example2, load_example())


  # one line for the folded Data step: file, number of studies, kind of data
  output$data_sum <- renderUI({
    d <- raw(); if (is.null(d)) return(NULL)
    n <- nrow(d$data); ty <- names(TYPE_CHOICES)[match(input$type, TYPE_CHOICES)]
    ty <- sub("\\s*\\(.*$", "", ty[!is.na(ty)])
    span(paste(c(d$name %||% "your data", sprintf("%d %s", n, if (n == 1) "study" else "studies"), ty), collapse = " \u00b7 "))
  })
  outputOptions(output, "data_sum", suspendWhenHidden = FALSE)

  output$detect_note <- renderUI({
    if (nzchar(detect_msg())) div(class = "aside", detect_msg())
  })

  # ---- Column matching ----
  output$mapping <- renderUI({
    d <- raw(); req(d)
    type <- pick(input$type, names(SPEC))
    nms <- names(d$data)
    keys <- names(SPEC[[type]]$cols)
    g <- guess_columns(c("study", "year", "subgroup", keys), nms)
    required <- if (type == "gen") "effect" else keys
    all_matched <- all(nzchar(g[required])) && (type != "gen" || nzchar(g[["se"]]) || (nzchar(g[["ci_lower"]]) && nzchar(g[["ci_upper"]])))
    sel <- function(id, label, choice0, selected)
      selectInput(paste0("map_", id), label, choices = c(setNames("", choice0), nms), selected = selected, width = "100%")
    req_inputs <- lapply(keys, function(k) {
      lab <- SPEC[[type]]$cols[[k]]
      sel(k, lab, if (type == "gen" && k %in% c("ci_lower", "ci_upper", "se")) "Not used" else "Choose a column", g[[k]])
    })
    tags$details(class = "mapping", open = if (!all_matched) NA else NULL,
      tags$summary(if (all_matched) "Columns matched automatically (review)" else "Match your columns"),
      sel("study", "Study name", "Use row numbers", g[["study"]]),
      req_inputs,
      if (type == "gen") div(class = "aside",
        "Give either the CI limits or the standard error. For HR, OR and RR, enter the estimate and CI as reported (ratio scale); a standard error must be the SE of the log estimate."),
      sel("year", "Year (optional, for ordering)", "None", g[["year"]]),
      sel("group", "Group studies by (optional)", "No subgroups", g[["subgroup"]])
    )
  })

  # ---- Measure options depend on the type ----
  output$measure_ui <- renderUI({
    type <- pick(input$type, names(SPEC))
    tagList(
      selectInput("sm", "Effect measure", SM_CHOICES[[type]], width = "100%")
    )
  })
  # pooling method and zero-cell correction (dichotomous data only) live under "Advanced options"
  output$method_ui <- renderUI({
    type <- pick(input$type, names(SPEC))
    if (type == "prop") return(selectInput("prop_method", "Pooling method (logit only)",
      c(if (requireNamespace("lme4", quietly = TRUE)) c("Generalised linear mixed model, GLMM (recommended)" = "GLMM"), "Inverse variance" = "Inverse"), width = "100%"))
    if (type == "dich") tagList(
      selectInput("method", "Pooling method",
        c("Mantel-Haenszel (good with sparse data)" = "MH", "Inverse variance" = "Inverse",
          "Peto (odds ratio only)" = "Peto"), width = "100%"),
      selectInput("incr", "Studies with zero cells",
        c("Add 0.5 only to those studies" = "only0", "Add 0.5 to all studies" = "all"), width = "100%"))
  })
  outputOptions(output, "method_ui", suspendWhenHidden = FALSE)

  current_map <- reactive({
    type <- pick(input$type, names(SPEC))
    keys <- names(SPEC[[type]]$cols)
    cols <- names(raw()$data)
    clean <- function(x) if (length(x) == 1 && !is.na(x) && x %in% cols) x else ""
    c(list(study = clean(input$map_study)),
      setNames(lapply(keys, function(k) clean(input[[paste0("map_", k)]])), keys))
  })

  # ---- the "Favours ..." labels follow the group names until the person edits them ----
  auto_lab <- reactiveVal(c("Favors treatment", "Favors control"))
  observeEvent(list(input$arm_e, input$arm_c), {
    nm <- function(x, d, dl) if (!nzchar(trimws(x %||% "")) || identical(x, d)) dl else x
    a <- nm(input$arm_e, "Treatment", "treatment"); b <- nm(input$arm_c, "Control", "control")
    new <- c(paste("Favors", a), paste("Favors", b)); old <- auto_lab()
    if (input$label_left %in% c("", old[1])) updateTextInput(session, "label_left", value = new[1])
    if (input$label_right %in% c("", old[2])) updateTextInput(session, "label_right", value = new[2])
    auto_lab(new)
  }, ignoreInit = TRUE)

  # ---- The analysis (debounced so typing in a label does not re-run on every key) ----
  fit <- debounce(reactive({
    d <- raw(); req(d)
    type <- pick(input$type, names(SPEC))
    map <- current_map()
    p <- make_params(input, type)
    cols <- names(d$data)
    gcol <- if (!is.null(input$map_group) && input$map_group %in% cols) input$map_group else ""
    ycol <- if (!is.null(input$map_year) && input$map_year %in% cols) input$map_year else ""

    v <- validate_data(d$data, type, map, p)
    if (length(v$errors)) return(list(ok = FALSE, errors = v$errors, warnings = v$warnings))
    if (isTRUE(v$hk_off)) p$hk <- FALSE   # 2 studies: the Hartung-Knapp interval (t with 1 df) says nothing; see the warning

    code <- build_code(p, map, v$need, group_col = gcol, year_col = ycol)
    env <- new.env(parent = globalenv())
    env$dat <- d$data
    err <- tryCatch({
      eval(parse(text = code$prepare), env)
      eval(parse(text = code$model), env)
      NULL
    }, error = function(e) conditionMessage(e))
    if (!is.null(err))
      return(list(ok = FALSE, errors = paste("The analysis could not run:", err), warnings = v$warnings))

    k <- env$m$k
    n_sub <- if (nzchar(gcol)) length(unique(env$grp)) else 0
    # Exact figure size from meta, with a small margin; fall back to an estimate.
    dm <- tryCatch(eval(parse(text = code$dims), env), error = function(e) NULL)
    # Fonts differ a little between devices (screen, PNG, PDF, SVG), so leave a proportional margin.
    w <- if (is.null(dm)) 11 else round(dm$width * 1.12 + 0.3, 2)
    h <- if (is.null(dm)) plot_height_in(k, n_sub, pi = p$pi && p$model != "common", het = p$het, details = p$details)
         else round(dm$height * 1.05 + 0.3 + if (nzchar(p$title)) 0.3 else 0, 2)
    dl <- tryCatch(eval(parse(text = code$loo_dims), env), error = function(e) NULL)
    list(ok = TRUE, env = env, code = code, p = p, k = k, warnings = v$warnings, w = w, h = h,
         loo_w = if (is.null(dl)) 9 else round(dl$width * 1.12 + 0.3, 2),
         loo_h = (if (is.null(dl)) max(3, 0.27 * k + 2.5) else round(dl$height * 1.05 + 0.3, 2)) + if (nzchar(p$title)) 0.3 else 0,
         fun_h = 5 + if (nzchar(p$title)) 0.45 else 0, bx_h = 5.2 + if (nzchar(p$title)) 0.45 else 0,
         used_cols = unique(c(unlist(map[v$need]), map$study)),
         csv = d$name, sep = d$sep, enc = d$enc)
  }), 400)

  rb_prefill <- reactiveVal(list())
  # the figures the Writing mode can put in the manuscript: each one knows if it can be drawn, a signature of its data, and how to draw itself
  figs <- new.env()
  extra_server(input, output, session, fit, raw, figs)
  fig_png_dev <- function(file, w, h, res) ragg::agg_png(file, width = w, height = h, units = "in", res = res)
  figs$forest <- list(ok = function() isTRUE(fit()$ok), sig = function() { f <- fit(); wr_hash(paste(f$code$prepare, f$code$model, f$code$forest, f$w, f$h, paste(unlist(f$env$dat), collapse = "|"))) },
    draw = function(file, res = 200) { f <- fit(); fig_png_dev(file, f$w, f$h, res); on.exit(grDevices::dev.off()); eval(parse(text = f$code$forest), f$env) },
    caption = function() { f <- fit(); sprintf("Forest plot of the pooled %s (%s model). Squares show the estimate of each study with its 95%% confidence interval, and the diamond shows the pooled estimate.", WR_SM[[f$p$sm]] %||% "effect", if (f$p$model == "common") "common-effect" else "random-effects") })
  figs$loo <- list(ok = function() isTRUE(fit()$ok) && fit()$k >= 3, sig = function() { f <- fit(); wr_hash(paste(f$code$prepare, f$code$model, f$code$loo, paste(unlist(f$env$dat), collapse = "|"))) },
    draw = function(file, res = 200) { f <- fit(); fig_png_dev(file, f$loo_w, f$loo_h, res); on.exit(grDevices::dev.off()); eval(parse(text = f$code$loo), f$env) },
    caption = function() "Leave-one-out analysis. Each row shows the pooled estimate when that study is left out.")
  figs$funnel <- list(ok = function() isTRUE(fit()$ok) && fit()$k >= 3, sig = function() { f <- fit(); wr_hash(paste(f$code$prepare, f$code$model, f$code$funnel, paste(unlist(f$env$dat), collapse = "|"))) },
    draw = function(file, res = 200) { f <- fit(); fig_png_dev(file, 5.8, f$fun_h, res); on.exit(grDevices::dev.off()); eval(parse(text = f$code$funnel), f$env) },
    caption = function() "Funnel plot of the included studies. Each dot is a study, and the dashed lines mark the expected 95% limits if there were no small-study effects.")
  scr <- scr_server(input, output, session, raw = raw, detect_msg = detect_msg, ai = ai, rb_prefill = rb_prefill, fit = fit, figs = figs)
  review_server(input, output, session, fit, prefill = rb_prefill, figs = figs)
  code_server(input, output, session, fit)
  code_page_server(input, output, session, fit, raw)
  output$hw_forest_guide <- renderUI({ f <- fit(); req(isTRUE(f$ok)); guide_forest(f$env$m$sm) })

  output$notices <- renderUI({
    f <- fit()
    tagList(
      lapply(f$errors, function(e) div(class = "notice error", role = "alert", e)),
      lapply(f$warnings, function(w) div(class = "notice warn", w))
    )
  })
  # the box is hidden while it is empty (CSS), and a hidden output would never be recalculated: keep it live
  outputOptions(output, "notices", suspendWhenHidden = FALSE)

  # ---- Drawing ----
  draw <- function(code, f) {
    tryCatch(eval(parse(text = code), f$env), error = function(e) {
      plot.new(); text(0.5, 0.5, paste("This plot could not be drawn.\n", conditionMessage(e)), cex = 0.9)
    })
  }

  # the forest plot and the leave-one-out on screen are drawn at the width of their card (the downloads keep the size set in Plot):
  # the same figure, with the letters scaled up with it, redrawn when the window changes size
  fit_card_image <- function(id, code, w_in, h_in) {
    f <- fit(); req(isTRUE(f$ok))
    cw <- session$clientData[[paste0("output_", id, "_width")]] %||% 0; pr <- session$clientData$pixelratio %||% 1
    base <- w_in * 96; sc <- if (is.finite(cw) && cw > 0) min(max(cw / base, 0.6), 1.8) else 1
    W <- round(base * sc); H <- round(h_in * 96 * sc)
    file <- tempfile(fileext = ".png")
    ragg::agg_png(file, width = W * pr, height = H * pr, res = 96 * sc * pr); on.exit(grDevices::dev.off(), add = TRUE)
    draw(code, f)
    list(src = file, width = W, height = H, alt = if (id == "forest_plot") "Forest plot" else "Leave-one-out plot", contentType = "image/png")
  }
  output$forest_plot <- renderImage({ f <- fit(); req(isTRUE(f$ok)); res <- fit_card_image("forest_plot", f$code$forest, f$w, f$h); res }, deleteFile = TRUE)
  output$loo_plot <- renderImage({ f <- fit(); req(isTRUE(f$ok)); fit_card_image("loo_plot", f$code$loo, f$loo_w, f$loo_h) }, deleteFile = TRUE)

  output$funnel_plot <- renderPlot({
    f <- fit(); req(isTRUE(f$ok))
    draw(f$code$funnel, f)
  }, width = 560, height = function() { f <- fit(); 480 + if (isTRUE(f$ok) && nzchar(f$p$title)) 40 else 0 }, res = 96)

  output$funnel_note <- renderUI({
    f <- fit(); req(isTRUE(f$ok))
    m <- f$env$m
    tagList(
      if (f$k < 10) div(class = "notice warn",
        sprintf("Only %d studies. Funnel plots and bias tests are unreliable with fewer than 10.", f$k)),
      if (isTRUE(f$p$trimfill) && isTRUE(m$I2 >= 0.5)) div(class = "notice warn",
        sprintf("Heterogeneity is high (I\u00B2 = %.0f%%). Trim-and-fill assumes that asymmetry comes only from missing studies, so with this much heterogeneity its adjusted estimate is not reliable. Report it, if at all, as a sensitivity analysis.", 100 * m$I2)),
      if (f$p$type == "prop") div(class = "notice warn", "For single proportions, funnel plots and small-study tests are hard to interpret: a proportion and its standard error are linked, so asymmetry appears without any bias (Hunter 2014). Read them with care."),
      if (f$p$type == "dich" && f$p$bias == "Egger") div(class = "aside", "For binary outcomes Egger's test gives too many false positives. \u201CRecommended for your data\u201D uses Harbord's test (odds ratio) or Peters' test (risk ratio, risk difference), as the Cochrane Handbook suggests."))
  })

  # one plain line in the Funnel tab; the full printout lives in the Audit trail
  output$bias_line <- renderUI({
    f <- fit(); req(isTRUE(f$ok))
    mb <- tryCatch(eval(parse(text = f$code$bias), f$env), error = function(e) NULL)
    pb <- tryCatch(as.numeric(mb$p.value)[1], error = function(e) NA_real_)
    req(is.finite(pb))
    nm <- BIAS_NAMES[[f$p$bias]]
    p(class = "aside", sprintf("%s test for small-study effects: p %s.", nm %||% "Egger", if (pb < 0.001) "< 0.001" else sprintf("= %.3f", pb)))
  })
  output$bias_txt <- renderPrint({
    f <- fit(); req(isTRUE(f$ok))
    tryCatch(print(eval(parse(text = f$code$bias), f$env)),
             error = function(e) cat("The bias test could not be run:", conditionMessage(e)))
  })

  # ---- Results tab ----
  output$an_strip_f <- renderUI({
    f <- fit(); req(isTRUE(f$ok)); k <- f$env$m$k; d <- raw()
    stu <- sprintf("%d %s in the meta-analysis", k, if (k == 1) "study" else "studies")
    left <- if (!is.null(d$data)) max(0L, nrow(d$data) - k) else 0L   # rows loaded that have no numbers yet
    more <- if (left > 0) tagList(" \u00b7 ", tags$a(href = "#", class = "an-go", `data-go-mode` = "collect", sprintf("%d more without numbers yet", left))) else NULL
    if (!is.null(d) && !is.null(d$oid)) an_strip(tagList(tags$b(stu), more, " \u00b7 from Data collection. Change the numbers there and this page updates."),
                  tags$button(type = "button", class = "an-go", `data-go-mode` = "collect", "Open Data collection"))
    else if (!is.null(d)) an_strip(tagList(tags$b(stu), more, " \u00b7 from ", d$name %||% "your file", ". Check that the columns were matched correctly."),
                              tags$button(type = "button", id = "an_review_cols", "Review columns"))
    else an_strip(tagList(tags$b(stu), " from Data collection. Change the numbers there and this page updates."),
                  tags$button(type = "button", class = "an-go", `data-go-mode` = "collect", "Open Data collection"))
  })
  outputOptions(output, "an_strip_f", suspendWhenHidden = FALSE)
  # the compact result card at the top of the side panel (Forest plot)
  output$fp_result <- renderUI({
    f <- fit(); req(isTRUE(f$ok))
    m <- f$env$m; d <- raw(); p <- f$p
    bt <- function(x) tryCatch(meta::backtransf(x, sm = m$sm, n = m$n.harmonic.mean), error = function(e) x)
    num <- function(x) formatC(x, digits = 2, format = "f")
    use_random <- p$model %in% c("random", "both")
    te <- if (use_random) m$TE.random else m$TE.common; lo <- if (use_random) m$lower.random else m$lower.common; hi <- if (use_random) m$upper.random else m$upper.common
    pv <- if (use_random) m$pval.random else m$pval.common
    est <- bt(te); L <- bt(lo); H <- bt(hi)
    ratio <- m$sm %in% c("RR", "OR", "HR", "IRR", "IR", "IRLN"); prop <- m$sm %in% c("PLOGIT", "PFT", "PAS", "PRAW", "PLN")
    nul <- if (ratio) 1 else 0
    # the outcome, when the numbers come from Data collection
    oc <- if (!is.null(d$oid)) sub("\\.csv$", "", d$name %||% "") else if (nzchar(p$title %||% "")) p$title else ""
    nn <- tryCatch({ if (!is.null(m$n.e) && !is.null(m$n.c)) sum(m$n.e + m$n.c, na.rm = TRUE) else if (!is.null(m$n)) sum(m$n, na.rm = TRUE) else NA_real_ }, error = function(e) NA_real_)
    meas <- c(RR = "Risk ratio", OR = "Odds ratio", HR = "Hazard ratio", RD = "Risk difference", MD = "Mean difference", SMD = "Std. mean difference", IRR = "Incidence rate ratio")[[m$sm]] %||% m$sm
    # what it means, in the words of the plot: no clear difference when the interval crosses the line of no effect
    verdict <- if (prop) "" else if (is.finite(L) && is.finite(H) && L <= nul && H >= nul) "No clear difference" else if (is.finite(est)) (if (est < nul) p$left else p$right) else ""
    pt <- if (is.na(pv)) "p = n/a" else if (pv < 0.001) "p < 0.001" else paste("p =", formatC(pv, digits = 2, format = "f"))
    i2 <- 100 * m$I2; hw <- if (is.na(i2)) "" else if (i2 < 25) "low" else if (i2 < 50) "moderate" else if (i2 < 75) "substantial" else "considerable"
    # the line: the estimate and its interval against the line of no effect, on the scale of the forest plot
    ci_line <- if (!prop && all(is.finite(c(est, L, H)))) {
      tr <- if (ratio) log else identity; a <- tr(L) - tr(nul); b <- tr(H) - tr(nul); e <- tr(est) - tr(nul)
      span <- max(abs(c(a, b)), if (ratio) log(2) else 0) * 1.15; if (!is.finite(span) || span <= 0) span <- 1
      pos <- function(x) 50 + 46 * x / span
      ends <- if (ratio) exp(tr(nul) + c(-1, 1) * span / 1.15) else c(-1, 1) * span / 1.15
      lab <- function(x) format(signif(x, 2), trim = TRUE, scientific = FALSE)
      div(class = "ra2-ci", div(class = "ax"), div(class = "bar", style = sprintf("left:%.1f%%;width:%.1f%%", pos(a), pos(b) - pos(a))), div(class = "nl", style = "left:50%"),
          div(class = "dia", style = sprintf("left:%.1f%%", pos(e))),
          span(class = "tk", style = sprintf("left:%.1f%%", pos(tr(ends[1]) - tr(nul))), lab(ends[1])), span(class = "tk", style = "left:50%", if (ratio) "1" else "0"), span(class = "tk", style = sprintf("left:%.1f%%", pos(tr(ends[2]) - tr(nul))), lab(ends[2])))
    } else NULL
    div(class = "ra2",
      div(class = "ra2-top", span(class = "oc", if (nzchar(oc)) tagList(tags$i(), oc) else "Your analysis"),
          span(class = "k", paste(c(sprintf("%d %s", m$k, if (m$k == 1) "study" else "studies"), if (is.finite(nn) && nn > 0) sprintf("%s participants", format(nn, big.mark = ","))), collapse = " · "))),
      div(class = "ra2-ey", paste(meas, "·", if (p$model == "common") "common effect" else "random effects")),
      div(class = "ra2-v", tags$b(if (prop) formatC(est, digits = 3, format = "f") else num(est)), span(sprintf("95%% CI %s to %s", num(L), num(H)))),
      ci_line,
      if (p$model == "both") div(class = "ra2-second", sprintf("Common effect %s (95%% CI %s to %s)", num(bt(m$TE.common)), num(bt(m$lower.common)), num(bt(m$upper.common)))),
      div(class = "ra2-row",
        if (nzchar(verdict)) span(class = paste("pill", if (verdict == "No clear difference") "n" else "fv"), paste(verdict, "·", pt)) else span(class = "pill n", pt),
        if (!is.na(i2) && m$k > 1) span(class = paste("pill", if (i2 >= 50) "am" else "n"), title = paste("Q test", if (is.na(m$pval.Q)) "p = n/a" else if (m$pval.Q < 0.0001) "p < 0.0001" else sprintf("p = %.4f", m$pval.Q)), sprintf("I² %.0f%% · %s", i2, hw)),
        if (m$k > 1) span(class = "pill n", sprintf("τ² %.3f", m$tau2))))
  })
  outputOptions(output, "fp_result", suspendWhenHidden = FALSE)

  # "Reset to defaults" under the side panel: the analysis choices and the look of the plot.
  # The person's own text (title, arm names, labels) and the data are left alone.
  observeEvent(input$reset_ctl, {
    type <- pick(input$type, names(SPEC))
    updateSelectInput(session, "sm", selected = unname(SM_CHOICES[[type]][1]))
    updateSelectInput(session, "model", selected = "random")
    updateSelectInput(session, "tau", selected = "REML")
    updateSelectInput(session, "method", selected = "MH")
    updateSelectInput(session, "incr", selected = "only0")
    updateCheckboxInput(session, "hk", value = TRUE)
    updateCheckboxInput(session, "pi", value = TRUE)
    updateSelectInput(session, "layout", selected = "meta")
    updateSelectInput(session, "sort", selected = "none")
    updateSelectInput(session, "sq_col", selected = "#000000")
    for (n in c("weights", "het", "overall_p")) updateCheckboxInput(session, n, value = TRUE)
  })

  headline_ui <- renderUI({
    f <- fit(); req(isTRUE(f$ok))
    m <- f$env$m
    bt <- function(x) tryCatch(meta::backtransf(x, sm = m$sm, n = m$n.harmonic.mean), error = function(e) x)
    num <- function(x) formatC(x, digits = 2, format = "f")
    pv <- function(x) if (is.na(x)) "n/a" else if (x < 0.0001) "< 0.0001" else formatC(x, digits = 4, format = "f")
    line <- function(lab, te, lo, hi, p) {
      div(class = "stat-line",
        span(class = "stat-label", lab),
        span(class = "stat-value", num(bt(te))),
        span(class = "stat-ci", sprintf("95%% CI %s to %s", num(bt(lo)), num(bt(hi)))),
        span(class = "stat-p", paste("p", if (grepl("^<", pv(p))) pv(p) else paste("=", pv(p)))))
    }
    lab <- if (nzchar(m$sm)) m$sm else "Effect"
    mdl <- f$p$model
    tagList(
      if (mdl %in% c("random", "both")) line(paste(lab, "(random)"), m$TE.random, m$lower.random, m$upper.random, m$pval.random),
      if (mdl %in% c("common", "both")) line(paste(lab, "(common)"), m$TE.common, m$lower.common, m$upper.common, m$pval.common),
      div(class = "stat-line sub",
        span(sprintf("%d studies", m$k)),
        span(sprintf("I\u00b2 = %.0f%%", 100 * m$I2)),
        span(sprintf("\u03c4\u00b2 = %.3f", m$tau2)),
        span(paste("Q test p", if (is.na(m$pval.Q)) "= n/a" else if (m$pval.Q < 0.0001) "< 0.0001" else sprintf("= %.4f", m$pval.Q))))
    )
  })

  output$headline <- headline_ui

  output$methods_txt <- renderUI({
    f <- fit(); req(isTRUE(f$ok))
    div(class = "methods-text", enc2utf8(methods_text(f$p, f$k)))
  })
  output$results_txt <- renderUI({
    f <- fit(); req(isTRUE(f$ok))
    txt_ <- tryCatch(results_text(f$env$m, f$p, f$k), error = function(e) "A results paragraph could not be written for this analysis.")
    div(class = "report-block",
      div(class = "report-head", tags$button(type = "button", class = "btn btn-outline-primary btn-sm", onclick = copy_js, "Copy")),
      div(class = "report-text", tags$p(enc2utf8(txt_))))
  })
  output$summary_txt <- renderPrint({
    f <- fit(); req(isTRUE(f$ok)); print(f$env$m)
  })

  output$data_tbl <- renderDT({
    d <- raw(); req(d)
    datatable(d$data, rownames = FALSE, options = list(pageLength = 15, scrollX = TRUE, dom = "tip"))
  })

  # ---- Downloads ----
  save_plot <- function(file, ext, f) {
    w <- f$w; h <- f$h
    switch(ext,
      png = ragg::agg_png(file, width = w, height = h, units = "in", res = 300),
      tiff = ragg::agg_tiff(file, width = w, height = h, units = "in", res = 300, compression = "lzw"),
      pdf = grDevices::cairo_pdf(file, width = w, height = h),
      svg = svglite::svglite(file, width = w, height = h))
    on.exit(grDevices::dev.off())
    eval(parse(text = f$code$forest), f$env)
  }
  output$dl_png <- downloadHandler("forest_plot.png", function(file) { f <- fit(); req(isTRUE(f$ok)); save_plot(file, "png", f) })
  output$dl_tiff <- downloadHandler("forest_plot.tiff", function(file) { f <- fit(); req(isTRUE(f$ok)); save_plot(file, "tiff", f) })
  output$dl_pdf <- downloadHandler("forest_plot.pdf", function(file) { f <- fit(); req(isTRUE(f$ok)); save_plot(file, "pdf", f) })
  output$dl_svg <- downloadHandler("forest_plot.svg", function(file) { f <- fit(); req(isTRUE(f$ok)); save_plot(file, "svg", f) })
  # leave-one-out and funnel plots, drawn from the same code as on screen
  save_sens <- function(file, ext, w, h, code, f) {
    switch(ext,
      png = ragg::agg_png(file, width = w, height = h, units = "in", res = 300),
      pdf = grDevices::cairo_pdf(file, width = w, height = h),
      svg = svglite::svglite(file, width = w, height = h))
    on.exit(grDevices::dev.off())
    eval(parse(text = code), f$env)
  }
  for (ext in c("png", "pdf", "svg")) local({
    e2 <- ext
    output[[paste0("dl_loo_", e2)]] <- downloadHandler(paste0("leave_one_out.", e2), function(file) {
      f <- fit(); req(isTRUE(f$ok)); save_sens(file, e2, f$loo_w, f$loo_h, f$code$loo, f) })
    output[[paste0("dl_funnel_", e2)]] <- downloadHandler(paste0("funnel_plot.", e2), function(file) {
      f <- fit(); req(isTRUE(f$ok)); save_sens(file, e2, 5.8, f$fun_h, f$code$funnel, f) })
  })
  # everything in one zip
  output$dl_all <- downloadHandler(function() paste0("meta_analysis_", format(Sys.Date(), "%Y%m%d"), ".zip"), function(file) {
    f <- fit(); req(isTRUE(f$ok))
    d <- tempfile("ma_all_"); dir.create(file.path(d, "figures"), recursive = TRUE); dir.create(file.path(d, "tables"))
    on.exit(unlink(d, recursive = TRUE), add = TRUE)
    withProgress(message = "Preparing the zip file", value = 0.1, {
      one <- function(nm, ext, w, h, draw) tryCatch({
        p <- file.path(d, "figures", paste0(nm, ".", ext))
        switch(ext, png = ragg::agg_png(p, width = w, height = h, units = "in", res = 300), pdf = grDevices::cairo_pdf(p, width = w, height = h), svg = svglite::svglite(p, width = w, height = h))
        draw(); grDevices::dev.off()
      }, error = function(err) { while (grDevices::dev.cur() > 1) grDevices::dev.off() })
      for (ext in c("png", "pdf", "svg")) one("forest_plot", ext, f$w, f$h, function() eval(parse(text = f$code$forest), f$env))
      incProgress(0.2)
      for (ext in c("png", "pdf")) {
        one("leave_one_out", ext, f$loo_w, f$loo_h, function() eval(parse(text = f$code$loo), f$env))
        one("funnel_plot", ext, 5.8, f$fun_h, function() eval(parse(text = f$code$funnel), f$env))
        one("baujat_plot", ext, 6, f$bx_h, function() baujat_plot(f$env$m, f$p$title))
        one("galbraith_plot", ext, 6, f$bx_h, function() radial_plot(f$env$m, f$p$title))
      }
      incProgress(0.3)
      ir <- tryCatch(infl_run(f$env$m, f$p$tau, f$p$hk), error = function(err) NULL)
      if (!is.null(ir) && isTRUE(ir$ok)) utils::write.csv(ir$table, file.path(d, "tables", "influence_diagnostics.csv"), row.names = FALSE)
      if (!is.null(raw())) utils::write.csv(raw()$data, file.path(d, "tables", "data.csv"), row.names = FALSE, na = "")
      txt <- c("METHODS", methods_text(f$p, f$k), "", "RESULTS", tryCatch(results_text(f$env$m, f$p, f$k), error = function(err) ""), "", "FULL OUTPUT", utils::capture.output(print(f$env$m)))
      writeLines(enc2utf8(txt), file.path(d, "methods_results_and_output.txt"), useBytes = TRUE)
      nm <- if (is.null(f$csv) || !grepl("\\.(csv|txt)$", f$csv, ignore.case = TRUE)) "your_data.csv" else f$csv
      writeLines(build_script(f$code, f$p, nm, f$sep, f$enc, f$w, f$h), file.path(d, "forest_plot_analysis.R"), useBytes = TRUE)
      writeLines(c("Contents", "figures/  forest plot (PNG, PDF, SVG), leave-one-out, funnel, Baujat and Galbraith plots", "tables/   the data and the influence diagnostics",
                   "methods_results_and_output.txt  written Methods and Results and the full model output", "forest_plot_analysis.R  script that repeats the analysis"), file.path(d, "README.txt"))
      setProgress(0.95); zip_dir(d, file)
    })
  })
  output$dl_script <- downloadHandler("forest_plot_analysis.R", function(file) {
    f <- fit(); req(isTRUE(f$ok))
    nm <- if (is.null(f$csv) || !grepl("\\.(csv|txt)$", f$csv, ignore.case = TRUE)) "your_data.csv" else f$csv
    writeLines(build_script(f$code, f$p, nm, f$sep, f$enc, f$w, f$h), file, useBytes = TRUE)
  })
}

shinyApp(ui, server)
