# "Review tools" mode: PRISMA flow chart, risk of bias (RoB 2, ROBINS-I, Newcastle-Ottawa) and GRADE certainty of evidence.

# The PRISMA flow diagram: step 5 of Screening
prisma_panel_ui <- function(plot = TRUE) {
div(class = "pr-layout",
          div(class = "pr-inputs",
            uiOutput("pr_screen_note"),
            div(class = "aside", "Type the numbers your search and screening gave. The app works out the rest of the flow and warns you when they do not add up."),
            step("Identification", help = "List each database you searched, one per line, followed by a comma and how many records it gave. Register or other-source records are optional: leave them empty and they disappear from the diagram. If records were removed before screening for another reason, write the reason and the count, one per line.",
              textAreaInput("pr_dbs", "Databases searched, with the number of records from each", rows = 4, width = "100%",
                            placeholder = "PubMed, 612\nEmbase, 540\nCochrane CENTRAL, 98"),
              fluidRow(column(6, numericInput("pr_other", "Records from registers or other sources", NA, min = 0)),
                       column(6, textInput("pr_other_name", "Name of that source (optional)", "", placeholder = "ClinicalTrials.gov"))),
              fluidRow(column(6, numericInput("pr_dup", "Duplicates removed", NA, min = 0)),
                       column(6, numericInput("pr_auto", "Removed by automation tools", NA, min = 0))),
              textAreaInput("pr_oth_rem", "Removed for other reasons, with the reason (optional)", rows = 2, width = "100%",
                            placeholder = "Retracted records, 4")),
            step("Screening", help = "Type how many records were excluded by title and abstract. If your review did not track reports sought or not retrieved, untick the box and that step leaves the diagram.",
              numericInput("pr_excl", "Records excluded at title and abstract", NA, min = 0),
              checkboxInput("pr_use_sought", "Show the step \"reports sought / not retrieved\"", TRUE),
              conditionalPanel("input.pr_use_sought", numericInput("pr_nr", "Reports not retrieved", NA, min = 0))),
            step("Eligibility and inclusion", help = "List why reports were excluded after reading them, one reason per line with the count. The flow diagram updates as you type.",
              textAreaInput("pr_reasons", "Reports excluded after reading, with the reason", rows = 5, width = "100%",
                            placeholder = "Wrong population, 12\nNo outcome data, 8\nConference abstract, 5"),
              div(class = "aside", "One reason per line, followed by a comma and the number."),
              numericInput("pr_ma", "Studies in the meta-analysis (filled from Full text)", NA, min = 0),
              actionLink("pr_from_fit", "Use the number of studies from my forest plot")),
            step("Appearance", help = "Choose what to show. The side labels (Identification, Screening, Included) and the yellow title follow the official PRISMA template, and you can hide either one.",
              checkboxInput("pr_banner", "Show the title banner", TRUE),
              checkboxInput("pr_bands", "Show the side labels (Identification, Screening, Included)", TRUE))
          ),
          div(class = "pr-out",
            uiOutput("pr_notice"),
            if (plot) div(class = "sheet narrow", plotOutput("pr_plot", width = "720px", height = "860px")),
            div(class = "downloads", span("Download"),
              downloadButton("dl_pr_png", "PNG (300 dpi)", class = "btn-outline-primary btn-sm"),
              downloadButton("dl_pr_pdf", "PDF", class = "btn-outline-primary btn-sm"),
              downloadButton("dl_pr_svg", "SVG", class = "btn-outline-primary btn-sm")),
            div(class = "aside", "Format follows the PRISMA statement (Page et al., BMJ 2021).")
          )
        )
}

review_ui <- function() {
  div(class = "review sq",
    uiOutput("sq_bar"),
    navset_underline(id = "rev_tabs",
      rb_panel_ui(),
      nav_panel("Summary and figure", value = "rob", rb_step2_ui())))
}

review_server <- function(input, output, session, fit, prefill = NULL, figs = NULL) {

  save_plot <- function(file, ext, w, h, draw) {
    switch(ext, png = ragg::agg_png(file, width = w, height = h, units = "in", res = 300),
                pdf = grDevices::cairo_pdf(file, width = w, height = h), svg = svglite::svglite(file, width = w, height = h))
    on.exit(grDevices::dev.off()); draw()
  }

  # ---------------- PRISMA ----------------
  observeEvent(input$pr_from_fit, {
    f <- fit(); if (isTRUE(f$ok)) updateNumericInput(session, "pr_ma", value = f$k)
    else showNotification("Load your data in the forest-plot mode first.", type = "warning")
  })
  pr <- reactive({
    dbs <- prisma_parse_reasons(input$pr_dbs); rem <- prisma_parse_reasons(input$pr_oth_rem)
    prisma_flow(0, input$pr_other, input$pr_dup, input$pr_auto, 0, input$pr_excl, input$pr_nr, prisma_parse_reasons(input$pr_reasons),
                if (is.na(input$pr_ma %||% NA)) NA else input$pr_ma,
                db_list = if (nrow(dbs)) dbs else NULL, removed_list = if (nrow(rem)) rem else NULL,
                other_name = input$pr_other_name, use_sought = isTRUE(input$pr_use_sought %||% TRUE))
  })
  pr_draw <- function() prisma_plot(pr(), bands = isTRUE(input$pr_bands %||% TRUE), banner = isTRUE(input$pr_banner %||% TRUE))
  output$pr_notice <- renderUI({
    fl <- pr(); tagList(lapply(fl$errors, function(e) div(class = if (grepl("^Enter the databases", e)) "notice info" else "notice error", role = if (grepl("^Enter the databases", e)) NULL else "alert", e)), lapply(fl$warnings, function(w) div(class = "notice warn", w)),
                        if (anyNA(c(prisma_parse_reasons(input$pr_reasons)$n, prisma_parse_reasons(input$pr_dbs)$n, prisma_parse_reasons(input$pr_oth_rem)$n))) div(class = "notice warn", "A line has no number after it and is counted as 0. Write it as: name, 12"))
  })
  output$pr_plot <- renderPlot(pr_draw(), width = 720, height = 860, res = 96)
  output$dl_pr_png <- downloadHandler("prisma_flow.png", function(file) save_plot(file, "png", 7.5, 9, function() pr_draw()))
  output$dl_pr_pdf <- downloadHandler("prisma_flow.pdf", function(file) save_plot(file, "pdf", 7.5, 9, function() pr_draw()))
  output$dl_pr_svg <- downloadHandler("prisma_flow.svg", function(file) save_plot(file, "svg", 7.5, 9, function() pr_draw()))
  for (o in c("dl_pr_png", "dl_pr_pdf", "dl_pr_svg")) outputOptions(output, o, suspendWhenHidden = FALSE)

  # ---------------- Risk of bias: the figure is drawn from the judgements made in step 1 ----------------
  rob_tool <- reactive(prefill()$tool %||% "rob2")
  rob_data <- reactive({
    tool <- rob_tool(); tl <- ROB_TOOLS[[tool]]; rows <- Filter(function(r) identical(r$tool, tool), prefill()$rows %||% list()); req(length(rows) > 0)
    d <- rob_template(tool, make.unique(trimws(vapply(rows, `[[`, "", "name"))))
    for (j in seq_along(tl$short)) d[[tl$short[j]]] <- vapply(rows, function(r) {
      if (tool == "nos") { if (is.na(r$overall)) NA_character_ else as.character(c(r$nos$sel, r$nos$comp, r$nos$out)[j]) }
      else { l <- if (j <= length(r$levels)) r$levels[j] else NA_character_; if (is.na(l)) NA_character_ else if (l == "Low*") "Low" else l }
    }, character(1))
    d
  })
  complete_rows <- reactive({ d <- rob_data(); d[stats::complete.cases(d), , drop = FALSE] })
  has_rows <- reactive({ r <- tryCatch(complete_rows(), error = function(e) NULL); !is.null(r) && nrow(r) > 0 })
  output$rob_has <- reactive(has_rows())
  outputOptions(output, "rob_has", suspendWhenHidden = FALSE)
  drawn <- reactiveVal(FALSE)
  observeEvent(input$rb_draw, drawn(TRUE))
  output$rob_shown <- reactive(isTRUE(drawn()) && isTRUE(has_rows())); outputOptions(output, "rob_shown", suspendWhenHidden = FALSE)
  output$rob_not_nos <- reactive(rob_tool() != "nos"); outputOptions(output, "rob_not_nos", suspendWhenHidden = FALSE)
  rob_rows <- debounce(complete_rows, 500)   # the figure takes a moment to draw, so wait until the person stops changing cells
  output$rob_note <- renderUI(if (!rob_has_robvis() && !rob_tool() %in% c("nos", "robins2"))
    div(class = "notice warn", "For the figure in the style of the robvis package (traffic light with the domain key, plus the summary bars), install it once in R: install.packages(\"robvis\"). Until then a simpler figure is drawn."))
  rob_fig_ok <- reactive(rob_has_robvis() && !rob_tool() %in% c("nos", "robins2"))
  output$rob_fig_on <- reactive(rob_fig_ok()); outputOptions(output, "rob_fig_on", suspendWhenHidden = FALSE)
  if (!is.null(figs)) {
    figs$prisma <- list(ok = function() length(pr()$errors) == 0, sig = function() wr_hash(paste(deparse(pr()), collapse = "")),
      draw = function(file, res = 200) { ragg::agg_png(file, width = 7.5, height = 9, units = "in", res = res); on.exit(grDevices::dev.off()); pr_draw() },
      caption = function() "PRISMA flow chart of the identification, screening and inclusion of studies.")
  }
  rob_psize <- ROB_PSIZE
  rob_dim <- reactive(rob_fig_size(rob_rows(), rob_tool(), rob_psize))
  rob_h <- reactive({ n <- nrow(rob_rows()); round(max(3.2, 0.62 * n + 2.8) * 96) })
  rob_w <- reactive({ round(max(7, 5 + length(ROB_TOOLS[[rob_tool()]]$short) * 1.1) * 96) })
  output$rob_fig <- renderPlot({ req(rob_fig_ok()); tryCatch(rob_fig_draw(rob_rows(), rob_tool(), input$rob_letter %||% "", rob_psize), error = function(e) { grid::grid.newpage(); grid::grid.text(paste(strwrap(paste("Could not draw the figure with robvis:", conditionMessage(e)), 70), collapse = "\n")) }) },
                               width = function() if (rob_fig_ok()) round(rob_dim()[["w"]] * 96) else 100, height = function() if (rob_fig_ok()) round(rob_dim()[["h"]] * 96) else 100, res = 96)
  output$rob_traffic <- renderPlot(rob_traffic_plot(rob_rows(), rob_tool()), width = function() rob_w(), height = function() rob_h(), res = 96)
  output$rob_summary <- renderPlot(rob_summary_plot(rob_rows(), rob_tool()), width = 760, height = 380, res = 96)
  output$rob_tbl <- renderTable(rob_table(rob_rows(), rob_tool()), striped = TRUE, spacing = "s", width = "auto")
  # one figure file: the robvis-style figure when available, else the plain traffic light
  rob_save <- function(file, ext) {
    d <- complete_rows(); tool <- rob_tool()
    if (rob_fig_ok()) {
      sz <- rob_fig_size(d, tool, rob_psize); w <- sz[["w"]]; h <- sz[["h"]]
      draw <- function() rob_fig_draw(d, tool, input$rob_letter %||% "", rob_psize)
    } else { w <- rob_w() / 96; h <- rob_h() / 96; draw <- function() rob_traffic_plot(d, tool) }
    switch(ext, png = ragg::agg_png(file, width = w, height = h, units = "in", res = 300),
                tiff = ragg::agg_tiff(file, width = w, height = h, units = "in", res = 300, compression = "lzw"),
                pdf = grDevices::cairo_pdf(file, width = w, height = h))
    on.exit(grDevices::dev.off()); draw()
  }
  if (!is.null(figs)) figs$rob <- list(ok = function() nrow(complete_rows()) > 0, sig = function() wr_hash(paste(deparse(complete_rows()), rob_tool(), collapse = "")),
    draw = function(file, res = 200) { d <- complete_rows(); tool <- rob_tool()
      if (rob_fig_ok()) { sz <- rob_fig_size(d, tool, rob_psize); w <- sz[["w"]]; h <- sz[["h"]]; dr <- function() rob_fig_draw(d, tool, input$rob_letter %||% "", rob_psize) } else { w <- rob_w() / 96; h <- rob_h() / 96; dr <- function() rob_traffic_plot(d, tool) }
      ragg::agg_png(file, width = w, height = h, units = "in", res = res); on.exit(grDevices::dev.off()); dr() },
    caption = function() sprintf("Risk of bias of the included studies, assessed with %s.", RB_TOOL_NAME[[rob_tool()]]))
  output$dl_rob_png <- downloadHandler("risk_of_bias_figure.png", function(file) rob_save(file, "png"))
  output$dl_rob_tiff <- downloadHandler("risk_of_bias_figure.tiff", function(file) rob_save(file, "tiff"))
  output$dl_rob_pdf <- downloadHandler("risk_of_bias_figure.pdf", function(file) rob_save(file, "pdf"))
  output$dl_rob_csv <- downloadHandler("risk_of_bias.csv", function(file) utils::write.csv(rob_table(complete_rows(), rob_tool()), file, row.names = FALSE))

  # ---------------- GRADE ----------------
  grade_server(input, output, session, fit, rob_rows = complete_rows, rob_tool = rob_tool, dc_outs = reactive(prefill()$outs), prefill = prefill)
}
