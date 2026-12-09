# Extra tabs of the forest-plot mode: meta-regression, and influence (Baujat, Galbraith, influence diagnostics).
# extra_tabs_ui() returns the nav panels; extra_server() wires them to the analysis `fit` and the raw data `raw`.

code_box <- function(id) {
  tags$details(class = "mapping", tags$summary("R code for this analysis"), verbatimTextOutput(id))
}

extra_tabs_ui <- function() {
  list(
    nav_panel("Meta-regression", value = "metareg",
      p(class = "aside", "Does the effect change with a study characteristic, such as year or mean age?"),
      uiOutput("mr_pick"),
      uiOutput("mr_notice"),
      conditionalPanel("output.mr_ready",
        div(class = "sheet narrow", plotOutput("mr_plot", width = "620px", height = "auto")),
        howto_box("metareg", guide_metareg(), uiOutput("hw_mr")),
        div(class = "downloads", span("Download"),
          downloadButton("dl_mr_png", "PNG (300 dpi)", class = "btn-outline-primary btn-sm"),
          downloadButton("dl_mr_pdf", "PDF", class = "btn-outline-primary btn-sm")),
        h3("Coefficients"),
        tableOutput("mr_tbl")
      )
    ),
    nav_panel("Subgroups", value = "subgroups",
      p(class = "aside", "Does the effect differ between groups of studies, such as design or risk of bias?"),
      uiOutput("sg_pick"),
      uiOutput("sg_notice"),
      conditionalPanel("output.sg_ready",
        div(class = "sheet", plotOutput("sg_plot", width = "auto", height = "auto")),
        howto_box("subgroups", guide_subgroups(), uiOutput("hw_sg")),
        div(class = "downloads", span("Download"),
          downloadButton("dl_sg_png", "PNG (300 dpi)", class = "btn-outline-primary btn-sm"),
          downloadButton("dl_sg_pdf", "PDF", class = "btn-outline-primary btn-sm"),
          downloadButton("dl_sg_svg", "SVG", class = "btn-outline-primary btn-sm"),
          downloadButton("dl_sg_csv", "Table (CSV)", class = "btn-outline-primary btn-sm"))
      )
    ),
    nav_panel("Influence", value = "influence",
      p(class = "aside", "Which studies pull the result or cause the heterogeneity?"),
      uiOutput("infl_note"),
      h3("Baujat plot"),
      div(class = "sheet narrow", plotOutput("baujat_plot", width = "560px", height = "auto")),
      h3("Galbraith (radial) plot"),
      div(class = "sheet narrow", plotOutput("radial_plot", width = "560px", height = "auto")),
      howto_box("influence", guide_influence(), uiOutput("hw_infl")),
      div(class = "downloads", span("Download"),
        downloadButton("dl_baujat", "Baujat plot (PNG)", class = "btn-outline-primary btn-sm"),
        downloadButton("dl_baujat_pdf", "Baujat plot (PDF)", class = "btn-outline-primary btn-sm"),
        downloadButton("dl_radial", "Galbraith plot (PNG)", class = "btn-outline-primary btn-sm"),
        downloadButton("dl_radial_pdf", "Galbraith plot (PDF)", class = "btn-outline-primary btn-sm")),
      h3("Influence diagnostics"),
      
      DTOutput("infl_tbl"),
      div(class = "sheet narrow", plotOutput("infl_plot", width = "720px", height = "auto")),
      div(class = "downloads", span("Download"),
        downloadButton("dl_infl_png", "Diagnostics (PNG)", class = "btn-outline-primary btn-sm"),
        downloadButton("dl_infl_pdf", "Diagnostics (PDF)", class = "btn-outline-primary btn-sm"),
        downloadButton("dl_infl_csv", "Diagnostics (CSV)", class = "btn-outline-primary btn-sm"))
    )
  )
}

extra_server <- function(input, output, session, fit, raw, figs = NULL) {

  # ---- candidates for meta-regression ----
  cand <- reactive({
    f <- fit(); req(isTRUE(f$ok))
    d <- f$env$dat
    used <- f$used_cols %||% character(0)
    mr_candidates(d, exclude = used)
  })

  go_vars <- tags$a(href = "#", class = "inline-link", onclick = "return ponderisGoVars();", "Add variables in Data collection")
  output$mr_pick <- renderUI({
    f <- fit(); req(isTRUE(f$ok)); cd <- cand()
    if (!nrow(cd)) return(div(class = "notice warn",
      "No variable to analyze yet. Type one value per study (mean age, follow-up, year...) next to the PDF: ", go_vars, ". You need at least 3 studies with a value."))
    nm <- setNames(cd$col, paste0(cd$col, ifelse(cd$kind == "number", " (number)", " (groups)")))
    tagList(selectInput("mr_cov", "Variable", nm, width = "320px"), div(class = "aside", HTML(paste0("Need another? ", as.character(go_vars), "."))))
  })

  ttl <- function() { f <- tryCatch(fit(), error = function(e) NULL); if (!is.null(f) && isTRUE(f$ok)) f$p$title %||% "" else "" }
  tt_in <- function() if (nzchar(ttl())) 0.45 else 0
  hh <- function(base) function() base + if (nzchar(ttl())) 40 else 0
  mr_res <- reactive({
    f <- fit(); req(isTRUE(f$ok)); cd <- cand(); req(nrow(cd) > 0, input$mr_cov %in% cd$col)
    kind <- cd$kind[cd$col == input$mr_cov]
    x <- mr_covariate(f$env$dat[[input$mr_cov]], kind)
    mr_run(f$env$m, x, kind, input$mr_cov, f$p$tau, f$p$hk)
  })

  output$mr_ready <- reactive({ r <- tryCatch(mr_res(), error = function(e) NULL); !is.null(r) && isTRUE(r$ok) })
  outputOptions(output, "mr_ready", suspendWhenHidden = FALSE)

  output$mr_notice <- renderUI({
    r <- tryCatch(mr_res(), error = function(e) NULL); req(!is.null(r))
    if (!isTRUE(r$ok)) div(class = "notice error", role = "alert", r$error)
    else if (r$k < 10) div(class = "notice warn", sprintf("Only %d studies. A meta-regression needs about 10 studies per covariate; treat this as exploratory.", r$k))
  })
  output$mr_plot <- renderPlot({ r <- mr_res(); req(isTRUE(r$ok)); mr_plot(r, ttl()) }, width = 620, height = hh(460), res = 96)
  output$mr_tbl <- renderTable({
    r <- mr_res(); req(isTRUE(r$ok)); t <- r$table
    out <- data.frame(Term = t$term, Estimate = sprintf("%.3f", t$estimate), `95% CI` = sprintf("%.3f to %.3f", t$ci_lower, t$ci_upper),
                      p = ifelse(t$p < 0.001, "< 0.001", sprintf("%.3f", t$p)), check.names = FALSE)
    if (isTRUE(r$ratio)) {
      out[["Ratio (95% CI)"]] <- sprintf("%.3f (%.3f to %.3f)", t$ratio, t$ratio_lower, t$ratio_upper)
      if (r$kind == "number") out[["Ratio (95% CI)"]][t$term == "Intercept"] <- "not meaningful (covariate = 0)"
    }
    out
  }, striped = TRUE, spacing = "s", width = "auto")
  output$mr_text <- renderUI({
    r <- mr_res(); req(isTRUE(r$ok))
    div(class = "report-block",
      div(class = "report-head", tags$button(type = "button", class = "btn btn-outline-primary btn-sm", onclick = copy_js, "Copy")),
      div(class = "report-text", tags$p(enc2utf8(paste0(r$text, sprintf(" Test of moderators: QM = %.2f, p %s.", r$qm, if (r$qm_p < 0.001) "< 0.001" else sprintf("= %.3f", r$qm_p)))))))
  })
  output$hw_mr <- renderUI({ r <- mr_res(); req(isTRUE(r$ok)); howto_text(reading_metareg(r)) })
  output$mr_code <- renderText({ r <- mr_res(); req(isTRUE(r$ok)); paste(r$code, collapse = "\n") })

  save_base <- function(file, ext, w, h, draw) {
    if (ext == "png") ragg::agg_png(file, width = w, height = h, units = "in", res = 300) else grDevices::cairo_pdf(file, width = w, height = h)
    on.exit(grDevices::dev.off()); draw()
  }
  output$dl_mr_png <- downloadHandler("meta_regression.png", function(file) { r <- mr_res(); req(isTRUE(r$ok)); save_base(file, "png", 6.5, 4.8 + tt_in(), function() mr_plot(r, ttl())) })
  output$dl_mr_pdf <- downloadHandler("meta_regression.pdf", function(file) { r <- mr_res(); req(isTRUE(r$ok)); save_base(file, "pdf", 6.5, 4.8 + tt_in(), function() mr_plot(r, ttl())) })

  # ---- subgroups ----
  sg_cols <- reactive({
    f <- fit(); req(isTRUE(f$ok))
    dat <- f$env$dat; used <- unique(c(unlist(f$used_cols)))
    all <- setdiff(names(dat), used); lik <- sg_candidates(dat, exclude = used)
    list(likely = lik, other = setdiff(all, lik))
  })
  output$sg_pick <- renderUI({
    f <- fit(); req(isTRUE(f$ok)); cc <- sg_cols()
    ch <- list()
    if (length(cc$likely)) ch[["Columns that look like groups"]] <- as.list(cc$likely)
    if (length(cc$other)) ch[["Other columns of the file"]] <- as.list(cc$other)
    ch[["Type the groups here"]] <- setNames(list(SG_MANUAL), "Assign a group to each study myself")
    allv <- unlist(ch, use.names = FALSE)
    cur <- isolate(input$sg_var)
    sel <- if (!is.null(cur) && cur %in% allv) cur else if ("subgroup" %in% allv) "subgroup" else if (length(cc$likely)) cc$likely[1] else SG_MANUAL
    tagList(
      div(class = "inline-opts sg-pick",
        selectInput("sg_var", "Which column gives the group of each study?", ch, selected = sel, width = "340px"),
        textInput("sg_name", "Name of the grouping (shown on the plot)", value = isolate(input$sg_name %||% ""), placeholder = "e.g. Risk of bias, Design, Country", width = "340px")),
      
      uiOutput("sg_manual"),
      if (f$p$model != "common") checkboxInput("sg_tau", "Use one \u03c4\u00b2 for all subgroups", isolate(isTRUE(input$sg_tau))))
  })
  output$sg_manual <- renderUI({
    req(identical(input$sg_var, SG_MANUAL)); f <- fit(); req(isTRUE(f$ok))
    labs <- as.character(f$env$m$studlab)
    div(class = "sg-manual",
      p(class = "aside", "One group per study. The same word means the same group."),
      div(class = "sg-grid", lapply(seq_along(labs), function(i)
        div(class = "sg-row", tags$label(`for` = paste0("sg_man_", i), labs[i]),
          textInput(paste0("sg_man_", i), NULL, value = isolate(input[[paste0("sg_man_", i)]] %||% ""), width = "100%")))))
  })
  # what was chosen, read together and with a short pause so typing the groups does not re-run the analysis on every key
  sg_in <- debounce(reactive({
    f <- fit(); req(isTRUE(f$ok)); req(input$sg_var)
    man <- if (identical(input$sg_var, SG_MANUAL)) vapply(seq_len(f$env$m$k), function(i) as.character(input[[paste0("sg_man_", i)]] %||% ""), "") else NULL
    list(var = input$sg_var, tau = isTRUE(input$sg_tau), name = input$sg_name %||% "", man = man)
  }), 600)
  sg_res <- reactive({
    f <- fit(); req(isTRUE(f$ok)); x <- sg_in()
    if (!identical(x$var, SG_MANUAL)) req(x$var %in% names(f$env$dat))
    sg_run(f, x$var, x$tau, x$name, x$man)
  })
  output$sg_ready <- reactive({ r <- tryCatch(sg_res(), error = function(e) NULL); !is.null(r) && isTRUE(r$ok) })
  outputOptions(output, "sg_ready", suspendWhenHidden = FALSE)
  output$sg_notice <- renderUI({
    r <- tryCatch(sg_res(), error = function(e) NULL); req(!is.null(r))
    # too few groups typed yet is a hint, not an error
    if (!isTRUE(r$ok) && grepl("^Type at least two different group names", r$error %||% "")) div(class = "sg-hint", "Type a group for each study, at least two different ones (for example \"Low risk\" and \"High risk\"). The comparison appears as soon as there are two.")
    else if (!isTRUE(r$ok)) div(class = "notice error", role = "alert", r$error)
    else tagList(
      if (r$small) div(class = "notice warn", "A subgroup with one study has no pooled estimate of its own: its row shows that study alone."),
      if (r$k < 10) div(class = "notice warn", sprintf("Only %d studies. A comparison between subgroups needs about 10 studies; treat it as exploratory.", r$k)))
  })
  sg_draw <- function(r) tryCatch(eval(parse(text = r$forest), r$env), error = function(e) { plot.new(); text(0.5, 0.5, paste("This plot could not be drawn.\n", conditionMessage(e)), cex = 0.9) })
  output$sg_plot <- renderPlot({ r <- sg_res(); req(isTRUE(r$ok)); sg_draw(r) },
    width = function() { r <- tryCatch(sg_res(), error = function(e) NULL); if (!is.null(r) && isTRUE(r$ok)) round(r$w * 96) else 400 },
    height = function() { r <- tryCatch(sg_res(), error = function(e) NULL); if (!is.null(r) && isTRUE(r$ok)) round(r$h * 96) else 200 }, res = 96)
  output$sg_tbl <- renderUI({
    r <- sg_res(); req(isTRUE(r$ok))
    mk <- function(tb, title) tagList(if (length(r$tabs) > 1) tags$h4(title),
      tags$table(class = "table table-sm km-table", tags$thead(tags$tr(lapply(names(tb), tags$th))),
        tags$tbody(lapply(seq_len(nrow(tb)), function(i) tags$tr(lapply(tb[i, , drop = FALSE], function(x) tags$td(if (is.na(x)) "" else as.character(x))))))))
    tt <- function(kind) { x <- r$tests[[kind]]; sprintf("Test for subgroup differences (%s): Q = %.2f, df = %d, p %s", if (kind == "random") "random effects" else "common effect", x$q, as.integer(x$df), .hw_p(x$p)) }
    tagList(
      if (!is.null(r$tabs$random)) mk(r$tabs$random, "Random-effects model"),
      if (!is.null(r$tabs$common)) mk(r$tabs$common, "Common-effect model"),
      lapply(names(r$tests), function(k) tags$p(tags$b(tt(k)))))
  })
  output$sg_text <- renderUI({
    r <- sg_res(); req(isTRUE(r$ok)); f <- fit()
    div(class = "report-block",
      div(class = "report-head", tags$button(type = "button", class = "btn btn-outline-primary btn-sm", onclick = copy_js, "Copy")),
      div(class = "report-text", tags$p(enc2utf8(paste(sg_reading(r, f), collapse = " ")))))
  })
  output$hw_sg <- renderUI({ r <- sg_res(); req(isTRUE(r$ok)); howto_text(sg_reading(r, fit())) })
  sg_code_txt <- function(r) paste(c("# Subgroup analysis (continues the analysis above, which created `m` and `dat`)", r$prep, "print(m_sub)", "", r$forest), collapse = "\n")
  output$sg_code <- renderText({ r <- sg_res(); req(isTRUE(r$ok)); sg_code_txt(r) })
  sg_save <- function(ext) function(file) {
    r <- sg_res(); req(isTRUE(r$ok))
    switch(ext, png = ragg::agg_png(file, width = r$w, height = r$h, units = "in", res = 300), pdf = grDevices::cairo_pdf(file, width = r$w, height = r$h), svg = svglite::svglite(file, width = r$w, height = r$h))
    on.exit(grDevices::dev.off()); sg_draw(r)
  }
  output$dl_sg_png <- downloadHandler("forest_plot_subgroups.png", sg_save("png"))
  output$dl_sg_pdf <- downloadHandler("forest_plot_subgroups.pdf", sg_save("pdf"))
  output$dl_sg_svg <- downloadHandler("forest_plot_subgroups.svg", sg_save("svg"))
  output$dl_sg_csv <- downloadHandler("subgroups_table.csv", function(file) {
    r <- sg_res(); req(isTRUE(r$ok))
    out <- do.call(rbind, lapply(names(r$tabs), function(k) cbind(Model = if (k == "random") "Random effects" else "Common effect", r$tabs[[k]])))
    utils::write.csv(out, file, row.names = FALSE, fileEncoding = "UTF-8")
  })
  # for the Code page and the zip: the code of the analyses that have been run in these tabs
  session$userData$mr_code <- function() { r <- tryCatch(mr_res(), error = function(e) NULL); if (!is.null(r) && isTRUE(r$ok)) paste(c("# Meta-regression (continues the analysis, which created `m`)", r$code), collapse = "\n") else NULL }
  session$userData$infl_code <- function() { r <- tryCatch(infl(), error = function(e) NULL); if (!is.null(r) && isTRUE(r$ok)) paste(c("# Influence diagnostics (continues the analysis, which created `m`)", r$code), collapse = "\n") else NULL }
  # for Writing: what the two analyses found, to suggest Methods and Results text (NULL until they have been run)
  session$userData$sg_result <- function() { r <- tryCatch(sg_res(), error = function(e) NULL); if (!is.null(r) && isTRUE(r$ok)) r else NULL }
  session$userData$mr_result <- function() { r <- tryCatch(mr_res(), error = function(e) NULL); if (!is.null(r) && isTRUE(r$ok)) r else NULL }
  # the subgroup code of the group last chosen
  session$userData$sg_code <- function() { r <- tryCatch(sg_res(), error = function(e) NULL); if (!is.null(r) && isTRUE(r$ok)) sg_code_txt(r) else NULL }

  # ---- influence ----
  infl <- reactive({ f <- fit(); req(isTRUE(f$ok)); infl_run(f$env$m, f$p$tau, f$p$hk) })
  output$infl_note <- renderUI({
    f <- fit(); req(isTRUE(f$ok)); r <- infl()
    if (f$k < 5) tagList(div(class = "notice warn", sprintf("Only %d studies. These plots are only a rough guide with so few studies.", f$k)), div(class = "aside", infl_note(r)))
    else div(class = "aside", infl_note(r))
  })
  output$baujat_plot <- renderPlot({ f <- fit(); req(isTRUE(f$ok)); baujat_plot(f$env$m, ttl()) }, width = 560, height = hh(480), res = 96)
  output$radial_plot <- renderPlot({ f <- fit(); req(isTRUE(f$ok)); radial_plot(f$env$m, ttl()) }, width = 560, height = hh(480), res = 96)
  output$infl_plot <- renderPlot({ r <- infl(); req(isTRUE(r$ok)); infl_plot(r, ttl()) }, width = 720, height = hh(720), res = 96)
  output$hw_infl <- renderUI({ r <- infl(); req(isTRUE(r$ok)); howto_text(reading_influence(r)) })
  output$infl_tbl <- renderDT({
    r <- infl(); req(isTRUE(r$ok)); t <- r$table
    names(t) <- c("Study", "Studentized residual", "DFFITS", "Cook's distance", "Hat value", "Weight (%)", "τ² without", "I² without (%)", "Influential")
    datatable(t, rownames = FALSE, options = list(pageLength = 20, dom = "t", scrollX = TRUE)) |>
      formatRound(c("Studentized residual", "DFFITS", "Cook's distance", "Hat value", "Weight (%)", "τ² without", "I² without (%)"), 3)
  })
  output$infl_code <- renderText({ r <- infl(); req(isTRUE(r$ok)); paste(r$code, collapse = "\n") })
  output$dl_baujat <- downloadHandler("baujat_plot.png", function(file) { f <- fit(); req(isTRUE(f$ok)); save_base(file, "png", 6, 5.2 + tt_in(), function() baujat_plot(f$env$m, ttl())) })
  output$dl_radial <- downloadHandler("galbraith_plot.png", function(file) { f <- fit(); req(isTRUE(f$ok)); save_base(file, "png", 6, 5.2 + tt_in(), function() radial_plot(f$env$m, ttl())) })
  output$dl_baujat_pdf <- downloadHandler("baujat_plot.pdf", function(file) { f <- fit(); req(isTRUE(f$ok)); save_base(file, "pdf", 6, 5.2 + tt_in(), function() baujat_plot(f$env$m, ttl())) })
  output$dl_radial_pdf <- downloadHandler("galbraith_plot.pdf", function(file) { f <- fit(); req(isTRUE(f$ok)); save_base(file, "pdf", 6, 5.2 + tt_in(), function() radial_plot(f$env$m, ttl())) })
  output$dl_infl_png <- downloadHandler("influence_diagnostics.png", function(file) { r <- infl(); req(isTRUE(r$ok)); save_base(file, "png", 7.5, 7.5 + tt_in(), function() infl_plot(r, ttl())) })
  output$dl_infl_pdf <- downloadHandler("influence_diagnostics.pdf", function(file) { r <- infl(); req(isTRUE(r$ok)); save_base(file, "pdf", 7.5, 7.5 + tt_in(), function() infl_plot(r, ttl())) })
  output$dl_infl_csv <- downloadHandler("influence_diagnostics.csv", function(file) { r <- infl(); req(isTRUE(r$ok)); utils::write.csv(r$table, file, row.names = FALSE) })

  # what "Send to Writing" can draw from this part of Analysis (a copy of the figure as it is now)
  if (!is.null(figs)) {
    png_dev <- function(file, w, h, res) ragg::agg_png(file, width = w, height = h, units = "in", res = res)
    okf <- function(expr) function() isTRUE(tryCatch(expr(), error = function(e) FALSE))
    figs$sg <- list(title = "Subgroup analysis", ok = okf(function() isTRUE(sg_res()$ok)),
      draw = function(file, res = 200) { r <- sg_res(); png_dev(file, r$w, r$h, res); on.exit(grDevices::dev.off()); sg_draw(r) },
      caption = function() "Forest plot by subgroup. The test for subgroup differences is shown under the plot.")
    figs$mr <- list(title = "Meta-regression", ok = okf(function() isTRUE(mr_res()$ok)),
      draw = function(file, res = 200) { r <- mr_res(); png_dev(file, 6.5, 4.8 + tt_in(), res); on.exit(grDevices::dev.off()); mr_plot(r, ttl()) },
      caption = function() "Meta-regression bubble plot. Each circle is a study, sized by its weight; the line is the fitted regression.")
    figs$baujat <- list(title = "Baujat plot", ok = okf(function() isTRUE(fit()$ok)),
      draw = function(file, res = 200) { f <- fit(); png_dev(file, 6, 5.2 + tt_in(), res); on.exit(grDevices::dev.off()); baujat_plot(f$env$m, ttl()) },
      caption = function() "Baujat plot. Horizontal axis: contribution of each study to the heterogeneity; vertical axis: its influence on the pooled result.")
    figs$radial <- list(title = "Galbraith plot", ok = okf(function() isTRUE(fit()$ok)),
      draw = function(file, res = 200) { f <- fit(); png_dev(file, 6, 5.2 + tt_in(), res); on.exit(grDevices::dev.off()); radial_plot(f$env$m, ttl()) },
      caption = function() "Galbraith (radial) plot of the included studies.")
    figs$infl <- list(title = "Influence diagnostics", ok = okf(function() isTRUE(infl()$ok)),
      draw = function(file, res = 200) { r <- infl(); png_dev(file, 7.5, 7.5 + tt_in(), res); on.exit(grDevices::dev.off()); infl_plot(r, ttl()) },
      caption = function() "Influence diagnostics of each study.")
  }
}
