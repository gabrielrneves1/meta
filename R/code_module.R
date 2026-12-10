# "Code" (main area): everything a reviewer may ask for in one place.
# What was used (settings and software), the tables, the code of every analysis and the full model output, all in one package.

cd_card <- function(id, title, lead = NULL, ...) tags$section(class = "cd-card", id = id,
  h2(class = "cd-h", title), if (!is.null(lead)) p(class = "aside cd-lead", lead), ...)

code_page_ui <- function() {
  div(class = "cd-page",
    div(class = "cd-top",
      h1("Audit trail"),
      p(class = "cd-sub", "For the reviewer: code and reproducibility. The settings and software behind each result, the tables, and the code that repeats every analysis. Nothing here changes your analysis; it only reads it.")),
    conditionalPanel("!output.has_data && !output.km_has_data",
      div(class = "empty cd-empty",
        h2("Nothing to document yet"),
        p(class = "lede", "Run an analysis first. The settings, tables and code appear here as soon as a forest plot or a Kaplan-Meier analysis exists."),
        div(class = "empty-actions",
          tags$button(type = "button", class = "btn btn-primary an-go", `data-go-mode` = "forest", "Open Analysis")))),
    conditionalPanel("output.has_data || output.km_has_data",
      div(class = "cd-index", tags$span("Jump to"),
        lapply(list(c("cd_settings", "Settings"), c("cd_software", "Software"), c("cd_tables", "Tables"), c("cd_code", "Code"), c("cd_output", "Model output"), c("cd_pack", "Download")),
          function(x) tags$a(href = paste0("#", x[1]), onclick = sprintf("document.getElementById('%s').scrollIntoView({behavior:'smooth',block:'start'});return false;", x[1]), x[2]))),
      cd_card("cd_settings", "1. What was used", "The choices behind the results, in the words of the methods section.",
        conditionalPanel("output.has_data", uiOutput("cd_settings_ui")),
        conditionalPanel("output.km_has_data", uiOutput("cd_km_settings_ui"))),
      cd_card("cd_software", "2. Software", NULL, uiOutput("code_software")),
      cd_card("cd_tables", "3. Tables", "The numbers behind the figures, ready to send or paste into a supplement.",
        conditionalPanel("output.has_data",
          tags$h3("Results of each study"),
          uiOutput("cd_study_tbl"),
          div(class = "downloads", downloadButton("dl_cd_study", "Study results (CSV)", class = "btn-outline-primary btn-sm")),
          tags$h3("Data as analyzed"),
          p(class = "aside", "The rows and columns the model used, after studies with missing values were left out."),
          DTOutput("cd_data_tbl"),
          div(class = "downloads", downloadButton("dl_cd_data", "Data as analyzed (CSV)", class = "btn-outline-primary btn-sm"))),
        conditionalPanel("!output.has_data && output.km_has_data",
          p(class = "aside", "The Kaplan-Meier tables are in Analysis, Time-to-event, tabs Data and Check."))),
      cd_card("cd_code", "4. Code", "Run in R, in this order, to repeat the analysis. Each block says what it does.",
        conditionalPanel("output.has_data",
          code_block("Analysis command", "code_analysis", "Reads your columns and runs the meta-analysis. This is the part journals usually ask for."),
          code_block("Forest plot command", "code_forest_cmd"),
          code_block("Sensitivity analyses and publication bias", "code_sens", "Leave-one-out, funnel plot and bias test, with the settings chosen in this app.")),
        uiOutput("cd_extra_code"),
        conditionalPanel("output.has_data",
          code_block("Complete script", "code_full", "The whole workflow in one file: reading the CSV, analysis, plots saved at publication size, and the versions used.",
            extra = downloadButton("dl_script2", "R script (.R)", class = "btn-primary btn-sm")))),
      cd_card("cd_output", "5. Full model output", "What R prints for the analysis, for the supplement or the reply to a reviewer.",
        conditionalPanel("output.has_data", verbatimTextOutput("summary_txt"),
          tags$h3("Publication bias test"), p(class = "aside", "The test chosen in the Funnel and bias tab."), verbatimTextOutput("bias_txt"))),
      cd_card("cd_pack", "6. Everything in one file", "A zip with the script, the data as loaded and as analyzed, the study table, the settings, the software versions and the model output.",
        div(class = "downloads", downloadButton("dl_code_zip", "Reproducibility package (.zip)", class = "btn-primary"))))
  )
}

code_page_server <- function(input, output, session, fit, raw) {
  sm_name <- function(sm) { x <- SM_NAMES[[sm]]; if (is.null(x)) sm else x }

  # one row per choice
  settings_rows <- function(f) {
    p <- f$p; rnd <- p$model %in% c("random", "both"); cmn <- p$model %in% c("common", "both")
    d <- raw()
    grp <- exists("grp", envir = f$env, inherits = FALSE)
    rows <- list(
      c("Data", sprintf("%s · %d studies analyzed", d$name %||% "your data", f$k)),
      c("Kind of data", SPEC[[p$type]]$title),
      c("Effect measure", sprintf("%s (%s)", sm_name(p$sm), p$sm)),
      c("Model", if (rnd && cmn) "Common effect and random effects" else if (rnd) "Random effects" else "Common effect"),
      if (identical(p$prop_method, "GLMM")) c("Pooling method", "Generalised linear mixed model (random-intercept logistic regression)"),
      if (rnd) c("Between-study variance (τ²)", if (identical(p$prop_method, "GLMM")) "Maximum likelihood (the GLMM)" else c(REML = "Restricted maximum likelihood (REML)", DL = "DerSimonian-Laird", PM = "Paule-Mandel")[[p$tau]]),
      if (rnd) c("Confidence interval of the pooled effect", if (isTRUE(p$hk)) (if (identical(p$prop_method, "GLMM")) "Hartung-Knapp adjustment" else "Hartung-Knapp adjustment with the ad hoc variance correction") else if (f$k < 3) "Wald (standard): Hartung-Knapp is not used with 2 studies" else "Wald (standard)"),
      if (rnd) c("Prediction interval", if (isTRUE(p$pi)) "Shown" else "Not shown"),
      if (p$type == "dich" && cmn) c("Common-effect method", c(MH = "Mantel-Haenszel", Inverse = "Inverse variance", Peto = "Peto")[[p$method]]),
      if (p$type == "dich" && p$method != "Peto") c("Zero cells", if (p$incr == "all") "0.5 added to every cell of every study when any study has a zero cell" else "0.5 added to the studies that have a zero cell"),
      c("Small-study effects test", BIAS_LONG[[p$bias]]),
      c("Subgroup column", if (grp) "Studies grouped in the forest plot (see the Subgroups tab for the test)" else "None in the main forest plot"),
      c("Order of the studies", c(none = "As in the file", year_asc = "Year, oldest first", year_desc = "Year, newest first", name_asc = "Study name, A to Z", name_desc = "Study name, Z to A", effect = "Effect size", weight = "Weight")[[p$sort]]),
      c("Forest plot style", p$layout))
    do.call(rbind, rows[!vapply(rows, is.null, TRUE)])
  }
  kv_table <- function(m) tags$table(class = "table table-sm cd-kv", tags$tbody(lapply(seq_len(nrow(m)), function(i) tags$tr(tags$th(m[i, 1]), tags$td(m[i, 2])))))

  output$cd_settings_ui <- renderUI({
    f <- fit(); req(isTRUE(f$ok))
    tagList(tags$h3("Forest plot"), kv_table(settings_rows(f)),
            div(class = "report-block",
              div(class = "report-head", tags$span("Methods sentence"), tags$button(type = "button", class = "btn btn-outline-primary btn-sm", onclick = copy_js, "Copy")),
              div(class = "report-text", tags$p(enc2utf8(methods_text(f$p, f$k))))))
  })
  output$cd_km_settings_ui <- renderUI({
    v <- function(x, d = "") if (is.null(x) || (length(x) == 1 && is.na(x)) || !nzchar(as.character(x))) d else as.character(x)
    rows <- rbind(
      c("Curve values", if (identical(input$km_scale, "percent")) "Percent (0 to 100)" else "Proportions (0 to 1)"),
      c("Published curves show", if (identical(input$km_curve_type, "cumulative")) "Cumulative incidence" else "Survival"),
      c("Time unit", v(input$km_time_unit, "months")),
      c("RMST horizon", v(input$km_tau, "shortest follow-up among the studies")),
      c("Landmark survival at", v(input$km_landmarks, "not requested")),
      c("Reconstruction", "Patient-level data rebuilt from the digitized curves and the numbers at risk (Guyot algorithm)"))
    tagList(tags$h3("Kaplan-Meier"), kv_table(rows))
  })

  study_tbl <- reactive({
    f <- fit(); req(isTRUE(f$ok)); m <- f$env$m
    bt <- function(x) tryCatch(meta::backtransf(x, sm = m$sm, n = m$n.harmonic.mean), error = function(e) x)
    out <- data.frame(Study = m$studlab, Effect = bt(m$TE), `CI lower` = bt(m$lower), `CI upper` = bt(m$upper), check.names = FALSE, stringsAsFactors = FALSE)
    if (!is.null(m$w.common) && f$p$model %in% c("common", "both")) out[["Weight, common (%)"]] <- 100 * m$w.common / sum(m$w.common)
    if (!is.null(m$w.random) && f$p$model %in% c("random", "both")) out[["Weight, random (%)"]] <- 100 * m$w.random / sum(m$w.random)
    pool <- function(lab, te, lo, hi) data.frame(Study = lab, Effect = bt(te), `CI lower` = bt(lo), `CI upper` = bt(hi), check.names = FALSE, stringsAsFactors = FALSE)
    pooled <- NULL
    if (f$p$model %in% c("common", "both")) pooled <- rbind(pooled, pool("Pooled, common effect", m$TE.common, m$lower.common, m$upper.common))
    if (f$p$model %in% c("random", "both")) pooled <- rbind(pooled, pool("Pooled, random effects", m$TE.random, m$lower.random, m$upper.random))
    for (nm in setdiff(names(out), names(pooled))) pooled[[nm]] <- NA_real_
    list(studies = out, pooled = pooled[, names(out), drop = FALSE], m = m)
  })
  output$cd_study_tbl <- renderUI({
    s <- study_tbl(); m <- s$m
    fmt <- function(x) ifelse(is.na(x), "", formatC(x, digits = 2, format = "f"))
    tb <- rbind(s$studies, s$pooled); for (j in 2:ncol(tb)) tb[[j]] <- fmt(tb[[j]])
    pq <- pq1(m)
    het <- sprintf("Heterogeneity: I² = %.0f%%, τ² = %s, Q = %.2f (df = %d), p %s", 100 * m$I2, formatC(m$tau2, digits = 3, format = "f"), as.numeric(m$Q)[1], as.integer(m$df.Q)[1],
                   if (is.na(pq)) "n/a" else if (pq < 0.001) "< 0.001" else paste("=", formatC(pq, digits = 3, format = "f")))
    tagList(
      tags$table(class = "table table-sm km-table", tags$thead(tags$tr(lapply(names(tb), tags$th))),
        tags$tbody(lapply(seq_len(nrow(tb)), function(i) tags$tr(class = if (i > nrow(s$studies)) "cd-pool", lapply(tb[i, , drop = FALSE], function(x) tags$td(as.character(x))))))),
      div(class = "aside", enc2utf8(het)))
  })
  output$dl_cd_study <- downloadHandler("study_results.csv", function(file) { s <- study_tbl(); utils::write.csv(rbind(s$studies, s$pooled), file, row.names = FALSE, na = "", fileEncoding = "UTF-8") })

  output$cd_data_tbl <- renderDT({
    f <- fit(); req(isTRUE(f$ok))
    datatable(f$env$dat, rownames = FALSE, options = list(pageLength = 10, scrollX = TRUE, dom = "tip"))
  })
  output$dl_cd_data <- downloadHandler("data_as_analysed.csv", function(file) { f <- fit(); req(isTRUE(f$ok)); utils::write.csv(f$env$dat, file, row.names = FALSE, na = "", fileEncoding = "UTF-8") })

  # code of the analyses that have been run in the Analysis tabs (subgroups, meta-regression, influence, Kaplan-Meier)
  extra_blocks <- reactive({
    ud <- session$userData; out <- list()
    f <- tryCatch(fit(), error = function(e) NULL)
    if (!is.null(f) && isTRUE(f$ok)) {
      sg <- tryCatch(ud$sg_code(), error = function(e) NULL); if (!is.null(sg)) out$sg <- list("Subgroup analysis", sg, "Continues the analysis command above. Run in R after it.")
      mr <- tryCatch(ud$mr_code(), error = function(e) NULL); if (!is.null(mr)) out$mr <- list("Meta-regression", mr, "For the covariate chosen in the Meta-regression tab.")
      inf <- tryCatch(ud$infl_code(), error = function(e) NULL); if (!is.null(inf)) out$infl <- list("Influence diagnostics", inf, "Baujat, Galbraith and influence diagnostics.")
    }
    km <- tryCatch(ud$km_script(), error = function(e) NULL); if (!is.null(km)) out$km <- list(paste0("Kaplan-Meier reconstruction", { o <- tryCatch(ud$km_outcome(), error = function(e) ""); if (nzchar(o)) paste0(" (", o, ")") else "" }), km, "Rebuilds the patients from the digitized curves and runs every Kaplan-Meier analysis. It is a complete script.")
    out
  })
  output$cd_extra_code <- renderUI({
    b <- extra_blocks(); if (!length(b)) return(NULL)
    lapply(names(b), function(k) {
      id <- paste0("cd_x_", k); output[[id]] <- renderText({ extra_blocks()[[k]][[2]] })
      code_block(b[[k]][[1]], id, b[[k]][[3]])
    })
  })

  # the whole package
  output$dl_code_zip <- downloadHandler(function() paste0("reproducibility_", format(Sys.Date(), "%Y%m%d"), ".zip"), function(file) {
    d <- tempfile("repro_"); dir.create(d); on.exit(unlink(d, recursive = TRUE), add = TRUE)
    f <- tryCatch(fit(), error = function(e) NULL); has_f <- !is.null(f) && isTRUE(f$ok)
    files <- character(0)
    wr <- function(nm, x) { writeLines(enc2utf8(x), file.path(d, nm), useBytes = TRUE); files <<- c(files, nm) }
    if (has_f) {
      nm <- if (is.null(f$csv) || !grepl("\\.(csv|txt)$", f$csv, ignore.case = TRUE)) "your_data.csv" else f$csv
      wr("forest_plot_analysis.R", build_script(f$code, f$p, nm, f$sep, f$enc, f$w, f$h))
      if (!is.null(raw())) utils::write.csv(raw()$data, file.path(d, "data_as_loaded.csv"), row.names = FALSE, na = "", fileEncoding = "UTF-8")
      utils::write.csv(f$env$dat, file.path(d, "data_as_analysed.csv"), row.names = FALSE, na = "", fileEncoding = "UTF-8")
      s <- study_tbl(); utils::write.csv(rbind(s$studies, s$pooled), file.path(d, "study_results.csv"), row.names = FALSE, na = "", fileEncoding = "UTF-8")
      st <- settings_rows(f); wr("settings.txt", c("Analysis settings", "", sprintf("%-42s %s", st[, 1], st[, 2]), "", methods_text(f$p, f$k)))
      wr("model_output.txt", utils::capture.output(print(f$env$m)))
    }
    ud <- session$userData
    for (k in names(extra_blocks())) { b <- extra_blocks()[[k]]; wr(c(sg = "subgroup_analysis.R", mr = "meta_regression.R", infl = "influence_diagnostics.R", km = "km_reconstruction.R")[[k]], b[[2]]) }
    sv <- software_versions()
    wr("software.txt", c(sprintf("R %s", sv$r), sprintf("meta %s", sv$meta), sprintf("metafor %s", if (is.na(sv$metafor)) "not installed" else sv$metafor), "", utils::capture.output(utils::sessionInfo())))
    wr("README.txt", c("Reproducibility package", "",
      "forest_plot_analysis.R   complete script of the forest plot analysis (needs the data file named inside it)",
      "data_as_loaded.csv       the file as it was read", "data_as_analysed.csv     the rows the model used", "study_results.csv        effect, confidence interval and weight of each study, and the pooled result",
      "settings.txt             what was chosen, and the methods sentence", "model_output.txt         the printed model", "software.txt             R and package versions",
      "other .R files           the subgroup, meta-regression, influence and Kaplan-Meier code, when they were run"))
    zip_dir(d, file)
  })
}
