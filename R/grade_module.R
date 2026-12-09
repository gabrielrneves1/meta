# GRADE tab: question, outcomes with the five domains, and the Summary of findings table, evidence profile and text for the paper.
# The pure functions (certainty, absolute effects, tables) live in grade_helpers.R.

GRADE_DOMAIN_CHOICES <- list(
  rob = c("Not serious" = "0", "Serious (-1)" = "1", "Very serious (-2)" = "2", "Extremely serious (-3, ROBINS-I critical)" = "3"),
  other = c("Not serious" = "0", "Serious (-1)" = "1", "Very serious (-2)" = "2"),
  pub = c("Undetected" = "0", "Suspected (-1)" = "1", "Strongly suspected (-2)" = "2"))
GRADE_DOMAIN_LABELS <- c(rob = "Risk of bias", inc = "Inconsistency", ind = "Indirectness", imp = "Imprecision", pub = "Publication bias")
GRADE_DOMAIN_HINTS <- c(
  rob = "Why? For example: most of the weight comes from trials with unclear allocation concealment.",
  inc = "Why? For example: substantial heterogeneity (I² = 62%) that is not explained.",
  ind = "Why? For example: the population differs from the review question, or a surrogate outcome was used.",
  imp = "Why? For example: the 95% CI includes appreciable benefit and harm.",
  pub = "Why? For example: funnel plot asymmetry, or many small studies from the industry.")

GRADE_SEG_LABELS <- list(
  rob = c("Not serious" = "0", "Serious" = "1", "Very serious" = "2", "Extremely serious" = "3"),
  other = c("Not serious" = "0", "Serious" = "1", "Very serious" = "2"),
  pub = c("Undetected" = "0", "Suspected" = "1", "Strongly suspected" = "2"))
GRADE_CERT_CLASS <- c("Very low" = "vl", "Low" = "lo", "Moderate" = "mo", "High" = "hi", "Not rated yet" = "nr")

# The GRADE tab, after Analysis: review question and outcomes on the left, one outcome at a time on the right, tables underneath.
grade_page_ui <- function() {
  div(class = "gd",
    div(class = "gd-main",
      div(class = "gd-left",
        div(class = "gd-card gd-rq", id = "gd_rq",
          div(class = "gd-rqh", tags$b("Review question"), tags$a(href = "#", class = "gd-edit", onclick = "gdToggleRq(); return false;", "Edit")),
          uiOutput("gr_qsum"),
          div(class = "gd-rqf",
            div(class = "gd-help", "These four lines become the title and the header of the Summary of findings table, as in Cochrane reviews."),
            textInput("gr_population", "Patient or population", "", width = "100%", placeholder = "Adults with a chronic total occlusion"),
            textInput("gr_setting", "Setting", "", width = "100%", placeholder = "Hospitals in several countries"),
            textInput("gr_intervention", "Intervention", "", width = "100%", placeholder = "PCI"),
            textInput("gr_comparison", "Comparison", "", width = "100%", placeholder = "CABG"))),
        div(class = "gd-card gd-outs",
          div(class = "gd-outh", tags$b("Outcomes"), span("from Data collection")),
          uiOutput("gr_list"),
          div(class = "gd-note", "A new outcome added in Data collection appears here."),
          div(class = "gd-btns",
            actionButton("gr_add", "Add an outcome", class = "btn-outline-primary btn-sm"),
            actionButton("gr_del", "Remove the last", class = "btn-outline-primary btn-sm")),
          actionLink("gr_from_fit", "Update from Analysis"),
          uiOutput("gr_suggest_note"),
          div(class = "gd-note", sprintf("At most %d outcomes, in order of importance. Include the important ones even when no study reported them.", GRADE_MAX_OUTCOMES)))),
      div(class = "gd-right",
        uiOutput("gr_blocks"),
        uiOutput("gr_issues"),
        div(class = "gd-card gd-tables", id = "gd_tables",
          navset_underline(id = "gr_views",
          nav_panel("Summary of findings", value = "sof",
            div(class = "sof-wrap", uiOutput("gr_sof")),
            div(class = "downloads", span("Copy or download"),
              tags$button(type = "button", class = "btn btn-primary btn-sm", onclick = grade_copy_js("gr_sof"), "Copy the table"),
              downloadButton("dl_gr_sof_doc", ".docx", class = "btn-outline-primary btn-sm"),
              downloadButton("dl_gr_csv", "Table (CSV)", class = "btn-outline-primary btn-sm")),
            div(class = "aside", "Layout and wording follow Chapter 14 of the Cochrane Handbook. \"Copy the table\" keeps the formatting when you paste it into your .docx.")),
          nav_panel("Evidence profile", value = "ep",
            div(class = "sof-wrap", uiOutput("gr_profile")),
            div(class = "downloads", span("Copy or download"),
              tags$button(type = "button", class = "btn btn-primary btn-sm", onclick = grade_copy_js("gr_profile"), "Copy the table"),
              downloadButton("dl_gr_ep_doc", ".docx", class = "btn-outline-primary btn-sm")),
            div(class = "aside", "The same judgments, one column per domain. It is usually placed in the supplement.")),
          nav_panel("Text for your paper", value = "txt",
            h3("Methods"),
            div(class = "report-block", div(class = "report-head", tags$button(type = "button", class = "btn btn-outline-primary btn-sm", onclick = copy_js, "Copy")),
                div(class = "report-text", uiOutput("gr_methods"))),
            h3("Results"),
            div(class = "report-block", div(class = "report-head", tags$button(type = "button", class = "btn btn-outline-primary btn-sm", onclick = copy_js, "Copy")),
                div(class = "report-text", uiOutput("gr_results"))),
            h3("References to cite"),
            tags$ul(lapply(grade_refs, tags$li))))))))
}

grade_copy_js <- function(id) sprintf(paste0("var t=document.querySelector('#%s table'); if(!t) return; var r=document.createRange(); r.selectNode(t); var s=window.getSelection(); s.removeAllRanges(); s.addRange(r);",
  "var ok=false; try{ ok=document.execCommand('copy'); }catch(e){} s.removeAllRanges(); var b=this; b.textContent= ok ? 'Copied' : 'Press Ctrl+C'; setTimeout(function(){b.textContent='Copy the table'},1800);"), id)

grade_server <- function(input, output, session, fit, rob_rows, rob_tool, dc_outs = function() NULL, prefill = function() NULL) {
  n_out <- reactiveVal(1L)
  gr_seed <- reactiveVal(list())     # values to put in blocks that are about to be (re)drawn
  gr_ver <- reactiveVal(0L)
  observeEvent(input$gr_add, { if (n_out() < GRADE_MAX_OUTCOMES) n_out(n_out() + 1L) else showNotification(sprintf("A Summary of findings table holds at most %d outcomes.", GRADE_MAX_OUTCOMES), type = "warning") })
  observeEvent(input$gr_del, n_out(max(n_out() - 1L, 1L)))

  gr_sug <- reactiveVal(list())      # suggestions per outcome block, from the open forest-plot analysis and the Risk of bias tab
  gr_i2 <- reactiveVal(list())
  gd_pal <- function(i) dc_col(i)[1]
  dc_color_of <- function(nm, i) { d <- dc_outs(); if (is.null(d) || !nrow(d) || !nzchar(nm)) return(gd_pal(i)); k <- match(tolower(trimws(nm)), tolower(trimws(as.character(d$name)))); if (is.na(k)) gd_pal(i) else dc_col(d$oid[k])[1] }

  # ---------------- outcomes of Data collection become blocks (names only: the person fills in the rest) ----------------
  dc_added <- reactiveVal(character())
  observe({
    d <- dc_outs(); req(!is.null(d), nrow(d) > 0)
    isolate({
      nm <- trimws(as.character(d$name)); nm <- nm[nzchar(nm)]; done <- dc_added(); new <- setdiff(nm, done); if (!length(new)) return()
      n <- n_out(); cur <- vapply(seq_len(n), function(i) .gt(input[[paste0("gr_name_", i)]]), ""); seed <- gr_seed(); added <- character()
      for (x in new) {
        if (tolower(x) %in% tolower(cur)) { added <- c(added, x); next }
        free <- which(!nzchar(cur) & !(as.character(seq_len(n)) %in% names(seed)))
        if (length(free)) t <- free[1] else if (n < GRADE_MAX_OUTCOMES) { n <- n + 1L; t <- n; cur[t] <- "" } else break
        ty <- if (!is.null(d$type)) as.character(d$type[match(x, trimws(as.character(d$name)))]) else ""
        ty <- if (length(ty) == 1 && !is.na(ty)) ty else ""
        ms <- if (ty == "cont") "MD" else if (ty %in% c("gen", "prop", "curves")) "Other" else "RR"
        # the starting point of the certainty follows the design of the included studies
        # (the design of the included studies: ROBINS-I starts high, other non-randomized studies start low, trials start high)
        dh <- tryCatch(prefill()$design, error = function(e) NULL) %||% ""
        dsg <- switch(dh, robins = GRADE_DESIGN_ROBINS, nrs = GRADE_DESIGN_NRS, rct = GRADE_DESIGN_RCT, GRADE_DESIGN_RCT)
        seed[[as.character(t)]] <- modifyList(seed[[as.character(t)]] %||% list(), list(name = x, measure = ms, design = dsg)); cur[t] <- x; added <- c(added, x)
      }
      if (!length(added)) return()
      gr_seed(seed); dc_added(c(done, added)); if (n > n_out()) n_out(n); gr_ver(gr_ver() + 1L)
    })
  })

  # ---------------- outcome blocks ----------------
  output$gr_blocks <- renderUI({
    n <- n_out(); gr_ver()
    seed <- isolate(gr_seed())
    blocks <- lapply(seq_len(n), function(i) {
      g <- function(f, default = "") {
        s <- seed[[as.character(i)]][[f]]
        if (!is.null(s)) s else { v <- isolate(input[[paste0("gr_", f, "_", i)]]); if (is.null(v)) default else v }
      }
      id <- function(f) paste0("gr_", f, "_", i)
      seg <- function(d) { ch <- GRADE_SEG_LABELS[[if (d == "rob") "rob" else if (d == "pub") "pub" else "other"]]
        sel <- as.character(g(d, "")); radioButtons(id(d), NULL, ch, selected = if (length(sel) == 1 && nzchar(sel)) sel else character(0), inline = TRUE) }
      dom <- function(d) div(class = "gd-dom",
        div(class = "gd-domh", tags$strong(GRADE_DOMAIN_LABELS[[d]]), div(class = paste("gd-seg", d), seg(d)), uiOutput(id(paste0("sug_", d)), class = "gd-sug")),
        textInput(id(paste0(d, "_t")), NULL, g(paste0(d, "_t")), width = "100%", placeholder = GRADE_DOMAIN_HINTS[[d]]))
      up <- function(d, label, choices) div(class = "gd-dom",
        div(class = "gd-domh", tags$strong(label), selectInput(id(d), NULL, choices, selected = g(d, "0"), width = "220px")),
        textInput(id(paste0(d, "_t")), NULL, g(paste0(d, "_t")), width = "100%", placeholder = "Why?"))
      div(class = "gd-block", `data-i` = i,
        div(class = "gd-card",
          div(class = "gd-bh",
            div(class = "gd-bt",
              div(class = "gd-bname", span(class = "gd-bdot", id = id("dot")), textInput(id("name"), NULL, g("name"), width = "100%", placeholder = "Outcome, for example all-cause mortality")),
              div(class = "gd-bsub",
                textInput(id("time"), NULL, g("time"), width = "150px", placeholder = "Time frame (optional)"),
                selectInput(id("importance"), NULL, c("Critical", "Important"), selected = g("importance", "Critical"), width = "130px"),
                span("Study design"),
                selectInput(id("design"), NULL,
                  c("Randomized trials (start high)" = GRADE_DESIGN_RCT, "Observational studies (start low)" = GRADE_DESIGN_NRS, "Observational studies assessed with ROBINS-I (start high)" = GRADE_DESIGN_ROBINS),
                  selected = g("design", GRADE_DESIGN_RCT), width = "320px"),
                # a design that does not match the included studies is pointed out (it changes the starting certainty)
                { dh <- tryCatch(prefill()$design, error = function(e) NULL) %||% ""; want <- switch(dh, robins = GRADE_DESIGN_ROBINS, nrs = GRADE_DESIGN_NRS, rct = GRADE_DESIGN_RCT, "")
                  have <- g("design", GRADE_DESIGN_RCT)
                  if (nzchar(want) && !identical(want, have) && !(identical(want, GRADE_DESIGN_NRS) && identical(have, GRADE_DESIGN_ROBINS)))
                    span(class = "gd-dwarn", sprintf("Your included studies look %s.", if (dh == "rct") "randomized" else "non-randomized"),
                      tags$a(href = "#", onclick = sprintf("var s=$('#%s')[0]; if (s && s.selectize) s.selectize.setValue('%s'); else $('#%s').val('%s').trigger('change'); return false;", id("design"), want, id("design"), want), "Use it")) })),
            uiOutput(id("cbox"), class = "gd-cbox-w")),
          div(class = "gd-strip",
            selectInput(id("measure"), "Effect measure", GRADE_MEASURES, selected = g("measure", "RR"), width = "100%"),
            numericInput(id("est"), "Effect", suppressWarnings(as.numeric(g("est", NA))), width = "100%"),
            numericInput(id("lo"), "95% CI lower", suppressWarnings(as.numeric(g("lo", NA))), width = "100%"),
            numericInput(id("hi"), "95% CI upper", suppressWarnings(as.numeric(g("hi", NA))), width = "100%"),
            numericInput(id("k"), "Studies", suppressWarnings(as.numeric(g("k", NA))), min = 0, width = "100%"),
            numericInput(id("n"), "Participants", suppressWarnings(as.numeric(g("n", NA))), min = 0, width = "100%")),
          uiOutput(id("i2"), class = "gd-i2"),
          div(class = "gd-fill", span(class = "gd-fdot"), "These numbers come from the forest plot of this outcome in Analysis. Press \"Update from Analysis\" after you change the plot. You can type over any of them.")),
        div(class = "gd-card",
          div(class = "gd-rdh", div(class = "gd-cap", "RATE DOWN. EXPLAIN EACH ONE: IT BECOMES A FOOTNOTE"), actionButton(id("useall"), "Use all suggestions", class = "gd-ghost")),
          dom("rob"), dom("inc"), dom("ind"), dom("imp"), dom("pub"),
          conditionalPanel(sprintf("input.gr_design_%d == '%s'", i, GRADE_DESIGN_NRS),
            div(class = "gd-cap gd-up", "RATE UP (ONLY WHEN NOTHING IS RATED DOWN)"),
            up("large", "Large effect", c("None" = "0", "Large (+1)" = "1", "Very large (+2)" = "2")),
            up("dose", "Dose-response gradient", c("None" = "0", "Present (+1)" = "1")),
            up("conf", "Confounding would reduce the effect", c("No" = "0", "Yes (+1)" = "1")))),
        div(class = "gd-card",
          div(class = "gd-cap", "WHAT IT MEANS IN ABSOLUTE TERMS"),
          conditionalPanel(sprintf("['RR','OR','HR'].indexOf(input.gr_measure_%d) >= 0", i),
            div(class = "gd-abs3",
              numericInput(id("ctrl"), "Assumed risk with the comparator, per 1,000", suppressWarnings(as.numeric(g("ctrl", NA))), min = 0, max = 1000, width = "100%"),
              textInput(id("src"), "Where that risk comes from (footnote)", g("src"), width = "100%", placeholder = "Median control group risk across the studies"),
              numericInput(id("rrr"), "Smallest relative reduction worth detecting, %", suppressWarnings(as.numeric(g("rrr", 25))), min = 1, max = 99, width = "100%")),
            uiOutput(id("ois"))),
          conditionalPanel(sprintf("['MD','SMD'].indexOf(input.gr_measure_%d) >= 0", i),
            div(class = "gd-abs3",
              numericInput(id("cmean"), "Mean in the control group (optional)", suppressWarnings(as.numeric(g("cmean", NA))), width = "100%"),
              textInput(id("unit"), "Unit (optional)", g("unit"), width = "100%", placeholder = "points"))),
          uiOutput(id("abs"), class = "gd-absbox"),
          textInput(id("comment"), "Comment for the table (optional)", g("comment"), width = "100%", placeholder = "Probably reduces mortality"),
          div(class = "gd-btns2",
            tags$button(type = "button", class = "gd-pri", onclick = "gdOpenTables()", "Open the Summary of findings table"),
            tags$button(type = "button", class = "gd-ghost", onclick = "gdSendWriting()", "Send to Writing"))))
    })
    gr_seed(list())
    tagList(blocks)
  })

  # ---------------- the outcomes, read from the blocks ----------------
  outcomes <- reactive({
    lapply(seq_len(n_out()), function(i) {
      v <- function(f) input[[paste0("gr_", f, "_", i)]]
      o <- list(name = .gt(v("name")), time = .gt(v("time")), importance = v("importance") %||% "Critical", design = v("design") %||% GRADE_DESIGN_RCT,
                measure = v("measure") %||% "RR", k = v("k"), n = v("n"), est = v("est"), lo = v("lo"), hi = v("hi"), control = v("ctrl"),
                source = .gt(v("src")), cmean = v("cmean"), unit = .gt(v("unit")), comment = .gt(v("comment")), rrr = v("rrr"))
      for (d in names(GRADE_DOMAINS)) { o[[d]] <- if (nzchar(.gt(v(d)))) .gn(v(d)) else NA_real_; o[[paste0(d, "_t")]] <- .gt(v(paste0(d, "_t"))) }
      o$rated <- all(vapply(names(GRADE_DOMAINS), function(d) !is.na(o[[d]]), TRUE))
      for (d in names(GRADE_UPS)) { o[[d]] <- .gn(v(d)); o[[paste0(d, "_t")]] <- .gt(v(paste0(d, "_t"))) }
      o
    })
  })
  question <- reactive(list(population = input$gr_population, setting = input$gr_setting, intervention = input$gr_intervention, comparison = input$gr_comparison))

  lapply(seq_len(GRADE_MAX_OUTCOMES), function(i) output[[paste0("gr_ois_", i)]] <- renderUI({
    o <- outcomes(); req(i <= length(o)); o <- o[[i]]
    ois <- grade_ois(.gv(o$control) / 1000, .gv(o$rrr) / 100)
    if (!is.finite(ois)) return(NULL)
    n <- .gv(o$n)
    div(class = "aside", sprintf("Optimal information size for a %.0f%% relative reduction (alpha 0.05, power 80%%): %s participants%s.", .gv(o$rrr), .gint(ois),
                                 if (is.finite(n)) sprintf(". Yours: %s", .gint(n)) else ""))
  }))

  # ---------------- what the cards show ----------------
  output$gr_qsum <- renderUI({
    q <- question(); L <- function(k, v) if (nzchar(.gt(v))) tagList(tags$b(k), " ", .gt(v))
    if (!any(nzchar(vapply(q, .gt, "")))) return(div(class = "gd-qs", `data-empty` = "1", "Not written yet. Press Edit and type the four lines."))
    div(class = "gd-qs", L("P", q$population), if (nzchar(.gt(q$population))) tags$br(), L("I", q$intervention), if (nzchar(.gt(q$intervention)) && nzchar(.gt(q$comparison))) " · ", L("C", q$comparison),
        if (nzchar(.gt(q$setting))) tagList(tags$br(), L("Setting", q$setting)))
  })
  output$gr_list <- renderUI({
    o <- outcomes()
    div(class = "gd-olist", lapply(seq_along(o), function(i) { x <- o[[i]]; cert <- grade_cert_show(x)
      tags$button(type = "button", class = "gd-o", `data-i` = i, onclick = sprintf("gdSelect(%d)", i),
        span(class = "gd-oname", span(class = "gd-dot", style = paste0("background:", dc_color_of(x$name, i))), if (nzchar(x$name)) x$name else sprintf("Outcome %d", i)),
        span(class = "gd-ometa", span(x$importance), span(class = paste("gd-cert", GRADE_CERT_CLASS[[cert]]), cert))) }))
  })
  lapply(seq_len(GRADE_MAX_OUTCOMES), function(i) {
    output[[paste0("gr_cbox_", i)]] <- renderUI({
      o <- outcomes(); req(i <= length(o)); x <- o[[i]]
      if (!isTRUE(x$rated)) { left <- sum(vapply(names(GRADE_DOMAINS), function(d) is.na(x[[d]]), TRUE))
        return(div(class = "gd-cbox nr", div(class = "gd-cbl", "CERTAINTY OF EVIDENCE"), div(class = "gd-cbv", "Not rated yet"), div(class = "gd-cbs", "\u25CB\u25CB\u25CB\u25CB"),
          div(class = "gd-cbn", sprintf("%d of 5 domains still to choose", left)))) }
      cert <- grade_cert_of(x); lv <- match(cert, GRADE_LEVELS)
      start <- if (x$design %in% c(GRADE_DESIGN_RCT, GRADE_DESIGN_ROBINS)) 4 else 2
      down <- sum(vapply(names(GRADE_DOMAINS), function(d) .gn(x[[d]]), 0)); up <- if (identical(x$design, GRADE_DESIGN_NRS) && down == 0) sum(vapply(names(GRADE_UPS), function(d) .gn(x[[d]]), 0)) else 0
      div(class = paste("gd-cbox", GRADE_CERT_CLASS[[cert]]), div(class = "gd-cbl", "CERTAINTY OF EVIDENCE"), div(class = "gd-cbv", cert),
          div(class = "gd-cbs", paste0(strrep("⊕", lv), strrep("◯", 4 - lv))),
          div(class = "gd-cbn", sprintf("starts %s%s", if (start == 4) "High" else "Low", if (down > 0) sprintf(", minus %d %s", down, if (down == 1) "level" else "levels") else if (up > 0) sprintf(", plus %d", up) else ", no downgrade")))
    })
    output[[paste0("gr_i2_", i)]] <- renderUI({ v <- gr_i2()[[as.character(i)]]; if (is.null(v)) NULL else div(class = "gd-i2t", sprintf("Heterogeneity in your analysis: I² = %s", v)) })
    output[[paste0("gr_abs_", i)]] <- renderUI({
      o <- outcomes(); req(i <= length(o)); a <- tryCatch(grade_abs_for(o[[i]]), error = function(e) NULL)
      if (is.null(a)) return(div(class = "gd-abst gd-abs-na", "Fill in the effect and its 95% CI to see what it means in absolute terms."))
      div(class = "gd-abst", if (isTRUE(a$wide)) a$control else tagList(a$control, " ", a$int, " ", a$diff))
    })
    lapply(names(GRADE_DOMAINS), function(d) output[[paste0("gr_sug_", d, "_", i)]] <- renderUI({
      o <- outcomes(); req(i <= length(o)); v <- .gn(o[[i]][[d]]); sg <- gr_sug()[[as.character(i)]][[d]]
      if (identical(d, "ind")) return(span(class = "gd-sugt", span(class = "gd-sc gd-sc-n", "Your call."), " Compare the population and outcome with your review question."))
      if (is.null(sg)) return(span(class = "gd-sugt", "No suggestion yet: it comes from the forest plot of this outcome in Analysis."))
      lab <- c("Not serious", "Serious", "Very serious", "Extremely serious")[sg$v + 1]
      span(class = "gd-sugt", if (is.na(v)) span(class = "gd-sc gd-sc-d", paste0("Suggestion: ", lab, ".")) else if (sg$v == v) span(class = "gd-sc gd-sc-ok", "✓ Matches the suggestion.") else span(class = "gd-sc gd-sc-d", paste0("Suggestion: ", lab, ".")), " ", sg$t)
    }))
    observeEvent(input[[paste0("gr_useall_", i)]], {
      sg <- gr_sug()[[as.character(i)]]; if (is.null(sg)) { showNotification("No suggestions yet: they come from the forest plot of this outcome in Analysis.", type = "warning"); return() }
      for (d in names(sg)) {
        updateRadioButtons(session, paste0("gr_", d, "_", i), selected = as.character(sg[[d]]$v))
        if (sg[[d]]$v > 0 && !nzchar(.gt(input[[paste0("gr_", d, "_t_", i)]])) && nzchar(.gt(sg[[d]]$why))) updateTextInput(session, paste0("gr_", d, "_t_", i), value = sg[[d]]$why)
      }
    }, ignoreInit = TRUE)
  })

  # ---------------- fill the outcomes from the analyses ----------------
  # Every outcome of Data collection is pooled in the background with the settings saved for it in Analysis, so GRADE does not
  # depend on which forest plot is open. The forest plot that is open counts too (it may have unsaved changes).
  note <- reactiveVal(NULL)
  pf <- function() tryCatch(prefill(), error = function(e) NULL)
  seed_one <- function(f, target, n, nm) {
    m <- f$env$m; rnd <- f$p$model != "common"
    te <- if (rnd) m$TE.random else m$TE.common; lo <- if (rnd) m$lower.random else m$lower.common; hi <- if (rnd) m$upper.random else m$upper.common
    bt <- function(x) tryCatch(meta::backtransf(x, sm = m$sm, n = m$n.harmonic.mean), error = function(e) x)
    measure <- if (m$sm %in% GRADE_MEASURES) m$sm else "Other"
    N <- if (!is.null(m$n.e) && !is.null(m$n.c)) sum(m$n.e + m$n.c, na.rm = TRUE) else if (!is.null(m$n)) sum(m$n, na.rm = TRUE) else NA_real_
    ctrl <- if (!is.null(m$event.c) && !is.null(m$n.c)) stats::median(m$event.c / m$n.c, na.rm = TRUE) * 1000 else NA_real_
    cmean <- if (!is.null(m$mean.c)) stats::median(m$mean.c, na.rm = TRUE) else NA_real_
    mb <- tryCatch(suppressWarnings(meta::metabias(m, method.bias = f$p$bias %||% "Egger", k.min = 3)), error = function(e) NULL)
    bp <- if (is.null(mb)) NA_real_ else suppressWarnings(as.numeric((mb$pval %||% mb$p.value %||% NA)[1]))
    rrr <- .gv(input[[paste0("gr_rrr_", target)]]); if (!is.finite(rrr)) rrr <- 25
    s <- grade_suggest(m, bp, if (measure %in% c("RR", "OR", "HR")) ctrl else NA_real_, rrr, N)
    rb <- tryCatch({
      r <- rob_rows(); tool <- rob_tool()
      if (is.null(r) || !nrow(r) || tool == "nos") NULL
      else grade_rob_suggest(m, data.frame(study = r$study, overall = rob_overall(r, tool), stringsAsFactors = FALSE), tool, GRADE_DESIGN_RCT, rnd)
    }, error = function(e) NULL)
    sd <- list(name = nm, k = m$k, n = if (is.finite(N)) N else NA, measure = measure,
               est = round(bt(te), 3), lo = round(bt(lo), 3), hi = round(bt(hi), 3),
               ctrl = if (is.finite(ctrl) && measure %in% c("RR", "OR", "HR")) round(ctrl, 1) else NA,
               src = if (is.finite(ctrl) && measure %in% c("RR", "OR", "HR")) "Assumed risk is the median control group risk across the studies." else "",
               cmean = if (is.finite(cmean) && measure == "MD") round(cmean, 2) else NA)
    # the five domains stay for the person to choose: the analysis only suggests (shown beside each one)
    sg <- list(inc = list(v = as.integer(s$inconsistency), t = if (s$inconsistency > 0) s$inc_text else s$inc_text, why = s$inc_text),
               imp = list(v = as.integer(s$imprecision), t = s$imp_text, why = s$imp_text),
               pub = list(v = as.integer(s$pubbias), t = if (s$pubbias > 0) s$pub_text else "No sign of funnel-plot asymmetry, or too few studies to judge.", why = s$pub_text))
    if (!is.null(rb) && isTRUE(rb$matched)) sg$rob <- list(v = as.integer(rb$level), t = if (rb$level > 0) rb$text else "From Risk of bias: no study at high risk.", why = rb$text)
    ss <- gr_sug(); ss[[as.character(target)]] <- sg; gr_sug(ss)
    i2 <- tryCatch(sprintf("%.0f%%", 100 * m$I2), error = function(e) NULL); if (!is.null(i2)) { z <- gr_i2(); z[[as.character(target)]] <- i2; gr_i2(z) }
    seed <- gr_seed(); seed[[as.character(target)]] <- sd; gr_seed(seed)
    paste(c(s$note, if (!is.null(rb)) rb$text else "Risk of bias is read from the Risk of bias step when its study names match the forest plot."), collapse = " ")
  }
  cur_names <- function(n) vapply(seq_len(n), function(i) tolower(.gt(input[[paste0("gr_name_", i)]] %||% (gr_seed()[[as.character(i)]]$name %||% ""))), "")
  # only_empty: fill the blocks that have no estimate yet (on opening GRADE); otherwise refresh every outcome found
  fill_all <- function(only_empty = FALSE, quiet = FALSE) {
    fl <- tryCatch({ x <- pf(); if (is.function(x$fits)) x$fits() else list() }, error = function(e) list())
    fl <- Filter(function(z) isTRUE(z$ok), fl)
    # the open forest plot replaces the saved version of its outcome
    f0 <- tryCatch(fit(), error = function(e) NULL)
    if (isTRUE(f0$ok)) { lab <- tolower(.gt(f0$p$title)); hit <- which(tolower(vapply(fl, function(z) .gt(z$name), "")) == lab); if (nzchar(lab)) { if (length(hit)) fl[[hit[1]]] <- modifyList(fl[[hit[1]]], list(env = f0$env, p = f0$p, k = f0$k)) else fl[[length(fl) + 1]] <- c(f0, list(name = .gt(f0$p$title))) } }
    if (!length(fl)) { if (!quiet) showNotification("No outcome can be pooled yet: collect the numbers of at least two studies in Data collection.", type = "warning"); return(invisible(FALSE)) }
    n <- n_out(); notes <- character(); done <- 0L
    for (z in fl) {
      nm <- .gt(z$name); if (!nzchar(nm)) next
      cn <- cur_names(n); t <- match(tolower(nm), cn)
      if (is.na(t)) { free <- which(!nzchar(cn)); t <- if (length(free)) free[1] else if (n < GRADE_MAX_OUTCOMES) { n <- n + 1L; n } else NA }
      if (is.na(t)) next
      if (only_empty && (is.finite(.gv(input[[paste0("gr_est_", t)]])) || as.character(t) %in% gr_has_est())) next
      if (t > n_out()) n_out(t)
      nt <- tryCatch(seed_one(z, t, n, nm), error = function(e) NULL)
      if (!is.null(nt)) { notes <- c(notes, sprintf("%s: %s", nm, nt)); done <- done + 1L }
    }
    if (done) { note(paste(notes, collapse = " ")); gr_ver(gr_ver() + 1L) }
    if (!quiet) showNotification(if (done) sprintf("%d outcome%s filled from your analyses.", done, if (done == 1) "" else "s") else "Nothing new to fill.", type = "message")
    invisible(done > 0)
  }
  observeEvent(input$gr_from_fit, fill_all(FALSE))

  # ---------------- saved with the project ----------------
  # The ratings, the numbers and the footnotes of every outcome go into the project file, so they are there when the project is opened again.
  GR_KEYS <- c("name", "time", "importance", "design", "measure", "est", "lo", "hi", "k", "n", "ctrl", "src", "rrr", "cmean", "unit", "comment",
               names(GRADE_DOMAINS), paste0(names(GRADE_DOMAINS), "_t"), names(GRADE_UPS), paste0(names(GRADE_UPS), "_t"))
  gr_applied <- reactiveVal(NULL)     # the saved text this screen shows (restored or written by it)
  gr_has_est <- reactiveVal(character())
  gr_state <- reactive({
    n <- n_out()
    list(n = n, q = list(population = .gt(input$gr_population), setting = .gt(input$gr_setting), intervention = .gt(input$gr_intervention), comparison = .gt(input$gr_comparison)),
         o = lapply(seq_len(n), function(i) { v <- lapply(GR_KEYS, function(k) { x <- input[[paste0("gr_", k, "_", i)]]; if (is.null(x) || length(x) != 1 || (is.numeric(x) && is.na(x))) NULL else x }); names(v) <- GR_KEYS; Filter(Negate(is.null), v) }))
  })
  gr_save <- debounce(gr_state, 1500)
  observe({
    s <- gr_save(); x <- pf(); req(is.function(x$gset), identical(input$mode, "grade"))
    isolate({
      if (is.null(gr_applied())) return()                 # the saved version of this project is not on screen yet
      if (!any(vapply(s$o, function(o) length(o) > 0, TRUE))) return()   # the blocks are not drawn yet
      j <- as.character(jsonlite::toJSON(s, auto_unbox = TRUE, null = "null"))
      if (!identical(j, gr_applied())) { gr_applied(j); x$gset(j) }
    })
  })
  observe({
    x <- pf(); req(is.function(x$gget)); j <- x$gget()
    isolate({
      if (identical(j, gr_applied())) return()
      gr_applied(j)
      s <- if (nzchar(j %||% "")) tryCatch(jsonlite::fromJSON(j, simplifyVector = FALSE), error = function(e) NULL) else NULL
      if (is.null(s) || !length(s$o)) { gr_has_est(character()); return() }
      seed <- list(); has <- character()
      for (i in seq_along(s$o)) { o <- s$o[[i]]; seed[[as.character(i)]] <- o; if (is.finite(.gv(o$est))) has <- c(has, as.character(i)) }
      gr_has_est(has); dc_added(unique(c(dc_added(), vapply(s$o, function(o) .gt(o$name), ""))))
      gr_seed(seed); n_out(max(1L, as.integer(s$n %||% length(s$o))))
      for (k in names(s$q)) updateTextInput(session, paste0("gr_", k), value = .gt(s$q[[k]]))
      gr_ver(gr_ver() + 1L)
    })
  })
  # opening GRADE fills, once, every outcome that has no estimate yet
  auto_done <- reactiveVal(FALSE)
  observe({ req(identical(input$mode, "grade")); d <- dc_outs(); req(!is.null(d), nrow(d) > 0)
    isolate(if (!auto_done()) { auto_done(TRUE); session$onFlushed(function() isolate(tryCatch(fill_all(TRUE, quiet = TRUE), error = function(e) NULL)), once = TRUE) }) })
  # the review question comes from the PICOT of Screening when it is still empty here
  observe({ req(identical(input$mode, "grade")); q <- tryCatch(pf()$q, error = function(e) NULL); req(is.list(q))
    isolate({
      put <- function(id, v) { v <- .gt(v); if (nzchar(v) && !nzchar(.gt(input[[id]]))) updateTextInput(session, id, value = v) }
      put("gr_population", q$p); put("gr_intervention", q$i); put("gr_comparison", q$c)
    }) })
  output$gr_suggest_note <- renderUI({ s <- note(); if (!is.null(s)) div(class = "aside", paste("Suggested from your analysis:", s, "Indirectness is for you to judge. Check every suggestion before you use it.")) })

  # ---------------- results ----------------
  output$gr_issues <- renderUI({
    w <- grade_issues(outcomes())
    if (length(w)) div(class = "notice warn", tags$div(tags$b("Check before you use the table")), tags$ul(class = "gr-issues", lapply(w, tags$li)))
  })
  output$gr_sof <- renderUI(grade_sof_html(question(), outcomes()))
  output$gr_profile <- renderUI(grade_profile_html(question(), outcomes()))
  output$gr_methods <- renderUI(tags$p(enc2utf8(grade_methods_text(outcomes()))))
  output$gr_results <- renderUI(tagList(lapply(grade_result_sentences(outcomes()), function(s) tags$p(enc2utf8(s)))))
  # the tables sit in tabs that are hidden at first: they render anyway, so a tab never stays blank
  for (o in c("gr_sof", "gr_profile", "gr_methods", "gr_results", "gr_issues")) outputOptions(output, o, suspendWhenHidden = FALSE)
  output$dl_gr_csv <- downloadHandler("grade_summary_of_findings.csv", function(file) utils::write.csv(grade_csv(outcomes()), file, row.names = FALSE, fileEncoding = "UTF-8"))
  output$dl_gr_sof_doc <- downloadHandler("summary_of_findings.docx", function(file) grade_docx(file, grade_sof_html(question(), outcomes()), "Summary of findings"), contentType = "application/vnd.openxmlformats-officedocument.wordprocessingml.document")
  output$dl_gr_ep_doc <- downloadHandler("evidence_profile.docx", function(file) grade_docx(file, grade_profile_html(question(), outcomes()), "Evidence profile"), contentType = "application/vnd.openxmlformats-officedocument.wordprocessingml.document")
}
