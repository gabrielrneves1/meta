# Screening, step 5: the PRISMA flow diagram, built from the decisions already made (nothing to type).
# The picture is the usual PRISMA figure drawn by prisma_plot() (the same one that is downloaded); the checks and downloads sit beside it.

# the numbers and the checks, from the Screening counts
pm_prisma_data <- function(c, sdates = list(), sources = NULL) {
  fx <- c$ft; ta <- c$ta
  reasons <- c$ft_reasons; reasons <- reasons[reasons > 0]
  ft_exc <- as.integer(fx[["exclude"]]); miss <- max(0L, ft_exc - sum(reasons))
  assessed <- c$read; included <- as.integer(fx[["include"]])
  screened <- c$screened; ta_exc <- as.integer(ta[["exclude"]])
  open_dups <- c$pending_groups; open_ta <- as.integer(ta[["pending"]] + ta[["conflict"]]); open_ft <- as.integer(fx[["pending"]] + fx[["conflict"]])
  src <- if (is.null(sources)) c$by_source else sources
  # files with exactly the same name are one database: one line in PRISMA with their records added up
  if (nrow(src) && anyDuplicated(src$name)) { u <- unique(src$name); src <- data.frame(name = u, type = src$type[match(u, src$name)], file = vapply(u, function(x) paste(src$file[src$name == x], collapse = " + "), ""), n = vapply(u, function(x) sum(src$n[src$name == x]), 0), stringsAsFactors = FALSE) }
  nodate <- if (nrow(src)) src$name[!vapply(src$name, function(n) nzchar(sdates[[n]] %||% ""), TRUE)] else character()
  list(identified = c$identified, by_source = src, removed = c$removed, screened = screened, ta_exc = ta_exc, sought = c$to_full_text, not_retrieved = c$not_retrieved,
       assessed = assessed, ft_exc = ft_exc, reasons = reasons, miss = miss, included = included, open_dups = open_dups, open_ta = open_ta, open_ft = open_ft, nodate = nodate,
       adds = (c$identified - c$removed == screened) && (screened - ta_exc == c$to_full_text) && (c$to_full_text - c$not_retrieved == assessed) && (assessed - ft_exc == included))
}

pm_prisma_ui <- function() {
  div(class = "pm-page",
    div(style = "display:flex;flex-wrap:wrap;gap:24px;padding:28px 32px 40px;align-items:flex-start",
      div(style = "flex:3 1 640px;min-width:0;display:flex;flex-direction:column;gap:16px",
        div(style = "display:flex;flex-direction:column;gap:6px", tags$h1(style = "margin:0;font-family:Literata,serif;font-weight:600;font-size:30px;line-height:1.2", "Your flow diagram"),
          div(style = "font-size:16px;color:#33424F;max-width:760px;line-height:1.5", "Built from your own decisions, so it is always current. Nothing to type.")),
        div(class = "sheet narrow pm-prisma-sheet", plotOutput("pr_plot", width = "720px", height = "860px"))),
      tags$aside(style = "flex:1 1 280px;min-width:0;display:flex;flex-direction:column;gap:16px", uiOutput("pm_prisma_body"))),
    div(class = "imp-hidden", prisma_panel_ui(plot = FALSE)))
}

pm_prisma_server <- function(input, output, session, ctx) {
  S <- ctx$S; cn <- ctx$cn
  n <- function(x) format(as.integer(x), big.mark = ",", trim = TRUE)
  output$pm_prisma_body <- renderUI({
    d <- pm_prisma_data(cn(), S$sdates, S$sources)
    if (!nrow(S$sources)) return(tags$section(style = paste0(PM_CARD, "padding:20px;display:flex;flex-direction:column;gap:10px"), tags$strong(style = "font-size:16px", "Nothing to show yet"),
      span(style = "font-size:15px;color:#33424F;line-height:1.5", "The diagram is built from your own decisions. Import your records and it fills in as you screen."),
      tags$button(type = "button", style = paste0(PM_PRI, ";align-self:flex-start"), onclick = pm_go("import"), HTML("Go to Import &rarr;"))))
    ok <- function(txt) div(style = "display:flex;gap:10px;font-size:14px;line-height:1.45", span(style = "color:#0E7C6B;font-weight:700", `aria-hidden` = "true", HTML("&#10003;")), span(txt))
    warn <- function(...) div(style = "display:flex;gap:10px;font-size:14px;line-height:1.45;background:#FDF1D6;border-radius:10px;padding:10px 12px;color:#4A3200", span(style = "font-weight:700", `aria-hidden` = "true", "!"), span(...))
    lnk <- function(step, txt) tags$a(href = "#", style = "color:#4A3200;font-weight:700", onclick = paste0(pm_go(step), "; return false;"), txt)
    open_msg <- c(if (d$open_dups) sprintf("%d duplicate groups are still to review", d$open_dups), if (d$open_ta) sprintf("%s records are still open in Title & abstract", n(d$open_ta)), if (d$open_ft) sprintf("%s reports are still open in Full text", n(d$open_ft)))
    checks <- tagList(
      if (d$adds && !length(open_msg)) ok("Every number adds up.")
      else warn(if (length(open_msg)) paste0(paste(open_msg, collapse = ". "), ". ") else "Some numbers do not add up yet. ", lnk(if (d$open_ft) "ft" else if (d$open_ta) "ta" else "dups", "Finish it")),
      if (d$miss == 0) ok("Every full-text exclusion has a reason.") else warn(sprintf("%s excluded %s no reason. ", n(d$miss), if (d$miss == 1) "report has" else "reports have"), lnk("ft", "Add it in Full text")),
      if (!length(d$nodate)) ok("Every source has a search date.") else warn(sprintf("%s %s no search date. ", paste(d$nodate, collapse = ", "), if (length(d$nodate) == 1) "has" else "have"), lnk("import", "Add it in Import")))
    dl <- function(id, txt) tags$button(type = "button", style = paste0(PM_OUT, ";flex:1;padding:10px"), onclick = sprintf("document.getElementById('%s').click()", id), txt)
    runs <- tryCatch(sr_parse(S$srch)$runs, error = function(e) list())
    tagList(
      tags$section(style = paste0(PM_CARD, "padding:20px;display:flex;flex-direction:column;gap:12px"), tags$strong(style = "font-size:16px", "Checks"), checks),
      if (length(runs)) tags$section(style = paste0(PM_CARD, "padding:20px;display:flex;flex-direction:column;gap:8px"), tags$strong(style = "font-size:16px", "Identification, from your search log"),
        lapply(runs, function(r) div(style = "font-size:14px;line-height:1.45;color:#33424F", sr_run_label(r))),
        span(style = "font-size:13px;color:#52606D", "The records of each run entered Screening as that database, so the numbers of the first box come from these runs. A database run again adds its new records on the date of the new run.")),
      tags$section(style = paste0(PM_CARD, "padding:20px;display:flex;flex-direction:column;gap:10px"), tags$strong(style = "font-size:16px", "Take it with you"),
        tags$button(type = "button", style = paste0(PM_PRI, ";width:100%"), onclick = "Shiny.setInputValue('pm_to_write', Math.random(), {priority:'event'})", "Send to Writing"),
        div(style = "display:flex;gap:8px", dl("dl_pr_png", "PNG"), dl("dl_pr_svg", "SVG"), dl("dl_pr_pdf", "PDF")),
        span(style = "font-size:13px;color:#52606D", "Format follows the PRISMA statement (Page et al., BMJ 2021).")))
  })
  observeEvent(input$pm_to_write, updateRadioButtons(session, "mode", selected = "write"))
  invisible(NULL)
}
