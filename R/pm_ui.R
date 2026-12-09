# Screening pages in the approved design: shared pieces (buttons, header with the steps, step drop-down).
# The style strings come straight from the approved mockups so the pages look the same.

PM_OUT <- "border:1.5px solid #C5CFDA;background:#fff;color:#1E3A5F;border-radius:12px;padding:12px 18px;font-family:inherit;font-size:15px;font-weight:700;cursor:pointer"
PM_PRI <- "border:0;background:#1E3A5F;color:#fff;border-radius:12px;padding:13px 20px;font-family:inherit;font-size:15px;font-weight:700;cursor:pointer"
PM_CARD <- "background:#fff;border:1px solid #D9E0E7;border-radius:16px;box-sizing:border-box;"
PM_INPUT <- "padding:9px 11px;border:1.5px solid #C5CFDA;border-radius:10px;font-size:15px;font-family:inherit;box-sizing:border-box;width:100%"

pm_fmt <- function(n) format(as.integer(n), big.mark = ",", trim = TRUE)
pm_go <- function(step) scr_js("scr_goto", sprintf("'%s'", step))
pm_date_out <- function(iso) { d <- suppressWarnings(as.Date(iso)); if (length(iso) != 1 || is.na(d)) "" else format(d, "%d %b %Y") }
# a date saved while the computer wrote months in Portuguese ("10 nov 2026") is shown in English
scr_en_date <- function(x) { x <- as.character(x %||% ""); pt <- c(jan = "Jan", fev = "Feb", mar = "Mar", abr = "Apr", mai = "May", jun = "Jun", jul = "Jul", ago = "Aug", set = "Sep", out = "Oct", nov = "Nov", dez = "Dec")
  for (k in names(pt)) x <- gsub(paste0("\\b", k, "\\.?\\b"), pt[[k]], x, ignore.case = TRUE, perl = TRUE); x }
pm_parse_date <- function(v) {
  v <- trimws(v %||% ""); if (!nzchar(v)) return(NA_character_)
  for (f in c("%d %b %Y", "%Y-%m-%d", "%d/%m/%Y", "%d %B %Y", "%d-%m-%Y", "%d.%m.%Y")) { d <- suppressWarnings(as.Date(v, format = f)); if (!is.na(d)) return(format(d)) }
  NA_character_
}

PM_STEPS <- list(list("import", "Import"), list("dups", "Duplicates"), list("ta", "Title & abstract"), list("ft", "Full text"), list("prisma", "PRISMA flow"))

# the numbered strip under the header (Import, Duplicates, PRISMA)
pm_stepper <- function(active, st) {
  CHK <- HTML('<svg width="14" height="14" viewBox="0 0 24 24" fill="none" stroke="#fff" stroke-width="3" stroke-linecap="round" stroke-linejoin="round" aria-hidden="true"><path d="M5 12l4 4 10-10"></path></svg>')
  items <- list()
  for (i in seq_along(PM_STEPS)) {
    k <- PM_STEPS[[i]][[1]]; s <- st[[k]]; on <- identical(k, active); done <- isTRUE(s$done)
    circ <- if (on) "background:#F2B84B;color:#0F1B27;border:2px solid #F2B84B" else if (done) "background:#0E7C6B;color:#fff;border:2px solid #0E7C6B" else "background:#fff;color:#52606D;border:2px solid #C5CFDA"
    box <- if (on) "background:#FFF8E6;border-color:#F2B84B;" else "background:#fff;border-color:#D9E0E7;"
    items[[length(items) + 1L]] <- tags$a(href = "#", role = "button", `aria-label` = sprintf("Step %d, %s", i, PM_STEPS[[i]][[2]]), `aria-current` = if (on) "step",
      onclick = paste0(pm_go(k), "; return false;"),
      style = paste0("display:flex;align-items:center;gap:10px;padding:10px 16px;border-radius:12px;border:1.5px solid;text-decoration:none;", box),
      span(style = paste0("flex:0 0 auto;width:26px;height:26px;border-radius:50%;box-sizing:border-box;display:flex;align-items:center;justify-content:center;font-size:13px;font-weight:700;", circ), if (done && !on) CHK else i),
      span(style = "display:flex;flex-direction:column;line-height:1.25",
        span(style = paste0("font-size:15px;color:", if (on) "#0F1B27" else if (done) "#0F1B27" else "#33424F", ";font-weight:", if (on) 700 else 400), PM_STEPS[[i]][[2]]),
        span(style = "font-size:13px;color:#52606D", s$sub)))
    if (i < length(PM_STEPS)) items[[length(items) + 1L]] <- span(`aria-hidden` = "true", style = "flex:0 0 18px;height:2px;background:#C5CFDA")
  }
  div(style = "padding:20px 32px 16px;background:#fff;border-bottom:1px solid #D9E0E7",
      tags$nav(`aria-label` = "Screening steps", style = "display:flex;align-items:center;gap:6px;flex-wrap:wrap", items))
}

# the five steps of Screening in one row, each as wide as its name and its count (sketches/screening-bar-a.html)
pm_steps_bar <- function(active, st) {
  items <- lapply(seq_along(PM_STEPS), function(i) {
    k <- PM_STEPS[[i]][[1]]; s <- st[[k]]; on <- identical(k, active); done <- isTRUE(s$done)
    tags$a(href = "#", class = paste("pm-st", if (on) "on", if (done && !on) "done"), `aria-current` = if (on) "step", title = paste(PM_STEPS[[i]][[2]], "\u00b7", s$sub),
      onclick = paste0(pm_go(k), "; return false;"),
      span(class = "n", if (done && !on) "\u2713" else i), span(class = "t", tags$b(PM_STEPS[[i]][[2]]), tags$small(s$sub)))
  })
  tags$nav(class = "pm-steps", `aria-label` = "Screening steps", items)
}

# the drop-down in the breadcrumb (Title & abstract, Full text)
pm_crumb_dd <- function(active, st) {
  n <- match(active, vapply(PM_STEPS, `[[`, "", 1))
  rows <- lapply(seq_along(PM_STEPS), function(i) {
    k <- PM_STEPS[[i]][[1]]; s <- st[[k]]; on <- identical(k, active); done <- isTRUE(s$done)
    circ <- if (on) "background:#F2B84B;color:#0F1B27" else if (done) "background:#0E7C6B;color:#fff" else "border:2px solid #9FB2C5;color:#52606D"
    tags$a(href = "#", onclick = paste0(pm_go(k), "; $(this).closest('details').removeAttr('open'); return false;"),
      style = paste0("display:flex;align-items:center;gap:10px;padding:9px 12px;border-radius:10px;text-decoration:none;color:#0F1B27;", if (on) "background:#FFF6E0;"),
      span(style = paste0("flex:0 0 auto;width:22px;height:22px;border-radius:50%;display:flex;align-items:center;justify-content:center;font-size:13px;font-weight:700;box-sizing:border-box;", circ), if (done && !on) "✓" else i),
      span(style = "display:flex;flex-direction:column;line-height:1.25", span(style = paste0("font-size:14px;font-weight:", if (on) 700 else 400), PM_STEPS[[i]][[2]]), span(style = "font-size:12px;color:#52606D", s$sub)))
  })
  tags$details(style = "position:relative", class = "pm-dd",
    tags$summary(style = "list-style:none;cursor:pointer;display:inline-flex;align-items:center;gap:8px;background:#FFF6E0;border:1.5px solid #F2B84B;border-radius:999px;padding:4px 12px 4px 6px;color:#0F1B27;font-weight:700",
      span(style = "width:20px;height:20px;border-radius:50%;background:#F2B84B;display:flex;align-items:center;justify-content:center;font-size:12px", n),
      PM_STEPS[[n]][[2]], span(style = "color:#52606D", "▾")),
    div(style = "position:absolute;top:38px;left:0;z-index:30;width:240px;background:#fff;border:1px solid #D9E0E7;border-radius:14px;box-shadow:0 10px 28px rgba(15,27,39,.18);padding:6px;display:flex;flex-direction:column;gap:2px", rows))
}

pm_gear <- function() tags$button(type = "button", class = "pm-gear", title = "Screening settings", `aria-label` = "Screening settings", onclick = "$('#pm_pop').toggle(); event.stopPropagation()",
  HTML('<svg width="18" height="18" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="1.8" stroke-linecap="round" stroke-linejoin="round" aria-hidden="true"><circle cx="12" cy="12" r="3"/><path d="M19.4 15a1.7 1.7 0 0 0 .3 1.8l.1.1a2 2 0 1 1-2.8 2.8l-.1-.1a1.7 1.7 0 0 0-1.8-.3 1.7 1.7 0 0 0-1 1.5V21a2 2 0 1 1-4 0v-.1a1.7 1.7 0 0 0-1.1-1.5 1.7 1.7 0 0 0-1.8.3l-.1.1a2 2 0 1 1-2.8-2.8l.1-.1a1.7 1.7 0 0 0 .3-1.8 1.7 1.7 0 0 0-1.5-1H3a2 2 0 1 1 0-4h.1a1.7 1.7 0 0 0 1.5-1.1 1.7 1.7 0 0 0-.3-1.8l-.1-.1a2 2 0 1 1 2.8-2.8l.1.1a1.7 1.7 0 0 0 1.8.3H9a1.7 1.7 0 0 0 1-1.5V3a2 2 0 1 1 4 0v.1a1.7 1.7 0 0 0 1 1.5 1.7 1.7 0 0 0 1.8-.3l.1-.1a2 2 0 1 1 2.8 2.8l-.1.1a1.7 1.7 0 0 0-.3 1.8V9a1.7 1.7 0 0 0 1.5 1H21a2 2 0 1 1 0 4h-.1a1.7 1.7 0 0 0-1.5 1z"/></svg>'))

PM_COL <- list(p = c("P", "#D6E6FA", "#14406F"), i = c("I", "#CDEDE6", "#0B4F44"), c = c("C", "#FDE6B0", "#5C3B00"), o = c("O", "#E5DAF7", "#3F2478"), t = c("T", "#DCE3EB", "#26384A"))

# header progress: the share done in large type, the count beside it, a thin bar under both.
# Rounded down, so 100% only shows when every record is done; "<1%" once the first one is.
pm_prog <- function(done, n, word) {
  pc <- if (n > 0) floor(100 * done / n) else 0
  lab <- if (done > 0 && pc == 0) "<1%" else paste0(pc, "%")
  txt <- sprintf("%s of %s %s", pm_fmt(done), pm_fmt(n), word)
  div(class = "pm-prog", role = "progressbar", `aria-valuemin` = 0, `aria-valuemax` = n, `aria-valuenow` = done, `aria-label` = txt,
    div(class = "pm-prog-top", tags$b(lab), span(txt)),
    div(class = "pm-prog-bar", tags$i(style = sprintf("width:%.1f%%", if (n > 0) 100 * min(1, done / n) else 0))))
}

# tags already used in the review, as chips like the reasons for excluding: one click puts a tag on this record, a second click takes it off
pm_tag_chips <- function(all, on, add_id, rm_id) lapply(all, function(z) { sel <- z %in% on
  tags$button(type = "button", class = paste("tag-chip", if (sel) "on"), `aria-pressed` = tolower(as.character(sel)), title = if (sel) "Click to take this tag off" else "Click to put this tag on",
    onclick = scr_js(if (sel) rm_id else add_id, as.character(jsonlite::toJSON(z, auto_unbox = TRUE))), if (sel) HTML("&#10003; "), z) })

# double chevron drawn as a vector, so it sits in the exact middle of its button
pm_dchev <- function(dir = "right") HTML(sprintf('<svg width="16" height="16" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="2.4" stroke-linecap="round" stroke-linejoin="round" aria-hidden="true"%s><path d="M6 6l6 6-6 6M13 6l6 6-6 6"></path></svg>', if (identical(dir, "left")) ' style="transform:scaleX(-1)"' else ""))

# the journal line of a record: some registry records (Cochrane CENTRAL, WHO ICTRP) carry a web address there, which is not a journal
pm_journal <- function(j) { j <- trimws(as.character(j %||% "")); if (length(j) != 1 || is.na(j) || grepl("^(https?://|www\\.)", j, ignore.case = TRUE)) "" else j }
