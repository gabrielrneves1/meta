# "Evidence" mode, plain functions (no Shiny): the study table, the card the AI fills from the PDF, the local check of every
# quote, the rule that compares a study with the pooled result, and the text of the Word and Excel files.

EV_VERSION <- 1L
EV_PDF_BASE <- 100000L        # the PDF of an added study is kept under the id 100000 + its number

# fields the AI reads from the article, each with the sentence it came from
EV_FIELDS <- c(design = "Design", population = "Population", intervention = "Intervention", comparator = "Comparator",
               n_by_group = "N by group", followup = "Follow-up", primary_outcome = "Primary outcome",
               limitations = "Limitations (authors)", funding = "Funding and conflicts")
# fields that are the AI's own reading (no quote): marked "AI" and meant to be edited
EV_AI_FIELDS <- c(why = "Why the result may look like this", strengths = "Strengths", rob = "Risk of bias (suggested)", discussion = "For your discussion")
EV_ROB <- c(low = "Low", some = "Some concerns", high = "High", unclear = "Unclear")
EV_VERDICT <- c(supports = "Supports", differs = "Differs", inconclusive = "Inconclusive")
EV_STATUS_LABEL <- c(verified = "Verified: the sentence and the number were found in the PDF.",
                     quote_only = "Check: the sentence is in the PDF but this number is not in it.",
                     not_found = "Check: the sentence was not found in the PDF.",
                     unverifiable = "Not checked: the PDF has no text layer (scanned).",
                     empty = "Not reported in the article.", edited = "Edited by you.", ai = "Written by the AI from the whole article. Edit it.")

ev_blank_studies <- function() data.frame(eid = integer(), kind = character(), rid = integer(), name = character(), pdf = character(),
  status = character(), confirmed = logical(), conf_by = character(), card = character(), outcomes = character(), added_by = character(),
  added_at = character(), err = character(), stringsAsFactors = FALSE)
ev_blank_cells <- function() data.frame(eid = integer(), col = character(), color = character(), note = character(), author = character(), time = character(), stringsAsFactors = FALSE)
ev_blank_notes <- function() data.frame(nid = integer(), eid = integer(), author = character(), text = character(), time = character(), stringsAsFactors = FALSE)

ev_study_pdf_id <- function(row) if (identical(row$kind, "added")) EV_PDF_BASE + as.integer(row$eid) else as.integer(row$rid)

# ---------------------------------------------------------------- the AI request
ev_cell_def <- list(type = "object", additionalProperties = FALSE, required = list("value", "page", "quote"),
  properties = list(value = list(type = "string"), page = list(anyOf = list(list(type = "integer"), list(type = "null"))), quote = list(type = "string")))
ev_num <- list(anyOf = list(list(type = "number"), list(type = "null")))

ev_schema <- function() {
  fld <- function(keys) setNames(rep(list(list(`$ref` = "#/$defs/cell")), length(keys)), keys)
  ai_txt <- list(type = "string")
  props_f <- c(fld(names(EV_FIELDS)),
               list(strengths = ai_txt, why = ai_txt, discussion = ai_txt, rob = list(type = "string", enum = as.list(names(EV_ROB))), rob_reason = ai_txt))
  res_props <- list(outcome = list(type = "string"), reported = list(type = "boolean"),
    measure = list(type = "string", enum = list("RR", "OR", "HR", "MD", "SMD", "RD", "other")),
    estimate = ev_num, ci_low = ev_num, ci_high = ev_num, events_tx = ev_num, n_tx = ev_num, events_ctrl = ev_num, n_ctrl = ev_num,
    time_point = list(type = "string"), page = list(anyOf = list(list(type = "integer"), list(type = "null"))), quote = list(type = "string"), note = list(type = "string"))
  list(type = "object", additionalProperties = FALSE, required = list("fields", "results", "ambiguities"),
    properties = list(
      fields = list(type = "object", additionalProperties = FALSE, required = as.list(names(props_f)), properties = props_f),
      results = list(type = "array", items = list(type = "object", additionalProperties = FALSE, required = as.list(names(res_props)), properties = res_props)),
      ambiguities = list(type = "array", items = list(type = "string"))),
    `$defs` = list(cell = ev_cell_def))
}

ev_system <- function() paste0(
  "You read one study article (PDF) for a systematic review and write a structured study card. All text is in English.\n\n",
  "Quoted fields (design, population, intervention, comparator, n_by_group, followup, primary_outcome, limitations, funding): ",
  "value is a short plain summary in English, page is the PDF page (the first page of the file is 1), and quote is ONE sentence or table row copied ",
  "verbatim, character for character, from the article, that supports the value. If the article does not say, set value to \"Not reported\", page to null and quote to \"\". ",
  "n_by_group: number of participants analyzed in each group, written with the group names given by the reviewer (for example \"150 PCI / 148 CABG\"). ",
  "limitations: what the AUTHORS say about their own limitations; do not add yours.\n\n",
  "results: one item per requested outcome. reported = false when the article has no result for that outcome (then leave the numbers null and quote empty). ",
  "Otherwise give the main result for that outcome at the primary time point: measure (RR, OR, HR, MD, SMD, RD or other), estimate, ci_low, ci_high ",
  "(95% CI exactly as printed) and, when the article gives them, events_tx, n_tx, events_ctrl, n_ctrl. Treatment is the experimental group, control the comparator. ",
  "The quote must be copied verbatim and contain the estimate. Never compute, convert or impute a number: copy only what the article prints.\n\n",
  "Your own reading (no quote needed; be specific to THIS article, never generic). The reviewer's question and PICOT are given in the request: they are the reference. ",
  "why (4 to 6 sentences) = the reasons the result may have come out the way it did: say for each of the reviewer's Population, Intervention, Comparator, Outcome and Time whether this study matches, partly matches or differs, ",
  "and how any difference could change the result; add sample size and number of events (precision), the analysis set (intention to treat, per protocol, as treated, adjusted or not), crossover, loss to follow-up, the era of the techniques, and confounding when the design is not randomized. ",
  "strengths (3 to 4 sentences) = what makes the study credible for THIS review (design, randomization, blinding or adjudication of the outcome, follow-up, pre-registration, size). ",
  "rob = your suggested overall risk of bias (low, some, high or unclear) and rob_reason = two sentences naming the domains that drive it (randomization, deviations, missing data, outcome measurement, selection of the reported result; or confounding and selection for non-randomised studies). ",
  "discussion (3 to 4 sentences) = how the reviewer can use this study in the Discussion: what it supports, what it does not, and the one limitation to state. Say when you are unsure and never invent a number.\n\n",
  "ambiguities: choices you had to make (which analysis, which time point). Return only JSON that follows the schema.")

ev_user_text <- function(outcomes, groups = "", notes = "", topic = "", parts = list()) {
  comb <- Filter(function(z) length(z$parts) > 0, lapply(names(parts), function(n) list(name = n, parts = unlist(parts[[n]]))))
  paste0("Write the study card for the attached article.\n",
         if (nzchar(trimws(topic))) paste0("The reviewer's question and PICOT (the reference for what matters in this article):\n", trimws(topic), "\n") else "",
         if (length(outcomes)) paste0("Outcomes to read (one results item for each, with this exact name): ", paste0("\"", outcomes, "\"", collapse = "; "), "\n") else "No outcome was requested: return an empty results list.\n",
         if (length(comb)) paste0("Combined outcomes (patients with at least ONE of the parts): ", paste(vapply(comb, function(z) sprintf("\"%s\" = %s", z$name, paste(z$parts, collapse = " or ")), ""), collapse = "; "),
           ". Authors may name the combined result differently (composite, combined end point, major adverse events, \"death or ...\"): report it when the article prints it. ",
           "If the article reports only the parts, set reported = false for the combined outcome and write in its note the events of EACH part for each group, with the page, so the reviewer can decide; never add the parts up yourself.\n") else "",
         if (nzchar(groups)) paste0("Group names used in this review (treatment vs control): ", groups, "\n") else "",
         if (nzchar(trimws(notes))) paste0("Reviewer's instructions: ", trimws(notes), "\n") else "")
}

# ---------------------------------------------------------------- the answer -> a card, with the local check
ev_verify_status <- function(value, quote, page, pages, numeric = FALSE) {
  cells <- data.frame(row = 1L, col = if (numeric) "effect" else "study_id", value = as.character(value), page = as.integer(page %||% NA), quote = as.character(quote %||% ""), note = "", status = NA_character_, stringsAsFactors = FALSE)
  out <- ai_verify(cells, pages)
  list(status = out$status[1], page = out$page[1])
}

ev_card_from_ai <- function(data, pages, outcomes) {
  f <- data$fields; card <- list(version = EV_VERSION, fields = list(), results = list(), ai = list(), ambiguities = as.character(unlist(data$ambiguities)))
  for (k in names(EV_FIELDS)) {
    c1 <- f[[k]] %||% list(value = "", page = NULL, quote = "")
    val <- as.character(c1$value %||% ""); q <- as.character(c1$quote %||% "")
    v <- if (!nzchar(trimws(val)) || identical(tolower(trimws(val)), "not reported")) list(status = "empty", page = NA) else ev_verify_status(val, q, c1$page %||% NA, pages)
    card$fields[[k]] <- list(value = if (identical(v$status, "empty")) "" else val, page = suppressWarnings(as.integer(v$page)), quote = q, status = v$status)
  }
  for (k in names(EV_AI_FIELDS)) {
    val <- if (k == "rob") as.character(f$rob %||% "unclear") else as.character(f[[k]] %||% "")
    card$ai[[k]] <- if (k == "rob") list(value = if (val %in% names(EV_ROB)) val else "unclear", reason = as.character(f$rob_reason %||% "")) else list(value = val)
  }
  for (r in data$results) {
    num <- function(x) if (is.null(x) || length(x) == 0 || is.na(suppressWarnings(as.numeric(x)))) NA_real_ else as.numeric(x)
    one <- list(outcome = as.character(r$outcome %||% ""), reported = isTRUE(r$reported), measure = as.character(r$measure %||% "other"),
      estimate = num(r$estimate), ci_low = num(r$ci_low), ci_high = num(r$ci_high), events_tx = num(r$events_tx), n_tx = num(r$n_tx), events_ctrl = num(r$events_ctrl), n_ctrl = num(r$n_ctrl),
      time_point = as.character(r$time_point %||% ""), page = suppressWarnings(as.integer(r$page %||% NA)), quote = as.character(r$quote %||% ""), note = as.character(r$note %||% ""), status = "empty", override = "")
    if (one$reported && is.finite(one$estimate)) {
      sts <- vapply(c("estimate", "ci_low", "ci_high"), function(k) if (is.finite(one[[k]])) ev_verify_status(one[[k]], one$quote, one$page, pages, TRUE)$status else "empty", "")
      sts <- sts[sts != "empty"]
      one$status <- if (all(sts == "verified")) "verified" else if ("not_found" %in% sts) "not_found" else if ("unverifiable" %in% sts) "unverifiable" else "quote_only"
      pg <- ev_verify_status(one$estimate, one$quote, one$page, pages, TRUE)$page; if (is.finite(pg)) one$page <- as.integer(pg)
    }
    card$results[[length(card$results) + 1L]] <- one
  }
  card
}

# One article from start to end, as the background worker runs it. `job` is a plain list.
ev_run_job <- function(job, transport = ai_http_transport) {
  if (identical(job$what, "disc")) return(ev_disc_job(job, transport))
  if (identical(job$what, "chat")) return(ev_chat_job(job, transport))
  if (identical(job$what, "suggest")) return(ev_sug_job(job, transport))
  chk <- ai_pdf_check(job$path)
  if (!is.null(chk)) return(c(chk, list(called = FALSE, usage = NULL)))
  content <- c(ai_pdf_blocks(job$path), list(ai_text_block(ev_user_text(job$outcomes, job$groups, job$notes, job$topic %||% "", job$parts %||% list()))))
  r <- ai_call(job$key, job$model, ev_system(), content, ev_schema(), max_tokens = 16000, effort = "medium", transport = transport)
  if (!isTRUE(r$ok)) return(c(r, list(called = !identical(r$error, "no_key"), usage = NULL)))
  pages <- tryCatch(pdftools::pdf_text(job$path), error = function(e) character(0))
  list(ok = TRUE, card = ev_card_from_ai(r$data, pages, job$outcomes), usage = r$usage, called = TRUE)
}

ev_cost_estimate <- function(pages, model = "claude-sonnet-5-5") {
  p <- AI_PRICES[[model]] %||% AI_PRICES[["claude-sonnet-5-5"]]
  (max(1, pages) * 1800 * p[1] + 4500 * p[2]) / 1e6
}

# ---------------------------------------------------------------- the card as stored
ev_card_to_json <- function(card) as.character(jsonlite::toJSON(card, auto_unbox = TRUE, na = "null", null = "null", digits = NA))
ev_card_from_json <- function(txt) {
  if (is.null(txt) || is.na(txt) || !nzchar(txt)) return(NULL)
  tryCatch(jsonlite::fromJSON(txt, simplifyVector = FALSE), error = function(e) NULL)
}
ev_num_or_na <- function(x) { if (is.null(x) || length(x) == 0) return(NA_real_); v <- suppressWarnings(as.numeric(x)); if (length(v) == 0) NA_real_ else v[1] }
ev_field <- function(card, k) { f <- card$fields[[k]]; if (is.null(f)) list(value = "", page = NA, quote = "", status = "empty") else f }
ev_result <- function(card, outcome) { for (r in card$results) if (identical(r$outcome, outcome)) return(r); NULL }

# ---------------------------------------------------------------- comparing a study with the pooled result
# The result of the study on the scale of the pooled one. Ratio measures are used as printed; a ratio
# pooled result with event counts and no printed ratio gets a risk ratio from the counts.
ev_study_effect <- function(r, ratio) {
  na <- list(est = NA_real_, lo = NA_real_, hi = NA_real_, measure = "", derived = FALSE)
  if (is.null(r) || !isTRUE(r$reported)) return(na)
  g <- function(k) ev_num_or_na(r[[k]])
  est <- g("estimate"); lo <- g("ci_low"); hi <- g("ci_high")
  if (is.finite(est)) {
    ok <- if (ratio) r$measure %in% c("RR", "OR", "HR") && est > 0 else r$measure %in% c("MD", "SMD", "RD", "other")
    if (ok) return(list(est = est, lo = lo, hi = hi, measure = r$measure, derived = FALSE))
  }
  if (ratio) {
    e1 <- g("events_tx"); n1 <- g("n_tx"); e2 <- g("events_ctrl"); n2 <- g("n_ctrl")
    if (all(is.finite(c(e1, n1, e2, n2))) && n1 > 0 && n2 > 0) {
      if (e1 == 0 || e2 == 0) { e1 <- e1 + 0.5; e2 <- e2 + 0.5; n1 <- n1 + 1; n2 <- n2 + 1 }
      rr <- (e1 / n1) / (e2 / n2); se <- sqrt(1 / e1 - 1 / n1 + 1 / e2 - 1 / n2)
      return(list(est = rr, lo = exp(log(rr) - 1.96 * se), hi = exp(log(rr) + 1.96 * se), measure = "RR", derived = TRUE))
    }
  }
  na
}

# Supports / Differs / Inconclusive, from the numbers only (the AI writes no verdict).
#  Inconclusive: the interval contains "no effect" and is more than twice as wide as the pooled one
#                (the study can neither confirm nor refute the pooled result).
#  Supports:     same direction as the pooled result and the intervals overlap.
#  Differs:      opposite direction, or the intervals do not overlap.
ev_verdict <- function(eff, pool, ratio) {
  if (!is.finite(eff$est) || is.null(pool$est) || !is.finite(pool$est)) return("")
  tr <- if (ratio) log else identity
  e <- tr(eff$est); l <- tr(eff$lo); h <- tr(eff$hi); pe <- tr(pool$est); pl <- tr(pool$lo); ph <- tr(pool$hi)
  same <- sign(e) == sign(pe)   # two zero effects point the same way
  if (!all(is.finite(c(l, h, pl, ph)))) return(if (same) "supports" else "differs")
  overlap <- l <= ph && h >= pl
  if (l < 0 && h > 0 && (h - l) > 2 * (ph - pl) && overlap) return("inconclusive")
  if (same && overlap) "supports" else "differs"
}

ev_fmt_eff <- function(eff, digits = 2) {
  if (!is.finite(eff$est)) return("")
  f <- function(x) formatC(x, digits = digits, format = "f")
  paste0(eff$measure, " ", f(eff$est), if (all(is.finite(c(eff$lo, eff$hi)))) paste0(" [", f(eff$lo), "; ", f(eff$hi), "]") else "")
}

# ---------------------------------------------------------------- one table for the screen and the files
# rows: one per study; the outcome columns hold the text of the result and the verdict
ev_pooled_for <- function(oc, S_data, ft, rec, chars) {
  d <- tryCatch(dc_export(oc, S_data, ft, rec, chars), error = function(e) NULL)
  if (is.null(d)) return(list(k = 0L))
  ov_pool(oc, d)
}

ev_group_n <- function(S_data, outcomes, id) {
  # the numbers typed in Data collection, with the group names of the outcome (dichotomous: totals; continuous: n)
  d <- S_data[S_data$id == id, , drop = FALSE]; if (!nrow(d) || !nrow(outcomes)) return("")
  for (i in seq_len(nrow(outcomes))) {
    oc <- outcomes[i, ]; r <- d[d$oid == oc$oid, , drop = FALSE]; if (!nrow(r)) next
    n1 <- switch(oc$type, dich = r$b[1], cont = r$c[1], prop = r$b[1], NA_real_); n2 <- switch(oc$type, dich = r$d[1], cont = r$f[1], NA_real_)
    if (is.finite(n1) && is.finite(n2)) return(sprintf("%s %s / %s %s", format(n1, big.mark = ","), oc$g1, format(n2, big.mark = ","), oc$g2))
  }
  ""
}

EV_GRP <- c(meta = "Meta-analysis", rev = "Review only", disc = "Discussion")
ev_tag <- function(row) { g <- row$grp %||% (if (identical(row$kind, "added")) "disc" else "meta"); EV_GRP[[g]] %||% "In the review" }
ev_grp_tag <- function(g) { g <- as.character(g %||% "meta"); if (!length(g) || is.na(g) || !g %in% names(EV_GRP)) g <- "meta"; span(class = paste("ev-tag", paste0("g-", g), if (g == "disc") "added"), EV_GRP[[g]]) }

# ---------------------------------------------------------------- the files
ev_xlsx <- function(path, studies, cards, outcomes, pooled, notes, S_data, include_source = TRUE, args = NULL) {
  wb <- openxlsx::createWorkbook()
  hs <- openxlsx::createStyle(textDecoration = "bold", fgFill = "#E3E8EC", wrapText = TRUE, valign = "top", border = "bottom")
  ws <- openxlsx::createStyle(wrapText = TRUE, valign = "top")
  put <- function(name, df) { openxlsx::addWorksheet(wb, name); openxlsx::writeData(wb, name, df, headerStyle = hs); openxlsx::addStyle(wb, name, ws, rows = seq_len(nrow(df) + 1), cols = seq_len(ncol(df)), gridExpand = TRUE, stack = TRUE)
    openxlsx::setColWidths(wb, name, cols = seq_len(ncol(df)), widths = pmin(60, pmax(12, vapply(df, function(x) max(nchar(as.character(x)), na.rm = TRUE), 1) * 0.9))); openxlsx::freezePane(wb, name, firstActiveRow = 2, firstActiveCol = 2) }
  rows <- lapply(seq_len(nrow(studies)), function(i) {
    s <- studies[i, ]; cd <- cards[[as.character(s$eid)]]
    g <- function(k) if (is.null(cd)) "" else { f <- ev_field(cd, k); paste0(f$value, if (include_source && nzchar(f$value) && is.finite(ev_num_or_na(f$page))) paste0(" (p. ", f$page, ")") else "") }
    a <- function(k) if (is.null(cd)) "" else (cd$ai[[k]]$value %||% "")
    data.frame(Study = s$name, Group = ev_tag(s), `Card confirmed` = if (s$confirmed) paste("Yes,", s$conf_by) else "No", Design = g("design"), Population = g("population"),
      `Intervention vs comparator` = if (is.null(cd)) "" else paste(ev_field(cd, "intervention")$value, "vs", ev_field(cd, "comparator")$value), `N by group` = { n <- if (s$kind == "review") ev_group_n(S_data, outcomes, s$rid) else ""; if (nzchar(n)) n else g("n_by_group") },
      `Follow-up` = g("followup"), `Primary outcome` = g("primary_outcome"), `Why the result may look like this` = a("why"), Strengths = a("strengths"), `Limitations (authors)` = g("limitations"),
      `Risk of bias (suggested)` = if (is.null(cd)) "" else EV_ROB[[cd$ai$rob$value %||% "unclear"]], `Funding and conflicts` = g("funding"), `For your discussion` = a("discussion"),
      check.names = FALSE, stringsAsFactors = FALSE) })
  put("Studies", if (length(rows)) do.call(rbind, rows) else data.frame(Study = character()))
  orows <- list()
  for (j in seq_len(nrow(outcomes))) { oc <- outcomes[j, ]; p <- pooled[[as.character(oc$oid)]]; ratio <- isTRUE(p$ratio)
    for (i in seq_len(nrow(studies))) { s <- studies[i, ]; cd <- cards[[as.character(s$eid)]]; r <- if (is.null(cd)) NULL else ev_result(cd, oc$name); if (is.null(r) || !isTRUE(r$reported)) next
      eff <- ev_study_effect(r, ratio); v <- if (nzchar(r$override %||% "")) r$override else if (!is.null(p$est)) ev_verdict(eff, p, ratio) else ""
      orows[[length(orows) + 1L]] <- data.frame(Outcome = oc$name, Study = s$name, Group = ev_tag(s), `Result in the article` = ev_fmt_eff(eff), `Your pooled result` = if (!is.null(p$est)) paste0(p$sm, " ", ev_fmt_eff(list(est = p$est, lo = p$lo, hi = p$hi, measure = ""))) else "Not analyzed in the meta-analysis",
        Verdict = if (nzchar(v)) EV_VERDICT[[v]] else "", `Source page` = if (include_source) r$page %||% "" else "", `Checked in PDF` = EV_STATUS_LABEL[[r$status %||% "empty"]], check.names = FALSE, stringsAsFactors = FALSE) } }
  put("Outcomes", if (length(orows)) do.call(rbind, orows) else data.frame(Outcome = character()))
  if (!is.null(args) && nrow(args)) put("Arguments", data.frame(Outcome = args$outcome, Claim = args$claim, Strength = unname(EV_STRENGTH[args$strength]), `Based on` = args$based, Acknowledge = args$counter,
    `Use in` = unname(EV_ARG_SECS[args$sec]), `In Writing` = ifelse(args$used, "Yes", "No"), Origin = args$origin, check.names = FALSE, stringsAsFactors = FALSE))
  nt <- if (nrow(notes)) data.frame(Study = studies$name[match(notes$eid, studies$eid)], Author = notes$author, Note = notes$text, When = notes$time, stringsAsFactors = FALSE) else data.frame(Study = character(), Author = character(), Note = character(), When = character())
  put("Notes", nt)
  openxlsx::saveWorkbook(wb, path, overwrite = TRUE)
}

ev_docx <- function(path, studies, cards, outcomes, pooled, notes, S_data, review_name = "", drafts = list(), include_source = TRUE, args = NULL) {
  doc <- officer::read_docx()
  H <- function(x, l = 1) doc <<- officer::body_add_par(doc, x, style = paste("heading", l))
  P <- function(x) doc <<- officer::body_add_par(doc, x, style = "Normal")
  TB <- function(df) { if (!nrow(df)) return(invisible()); doc <<- officer::body_add_table(doc, df, style = "table_template") }
  H(paste0("Evidence from the studies", if (nzchar(review_name)) paste0(": ", review_name) else ""))
  P("Cards written by AI from each article's PDF and checked against its text. Sentences marked \"AI\" are the AI's own reading and should be edited by the team.")
  for (j in seq_len(nrow(outcomes))) { oc <- outcomes[j, ]; p <- pooled[[as.character(oc$oid)]]; ratio <- isTRUE(p$ratio); rows <- list()
    for (i in seq_len(nrow(studies))) { s <- studies[i, ]; cd <- cards[[as.character(s$eid)]]; r <- if (is.null(cd)) NULL else ev_result(cd, oc$name); if (is.null(r) || !isTRUE(r$reported)) next
      eff <- ev_study_effect(r, ratio); v <- if (nzchar(r$override %||% "")) r$override else if (!is.null(p$est)) ev_verdict(eff, p, ratio) else ""
      rows[[length(rows) + 1L]] <- data.frame(Study = paste0(s$name, if (s$kind == "added") " (added)" else ""), Result = ev_fmt_eff(eff), Verdict = if (nzchar(v)) EV_VERDICT[[v]] else "", Why = cd$ai$why$value %||% "", stringsAsFactors = FALSE) }
    if (!length(rows)) next
    H(oc$name, 2)
    P(if (!is.null(p$est)) paste0("Your pooled result: ", p$sm, " ", ev_fmt_eff(list(est = p$est, lo = p$lo, hi = p$hi, measure = "")), " (", p$k, " studies).") else "This outcome was not pooled in the meta-analysis; only the result of each article is shown.")
    TB(do.call(rbind, rows))
    dr <- drafts[[oc$name]]; if (!is.null(dr) && nzchar(dr)) { P("Draft for the Discussion (edit before use):"); P(dr) } }
  if (!is.null(args) && nrow(args)) { H("Arguments for the paper", 1)
    P("Claims written or kept by the team. Each shows what it rests on and the counter-point to admit.")
    for (o in unique(args$outcome)) { H(if (nzchar(o)) o else "(no outcome)", 2); x <- args[args$outcome == o, , drop = FALSE]
      for (i in seq_len(nrow(x))) { P(paste0(x$claim[i], "  [", EV_STRENGTH[[if (x$strength[i] %in% names(EV_STRENGTH)) x$strength[i] else "moderate"]], "; ", EV_ARG_SECS[[if (x$sec[i] %in% names(EV_ARG_SECS)) x$sec[i] else "main"]], "]"))
        if (nzchar(x$based[i])) P(paste("Based on:", x$based[i])); if (nzchar(x$counter[i])) P(paste("Acknowledge:", x$counter[i])) } } }
  H("Study cards", 1)
  for (i in seq_len(nrow(studies))) { s <- studies[i, ]; cd <- cards[[as.character(s$eid)]]; if (is.null(cd)) next
    H(paste0(s$name, " – ", ev_tag(s)), 2)
    fr <- lapply(names(EV_FIELDS), function(k) { f <- ev_field(cd, k); data.frame(Field = EV_FIELDS[[k]], Text = f$value, Source = if (include_source && is.finite(ev_num_or_na(f$page))) paste0("p. ", f$page) else "", stringsAsFactors = FALSE) })
    ar <- lapply(names(EV_AI_FIELDS), function(k) data.frame(Field = EV_AI_FIELDS[[k]], Text = if (k == "rob") paste0(EV_ROB[[cd$ai$rob$value %||% "unclear"]], ". ", cd$ai$rob$reason %||% "") else (cd$ai[[k]]$value %||% ""), Source = "AI", stringsAsFactors = FALSE))
    TB(do.call(rbind, c(fr, ar)))
    nn <- notes[notes$eid == s$eid, , drop = FALSE]
    if (nrow(nn)) { P("Team notes:"); for (k in seq_len(nrow(nn))) P(paste0(nn$author[k], " (", nn$time[k], "): ", nn$text[k])) } }
  print(doc, target = path)
}

# ================================================================================================================
# By outcome: the points the app calculates, the AI discussion of the PDFs, the chat, and the arguments for the paper
# ================================================================================================================
EV_ARG_SECS <- c(main = "Discussion: main finding", lit = "Discussion: versus the literature", why = "Discussion: possible explanations",
                 lim = "Discussion: limitations", conc = "Conclusions")
EV_STRENGTH <- c(strong = "Strong", moderate = "Moderate", weak = "Weak", exploratory = "Exploratory")

ev_blank_args <- function() data.frame(aid = integer(), outcome = character(), claim = character(), strength = character(), based = character(),
  counter = character(), sec = character(), used = logical(), origin = character(), stringsAsFactors = FALSE)
ev_args_from_json <- function(txt) {
  b <- ev_blank_args(); if (is.null(txt) || is.na(txt) || !nzchar(txt)) return(b)
  d <- tryCatch(jsonlite::fromJSON(txt, simplifyDataFrame = TRUE), error = function(e) NULL)
  if (is.null(d) || !is.data.frame(d) || !nrow(d)) return(b)
  for (k in names(b)) if (is.null(d[[k]])) d[[k]] <- rep(if (k == "aid") NA_integer_ else if (k == "used") FALSE else "", nrow(d))
  d <- d[, names(b), drop = FALSE]; d$aid <- as.integer(d$aid); d$used <- d$used %in% TRUE
  for (k in setdiff(names(b), c("aid", "used"))) { d[[k]] <- as.character(d[[k]]); d[[k]][is.na(d[[k]])] <- "" }
  d[!is.na(d$aid), , drop = FALSE]
}
ev_args_to_json <- function(d) as.character(jsonlite::toJSON(d, dataframe = "rows", na = "null", auto_unbox = TRUE))
ev_join <- function(x) { x <- as.character(x); if (length(x) <= 1) x else paste(paste(x[-length(x)], collapse = ", "), "and", x[length(x)]) }

# "5 years (median)", "30 days", "24 months" -> years (first number with a unit); NA when the text has none
ev_followup_years <- function(x) {
  x <- tolower(as.character(x %||% "")); if (!nzchar(x)) return(NA_real_)
  m <- regmatches(x, regexec("([0-9]+(?:[.,][0-9]+)?)\\s*(years?|yrs?|y|months?|mos?|weeks?|wks?|days?|d)\\b", x, perl = TRUE))[[1]]
  if (length(m) < 3) return(NA_real_)
  v <- suppressWarnings(as.numeric(sub(",", ".", m[2]))); u <- m[3]
  if (is.na(v)) return(NA_real_)
  if (grepl("^(y|yr)", u)) v else if (grepl("^mo", u)) v / 12 else if (grepl("^(w)", u)) v / 52 else v / 365
}

# pooled result without each study, from the study estimates (approximate: inverse-variance with REML)
ev_loo <- function(p) {
  st <- p$st; if (is.null(st) || nrow(st) < 3) return(NULL)
  ratio <- isTRUE(p$ratio); tr <- if (ratio) log else identity; f <- if (ratio) exp else identity
  te <- tr(st$te); se <- (tr(st$hi) - tr(st$lo)) / (2 * stats::qnorm(0.975)); ok <- is.finite(te) & is.finite(se) & se > 0
  if (sum(ok) < 3) return(NULL)
  st <- st[ok, , drop = FALSE]; te <- te[ok]; se <- se[ok]
  out <- lapply(seq_along(te), function(i) tryCatch({
    m <- meta::metagen(TE = te[-i], seTE = se[-i], common = FALSE, random = TRUE, method.tau = "REML")
    data.frame(omit = st$lab[i], est = f(m$TE.random), lo = f(m$lower.random), hi = f(m$upper.random), stringsAsFactors = FALSE)
  }, error = function(e) NULL))
  out <- do.call(rbind, out); if (is.null(out) || !nrow(out)) NULL else out
}

# Do the Forest plot pooled result and the time-to-event pooled hazard ratio agree? state: agree, partial (same direction but only one excludes no effect), differ
ev_pool_agree <- function(p, tte) {
  same <- log(tte$hr) * log(p$est) > 0; ov <- tte$lo <= p$hi && tte$hi >= p$lo
  sig_f <- p$lo > 1 || p$hi < 1; sig_t <- tte$lo > 1 || tte$hi < 1
  state <- if (!same || !ov) "differ" else if (sig_f != sig_t) "partial" else "agree"
  why <- switch(state, agree = "same direction, overlapping intervals and the same conclusion about statistical significance",
    partial = sprintf("same direction and overlapping intervals, but only the %s result excludes no effect", if (sig_t) "time-to-event" else "Forest plot"),
    differ = if (!same) "opposite direction" else "the intervals do not overlap")
  list(state = state, why = why)
}

# What the app can say from the numbers alone. vs: one item per study (row, eff, v, auto, reported); p: Forest pooled; tte: list(hr, lo, hi, p, k) or NULL
ev_calc_points <- function(vs, p, tte, loo, cards) {
  good <- character(); bad <- character(); inf <- list()
  lab <- function(z) paste0(z$row$name, if (identical(z$row$kind, "added")) " (added)" else "")
  has_p <- !is.null(p$est) && is.finite(p$est); ratio <- isTRUE(p$ratio); null <- if (ratio) 1 else 0
  got <- Filter(function(z) isTRUE(z$reported) && is.finite(z$eff$est) && nzchar(z$v), vs)
  sup <- Filter(function(z) identical(z$v, "supports"), got); dif <- Filter(function(z) identical(z$v, "differs"), got); inc <- Filter(function(z) identical(z$v, "inconclusive"), got)
  if (length(sup)) good <- c(good, sprintf("%s %s the same way as the pooled result, with overlapping intervals.", ev_join(vapply(sup, lab, "")), if (length(sup) == 1) "points" else "point"))
  if (length(dif)) bad <- c(bad, sprintf("%s %s from the pooled result (opposite direction or non-overlapping interval).", ev_join(vapply(dif, lab, "")), if (length(dif) == 1) "differs" else "differ"))
  if (length(inc)) bad <- c(bad, sprintf("%s %s inconclusive: the interval is much wider than the pooled one.", ev_join(vapply(inc, lab, "")), if (length(inc) == 1) "is" else "are"))
  if (has_p && isTRUE(is.finite(p$i2))) {
    if (p$i2 < 40) good <- c(good, sprintf("Low heterogeneity (I² %.0f%%).", p$i2)) else if (p$i2 >= 50) bad <- c(bad, sprintf("%s heterogeneity (I² %.0f%%): the studies do not estimate the same effect.", if (p$i2 >= 75) "Substantial" else "Moderate", p$i2))
  }
  if (has_p && is.finite(p$lo) && is.finite(p$hi) && p$lo < null && p$hi > null) bad <- c(bad, "The pooled interval includes no effect: the data cannot exclude a benefit or a harm of either group.")
  if (has_p && is.finite(p$lo) && is.finite(p$hi) && (p$lo > null || p$hi < null)) good <- c(good, "The pooled interval excludes no effect: a difference between the groups is supported.")
  if (has_p && isTRUE(p$k < 5)) bad <- c(bad, sprintf("Only %d studies are pooled: the interval is wide and small-study effects cannot be assessed.", p$k))
  if (has_p && !is.null(tte) && is.finite(tte$hr) && ratio) {
    ag <- ev_pool_agree(p, tte); msg <- sprintf("Forest plot (%s %.2f) and time-to-event pooled result (HR %.2f): %s.", p$sm, p$est, tte$hr, ag$why)
    if (ag$state == "agree") good <- c(good, msg) else bad <- c(bad, msg)
  }
  if (!is.null(loo) && nrow(loo) && has_p) {
    flip <- loo$omit[(log(loo$est) * log(p$est) < 0) | ((loo$lo < null & loo$hi > null) != (p$lo < null & p$hi > null))]
    if (!ratio) flip <- loo$omit[(loo$est * p$est < 0) | ((loo$lo < null & loo$hi > null) != (p$lo < null & p$hi > null))]
    if (length(flip)) bad <- c(bad, sprintf("The conclusion depends on %s: removing %s changes the direction or the significance.", ev_join(flip), if (length(flip) == 1) "it" else "any of them"))
    else good <- c(good, "No single study changes the conclusion (leave-one-out).")
  }
  # factors that may influence the result
  fu <- vapply(vs, function(z) { cd <- cards[[as.character(z$row$eid)]]; if (is.null(cd)) "" else ev_field(cd, "followup")$value }, "")
  yrs <- vapply(fu, ev_followup_years, 1); names(yrs) <- vapply(vs, function(z) z$row$name, ""); names(fu) <- names(yrs)
  if (any(nzchar(fu))) {
    flag <- sum(is.finite(yrs)) >= 2 && max(yrs, na.rm = TRUE) / max(1e-9, min(yrs, na.rm = TRUE)) >= 2
    inf[[length(inf) + 1L]] <- list(factor = "Follow-up", flag = if (flag) "may matter" else "", text = paste(sprintf("%s: %s", names(fu)[nzchar(fu)], fu[nzchar(fu)]), collapse = ". "),
      affects = if (flag) paste(names(yrs)[is.finite(yrs) & yrs == min(yrs, na.rm = TRUE)], collapse = ", ") else "All", origin = "card")
  }
  if (!is.null(loo) && nrow(loo)) inf[[length(inf) + 1L]] <- list(factor = "Leave-one-out", flag = "", origin = "calculated", affects = "Pooled",
    text = if (nrow(loo) <= 4) paste(sprintf("Without %s: %s %.2f (%.2f to %.2f)", loo$omit, p$sm, loo$est, loo$lo, loo$hi), collapse = ". ")
      else sprintf("Removing one study at a time, the pooled %s ranges from %.2f (without %s) to %.2f (without %s).", p$sm, min(loo$est), loo$omit[which.min(loo$est)], max(loo$est), loo$omit[which.max(loo$est)]))
  if (has_p && isTRUE(is.finite(p$i2))) inf[[length(inf) + 1L]] <- list(factor = "Heterogeneity", flag = if (p$i2 >= 50) "may matter" else "low", origin = "calculated", affects = "Pooled", text = sprintf("I² %.0f%%.", p$i2))
  rob <- vapply(vs, function(z) { cd <- cards[[as.character(z$row$eid)]]; if (is.null(cd)) "" else (cd$ai$rob$value %||% "") }, "")
  if (any(nzchar(rob))) {
    inf[[length(inf) + 1L]] <- list(factor = "Risk of bias", flag = if (any(rob %in% c("high", "some"))) "may matter" else "", origin = "AI",
      text = paste(sprintf("%s: %s", names(yrs)[nzchar(rob)], tolower(unname(EV_ROB[rob[nzchar(rob)]]))), collapse = ". "), affects = paste(names(yrs)[rob %in% c("high", "some")], collapse = ", "))
  }
  list(good = good, bad = bad, inf = inf)
}

# ---------------------------------------------------------------- the AI discussion of an outcome
ev_frank <- function() paste0(
  "You are a methodologist and clinician-scientist helping the authors of a systematic review and meta-analysis think about their evidence. ",
  "Be frank and scientific. Do not flatter and do not agree to please: if the authors' idea is not supported by the data, say so plainly and say what the data do allow. ",
  "Separate what the data show from your own inference. Absence of statistical significance is not evidence of no difference, and you never call a result non-inferior or equivalent without a pre-specified margin. ",
  "Say when the evidence is insufficient. Give the strongest argument against the conclusion as well as the one in favor. ",
  "Use only the attached articles and the facts given. Quote verbatim, character for character, and give the PDF page (the first page of the file is 1). Never invent a number, a page or a quotation. ",
  "Write plain English.")
ev_basis_def <- list(type = "array", items = list(type = "object", additionalProperties = FALSE, required = list("study", "page", "quote"),
  properties = list(study = list(type = "string"), page = list(anyOf = list(list(type = "integer"), list(type = "null"))), quote = list(type = "string"))))
ev_disc_item_def <- list(type = "object", additionalProperties = FALSE, required = list("text", "strength", "uses_calc", "basis"),
  properties = list(text = list(type = "string"), strength = list(type = "string", enum = list("strong", "moderate", "weak")), uses_calc = list(type = "boolean"), basis = ev_basis_def))
ev_disc_schema <- function() list(type = "object", additionalProperties = FALSE, required = list("corroborates", "disagrees", "pooled_difference", "added_studies", "balance"),
  properties = list(corroborates = list(type = "array", items = ev_disc_item_def), disagrees = list(type = "array", items = ev_disc_item_def),
    pooled_difference = list(type = "string"),
    added_studies = list(type = "array", items = list(type = "object", additionalProperties = FALSE, required = list("study", "text", "basis"),
      properties = list(study = list(type = "string"), text = list(type = "string"), basis = ev_basis_def))),
    balance = list(type = "string")))
ev_disc_system <- function() paste0(ev_frank(), "\n\n",
  "Task: discuss ONE outcome of the review. You receive the full article of each study and a block of FACTS calculated by the app (pooled results, each study's result, follow-up, leave-one-out). ",
  "Write: corroborates = points that support the pooled conclusion (at most 6); disagrees = points that weaken it or disagree with it (at most 6; include design, population, outcome definition, follow-up, risk of bias or reporting problems you find in the full text). ",
  "Each item: text (one to three sentences), strength (how strongly the evidence supports the point itself), uses_calc (true when the point rests on a number from the FACTS), basis (the quotes from the articles that support it: study name exactly as labeled, page, one verbatim sentence; empty when the point is your own inference). ",
  "pooled_difference: if two pooled results are given (Forest plot and time-to-event), explain honestly why they differ; otherwise an empty string. ",
  "added_studies: for every article labeled as added for discussion (not in the pooled result), say how it compares with the pooled result and how the authors could cite it; it must never be treated as part of the pooled result. ",
  "balance: two or three sentences weighing both sides, naming how strong the overall support is and what would change it. Return only JSON that follows the schema.")
ev_disc_user <- function(job) paste0("Topic of the review: ", job$topic %||% "", "\nOutcome: ", job$outcome, "\n\nFACTS calculated by the app:\n", job$facts, "\n\nDiscuss this outcome.")

ev_check_basis <- function(basis, pages_by) lapply(basis, function(b) {
  st <- as.character(b$study %||% ""); q <- as.character(b$quote %||% ""); pg <- suppressWarnings(as.integer(b$page %||% NA)); pages <- pages_by[[st]]
  if (is.null(pages) || !nzchar(trimws(q))) return(list(study = st, page = pg, quote = q, status = "none"))
  v <- tryCatch(ev_verify_status(q, q, pg, pages), error = function(e) list(status = "none", page = pg))
  list(study = st, page = suppressWarnings(as.integer(v$page)), quote = q, status = v$status)
})
ev_item_kind <- function(basis, uses_calc) {
  if (!length(basis)) return(if (isTRUE(uses_calc)) "calculated" else "inference")
  st <- vapply(basis, function(b) b$status %||% "none", "")
  if (all(st == "verified")) "quote" else if (all(st %in% c("unverifiable", "none"))) "unchecked" else "check"
}
ev_pages_for <- function(studies) { pb <- list(); for (s in studies) if (file.exists(s$path)) pb[[s$name]] <- tryCatch(pdftools::pdf_text(s$path), error = function(e) character(0)); pb }
ev_study_blocks <- function(studies) {
  content <- list(); bad <- character()
  for (s in studies) { chk <- ai_pdf_check(s$path); if (!is.null(chk)) { bad <- c(bad, paste0(s$name, ": ", chk$message)); next }
    content[[length(content) + 1L]] <- ai_text_block(paste0("ARTICLE: ", s$name, if (identical(s$kind, "added")) " (added for discussion, NOT in the pooled result)" else " (included in the review)"))
    content <- c(content, ai_pdf_blocks(s$path)) }
  list(content = content, bad = bad)
}
ev_disc_build <- function(d, pages_by) {
  mk <- function(it, side, i) { b <- ev_check_basis(it$basis %||% list(), pages_by); uc <- isTRUE(it$uses_calc)
    list(id = paste0(substr(side, 1, 1), i), side = side, text = as.character(it$text %||% ""), strength = as.character(it$strength %||% "moderate"), uses_calc = uc, basis = b, kind = ev_item_kind(b, uc), status = "new") }
  list(ts = format(Sys.time(), "%Y-%m-%d %H:%M"),
    corroborates = lapply(seq_along(d$corroborates), function(i) mk(d$corroborates[[i]], "corroborates", i)),
    disagrees = lapply(seq_along(d$disagrees), function(i) mk(d$disagrees[[i]], "disagrees", i)),
    pooled_difference = as.character(d$pooled_difference %||% ""),
    added = lapply(d$added_studies, function(a) { b <- ev_check_basis(a$basis %||% list(), pages_by); list(study = as.character(a$study %||% ""), text = as.character(a$text %||% ""), basis = b, kind = ev_item_kind(b, FALSE)) }),
    balance = as.character(d$balance %||% ""))
}
ev_disc_job <- function(job, transport = ai_http_transport) {
  sb <- ev_study_blocks(job$studies); if (!length(sb$content)) return(list(ok = FALSE, message = paste(c("No PDF could be sent.", sb$bad), collapse = " "), called = FALSE, usage = NULL))
  content <- c(sb$content, list(ai_text_block(ev_disc_user(job))))
  r <- ai_call(job$key, job$model, ev_disc_system(), content, ev_disc_schema(), max_tokens = 16000, effort = "medium", transport = transport)
  if (!isTRUE(r$ok)) return(c(r, list(called = !identical(r$error, "no_key"), usage = NULL)))
  list(ok = TRUE, disc = ev_disc_build(r$data, ev_pages_for(job$studies)), usage = r$usage, called = TRUE, skipped = sb$bad)
}

# ---------------------------------------------------------------- the chat
ev_chat_schema <- function() list(type = "object", additionalProperties = FALSE, required = list("answer", "basis"),
  properties = list(answer = list(type = "string"), basis = ev_basis_def))
ev_chat_system <- function() paste0(ev_frank(), "\n\n",
  "You are in a conversation with a reviewer about ONE outcome. You receive the facts calculated by the app, the cards and the earlier discussion, and the conversation so far. Answer the LAST message of the reviewer. ",
  "Be concise (a short paragraph, or a few lines). If the reviewer proposes a claim, test it: say whether the data support it, what the data do allow, and what a critical reviewer would say. ",
  "basis: quotes that support your answer (study name exactly as labeled, page, one verbatim sentence); empty when the answer rests on the calculated facts or on your own reasoning. Return only JSON that follows the schema.")
ev_chat_job <- function(job, transport = ai_http_transport) {
  content <- list()
  if (isTRUE(job$with_pdf)) { sb <- ev_study_blocks(job$studies); content <- sb$content }
  content <- c(content, list(ai_text_block(job$context)))
  r <- ai_call(job$key, job$model, ev_chat_system(), content, ev_chat_schema(), max_tokens = 6000, effort = "medium", transport = transport)
  if (!isTRUE(r$ok)) return(c(r, list(called = !identical(r$error, "no_key"), usage = NULL)))
  b <- ev_check_basis(r$data$basis %||% list(), ev_pages_for(job$studies)); uc <- !length(b)
  list(ok = TRUE, msg = list(role = "assistant", text = as.character(r$data$answer %||% ""), basis = b, kind = if (uc) "inference" else ev_item_kind(b, FALSE)), usage = r$usage, called = TRUE)
}

# ---------------------------------------------------------------- ideas for arguments
ev_sug_schema <- function() list(type = "object", additionalProperties = FALSE, required = list("arguments"),
  properties = list(arguments = list(type = "array", items = list(type = "object", additionalProperties = FALSE, required = list("claim", "strength", "based", "counter", "sec"),
    properties = list(claim = list(type = "string"), strength = list(type = "string", enum = list("strong", "moderate", "weak", "exploratory")), based = list(type = "string"),
      counter = list(type = "string"), sec = list(type = "string", enum = as.list(names(EV_ARG_SECS))))))))
ev_sug_system <- function() paste0(ev_frank(), "\n\n",
  "Task: propose up to 5 arguments the authors could make in the Discussion or Conclusions about ONE outcome, using only the facts and the discussion given. ",
  "claim: one or two sentences, written so the authors can paste them in the paper; strength: how well the numbers support it (strong, moderate, weak, or exploratory when it is only a hypothesis); based: the studies and numbers it rests on, in one line; ",
  "counter: the limit or counter-point the authors must admit; sec: main (main finding), lit (versus the literature), why (possible explanations), lim (limitations) or conc (conclusions). ",
  "Do not repeat arguments already listed. Never overstate: no claim of equivalence or non-inferiority without a pre-specified margin. Return only JSON that follows the schema.")
ev_sug_job <- function(job, transport = ai_http_transport) {
  r <- ai_call(job$key, job$model, ev_sug_system(), list(ai_text_block(job$context)), ev_sug_schema(), max_tokens = 6000, effort = "medium", transport = transport)
  if (!isTRUE(r$ok)) return(c(r, list(called = !identical(r$error, "no_key"), usage = NULL)))
  list(ok = TRUE, args = r$data$arguments, usage = r$usage, called = TRUE)
}
