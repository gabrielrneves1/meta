# Full text: the AI reads each PDF against the review question (PICOT) and fills what Data collection and Evidence need.
# It estimates and the reviewer decides. Every quote is looked for in the PDF text, so a made-up sentence shows up as "Check".

FT_PICOT <- c(P = "Population", I = "Intervention", C = "Comparator", O = "Outcome", T = "Time or design")
FT_PICOT_LOW <- c(P = "population", I = "intervention", C = "comparator", O = "outcome", T = "time or design")
FT_FIELDS <- c(design = "Design", participants = "Participants", mean_age = "Mean age", follow_up = "Follow-up", funding = "Funding",
               out_tx = "Outcome, intervention", out_ctrl = "Outcome, control", effect = "Effect reported")
FT_VERSION <- 1L

ft_cell_def <- list(type = "object", additionalProperties = FALSE, required = list("value", "confidence", "page", "quote"),
  properties = list(value = list(type = "string"), confidence = list(type = "string", enum = list("high", "check")),
                    page = list(anyOf = list(list(type = "integer"), list(type = "null"))), quote = list(type = "string")))
ft_part_def <- list(type = "object", additionalProperties = FALSE, required = list("status", "confidence", "text", "page", "quote"),
  properties = list(status = list(type = "string", enum = list("match", "check", "mismatch", "not_set")), confidence = list(type = "integer"),
                    text = list(type = "string"), page = list(anyOf = list(list(type = "integer"), list(type = "null"))), quote = list(type = "string")))

ft_schema <- function() {
  list(type = "object", additionalProperties = FALSE, required = list("probability", "note", "picot", "fields"),
    properties = list(
      probability = list(anyOf = list(list(type = "integer"), list(type = "null"))),
      note = list(type = "string"),
      picot = list(type = "object", additionalProperties = FALSE, required = as.list(names(FT_PICOT)),
                   properties = setNames(rep(list(list(`$ref` = "#/$defs/part")), length(FT_PICOT)), names(FT_PICOT))),
      fields = list(type = "object", additionalProperties = FALSE, required = as.list(names(FT_FIELDS)),
                    properties = setNames(rep(list(list(`$ref` = "#/$defs/cell")), length(FT_FIELDS)), names(FT_FIELDS)))),
    `$defs` = list(cell = ft_cell_def, part = ft_part_def))
}

ft_system <- function() paste0(
  "You help a reviewer decide, at the full-text stage of a systematic review, whether one report fits the review question. ",
  "You read the attached PDF against the protocol the reviewer wrote (PICOT) and you also copy a few study details. All text is in English. ", q_syn_note(),
  "You estimate, the reviewer decides: never claim certainty.\n\n",
  "picot: one item for each of P (population), I (intervention), C (comparator), O (outcome) and T (time or design). ",
  "For each part, `text` is one short plain sentence saying what THIS REPORT has for that part, page is the PDF page (the first page of the file is 1), ",
  "and quote is ONE sentence or table row copied verbatim, character for character, from the PDF. ",
  "status is match (the report fits the protocol for that part), check (partly fits, or you cannot tell, or only a sub-group fits) or mismatch (clearly does not fit). ",
  "confidence is how sure you are of that status, from 0 to 100. ",
  "If the reviewer left a part empty, set status to not_set, confidence 0, text \"\", page null and quote \"\". ",
  "If the report has nothing for a part that the protocol asks for, use status check or mismatch, text \"Not reported\", page null and quote \"\".\n\n",
  "probability: an integer from 0 to 100, your estimate of the chance that this report meets the protocol and should be included in the review. ",
  "Be calibrated: 90 or more only when every part clearly matches. If the reviewer left every PICOT part empty, set probability to null. ",
  "note: one or two short sentences, with page numbers, about the main doubt (for example a sub-study with children when the protocol says adults). ",
  "When everything fits, say so in one sentence.\n\n",
  "fields: value is a short plain summary, confidence is high when the report states it clearly or check when you had to choose or it is hard to read, ",
  "page is the PDF page, quote is ONE sentence or table row copied verbatim that supports the value. ",
  "design: study design in a few words. participants: number analyzed, with the group sizes if given (for example \"240 (120 vs 120)\"). mean_age: mean age with its unit. ",
  "follow_up: length of follow-up. funding: who funded the study. out_tx: the main outcome result for the intervention group as printed (mean, SD and n, or events and n). ",
  "out_ctrl: the same for the control group. effect: the effect size the authors report, with its 95% CI, as printed. ",
  "If the report does not say, set value to \"Not reported\", page to null and quote to \"\". Never compute, convert or invent a number: copy only what the report prints. ",
  "Return only JSON that follows the schema.")

ft_user_text <- function(q) {
  g <- function(k) trimws(as.character(q[[k]] %||% ""))
  paste0("Protocol (the review question written by the reviewer). Empty means the reviewer wrote nothing for that part.\n",
         paste(sprintf("%s (%s): %s", FT_PICOT, names(FT_PICOT), vapply(tolower(names(FT_PICOT)), function(k) { v <- g(k); if (nzchar(v)) paste0(v, q_syn_line(q, k)) else "(empty)" }, "")), collapse = "\n"),
         if (nzchar(g("x"))) paste0("\nLeave out (the reviewer wants to exclude): ", g("x")) else "",
         if (nzchar(g("brief"))) paste0("\nMore about the review, from its set-up (use it for the values to pull, the time point and the definitions):\n", g("brief")) else "",
         "\n\nRead the attached report and return the JSON.")
}

# the answer -> a card, with the local check of every quote against the text of the PDF
ft_card_from_ai <- function(data, pages, q, secs = NA_real_) {
  rows <- list(); add <- function(kind, key, value, quote, page) rows[[length(rows) + 1L]] <<- data.frame(row = length(rows) + 1L, col = "study_id", kind = kind, key = key,
    value = as.character(value), page = suppressWarnings(as.integer(page %||% NA)), quote = as.character(quote %||% ""), note = "", status = NA_character_, stringsAsFactors = FALSE)
  card <- list(version = FT_VERSION, probability = NA_integer_, note = as.character(data$note %||% ""), picot = list(), fields = list(), pages = length(pages), secs = secs)
  pr <- suppressWarnings(as.integer(data$probability %||% NA)); if (length(pr) == 1 && !is.na(pr)) card$probability <- as.integer(max(0L, min(100L, pr)))
  qv <- function(k) trimws(as.character(q[[tolower(k)]] %||% ""))
  for (k in names(FT_PICOT)) {
    p <- data$picot[[k]] %||% list(); st <- as.character(p$status %||% "check"); if (!st %in% c("match", "check", "mismatch", "not_set")) st <- "check"
    if (!nzchar(qv(k))) st <- "not_set"
    txt <- as.character(p$text %||% ""); if (identical(st, "not_set")) txt <- ""
    card$picot[[k]] <- list(status = st, conf = suppressWarnings(as.integer(max(0, min(100, as.numeric(p$confidence %||% 0))))), text = txt,
                            page = suppressWarnings(as.integer(p$page %||% NA)), quote = as.character(p$quote %||% ""), checked = "empty")
    if (nzchar(txt) && nzchar(trimws(card$picot[[k]]$quote))) add("picot", k, txt, card$picot[[k]]$quote, card$picot[[k]]$page)
  }
  for (k in names(FT_FIELDS)) {
    f <- data$fields[[k]] %||% list(); v <- trimws(as.character(f$value %||% ""))
    none <- !nzchar(v) || identical(tolower(v), "not reported")
    card$fields[[k]] <- list(value = if (none) "" else v, conf = if (identical(as.character(f$confidence), "high")) "high" else "check", page = suppressWarnings(as.integer(f$page %||% NA)),
                             quote = if (none) "" else as.character(f$quote %||% ""), checked = "empty")
    if (!none && nzchar(trimws(card$fields[[k]]$quote))) add("field", k, v, card$fields[[k]]$quote, card$fields[[k]]$page)
  }
  if (length(rows)) {
    cells <- do.call(rbind, rows); out <- ai_verify(cells[, c("row", "col", "value", "page", "quote", "note", "status")], pages)
    for (i in seq_len(nrow(out))) {
      kind <- cells$kind[i]; key <- cells$key[i]; sl <- if (kind == "picot") "picot" else "fields"
      card[[sl]][[key]]$checked <- out$status[i]
      if (is.finite(out$page[i])) card[[sl]][[key]]$page <- as.integer(out$page[i])
    }
  }
  card
}

# the plain-language line under the percentage, built here so the counts are always right
ft_headline <- function(card) {
  pr <- card$probability; if (is.null(pr) || is.na(pr)) return("No estimate yet. Write your PICOT in Import.")
  st <- vapply(card$picot, `[[`, "", "status"); bad <- names(st)[st %in% c("check", "mismatch")]
  head <- if (pr >= 75) "Probably eligible." else if (pr >= 40) "Not sure. Read it with care." else "Probably not eligible."
  if (!length(bad)) return(head)
  mis <- names(st)[st == "mismatch"]
  paste(head, if (length(mis)) sprintf("The %s does not match.", FT_PICOT_LOW[[mis[1]]]) else sprintf("Check the %s.", FT_PICOT_LOW[[bad[1]]]))
}
ft_match_line <- function(card) {
  st <- vapply(card$picot, `[[`, "", "status"); set <- st[st != "not_set"]
  if (!length(set)) return(card$note %||% "")
  trimws(paste0(sprintf("%d of %d PICOT parts match.", sum(set == "match"), length(set)), if (nzchar(card$note %||% "")) paste0(" ", card$note) else ""))
}

# one report, start to end (runs in the background worker). `job` is a plain list.
ft_run_job <- function(job, transport = ai_http_transport) {
  t0 <- Sys.time()
  chk <- ai_pdf_check(job$path)
  if (!is.null(chk)) return(c(chk, list(called = FALSE, usage = NULL)))
  content <- c(ai_pdf_blocks(job$path), list(ai_text_block(ft_user_text(job$q))))
  r <- ai_call(job$key, job$model, ft_system(), content, ft_schema(), max_tokens = 8000, effort = "medium", transport = transport)
  if (!isTRUE(r$ok)) return(c(r, list(called = !identical(r$error, "no_key"), usage = NULL)))
  pages <- tryCatch(pdftools::pdf_text(job$path), error = function(e) character(0))
  list(ok = TRUE, card = ft_card_from_ai(r$data, pages, job$q, secs = as.numeric(difftime(Sys.time(), t0, units = "secs"))), usage = r$usage, called = TRUE)
}

ft_card_to_json <- function(card) as.character(jsonlite::toJSON(card, auto_unbox = TRUE, na = "null", null = "null", digits = NA))
ft_card_from_json <- function(txt) {
  if (is.null(txt) || !nzchar(txt)) return(NULL)
  x <- tryCatch(jsonlite::fromJSON(txt, simplifyVector = FALSE), error = function(e) NULL)
  if (is.null(x) || !is.list(x) || is.null(x$picot)) return(NULL)
  x
}

# the chip beside a PICOT row or a field: green when the report matches and the quote was found, amber otherwise
ft_chip_style <- function(kind) switch(kind,
  ok = "font-size:13px;font-weight:700;color:#0E7C6B;background:#E1F3EF;border-radius:999px;padding:3px 10px;white-space:nowrap",
  check = "font-size:13px;font-weight:700;color:#7A4F00;background:#FDF1D6;border-radius:999px;padding:3px 10px;white-space:nowrap",
  bad = "font-size:13px;font-weight:700;color:#B01E32;background:#FBE7EA;border-radius:999px;padding:3px 10px;white-space:nowrap",
  none = "font-size:13px;font-weight:700;color:#52606D;background:#E6EBF0;border-radius:999px;padding:3px 10px;white-space:nowrap")

# which report matches a PDF: by DOI in the first pages, then by title, then by the file name (author and year)
ft_match_pdf <- function(path, name, recs) {
  if (!nrow(recs)) return(NA_integer_)
  txt <- tryCatch(paste(utils::head(pdftools::pdf_text(path), 2), collapse = " "), error = function(e) "")
  low <- tolower(txt)
  ok <- which(nzchar(tolower(trimws(recs$doi))) & vapply(tolower(trimws(recs$doi)), function(z) nzchar(z) && grepl(z, low, fixed = TRUE), TRUE))
  if (length(ok) == 1) return(recs$id[ok])
  nt <- ai_norm_text(txt); tt <- ai_norm_text(recs$title)
  tok <- strsplit(nt, " ", fixed = TRUE)[[1]]
  sc <- vapply(tt, function(z) { w <- unique(strsplit(z, " ", fixed = TRUE)[[1]]); w <- w[nchar(w) >= 4]; if (length(w) < 3) 0 else mean(w %in% tok) }, 0)
  hit <- which(sc >= 0.85)
  if (length(hit) > 1) { o <- hit[order(-sc[hit])]; if (sc[o[1]] - sc[o[2]] >= 0.1) hit <- o[1] }
  if (length(hit) == 1) return(recs$id[hit])
  if (length(hit) > 1) ok <- hit
  fn <- ai_norm_text(gsub("[_.-]+", " ", sub("\\.pdf$", "", name, ignore.case = TRUE)))
  yr <- regmatches(fn, regexpr("(19|20)[0-9]{2}", fn))
  au <- tolower(sub("[ ,;].*$", "", trimws(recs$authors)))
  cand <- which(nzchar(au) & vapply(au, function(a) nchar(a) >= 3 && grepl(paste0("\\b", gsub("[^a-z0-9]", "", a)), fn), TRUE) & (length(yr) == 0 | as.character(recs$year) == yr))
  if (length(ok)) cand <- intersect(cand, ok) else cand <- cand
  if (length(cand) == 1) return(recs$id[cand])
  NA_integer_
}

# the details drafted at Full text, written as a study card for Evidence (no outcome results: those come from reading the PDF there)
ft_to_ev_card <- function(cd) {
  none <- function() list(value = "", page = NA_integer_, quote = "", status = "empty")
  mk <- function(v, page, quote, checked) { v <- as.character(v %||% ""); if (!nzchar(trimws(v))) return(none())
    list(value = v, page = suppressWarnings(as.integer(page %||% NA)), quote = as.character(quote %||% ""), status = if (checked %in% c("verified", "not_found", "unverifiable")) checked else "quote_only") }
  pk <- function(k) { p <- cd$picot[[k]]; mk(p$text, p$page, p$quote, p$checked %||% "empty") }
  fk <- function(k) { f <- cd$fields[[k]]; mk(f$value, f$page, f$quote, f$checked %||% "empty") }
  list(version = EV_VERSION, fields = list(design = fk("design"), population = pk("P"), intervention = pk("I"), comparator = pk("C"), n_by_group = fk("participants"),
         followup = fk("follow_up"), primary_outcome = pk("O"), limitations = none(), funding = fk("funding")),
       results = list(), ai = list(why = list(value = ""), strengths = list(value = ""), rob = list(value = "unclear", reason = ""), discussion = list(value = "")), ambiguities = list(), from_fulltext = TRUE)
}

# ---------------------------------------------------------------- the full reading: the decision and, when it goes in, the Evidence analysis
# One button at Full text. The AI reads the whole report against the PICOT (the same card as above) and also suggests where the report
# goes: the meta-analysis, the review only, or out with a reason from the reviewer's list. When it goes in, the same PDF is then read for
# Evidence (outcome results, risk of bias, limitations), so the study card is ready when the study reaches that tab. The reviewer decides.
FT_DECISIONS <- c(meta = "Include in meta-analysis", review = "Include in review only", exclude = "Exclude")
ft_suggest_def <- function(reasons) list(type = "object", additionalProperties = FALSE, required = list("decision", "reason", "why", "page", "quote"),
  properties = list(decision = list(type = "string", enum = list("meta", "review", "exclude")),
                    reason = list(type = "string"), why = list(type = "string"),
                    page = list(anyOf = list(list(type = "integer"), list(type = "null"))), quote = list(type = "string")))
ft_full_schema <- function(reasons) { s <- ft_schema(); s$required <- c(s$required, list("suggest")); s$properties$suggest <- ft_suggest_def(reasons); s }
ft_full_system <- function(reasons) paste0(ft_system(), "\n\n",
  "suggest: where this report should go, for the reviewer to confirm. Read the whole report, the methods and the results tables too. ",
  "decision is meta when the report fits the protocol AND prints, for at least one outcome of the protocol, numbers for the intervention and the comparator groups that a meta-analysis can use ",
  "(events and totals, or mean, SD and n, or an effect with its 95% CI). decision is review when the report fits the protocol but has no such numbers, or reports them in a form that cannot be pooled ",
  "(only medians, only one group, only a figure). decision is exclude when the report does not fit the protocol (population, intervention, comparator, outcomes or design), ",
  "or is not original research, or duplicates another report. ",
  "reason: when decision is exclude, copy the one reason from this list that fits best: ", paste(sprintf("\"%s\"", reasons), collapse = ", "),
  ". If none fits, write a new reason in five words or fewer. When decision is meta or review, reason is \"\". ",
  "why: one or two plain sentences, with page numbers, that say why. page and quote: the page and ONE sentence or table row copied verbatim from the PDF that supports the decision ",
  "(the table row with the numbers for meta, the line that shows the mismatch for exclude).")
ft_full_user_text <- function(q, reasons) paste0(ft_user_text(q), "\nThe reviewer's reasons for excluding: ", paste(reasons, collapse = "; "), ".")

ft_suggest_from_ai <- function(s, pages, reasons) {
  d <- as.character(s$decision %||% ""); if (!d %in% names(FT_DECISIONS)) d <- "review"
  rs <- trimws(as.character(s$reason %||% "")); if (d != "exclude") rs <- ""
  if (d == "exclude" && nzchar(rs)) { m <- reasons[tolower(reasons) == tolower(rs)]; if (length(m)) rs <- m[1] }
  out <- list(decision = d, reason = rs, why = as.character(s$why %||% ""), page = suppressWarnings(as.integer(s$page %||% NA)), quote = as.character(s$quote %||% ""), checked = "empty")
  if (nzchar(trimws(out$quote))) {
    v <- tryCatch(ai_verify(data.frame(row = 1L, col = "study_id", value = d, page = out$page, quote = out$quote, note = "", status = NA_character_, stringsAsFactors = FALSE), pages), error = function(e) NULL)
    if (!is.null(v) && nrow(v)) { out$checked <- v$status[1]; if (is.finite(v$page[1])) out$page <- as.integer(v$page[1]) }
  }
  out
}

ft_full_job <- function(job, transport = ai_http_transport) {
  t0 <- Sys.time()
  chk <- ai_pdf_check(job$path)
  if (!is.null(chk)) return(c(chk, list(called = FALSE, usage = NULL)))
  reasons <- as.character(unlist(job$reasons)); if (!length(reasons)) reasons <- "Wrong population"
  content <- c(ai_pdf_blocks(job$path), list(ai_text_block(ft_full_user_text(job$q, reasons))))
  r <- ai_call(job$key, job$model, ft_full_system(reasons), content, ft_full_schema(reasons), max_tokens = 9000, effort = "medium", transport = transport)
  if (!isTRUE(r$ok)) return(c(r, list(called = !identical(r$error, "no_key"), usage = NULL)))
  pages <- tryCatch(pdftools::pdf_text(job$path), error = function(e) character(0))
  card <- ft_card_from_ai(r$data, pages, job$q, secs = as.numeric(difftime(Sys.time(), t0, units = "secs")))
  card$suggest <- ft_suggest_from_ai(r$data$suggest %||% list(), pages, reasons); card$full <- TRUE
  out <- list(ok = TRUE, card = card, usage = r$usage, called = TRUE)
  # it goes in: read the same PDF for Evidence now
  if (card$suggest$decision %in% c("meta", "review") && is.list(job$ev)) {
    ej <- c(job$ev, list(path = job$path, key = job$key, model = job$model))
    out$ev <- tryCatch(ev_run_job(ej, transport = transport), error = function(e) list(ok = FALSE, message = conditionMessage(e), called = FALSE))
  }
  out
}
