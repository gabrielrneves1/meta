# Risk of bias with the AI, by the rules of the tool: the AI answers each signalling question of RoB 2 or ROBINS-I (V2) from the
# article, with the reason, the page and a quote. The domain and overall judgements are then worked out by the app with the official
# algorithms (rb_helpers.R), from those answers, exactly as for a person's answers. The reviewer sees each suggestion and decides.
# Plain functions only, so the background worker can load this file on its own.

RB_AI_CODES <- c("Y", "PY", "PN", "N", "NI", "WN", "SN", "SY", "WY", "NA")

rb_ai_schema <- function(qids) {
  item <- list(type = "object", additionalProperties = FALSE, required = list("q", "answer", "reason", "page", "quote"),
    properties = list(q = list(type = "string", enum = as.list(qids)), answer = list(type = "string", enum = as.list(RB_AI_CODES)),
                      reason = list(type = "string"), page = list(anyOf = list(list(type = "integer"), list(type = "null"))), quote = list(type = "string")))
  list(type = "object", additionalProperties = FALSE, required = list("answers"), properties = list(answers = list(type = "array", items = item)))
}

rb_ai_system <- function(tool) {
  name <- if (identical(tool, "robins2")) "ROBINS-I version 2 (risk of bias in non-randomized studies of interventions)" else "RoB 2 (the Cochrane risk-of-bias tool for randomized trials)"
  paste0(
    "You are an experienced systematic reviewer assessing the risk of bias of ONE result of ONE study with ", name, ". ",
    "Follow the official guidance document of the tool: answer each signalling question with one of the responses allowed for it, exactly as the guidance defines them. ",
    "Y and N when the article states it; PY and PN when the article supports it but does not state it, or a judgment is needed; NI only when the article gives no information to answer. ",
    if (identical(tool, "robins2")) "For ROBINS-I the strong and weak responses (SN, WN, SY, WY) follow the guidance: strong when the problem is likely to be important, weak when it is likely to be small. " else "",
    "Answer every question listed, in order, even those that the algorithm may later skip: the app works out which ones count. ",
    "Assess the result the reviewer names (the outcome and the comparison), not the study in general. Judge what the article reports; do not assume good practice that is not described. ",
    "reason: one or two plain sentences that say what the article reports and why that leads to the answer, with the page (for example \"Sealed opaque envelopes prepared by a statistician, p. 3\"). ",
    "page: the PDF page (the first page of the file is 1). quote: ONE sentence or table row copied verbatim, character for character, from the article that supports the answer; \"\" when the answer is NI. ",
    "Never invent a method, a number or a quote. All text in English. Return only JSON that follows the schema.")
}

rb_ai_user_text <- function(job) {
  qs <- vapply(job$questions, function(q) sprintf("[%s] %s %s (allowed: %s)", q$domain, q$id, q$text, paste(q$allowed, collapse = ", ")), "")
  paste0(if (nzchar(job$topic %||% "")) paste0("The review (its question and PICOT):\n", job$topic, "\n\n") else "",
         "Result being assessed: ", if (nzchar(job$result %||% "")) job$result else "the main result of the comparison in this review", "\n",
         if (nzchar(job$variant %||% "")) paste0("Version: ", job$variant, "\n") else "",
         if (nzchar(job$target %||% "")) paste0("Target trial: ", job$target, "\n") else "",
         "\nSignalling questions:\n", paste(qs, collapse = "\n"), "\n\nAnswer them for the attached article and return the JSON.")
}

# one study, start to end (background worker). job: path, tool, questions (id, domain, text, allowed), result, variant, target, topic, key, model
rb_ai_job <- function(job, transport = ai_http_transport) {
  chk <- ai_pdf_check(job$path)
  if (!is.null(chk)) return(c(chk, list(called = FALSE, usage = NULL)))
  qids <- vapply(job$questions, `[[`, "", "id")
  content <- c(ai_pdf_blocks(job$path), list(ai_text_block(rb_ai_user_text(job))))
  r <- ai_call(job$key, job$model, rb_ai_system(job$tool), content, rb_ai_schema(qids), max_tokens = 8000, effort = "medium", transport = transport)
  if (!isTRUE(r$ok)) return(c(r, list(called = !identical(r$error, "no_key"), usage = NULL)))
  pages <- tryCatch(pdftools::pdf_text(job$path), error = function(e) character(0))
  allowed <- stats::setNames(lapply(job$questions, `[[`, "allowed"), qids)
  out <- list()
  for (it in r$data$answers %||% list()) {
    q <- as.character(it$q %||% ""); if (!q %in% qids || !is.null(out[[q]])) next
    a <- as.character(it$answer %||% "NI"); ok <- unlist(allowed[[q]])
    # an answer from the wrong scale is moved to the nearest allowed one
    if (!a %in% ok) a <- switch(a, WN = if ("PN" %in% ok) "PN" else "NI", SN = if ("N" %in% ok) "N" else "NI", SY = if ("Y" %in% ok) "Y" else "NI", WY = if ("PY" %in% ok) "PY" else "NI",
                               PN = if ("WN" %in% ok) "WN" else "NI", N = if ("SN" %in% ok) "SN" else "NI", NI = if ("NI" %in% ok) "NI" else ok[length(ok)], if ("NI" %in% ok) "NI" else ok[1])
    x <- list(q = q, a = a, why = trimws(as.character(it$reason %||% "")), page = suppressWarnings(as.integer(it$page %||% NA)), quote = as.character(it$quote %||% ""), checked = "empty")
    if (nzchar(trimws(x$quote))) {
      v <- tryCatch(ai_verify(data.frame(row = 1L, col = "study_id", value = a, page = x$page, quote = x$quote, note = "", status = NA_character_, stringsAsFactors = FALSE), pages), error = function(e) NULL)
      if (!is.null(v) && nrow(v)) { x$checked <- v$status[1]; if (is.finite(v$page[1])) x$page <- as.integer(v$page[1]) }
    }
    out[[q]] <- x
  }
  list(ok = TRUE, answers = out, usage = r$usage, called = TRUE)
}
