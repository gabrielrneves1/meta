# Claude API client for the optional AI features. Plain functions, no Shiny.
#
# Every request asks for JSON that follows a schema (structured outputs), so the app never
# has to interpret free text, and nothing the model returns is ever run as code.
# The transport is a plain function (body, key) -> list(status, body_text); the tests pass a
# fake one, so they need no network and no key.

AI_URL <- "https://api.anthropic.com/v1/messages"
AI_MODELS <- c("Claude Opus 5.5 (most accurate)" = "claude-opus-5-5",
               "Claude Sonnet 5.5 (cheaper)" = "claude-sonnet-5-5")
# US dollars per million tokens (input, output); shown as an estimate
AI_PRICES <- list("claude-opus-5-5" = c(4, 20), "claude-sonnet-5-5" = c(2, 10))
AI_PKGS <- c("httr2", "jsonlite", "mirai", "promises", "pdftools")
# the API takes requests up to 32 MB and base64 makes the PDF a third larger
AI_MAX_PDF_BYTES <- 24 * 1024^2
AI_MAX_PDF_PAGES <- 600
AI_MAX_IMG_PAGES <- 100

ai_available <- function() AI_PKGS[!vapply(AI_PKGS, requireNamespace, logical(1), quietly = TRUE)]

ai_text_block <- function(txt) list(type = "text", text = as.character(txt))

ai_pdf_block <- function(path) {
  bytes <- readBin(path, "raw", file.size(path))
  list(type = "document", source = list(type = "base64", media_type = "application/pdf",
                                        data = gsub("[\r\n]", "", jsonlite::base64_enc(bytes))))
}

# A PDF over the size the AI accepts (often a 7-page article with huge images) is still read: its text goes instead, page by page,
# and a scanned PDF with no text goes as light page images. The quotes are still checked against the original file.
ai_pdf_blocks <- function(path) {
  if (file.size(path) <= AI_MAX_PDF_BYTES) return(list(ai_pdf_block(path)))
  txt <- tryCatch(pdftools::pdf_text(path), error = function(e) character(0))
  if (sum(nchar(trimws(txt))) >= 1000)
    return(list(ai_text_block(paste0("The PDF was too large to attach, so its text follows, page by page (page 1 is the first page of the file). ",
      "Tables may have lost their layout: read the numbers with care.\n\n", paste(sprintf("--- Page %d ---\n%s", seq_along(txt), txt), collapse = "\n\n")))))
  n <- tryCatch(pdftools::pdf_info(path)$pages, error = function(e) 0L); n <- min(n, AI_MAX_IMG_PAGES)
  for (dpi in c(110, 80, 60)) {
    blocks <- lapply(seq_len(n), function(i) { f <- tempfile(fileext = ".jpg"); on.exit(unlink(f))
      img <- pdftools::pdf_render_page(path, page = i, dpi = dpi, numeric = TRUE); jpeg::writeJPEG(img, f, quality = 0.7)
      list(type = "image", source = list(type = "base64", media_type = "image/jpeg", data = gsub("[\r\n]", "", jsonlite::base64_enc(readBin(f, "raw", file.size(f)))))) })
    if (sum(vapply(blocks, function(b) nchar(b$source$data), 0)) < AI_MAX_PDF_BYTES) return(c(list(ai_text_block("The PDF was too large to attach, so its pages follow as images (page 1 first).")), blocks))
  }
  list(ai_pdf_block(path))
}

ai_body <- function(model, system, content, schema, max_tokens = 16000, effort = "high") {
  list(model = model, max_tokens = max_tokens, system = system,
       messages = list(list(role = "user", content = content)),
       output_config = list(effort = effort, format = list(type = "json_schema", schema = schema)),
       # on a policy decline the API re-runs the request on a fallback model inside the same call
       fallbacks = "default")
}

ai_http_transport <- function(body, key) {
  json <- jsonlite::toJSON(body, auto_unbox = TRUE, null = "null", digits = NA)
  req <- httr2::request(AI_URL) |>
    httr2::req_headers(`x-api-key` = key, `anthropic-version` = "2023-06-01",
                       `anthropic-beta` = "server-side-fallback-2026-07-01", .redact = "x-api-key") |>
    httr2::req_body_raw(json, type = "application/json") |>
    httr2::req_timeout(300) |>
    httr2::req_retry(max_tries = 3, retry_on_failure = TRUE,
                     is_transient = function(resp) httr2::resp_status(resp) %in% c(429, 500, 502, 503, 504, 529)) |>
    httr2::req_error(is_error = function(resp) FALSE)
  resp <- tryCatch(httr2::req_perform(req), error = function(e) e)
  # no answer at all: status 0, and whether the wait ran out (httr2 wraps the curl error as `parent`)
  if (inherits(resp, "error")) {
    timeout <- inherits(resp, "curl_error_operation_timedout") || inherits(resp$parent, "curl_error_operation_timedout")
    return(list(status = 0L, body_text = "", error = if (timeout) "timeout" else "network"))
  }
  list(status = httr2::resp_status(resp),
       body_text = if (httr2::resp_has_body(resp)) httr2::resp_body_string(resp) else "")
}

ai_redact <- function(txt, key = "") {
  txt <- as.character(txt)
  if (length(key) == 1 && !is.na(key) && nzchar(key)) txt <- gsub(key, "[key hidden]", txt, fixed = TRUE)
  gsub("sk-ant-[A-Za-z0-9_-]+", "[key hidden]", txt, perl = TRUE)
}

AI_ERRORS <- c(
  no_key = "No API key: add your Anthropic key in the AI panel.",
  bad_key = "The API key was refused. Check it in the AI panel.",
  rate_limited = "Too many requests to the AI service. Wait a minute and try again.",
  overloaded = "The AI service is busy or unavailable. Try again in a few minutes.",
  too_large = "This PDF is too large for the AI (more than 24 MB or 600 pages). Split it or send only the relevant pages.",
  bad_pdf = "This file could not be read as a PDF.",
  bad_request = "The AI service rejected the request.",
  refusal = "The AI declined to process this document.",
  truncated = "The AI answer was cut off before the end, so it was not used. Try again, or send fewer pages.",
  bad_json = "The AI answer could not be read, so it was not used. Try again.",
  network = "Could not reach the AI service. Check the internet connection.",
  timeout = "The AI service took too long to answer (more than 5 minutes). Try again, or send fewer pages.",
  limit_reached = "The AI limit for this session was reached.")

ai_fail <- function(code, detail = "", key = "") {
  msg <- AI_ERRORS[[code]]
  if (nzchar(detail)) msg <- paste(msg, ai_redact(detail, key))
  list(ok = FALSE, error = code, message = msg)
}

ai_parse <- function(resp, key = "") {
  st <- as.integer(resp$status)
  if (st != 200L) {
    api_msg <- tryCatch(jsonlite::fromJSON(resp$body_text)$error$message, error = function(e) NULL)
    code <- if (st == 0L) (if (identical(resp$error, "timeout")) "timeout" else "network") else if (st %in% c(401L, 403L)) "bad_key" else if (st == 429L) "rate_limited"
            else if (st == 413L) "too_large" else if (st >= 500L) "overloaded" else "bad_request"
    return(ai_fail(code, if (code == "bad_request" && is.character(api_msg)) api_msg[1] else "", key))
  }
  m <- tryCatch(jsonlite::fromJSON(resp$body_text, simplifyVector = FALSE), error = function(e) NULL)
  if (is.null(m)) return(ai_fail("bad_json"))
  # stop_reason first: a refused or truncated answer may not follow the schema
  if (identical(m$stop_reason, "refusal")) return(ai_fail("refusal"))
  if (identical(m$stop_reason, "max_tokens")) return(ai_fail("truncated"))
  txt <- NULL
  for (b in m$content) if (identical(b$type, "text")) { txt <- b$text; break }
  data <- if (is.null(txt)) NULL else tryCatch(jsonlite::fromJSON(txt, simplifyVector = FALSE), error = function(e) NULL)
  if (is.null(data)) return(ai_fail("bad_json"))
  list(ok = TRUE, data = data,
       usage = list(input_tokens = m$usage$input_tokens %||% 0, output_tokens = m$usage$output_tokens %||% 0),
       model = m$model %||% "")
}

ai_call <- function(key, model, system, content, schema, max_tokens = 16000, effort = "high", transport = ai_http_transport) {
  if (length(key) != 1 || is.na(key) || !nzchar(key)) return(ai_fail("no_key"))
  resp <- tryCatch(transport(ai_body(model, system, content, schema, max_tokens, effort), key),
                   error = function(e) list(status = 0L, body_text = ""))
  ai_parse(resp, key)
}

# NULL when the PDF can be sent, otherwise the error to show
ai_pdf_check <- function(path) {
  pages <- tryCatch(pdftools::pdf_info(path)$pages, error = function(e) NA)
  if (is.na(pages)) return(ai_fail("bad_pdf"))
  if (pages > AI_MAX_PDF_PAGES) return(ai_fail("too_large"))
  # a file over the size limit goes as its text (or as page images when it is a scan, up to 100 pages)
  if (file.size(path) > AI_MAX_PDF_BYTES && pages > AI_MAX_IMG_PAGES && sum(nchar(trimws(tryCatch(pdftools::pdf_text(path), error = function(e) "")))) < 1000) return(ai_fail("too_large"))
  NULL
}

ai_cost <- function(usage, model) {
  p <- AI_PRICES[[model]] %||% AI_PRICES[["claude-opus-5-5"]]
  (usage$input_tokens * p[1] + usage$output_tokens * p[2]) / 1e6
}

# ---------------------------------------------------------------- equivalent terms of the PICOT (the reviewer confirms each one)
# Kept in the question as syn_p, syn_i, syn_c, syn_o, syn_t ("|" between terms). Every AI reading is told them, and the highlights use them.
PICOT_KEYS <- c(p = "Population", i = "Intervention", c = "Comparator", o = "Outcome", t = "Time or design")
q_syn <- function(q, k) { v <- as.character(q[[paste0("syn_", k)]] %||% ""); if (!length(v) || is.na(v[1])) return(character()); s <- trimws(strsplit(v[1], "|", fixed = TRUE)[[1]]); unique(s[nzchar(s)]) }
q_syn_line <- function(q, k) { s <- q_syn(q, k); if (length(s)) paste0(" | also written as: ", paste(s, collapse = "; ")) else "" }
q_syn_note <- function() "Terms listed as \"also written as\" are the reviewer's own synonyms for that part: a report that uses one of them matches that part as much as one that uses the main words. "

SYN_KINDS <- c(synonym = "synonym", abbreviation = "abbreviation", technique = "technique", related = "related", mesh = "MeSH")
syn_schema <- function() {
  item <- list(type = "object", additionalProperties = FALSE, required = list("term", "kind", "why"),
    properties = list(term = list(type = "string"), kind = list(type = "string", enum = list("synonym", "abbreviation", "technique", "related")), why = list(type = "string")))
  arr <- list(type = "array", items = item)
  list(type = "object", additionalProperties = FALSE, required = as.list(names(PICOT_KEYS)), properties = stats::setNames(rep(list(arr), length(PICOT_KEYS)), names(PICOT_KEYS)))
}
syn_system <- function() paste0(
  "You help a reviewer of a systematic review list the other ways authors write each part of the review question (PICOT), so that titles, abstracts and articles that use a different name ",
  "for the same thing are still recognized. For each part give up to 20 terms: synonyms, abbreviations and their long forms, British and American spellings, hyphenated and unhyphenated forms, older or regional names, ",
  "MeSH or Emtree headings, and the names of the procedures, set-ups or strategies by which the SAME intervention or comparator is delivered ",
  "(for example the cannulation or perfusion strategies that achieve it, or the operations that define the population). ",
  "Most important: the reviewer's own records (titles and abstracts from their search) are given. Read them and list every phrase they use for each part, even when it is uncommon, ",
  "long or written in a different way; a phrase seen in the records is worth more than a textbook synonym. ",
  "Think as an expert in the field who knows its literature: include the names other centers, countries and eras use for the same strategy, eponyms, and the technique-based names that describe how it is done. ",
  "For each term give kind: synonym (same thing, other words), abbreviation, technique (a named way of delivering the same intervention or comparator) or related (close, used by some authors for the same idea, but the reviewer should judge). ",
  "why: one short sentence, specific and factual, saying how the term relates to the reviewer's wording (for example \"Achieves whole-body perfusion by a second arterial line in the descending aorta\"). ",
  "Never add a broader or narrower concept, a different technique, a comparator under the intervention, or an outcome the reviewer did not ask for: a term that would change who or what is included is wrong. ",
  "Do not repeat words the reviewer already wrote. Use the search strings, when given, as a source: they show the words the reviewer searched with. ",
  "Leave a part empty when the reviewer left it empty or when you are not sure. All terms in English, lower case except abbreviations. Return only JSON that follows the schema.")
syn_user_text <- function(q, searches = character(), records = character()) paste0(
  "Review question (PICOT):\n", paste(sprintf("%s (%s): %s", PICOT_KEYS, names(PICOT_KEYS), vapply(names(PICOT_KEYS), function(k) { v <- trimws(as.character(q[[k]] %||% "")); if (nzchar(v)) v else "(empty)" }, "")), collapse = "\n"),
  vapply(names(PICOT_KEYS), function(k) { s <- q_syn(q, k); if (length(s)) sprintf("\nAlready listed for %s: %s", PICOT_KEYS[[k]], paste(s, collapse = "; ")) else "" }, "") |> paste(collapse = ""),
  if (length(searches)) paste0("\n\nThe reviewer's search strings:\n", paste(searches, collapse = "\n")) else "",
  if (length(records)) paste0("\n\nThe reviewer's records (the ones they kept first, then other titles):\n", paste(records, collapse = "\n")) else "", "\n\nReturn the JSON.")
# NCBI E-utilities (public, no key): the entry terms of the MeSH heading that matches a phrase, and the number of PubMed articles that use a phrase
syn_ncbi <- function(path, query) { u <- paste0("https://eutils.ncbi.nlm.nih.gov/entrez/eutils/", path, "?", query, "&retmode=json&tool=ponderis")
  Sys.sleep(0.34); tryCatch(jsonlite::fromJSON(httr2::req_perform(httr2::req_timeout(httr2::request(u), 20)) |> httr2::resp_body_string(), simplifyVector = FALSE), error = function(e) NULL) }
syn_pubmed_count <- function(term) { r <- syn_ncbi("esearch.fcgi", paste0("db=pubmed&rettype=count&term=", utils::URLencode(sprintf("\"%s\"[tiab]", term), reserved = TRUE)))
  v <- suppressWarnings(as.integer(r$esearchresult$count %||% NA)); if (length(v) != 1) NA_integer_ else v }
syn_mesh_terms <- function(phrase) {
  r <- syn_ncbi("esearch.fcgi", paste0("db=mesh&term=", utils::URLencode(phrase, reserved = TRUE))); ids <- utils::head(unlist(r$esearchresult$idlist), 1)
  if (!length(ids)) return(NULL)
  s <- syn_ncbi("esummary.fcgi", paste0("db=mesh&id=", ids[1])); x <- s$result[[ids[1]]]; if (is.null(x)) return(NULL)
  list(heading = as.character(unlist(x$ds_meshterms))[1], terms = unique(as.character(unlist(x$ds_meshterms)))) }
syn_main_phrases <- function(v) { v <- gsub("\\([^)]*\\)", " ", as.character(v %||% "")); p <- trimws(unlist(strsplit(v, "[,;\n]| and | or ")))
  p <- gsub("\\s+", " ", gsub("[^A-Za-z0-9 -]", " ", p)); utils::head(unique(p[nchar(p) >= 4]), 4) }

syn_run_job <- function(job, transport = ai_http_transport) {
  r <- ai_call(job$key, job$model, syn_system(), list(ai_text_block(syn_user_text(job$q, job$searches, job$records %||% character()))), syn_schema(), max_tokens = 6000, effort = "medium", transport = transport)
  if (!isTRUE(r$ok)) return(c(r, list(called = !identical(r$error, "no_key"), usage = NULL)))
  nk <- function(x) gsub("[^a-z0-9]", "", tolower(x)); cnt <- 0L; check <- !isFALSE(job$check)
  out <- lapply(stats::setNames(names(PICOT_KEYS), names(PICOT_KEYS)), function(k) {
    main <- tolower(as.character(job$q[[k]] %||% "")); have <- nk(c(q_syn(job$q, k), unlist(strsplit(as.character(job$q[[paste0("no_", k)]] %||% ""), "|", fixed = TRUE))))
    items <- lapply(r$data[[k]] %||% list(), function(it) list(term = trimws(as.character(it$term %||% "")), kind = as.character(it$kind %||% "synonym"), why = trimws(as.character(it$why %||% ""))))
    # MeSH: the official entry terms of the heading that matches what the reviewer wrote
    if (check && nzchar(main)) for (ph in syn_main_phrases(job$q[[k]])) { m <- syn_mesh_terms(ph); if (is.null(m)) next
      for (t in m$terms) items[[length(items) + 1]] <- list(term = tolower(t), kind = "mesh", why = sprintf("Entry term of the MeSH heading \"%s\" (NLM)", m$heading)) }
    items <- Filter(function(it) nzchar(it$term) && nchar(it$term) <= 80 && !(nk(it$term) %in% have) && !grepl(tolower(it$term), main, fixed = TRUE), items)
    items <- items[!duplicated(vapply(items, function(it) nk(it$term), ""))]
    items <- utils::head(items, 25)
    # PubMed: how many articles use the phrase in their title or abstract (a name nobody uses is a doubtful suggestion)
    lapply(items, function(it) { pm <- NA_integer_; if (check && cnt < 90L) { cnt <<- cnt + 1L; pm <- syn_pubmed_count(it$term) }; c(it, list(pm = pm)) })
  })
  list(ok = TRUE, terms = out, usage = r$usage, called = TRUE)
}
