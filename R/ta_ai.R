# Title & abstract: study type (found locally, always on) and the AI triage of every abstract against the review question (PICOT).
# The AI estimates, the reviewer decides. Everything here is plain functions so a background worker can load this file on its own.

TA_PICOT <- c(p = "Population", i = "Intervention", c = "Comparator", o = "Outcome", t = "Time or design")

# id, label, words to look for (title first, then abstract), colours (background, text), usually left out of a review
TA_TYPES <- list(
  meta_analysis     = list("Meta-analysis",      "meta-analy|meta analy|metaanaly|pooled analysis|network meta", c("#E5DAF7", "#3F2478"), FALSE),
  systematic_review = list("Systematic review",  "systematic review|scoping review|umbrella review|systematic literature review", c("#E5DAF7", "#3F2478"), FALSE),
  narrative_review  = list("Review",             "\\breview\\b|literature review|state of the art|overview of|\\bupdate on\\b|current concepts", c("#E5DAF7", "#3F2478"), TRUE),
  case_report       = list("Case report",        "case report|we report a|we report the case|we present a case|we describe a case|a case of\\b|report of a case", c("#FBE7EA", "#7A1626"), TRUE),
  case_series       = list("Case series",        "case series", c("#FDF1D6", "#7A4F00"), FALSE),
  rct               = list("Randomized trial",   "(?<!non-)(?<!non )(?<!quasi-)randomi[sz]ed,? (?:[a-z-]+ ){0,4}trial|randomly (?:assigned|allocated)|\\brct\\b", c("#CDEDE6", "#0B4F44"), FALSE),
  case_control      = list("Case-control",       "case-control|case control", c("#DCE3EB", "#26384A"), FALSE),
  cohort            = list("Cohort",             "cohort", c("#DCE3EB", "#26384A"), FALSE),
  cross_sectional   = list("Cross-sectional",    "cross-sectional|cross sectional", c("#DCE3EB", "#26384A"), FALSE),
  editorial_letter  = list("Editorial or letter", "editorial|letter to the editor|commentary|\\berratum\\b|corrigendum|reply to|comment on|in memoriam|\\bviewpoint\\b", c("#FBE7EA", "#7A1626"), TRUE),
  conference_abstract = list("Conference abstract", "conference|congress|annual meeting|poster presentation|meeting abstract|symposium", c("#FBE7EA", "#7A1626"), TRUE),
  protocol          = list("Protocol",           "study protocol|trial protocol|protocol for|rationale and design|design and rationale", c("#FDF1D6", "#7A4F00"), TRUE),
  animal_lab        = list("Animal or lab",      "\\bmice\\b|\\bmouse\\b|\\brats?\\b|\\brabbits?\\b|porcine|\\bswine\\b|\\bpigs?\\b|canine|ovine|\\bin vitro\\b|animal model|\\bex vivo\\b", c("#FBE7EA", "#7A1626"), TRUE),
  guideline         = list("Guideline",          "guideline|consensus statement|expert consensus|position statement", c("#FDF1D6", "#7A4F00"), TRUE),
  other             = list("Other",              "", c("#EEF1F5", "#33424F"), FALSE),
  unclear           = list("Not stated",         "", c("#EEF1F5", "#33424F"), FALSE))
TA_TYPE_IDS <- names(TA_TYPES)
TA_TYPE_LABEL <- vapply(TA_TYPES, `[[`, "", 1)
# in the order they are tried: the strongest design words first
TA_TYPE_ORDER <- c("meta_analysis", "systematic_review", "case_report", "case_series", "rct", "case_control", "editorial_letter", "protocol", "conference_abstract",
                   "animal_lab", "guideline", "narrative_review", "cross_sectional", "cohort")

# In the abstract only sentences that state the design of THIS study count (a word such as "randomized" alone is not enough:
# the abstract may compare with randomized trials, or be a post hoc or registry analysis).
TA_ABS_DESIGN <- list(
  meta_analysis     = "(?:this|we performed a|we conducted a|a) (?:systematic review and )?meta-?analys[ie]s",
  systematic_review = "(?:this|we performed a|we conducted a) systematic review",
  case_report       = "we (?:report|present|describe) (?:a|the) (?:rare )?case|case report",
  case_series       = "case series",
  rct               = "(?:were|was) randomly (?:assigned|allocated)|(?:were|was) randomi[sz]ed (?:to|in a|1:1|2:1)|(?:in )?(?:this|a|the present) (?:multicent(?:er|re),? |double-blind,? |open-label,? |single-cent(?:er|re),? |pilot,? |prospective,? )*randomi[sz]ed,? (?:[a-z-]+ ){0,3}trial",
  case_control      = "case-control study|case control study",
  cohort            = "(?:retrospective|prospective|population-based|multicent(?:er|re)|observational) (?:[a-z-]+ ){0,2}cohort|cohort study",
  cross_sectional   = "cross-sectional (?:study|survey|analysis)",
  animal_lab        = "\\b(?:mice|rats|rabbits|pigs|swine|dogs)\\b were|\\bin vitro\\b study|animal model")

# the study type of one record from its words, before the AI has read it: list(type, phrase). It says a type only when the
# words are explicit (in the title, or a design sentence in the abstract); otherwise nothing.
ta_local_type <- function(title, abstract) {
  title <- tolower(as.character(title %||% "")); abstract <- tolower(as.character(abstract %||% ""))
  hit <- function(txt, pat) { m <- regexpr(paste0("(?:", pat, ")[a-z]*"), txt, perl = TRUE); if (m[1] > 0) regmatches(txt, m) else NULL }
  # a post hoc, secondary or pooled analysis of a trial is not the trial itself: the words alone cannot say its design
  derived <- function(txt) grepl("post[- ]hoc|secondary analys|sub-?stud|ancillary|pooled analys|exploratory analys|individual patient data|participant-level", txt, perl = TRUE)
  for (id in TA_TYPE_ORDER) { z <- hit(title, TA_TYPES[[id]][[2]]); if (!is.null(z)) { if (id == "rct" && derived(title)) return(list(type = "unclear", phrase = character())); return(list(type = id, phrase = z)) } }
  for (id in intersect(TA_TYPE_ORDER, names(TA_ABS_DESIGN))) { z <- hit(abstract, TA_ABS_DESIGN[[id]]); if (!is.null(z)) { if (id == "rct" && derived(paste(title, abstract))) return(list(type = "unclear", phrase = character())); return(list(type = id, phrase = z)) } }
  list(type = "unclear", phrase = character())
}

# is this type one the reviewer wrote under "Leave out"? (for example "case report" or "review")
ta_type_is_out <- function(type, phrase = character(), leave_out = "") {
  w <- tolower(trimws(unlist(strsplit(as.character(leave_out %||% ""), "[,;\n]")))); w <- w[nzchar(w)]
  if (!length(w) || type %in% c("other", "unclear")) return(FALSE)
  lab <- tolower(TA_TYPE_LABEL[[type]]); id <- gsub("_", " ", type)
  any(vapply(w, function(z) grepl(z, lab, fixed = TRUE) || grepl(z, id, fixed = TRUE) || (length(phrase) && any(grepl(z, phrase, fixed = TRUE))) || grepl(lab, z, fixed = TRUE), TRUE))
}

ta_chip_style <- function(type, out = FALSE) {
  col <- TA_TYPES[[type]][[3]]
  if (out) sprintf("display:inline-flex;align-items:center;gap:4px;font-size:12px;font-weight:700;color:#fff;background:#B01E32;border-radius:999px;padding:2px 9px;white-space:nowrap")
  else sprintf("display:inline-flex;align-items:center;gap:4px;font-size:12px;font-weight:700;color:%s;background:%s;border-radius:999px;padding:2px 9px;white-space:nowrap", col[2], col[1])
}

# ---- the AI triage
TA_BATCH <- 8L
TA_MODEL <- "claude-sonnet-5-5"   # the screening of titles and abstracts uses the cheaper model (half the price); full texts, Evidence and risk of bias keep the model chosen in the AI panel
TA_ABS_CHARS <- 2200L

ta_schema <- function() {
  part <- list(type = "object", additionalProperties = FALSE, required = list("status", "note", "quote"),
    properties = list(status = list(type = "string", enum = list("match", "partial", "no", "not_reported", "not_set")), note = list(type = "string"), quote = list(type = "string")))
  item <- list(type = "object", additionalProperties = FALSE, required = list("id", "probability", "study_type", "type_sure", "summary", "picot"),
    properties = list(id = list(type = "integer"), probability = list(anyOf = list(list(type = "integer"), list(type = "null"))),
                      study_type = list(type = "string", enum = as.list(TA_TYPE_IDS)), type_sure = list(type = "boolean"), summary = list(type = "string"),
                      picot = list(type = "object", additionalProperties = FALSE, required = as.list(names(TA_PICOT)), properties = stats::setNames(rep(list(list(`$ref` = "#/$defs/part")), length(TA_PICOT)), names(TA_PICOT)))))
  list(type = "object", additionalProperties = FALSE, required = list("results"),
       properties = list(results = list(type = "array", items = item)), `$defs` = list(part = part))
}

ta_system <- function() paste0(
  "You help a reviewer screen titles and abstracts for a systematic review. For every record you read the title and abstract against the protocol the reviewer wrote (PICOT) ",
  "and tell the reviewer how well it fits. All text is in English. You estimate, the reviewer decides: never claim certainty.\n\n",
  "For each record return an item with the same id you were given. ",
  "probability: an integer from 0 to 100, your estimate of the chance the record should go on to full-text reading (it meets the protocol). Be calibrated: 90 or more only when every part clearly fits, and low when the record is a type the reviewer wants left out. ",
  "If the reviewer left every PICOT part empty, set probability to null. ",
  "study_type: the design of THIS record, one of: ", paste(sprintf("%s (%s)", TA_TYPE_IDS, TA_TYPE_LABEL), collapse = ", "), ". ",
  "Use meta_analysis, systematic_review or narrative_review only when the record itself is that kind of paper, not when it cites one. Use unclear if the title and abstract do not say. ",
  "Be strict with the design: rct only when THIS study allocated its own participants at random (for example \"patients were randomly assigned\", \"in this randomized trial\"). ",
  "The word randomized alone is not enough: an abstract that compares with randomized trials, cites them, analyses a registry, or is a post hoc, secondary or pooled analysis of a trial is not itself an rct ",
  "(a post hoc or substudy of one trial is other unless it clearly keeps the randomized comparison). Observational studies are cohort, case_control or cross_sectional only when the abstract describes that design. ",
  "type_sure: true only when the title or abstract states the design explicitly and you have no real doubt; otherwise false. When type_sure is false the reviewer sees no study type, so never guess. ",
  q_syn_note(),
  "picot: for each of p, i, c, o, t give status and note. status is match (the abstract fits the protocol for that part), partial (partly fits, or only a subgroup fits), no (clearly does not fit), ",
  "not_reported (the abstract says nothing about this part) or not_set (the reviewer left that part empty). ",
  "note is a few plain words saying what the abstract has for that part, for example \"adults with CTO\" or \"children only\"; use \"\" for not_set. ",
  "quote is the shortest phrase (at most 12 words) copied verbatim, character for character, from the title or abstract, that shows what the record has for that part, so the reviewer can see it highlighted; use \"\" if nothing in the text shows it. Never invent or reword a quote. ",
  "summary: one short plain sentence about the main doubt or why it fits (for example \"Case report of one patient, not a cohort\"). ",
  "If a record has no abstract, judge the title alone and say so in the summary. Return only JSON that follows the schema.")

ta_user_text <- function(q, recs) {
  g <- function(k) trimws(as.character(q[[k]] %||% ""))
  items <- vapply(seq_len(nrow(recs)), function(i) {
    ab <- trimws(as.character(recs$abstract[i])); if (nchar(ab) > TA_ABS_CHARS) ab <- paste0(substr(ab, 1, TA_ABS_CHARS), " ...")
    sprintf("[id=%d]\nTitle: %s\nAbstract: %s", as.integer(recs$id[i]), trimws(as.character(recs$title[i])), if (nzchar(ab)) ab else "(no abstract)")
  }, "")
  paste0("Protocol (the review question written by the reviewer). Empty means the reviewer wrote nothing for that part.\n",
         paste(sprintf("%s (%s): %s", TA_PICOT, names(TA_PICOT), vapply(names(TA_PICOT), function(k) { v <- g(k); if (nzchar(v)) paste0(v, q_syn_line(q, k)) else "(empty)" }, "")), collapse = "\n"),
         if (nzchar(g("x"))) paste0("\nLeave out (the reviewer wants to exclude): ", g("x")) else "",
         if (nzchar(g("brief"))) paste0("\nMore about the review, from its set-up:\n", g("brief")) else "",
         "\n\nRecords:\n\n", paste(items, collapse = "\n\n"), "\n\nReturn one item for every record, in the same order, as JSON.")
}

# one AI answer -> a compact list per record, never trusting the model's shape
ta_norm <- function(x) tolower(trimws(gsub("[[:space:]]+", " ", as.character(x))))
ta_clean_item <- function(it, text = "") {
  st <- function(z) { z <- as.character(z %||% ""); if (z %in% c("match", "partial", "no", "not_reported", "not_set")) z else "not_reported" }
  pr <- suppressWarnings(as.integer(it$probability %||% NA)); if (!is.na(pr)) pr <- max(0L, min(100L, pr))
  ty <- as.character(it$study_type %||% "unclear"); if (!ty %in% TA_TYPE_IDS) ty <- "unclear"
  if (!isTRUE(it$type_sure)) ty <- "unclear"   # the study type is shown only when the AI is sure of it
  parts <- lapply(stats::setNames(names(TA_PICOT), names(TA_PICOT)), function(k) { z <- it$picot[[k]]; qt <- ta_norm(z$quote %||% ""); if (!nzchar(qt) || nchar(qt) < 3 || !grepl(qt, ta_norm(text), fixed = TRUE)) qt <- ""
    list(st = st(z$status), tx = substr(trimws(as.character(z$note %||% "")), 1, 160), qt = qt) })
  list(prob = if (is.na(pr)) NULL else pr, type = ty, sum = substr(trimws(as.character(it$summary %||% "")), 1, 240), parts = parts)
}

# job = list(recs = data.frame(id, title, abstract), q = list(p, i, c, o, t, x), key, model)
ta_run_job <- function(job, transport = ai_http_transport) {
  content <- list(ai_text_block(ta_user_text(job$q, job$recs)))
  r <- ai_call(job$key, job$model, ta_system(), content, ta_schema(), max_tokens = 600L * nrow(job$recs) + 600L, effort = "low", transport = transport)
  if (!isTRUE(r$ok)) return(c(r, list(called = !identical(r$error, "no_key"), usage = NULL, ids = job$recs$id)))
  out <- list()
  for (it in r$data$results) { id <- suppressWarnings(as.integer(it$id)); if (!is.na(id) && id %in% job$recs$id) j <- match(id, job$recs$id); out[[as.character(id)]] <- ta_clean_item(it, paste(job$recs$title[j], job$recs$abstract[j])) }
  list(ok = TRUE, results = out, usage = r$usage, called = TRUE, ids = job$recs$id)
}

ta_item_to_json <- function(x) as.character(jsonlite::toJSON(x, auto_unbox = TRUE, null = "null", na = "null", digits = NA))
ta_item_from_json <- function(txt) {
  if (is.null(txt) || !nzchar(txt)) return(NULL)
  x <- tryCatch(jsonlite::fromJSON(txt, simplifyVector = FALSE), error = function(e) NULL)
  if (is.null(x) || !is.list(x) || is.null(x$parts)) return(NULL)
  x
}

# the same wording the Full text step uses for the chip of a PICOT part
ta_status_chip <- function(st) switch(st,
  match = list("Fits", "#0E7C6B", "#E1F3EF"), partial = list("Partly", "#7A4F00", "#FDF1D6"), no = list("Does not fit", "#7A1626", "#FBE7EA"),
  not_reported = list("Not said", "#33424F", "#EEF1F5"), list("Not set", "#6B7B8B", "#F3F5F8"))

# a background worker (the page stays usable while the AI reads)
ta_runner_mirai <- function() {
  dir <- normalizePath("."); waiting <- list()
  task <- shiny::ExtendedTask$new(function(job) mirai::mirai({
    source(file.path(dir, "R", "helpers.R")); source(file.path(dir, "R", "ai_client.R")); source(file.path(dir, "R", "ta_ai.R"))
    ta_run_job(job)
  }, job = job, dir = dir))
  shiny::observeEvent(task$status(), {
    st <- task$status(); if (!st %in% c("success", "error") || !length(waiting)) return()
    cb <- waiting[[1]]; waiting <<- waiting[-1]
    cb(tryCatch(task$result(), error = function(e) NULL))
  })
  function(job, done) { waiting[[length(waiting) + 1]] <<- done; task$invoke(job) }
}
