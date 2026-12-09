# Search strategy: the concept blocks, their translation into the syntax of each database, the checks of a string,
# the searches the app can run itself (PubMed, OpenAlex, Europe PMC) and the runs that record what was really done.
# Everything lives in one JSON string of the project (S$srch); a project without it opens with a blank strategy.

SR_BLOCKS <- list(
  list(id = "p", label = "Population", req = TRUE, help = "Who the studies are about (age group, sex, people)."),
  list(id = "s", label = "Condition or procedure", req = FALSE, help = "The disease, condition or procedure of the population, when it is a concept of its own (for example, aortic surgery). Joined to the population with AND."),
  list(id = "i", label = "Intervention or exposure", req = TRUE, help = "What is tested or the exposure."),
  list(id = "c", label = "Comparator", req = FALSE, help = "Optional. Most strategies leave it out: comparators are often not named in titles and abstracts."),
  list(id = "o", label = "Outcome", req = FALSE, help = "Optional. Searching by outcome makes the search less sensitive, because many abstracts do not name every outcome."),
  list(id = "d", label = "Study design filter", req = FALSE, help = "Optional. A validated filter (for example, the Cochrane filter for randomized trials) or design words."))

# the databases: a string for each; run = the app can run it (free public API); vocab = its controlled vocabulary
SR_DBS <- list(
  pubmed    = list(name = "PubMed", platform = "PubMed (NLM)", vocab = "MeSH", run = TRUE, url = "https://pubmed.ncbi.nlm.nih.gov/?term=%s"),
  embase    = list(name = "Embase", platform = "Embase.com (Elsevier)", vocab = "Emtree", run = FALSE, url = "https://www.embase.com/"),
  central   = list(name = "Cochrane CENTRAL", platform = "Cochrane Library (Wiley)", vocab = "MeSH", run = FALSE, url = "https://www.cochranelibrary.com/advanced-search"),
  scopus    = list(name = "Scopus", platform = "Scopus (Elsevier)", vocab = "", run = FALSE, url = "https://www.scopus.com/search/form.uri?display=advanced"),
  wos       = list(name = "Web of Science", platform = "Web of Science Core Collection (Clarivate)", vocab = "", run = FALSE, url = "https://www.webofscience.com/wos/woscc/advanced-search"),
  cinahl    = list(name = "CINAHL", platform = "EBSCOhost", vocab = "CINAHL Subject Headings", run = FALSE, url = "https://search.ebscohost.com/"),
  psycinfo  = list(name = "APA PsycInfo", platform = "EBSCOhost", vocab = "APA Thesaurus", run = FALSE, url = "https://search.ebscohost.com/"),
  lilacs    = list(name = "LILACS", platform = "BVS (BIREME)", vocab = "DeCS", run = FALSE, url = "https://pesquisa.bvsalud.org/portal/?q=%s"),
  scielo    = list(name = "SciELO", platform = "SciELO Search", vocab = "", run = FALSE, url = "https://search.scielo.org/?q=%s"),
  openalex  = list(name = "OpenAlex", platform = "OpenAlex API", vocab = "", run = TRUE, url = "https://openalex.org/works?filter=title_and_abstract.search:%s"),
  europepmc = list(name = "Europe PMC", platform = "Europe PMC REST API", vocab = "", run = TRUE, url = "https://europepmc.org/search?query=%s"))
SR_DB_IDS <- names(SR_DBS)
SR_DEFAULT_DBS <- c("pubmed", "embase", "central")
SR_LANGS <- c(English = "en", Portuguese = "pt", Spanish = "es", French = "fr", German = "de", Italian = "it", Chinese = "zh", Japanese = "ja")
SR_LANG3 <- c(en = "eng", pt = "por", es = "spa", fr = "fre", de = "ger", it = "ita", zh = "chi", ja = "jpn")
SR_FIELDS <- c(tiab = "Title or abstract", ti = "Title", ab = "Abstract", all = "All fields", pt = "Publication type")
SR_KINDS <- c(free = "Free text", ctrl = "Controlled vocabulary", both = "Both")
SR_STATUS <- c(app = "Run in the app", imported = "Run outside and imported", string = "String only, not run here")
SR_CAP <- 9999L   # PubMed's ESearch returns at most the first 9,999 records of a search; the same cap is kept for OpenAlex and Europe PMC


# ---------------------------------------------------------------- the strategy object
sr_term <- function(text = "", kind = "free", field = "tiab", syn = character(), mesh = "", emtree = "", decs = "")
  list(text = text, kind = kind, field = field, syn = as.list(syn), mesh = mesh, emtree = emtree, decs = decs)
sr_blank_version <- function(v = 1L, by = "") list(v = as.integer(v), at = sr_now(), by = by, note = "",
  blocks = stats::setNames(lapply(SR_BLOCKS, function(b) list(terms = list())), vapply(SR_BLOCKS, `[[`, "", "id")), not = list(), edits = list(), limits = NULL)
sr_blank <- function() list(versions = list(sr_blank_version()), cur = 1L, runs = list(), sentinels = list(), sent_res = NULL)
sr_now <- function() format(Sys.time(), "%Y-%m-%d %H:%M")
sr_day <- function(at) { d <- suppressWarnings(as.Date(substr(at %||% "", 1, 10))); if (is.na(d)) "" else sprintf("%02d %s %s", as.integer(format(d, "%d")), month.abb[as.integer(format(d, "%m"))], format(d, "%Y")) }
sr_n <- function(x) if (is.null(x) || is.na(x)) "?" else format(as.integer(x), big.mark = ",")

sr_parse <- function(txt) {
  if (is.null(txt) || !nzchar(txt %||% "")) return(sr_blank())
  s <- tryCatch(jsonlite::fromJSON(txt, simplifyVector = FALSE), error = function(e) NULL)
  if (!is.list(s) || !length(s$versions)) return(sr_blank())
  s$cur <- as.integer(s$cur %||% length(s$versions)); if (is.na(s$cur) || s$cur < 1 || s$cur > length(s$versions)) s$cur <- length(s$versions)
  s$runs <- lapply(s$runs %||% list(), function(r) { for (k in c("hits", "imported")) r[[k]] <- suppressWarnings(as.integer(r[[k]] %||% NA)); r$v <- as.integer(r$v); r }); s$sentinels <- s$sentinels %||% list()
  for (j in seq_along(s$versions)) { v <- s$versions[[j]]
    for (b in SR_BLOCKS) if (is.null(v$blocks[[b$id]])) v$blocks[[b$id]] <- list(terms = list())
    v$not <- v$not %||% list(); v$edits <- v$edits %||% list(); s$versions[[j]] <- v }
  s
}
sr_json <- function(s) as.character(jsonlite::toJSON(s, auto_unbox = TRUE, null = "null", na = "null", digits = NA))

sr_locked <- function(s, v) any(vapply(s$runs, function(r) identical(as.integer(r$v), as.integer(v)), TRUE))
sr_ver <- function(s, v = NULL) { if (is.null(v)) return(s$versions[[s$cur]]); for (x in s$versions) if (identical(as.integer(x$v), as.integer(v))) return(x); NULL }
sr_new_version <- function(s, by = "") {
  old <- s$versions[[length(s$versions)]]; nv <- old; nv$v <- as.integer(max(vapply(s$versions, function(x) as.integer(x$v), 1L)) + 1L)
  nv$at <- sr_now(); nv$by <- by; nv$limits <- NULL; nv$note <- sprintf("Made from v%d", old$v)
  s$versions[[length(s$versions) + 1]] <- nv; s$cur <- length(s$versions); s
}
sr_has_terms <- function(v) any(vapply(v$blocks, function(b) length(Filter(sr_term_ok, b$terms)) > 0, TRUE))
sr_term_ok <- function(t) nzchar(trimws(t$text %||% "")) || length(Filter(function(z) nzchar(trimws(z)), unlist(t$syn))) > 0

# ---------------------------------------------------------------- limits (from the protocol)
# lim: list(from, to, langs (codes), humans (TRUE/FALSE), other = list(list(what, why)))
sr_limits_from_proto <- function(pr) {
  f <- pr$f %||% list()
  list(from = trimws(as.character(f$s_from %||% "")), to = trimws(as.character(f$s_to %||% "")),
       langs = as.character(unlist(f$s_langs %||% list())), humans = isTRUE(f$s_humans),
       other = Filter(function(z) nzchar(trimws(z$what %||% "")), pr$rows$limits %||% list()))
}
sr_year <- function(x) { y <- suppressWarnings(as.integer(substr(gsub("[^0-9]", "", x %||% ""), 1, 4))); if (length(y) != 1 || is.na(y) || y < 1800 || y > 2200) NA_integer_ else y }

# ---------------------------------------------------------------- translation
sr_q <- function(x, db) {   # a phrase in the quotes of the database
  x <- trimws(gsub("\\s+", " ", x)); if (!nzchar(x)) return("")
  if (identical(db, "openalex")) x <- gsub("\\*", "", x)
  ph <- grepl("[^A-Za-z0-9*?]", x)   # a phrase, or a word with a hyphen or other signs, goes in quotes; a plain word (with or without *) does not
  if (grepl('^".*"$', x) || grepl("^'.*'$", x)) x <- substr(x, 2, nchar(x) - 1)
  if (identical(db, "embase")) return(if (ph) sprintf("'%s'", gsub("'", "", x)) else x)
  if (ph) sprintf('"%s"', gsub('"', "", x)) else x
}
sr_free <- function(x, field, db) {
  q <- sr_q(x, db); if (!nzchar(q)) return("")
  if (identical(field, "pt")) return(switch(db, pubmed = sprintf("%s[pt]", q), embase = sprintf("%s/de", if (startsWith(q, "'")) q else sprintf("'%s'", q)), central = paste0(q, ":pt"),
    europepmc = sprintf('PUB_TYPE:"%s"', gsub('"', "", q)), sr_free(x, "tiab", db)))
  switch(db,
    pubmed = sprintf("%s[%s]", q, switch(field, ti = "ti", all = "All Fields", "tiab")),
    embase = switch(field, ti = paste0(q, ":ti"), ab = paste0(q, ":ab"), all = q, paste0(q, ":ti,ab")),
    central = switch(field, ti = paste0(q, ":ti"), ab = paste0(q, ":ab"), all = q, paste0(q, ":ti,ab,kw")),
    scopus = sprintf("%s(%s)", switch(field, ti = "TITLE", ab = "ABS", all = "ALL", "TITLE-ABS-KEY"), q),
    wos = sprintf("%s=(%s)", switch(field, ti = "TI", ab = "AB", all = "ALL", "TS"), q),
    cinahl = , psycinfo = switch(field, ti = paste("TI", q), ab = paste("AB", q), all = paste("TX", q), sprintf("(TI %s OR AB %s)", q, q)),
    lilacs = , scielo = switch(field, ti = sprintf("ti:(%s)", q), ab = sprintf("ab:(%s)", q), all = q, sprintf("(ti:(%s) OR ab:(%s))", q, q)),
    europepmc = switch(field, ti = paste0("TITLE:", q), ab = paste0("ABSTRACT:", q), all = q, sprintf("(TITLE:%s OR ABSTRACT:%s)", q, q)),
    openalex = q, q)
}
sr_ctrl_heading <- function(t, db) switch(db, embase = trimws(t$emtree %||% ""), lilacs = { d <- trimws(t$decs %||% ""); if (nzchar(d)) d else trimws(t$mesh %||% "") }, trimws(t$mesh %||% ""))
sr_ctrl <- function(h, db) {
  if (!nzchar(h)) return("")
  switch(db,
    pubmed = sprintf('"%s"[Mesh]', h), embase = sprintf("'%s'/exp", tolower(h)), central = sprintf('[mh "%s"]', h),
    cinahl = sprintf('(MH "%s+")', h), psycinfo = sprintf('DE "%s"', h), lilacs = sprintf('mh:("%s")', h), europepmc = sprintf('MESH:"%s"', h),
    "")   # Scopus, Web of Science, SciELO and OpenAlex have no thesaurus to search
}
sr_has_vocab <- function(db) db %in% c("pubmed", "embase", "central", "cinahl", "psycinfo", "lilacs")   # Europe PMC: its MeSH field gave unreliable counts in tests, so headings are searched as words there
# one term: its free-text words and its heading, joined with OR
sr_term_parts <- function(t, db) {
  words <- unique(c(trimws(t$text %||% ""), trimws(unlist(t$syn)))); words <- words[nzchar(words)]
  h <- sr_ctrl_heading(t, db); kind <- t$kind %||% "free"
  free <- if (kind %in% c("free", "both") || (kind == "ctrl" && (!nzchar(h) || !sr_has_vocab(db)))) vapply(words, sr_free, "", field = t$field %||% "tiab", db = db) else character()
  # a database without the thesaurus searches the heading as words in title and abstract
  if (kind %in% c("ctrl", "both") && nzchar(h) && !sr_has_vocab(db)) free <- unique(c(free, sr_free(h, "tiab", db)))
  ctrl <- if (kind %in% c("ctrl", "both") && sr_has_vocab(db) && nzchar(h)) sr_ctrl(h, db) else character()
  p <- c(ctrl, free); p <- p[nzchar(p)]; p[!duplicated(tolower(p))]
}
sr_block_str <- function(b, db) {
  p <- unlist(lapply(Filter(sr_term_ok, b$terms), sr_term_parts, db = db)); p <- unique(p[nzchar(p)])
  if (!length(p)) return("")
  if (length(p) == 1) p else sprintf("(%s)", paste(p, collapse = " OR "))
}
sr_limit_parts <- function(lim, db) {
  if (is.null(lim)) return(list(str = character(), notes = character()))
  y1 <- sr_year(lim$from); y2 <- sr_year(lim$to); lg <- intersect(lim$langs %||% character(), SR_LANGS); ln <- names(SR_LANGS)[match(lg, SR_LANGS)]
  s <- character(); n <- character(); hasy <- !is.na(y1) || !is.na(y2); a <- if (is.na(y1)) 1800L else y1; b <- if (is.na(y2)) as.integer(format(Sys.Date(), "%Y")) else y2
  switch(db,
    pubmed = { if (hasy) s <- c(s, sprintf('("%d/01/01"[dp] : "%d/12/31"[dp])', a, b)); if (length(lg)) s <- c(s, sprintf("(%s)", paste0(tolower(ln), "[la]", collapse = " OR ")))
      if (isTRUE(lim$humans)) s <- c(s, "NOT (animals[mh] NOT humans[mh])") },
    embase = { if (hasy) s <- c(s, sprintf("[%d-%d]/py", a, b)); if (length(lg)) s <- c(s, sprintf("(%s)", paste0("[", tolower(ln), "]/lim", collapse = " OR "))); if (isTRUE(lim$humans)) s <- c(s, "[humans]/lim") },
    scopus = { if (hasy) s <- c(s, sprintf("PUBYEAR > %d AND PUBYEAR < %d", a - 1L, b + 1L)); if (length(lg)) s <- c(s, sprintf("(%s)", paste0('LIMIT-TO(LANGUAGE, "', ln, '")', collapse = " OR "))) },
    wos = { if (hasy) s <- c(s, sprintf("PY=(%d-%d)", a, b)); if (length(lg)) s <- c(s, sprintf("LA=(%s)", paste(ln, collapse = " OR "))) },
    cinahl = , psycinfo = { if (hasy) s <- c(s, sprintf("DT %d-%d", a, b)); if (length(lg)) s <- c(s, sprintf("(%s)", paste("LA", ln, collapse = " OR "))) },
    lilacs = { if (hasy) s <- c(s, sprintf("(year_cluster:[%d TO %d])", a, b)); if (length(lg)) s <- c(s, sprintf("(la:(%s))", paste0('"', lg, '"', collapse = " OR "))) },
    europepmc = { if (hasy) s <- c(s, sprintf("(PUB_YEAR:[%d TO %d])", a, b)); if (length(lg)) s <- c(s, sprintf("(%s)", paste0('LANG:"', SR_LANG3[lg], '"', collapse = " OR "))) },
    NULL)
  if (db %in% c("central", "scielo") && (hasy || length(lg))) n <- c(n, "Set the years and languages in the limits panel of the database: they cannot be written in its search line.")
  if (identical(db, "openalex") && (hasy || length(lg))) n <- c(n, "Years and languages are sent as OpenAlex filters, next to the search line.")
  if (isTRUE(lim$humans) && !db %in% c("pubmed", "embase")) n <- c(n, "Humans only: this database has no reliable limit for it. Leave it to the screening.")
  for (o in lim$other %||% list()) n <- c(n, sprintf("Apply by hand: %s.", trimws(o$what)))
  list(str = s, notes = n)
}
sr_openalex_filter <- function(lim) {
  if (is.null(lim)) return("")
  y1 <- sr_year(lim$from); y2 <- sr_year(lim$to); lg <- intersect(lim$langs %||% character(), SR_LANGS); f <- character()
  if (!is.na(y1) || !is.na(y2)) f <- c(f, sprintf("publication_year:%s-%s", if (is.na(y1)) "" else y1, if (is.na(y2)) "" else y2))
  if (length(lg)) f <- c(f, sprintf("language:%s", paste(lg, collapse = "|")))
  paste(f, collapse = ",")
}

# the whole string of one database, its parts by block (to color them) and the notes on what changed
sr_build <- function(v, db, lim = NULL) {
  segs <- list()
  for (b in SR_BLOCKS) { x <- sr_block_str(v$blocks[[b$id]], db); if (nzchar(x)) segs[[length(segs) + 1]] <- list(b = b$id, t = x) }
  body <- paste(vapply(segs, `[[`, "", "t"), collapse = " AND ")
  nt <- unlist(lapply(Filter(sr_term_ok, v$not), sr_term_parts, db = db)); nt <- unique(nt[nzchar(nt)])
  if (length(nt) && nzchar(body)) { x <- if (length(nt) == 1) nt else sprintf("(%s)", paste(nt, collapse = " OR ")); segs[[length(segs) + 1]] <- list(b = "not", t = x); body <- paste(body, "NOT", x) }
  lp <- sr_limit_parts(lim, db)
  if (length(lp$str) && nzchar(body)) { if (length(segs) > 1) body <- sprintf("(%s)", body)
    for (z in lp$str) { segs[[length(segs) + 1]] <- list(b = "lim", t = z); body <- paste0(body, if (startsWith(z, "NOT ")) " " else " AND ", z) } }
  list(str = body, segs = segs, notes = lp$notes)
}
# the string in use for a database: the one edited by hand, else the generated one
sr_string <- function(v, db, lim = NULL) { e <- v$edits[[db]]; if (!is.null(e) && nzchar(e$text %||% "")) e$text else sr_build(v, db, lim)$str }

# the translation table: each term as PubMed has it and as this database has it, with what changed
sr_translation <- function(v, db) {
  rows <- list()
  why_ctrl <- function(t) { h <- sr_ctrl_heading(t, db); kind <- t$kind %||% "free"
    if (!kind %in% c("ctrl", "both")) return("")
    if (!nzchar(trimws(t$mesh %||% ""))) return("No heading confirmed: searched as free text.")
    switch(db, pubmed = "MeSH heading, with its narrower terms.", embase = if (nzchar(trimws(t$emtree %||% ""))) "Emtree heading confirmed by you, exploded (/exp)." else "No Emtree heading confirmed: searched as free text. Check the Emtree term in Embase.",
      central = "The same MeSH heading ([mh]), with its narrower terms.", cinahl = "Searched as a CINAHL heading with the MeSH name (MH, + explodes). Check that CINAHL uses the same heading.",
      psycinfo = "Searched as an APA Thesaurus term with the MeSH name (DE). Check that the APA Thesaurus has it.",
      lilacs = if (nzchar(trimws(t$decs %||% ""))) "DeCS heading confirmed by you (mh:)." else "Searched with the MeSH name as a DeCS heading (DeCS includes MeSH). Check it in DeCS.",
      "This database has no thesaurus: the heading is searched as words in title, abstract and keywords.") }
  why_field <- function(t) { f <- t$field %||% "tiab"
    if (f == "pt") return(switch(db, pubmed = "Publication type [pt].", embase = "Searched as an Emtree index term (/de).", central = "Publication type (:pt).", europepmc = "Publication type (PUB_TYPE).",
      "This database has no publication type field: searched as words in title and abstract."))
    switch(db, pubmed = if (f == "ab") "PubMed has no abstract-only field: searched in title or abstract [tiab]." else "",
      embase = sprintf("[%s] becomes :%s.", f, switch(f, ti = "ti", ab = "ab", all = "(no field)", "ti,ab")),
      central = if (f == "tiab") "[tiab] becomes :ti,ab,kw (the Cochrane default also searches keywords)." else "",
      scopus = if (f == "tiab") "[tiab] becomes TITLE-ABS-KEY (Scopus also searches keywords)." else "",
      wos = if (f == "tiab") "[tiab] becomes TS= (Topic: title, abstract and keywords)." else "",
      cinahl = , psycinfo = if (f == "tiab") "[tiab] becomes TI or AB." else "",
      lilacs = , scielo = if (f == "tiab") "[tiab] becomes ti: or ab:." else "",
      openalex = "OpenAlex searches title and abstract together and stems words; the * truncation is removed.",
      europepmc = if (f == "tiab") "[tiab] becomes TITLE or ABSTRACT." else "", "") }
  for (b in c(SR_BLOCKS, list(list(id = "not", label = "NOT")))) {
    terms <- if (b$id == "not") v$not else v$blocks[[b$id]]$terms
    for (t in Filter(sr_term_ok, terms)) {
      pm <- paste(sr_term_parts(t, "pubmed"), collapse = " OR "); here <- paste(sr_term_parts(t, db), collapse = " OR ")
      note <- trimws(paste(why_ctrl(t), why_field(t)))
      rows[[length(rows) + 1]] <- list(block = b$label, term = trimws(t$text %||% ""), pubmed = pm, here = here, note = if (nzchar(note)) note else if (identical(pm, here)) "Same as PubMed." else "Field tags in the syntax of this database.")
    }
  }
  rows
}

# ---------------------------------------------------------------- checks
sr_checks <- function(v, db = "pubmed", str = NULL) {
  out <- list(); add <- function(level, msg) out[[length(out) + 1]] <<- list(level = level, msg = msg)
  for (b in SR_BLOCKS) { n <- length(Filter(sr_term_ok, v$blocks[[b$id]]$terms))
    if (b$req && !n) add("err", sprintf("The %s block is empty. A strategy needs at least the population and the intervention.", tolower(b$label)))
    nb <- length(v$blocks[[b$id]]$terms) - n; if (nb > 0) add("warn", sprintf("%s: %d empty %s, so an OR would have nothing on one side. Fill %s in or remove %s.", b$label, nb, if (nb == 1) "term" else "terms", if (nb == 1) "it" else "them", if (nb == 1) "it" else "them")) }
  nk <- function(x) gsub("[^a-z0-9*]", "", tolower(x))
  all <- unlist(lapply(SR_BLOCKS, function(b) vapply(Filter(sr_term_ok, v$blocks[[b$id]]$terms), function(t) paste0(b$label, "\t", trimws(t$text)), "")))
  if (length(all)) { k <- nk(sub("^[^\t]*\t", "", all)); d <- unique(k[duplicated(k) & nzchar(k)])
    for (z in d) add("warn", sprintf("\"%s\" is in the strategy more than once (%s).", sub("^[^\t]*\t", "", all[match(z, k)]), paste(unique(sub("\t.*$", "", all[k == z])), collapse = ", "))) }
  for (b in SR_BLOCKS) for (t in v$blocks[[b$id]]$terms) if ((t$kind %||% "free") %in% c("ctrl", "both") && !nzchar(trimws(t$mesh %||% "")) && sr_term_ok(t))
    add("warn", sprintf("\"%s\" is marked as controlled vocabulary but has no heading confirmed: it is searched as free text.", trimws(t$text)))
  if (length(Filter(sr_term_ok, v$not))) add("warn", "NOT removes every record that has these words, including relevant studies that mention them. Use it only for what can never be eligible.")
  s <- str %||% sr_string(v, db)
  if (nzchar(s)) {
    o <- nchar(gsub("[^(]", "", s)); cl <- nchar(gsub("[^)]", "", s)); if (o != cl) add("err", sprintf("Parentheses are not balanced: %d opened, %d closed.", o, cl))
    if (nchar(gsub('[^"]', "", s)) %% 2 == 1) add("err", "A quotation mark is not closed.")
    if (grepl("\\b(OR|AND)\\s*\\)|\\(\\s*(OR|AND)\\b|\\b(OR|AND)\\s*$|^\\s*(OR|AND)\\b|\\b(OR|AND)\\s+(OR|AND)\\b", s)) add("err", "An AND or OR has no term on one side.")
    nblk <- sum(vapply(SR_BLOCKS, function(b) length(Filter(sr_term_ok, v$blocks[[b$id]]$terms)) > 0, TRUE))
    if (nblk >= 2 && !grepl("\\bAND\\b", s)) add("err", "The blocks are not joined with AND: this string would find records with any of the concepts, not all of them.")
  }
  out
}

# ---------------------------------------------------------------- runs in the app (public, free APIs only)
sr_http <- function(url, headers = list(), tries = 5, pause = 0.34) {
  for (k in seq_len(tries)) {
    Sys.sleep(pause)
    req <- httr2::request(url) |> httr2::req_timeout(60) |> httr2::req_user_agent("Ponderis (systematic review app)") |> httr2::req_error(is_error = function(r) FALSE)
    if (length(headers)) req <- do.call(httr2::req_headers, c(list(req), headers))
    r <- tryCatch(httr2::req_perform(req), error = function(e) NULL)
    st <- if (is.null(r)) 0L else httr2::resp_status(r)
    if (st == 200L) return(httr2::resp_body_string(r))
    if (st %in% c(0L, 429L, 500L, 502L, 503L, 504L)) { Sys.sleep(2^(k - 1)); next }   # too many requests or a busy server: wait longer each time
    stop(sprintf("The database answered with error %d.", st))
  }
  stop("The database did not answer after several tries. Check the connection and try again later.")
}
sr_ncbi_key <- function() Sys.getenv("NCBI_API_KEY")
sr_eutils <- function(path, args) {
  key <- sr_ncbi_key(); if (nzchar(key)) args$api_key <- key
  args$tool <- "ponderis"
  # sent as a form (POST): a full strategy is longer than the address of a request may be
  for (k in seq_len(5)) {
    Sys.sleep(if (nzchar(key)) 0.11 else 0.34)   # 10 requests a second with a key, 3 without
    r <- tryCatch(httr2::request(paste0("https://eutils.ncbi.nlm.nih.gov/entrez/eutils/", path)) |> httr2::req_body_form(!!!lapply(args, as.character)) |> httr2::req_timeout(60) |>
      httr2::req_user_agent("Ponderis (systematic review app)") |> httr2::req_error(is_error = function(r) FALSE) |> httr2::req_perform(), error = function(e) NULL)
    st <- if (is.null(r)) 0L else httr2::resp_status(r)
    if (st == 200L) return(httr2::resp_body_string(r))
    if (st %in% c(0L, 429L, 500L, 502L, 503L, 504L)) { Sys.sleep(2^(k - 1)); next }
    stop(sprintf("PubMed answered with error %d.", st))
  }
  stop("PubMed did not answer after several tries. Check the connection and try again later.")
}
sr_pubmed_count <- function(q) {
  j <- jsonlite::fromJSON(sr_eutils("esearch.fcgi", list(db = "pubmed", term = q, retmax = 0, retmode = "json")), simplifyVector = FALSE)
  if (length(j$esearchresult$errorlist$phrasesnotfound)) NULL
  list(n = as.integer(j$esearchresult$count %||% NA), translation = as.character(j$esearchresult$querytranslation %||% ""),
       warn = unlist(c(j$esearchresult$warninglist$outputmessages, j$esearchresult$errorlist$phrasesnotfound)))
}
sr_pubmed_ids <- function(q, n) {
  ids <- character(); step <- 5000L; got <- 0L
  while (got < n) { m <- min(step, n - got)
    j <- jsonlite::fromJSON(sr_eutils("esearch.fcgi", list(db = "pubmed", term = q, retstart = got, retmax = m, retmode = "json")), simplifyVector = FALSE)
    x <- as.character(unlist(j$esearchresult$idlist)); if (!length(x)) break
    ids <- c(ids, x); got <- got + length(x) }
  unique(ids)
}
sr_pubmed_fetch <- function(ids, progress = NULL) {
  out <- list(); ch <- split(ids, ceiling(seq_along(ids) / 200))
  for (k in seq_along(ch)) {
    if (is.function(progress)) progress(k / length(ch))
    key <- sr_ncbi_key(); body <- list(db = "pubmed", id = paste(ch[[k]], collapse = ","), rettype = "medline", retmode = "text", tool = "ponderis"); if (nzchar(key)) body$api_key <- key
    txt <- NULL
    for (tr in 1:5) { Sys.sleep(if (nzchar(key)) 0.11 else 0.34)
      r <- tryCatch(httr2::request("https://eutils.ncbi.nlm.nih.gov/entrez/eutils/efetch.fcgi") |> httr2::req_body_form(!!!body) |> httr2::req_timeout(120) |> httr2::req_error(is_error = function(r) FALSE) |> httr2::req_perform(), error = function(e) NULL)
      st <- if (is.null(r)) 0L else httr2::resp_status(r)
      if (st == 200L) { txt <- httr2::resp_body_string(r); break }
      if (st %in% c(0L, 429L, 500L, 502L, 503L, 504L)) { Sys.sleep(2^(tr - 1)); next }
      stop(sprintf("PubMed answered with error %d.", st)) }
    if (is.null(txt)) stop("PubMed did not answer after several tries. The records found so far were not imported; try again later.")
    out[[k]] <- txt
  }
  f <- tempfile(fileext = ".nbib"); writeLines(paste(unlist(out), collapse = "\n"), f, useBytes = TRUE)
  scr_read_file(f, "pubmed.nbib")
}
sr_openalex <- function(q, filt = "", count_only = FALSE, cap = SR_CAP, progress = NULL) {
  ff <- paste(c(paste0("title_and_abstract.search:", q), if (nzchar(filt)) filt), collapse = ",")
  base <- paste0("https://api.openalex.org/works?filter=", utils::URLencode(ff, reserved = TRUE))
  j <- jsonlite::fromJSON(sr_http(paste0(base, "&per-page=1&select=id"), pause = 0.11), simplifyVector = FALSE); n <- as.integer(j$meta$count %||% NA)
  if (count_only) return(list(n = n))
  rows <- list(); cur <- "*"; got <- 0L
  sel <- "id,doi,title,publication_year,ids,authorships,primary_location,abstract_inverted_index,keywords"
  while (!is.null(cur) && got < min(n, cap)) {
    if (is.function(progress)) progress(got / max(1, min(n, cap)))
    j <- jsonlite::fromJSON(sr_http(paste0(base, "&per-page=200&cursor=", utils::URLencode(cur, reserved = TRUE), "&select=", sel), pause = 0.11), simplifyVector = FALSE)
    for (w in j$results) { if (got >= cap) break; got <- got + 1L
      ab <- w$abstract_inverted_index; abs <- if (length(ab)) { pos <- unlist(lapply(names(ab), function(k) stats::setNames(unlist(ab[[k]]), rep(k, length(ab[[k]]))))); paste(names(sort(pos)), collapse = " ") } else ""
      rows[[got]] <- data.frame(title = w$title %||% "", abstract = abs, authors = paste(vapply(w$authorships %||% list(), function(a) a$author$display_name %||% "", ""), collapse = "; "),
        year = as.character(w$publication_year %||% ""), journal = w$primary_location$source$display_name %||% "", doi = sub("^https?://(dx\\.)?doi\\.org/", "", w$doi %||% ""),
        pmid = sub("^.*/", "", w$ids$pmid %||% ""), keywords = paste(vapply(w$keywords %||% list(), function(k) k$display_name %||% "", ""), collapse = "; "), url = w$id %||% "", stringsAsFactors = FALSE) }
    cur <- j$meta$next_cursor; if (!length(j$results)) break
  }
  d <- if (length(rows)) do.call(rbind, rows) else scr_blank()
  list(n = n, records = d)
}
sr_europepmc <- function(q, count_only = FALSE, cap = SR_CAP, progress = NULL) {
  base <- paste0("https://www.ebi.ac.uk/europepmc/webservices/rest/search?format=json&query=", utils::URLencode(q, reserved = TRUE))
  j <- jsonlite::fromJSON(sr_http(paste0(base, "&pageSize=1&resultType=idlist"), pause = 0.11), simplifyVector = FALSE); n <- as.integer(j$hitCount %||% NA)
  if (count_only) return(list(n = n))
  rows <- list(); cur <- "*"; got <- 0L
  while (got < min(n, cap)) {
    if (is.function(progress)) progress(got / max(1, min(n, cap)))
    j <- jsonlite::fromJSON(sr_http(paste0(base, "&pageSize=1000&resultType=core&cursorMark=", utils::URLencode(cur, reserved = TRUE)), pause = 0.11), simplifyVector = FALSE)
    res <- j$resultList$result; if (!length(res)) break
    for (w in res) { if (got >= cap) break; got <- got + 1L
      rows[[got]] <- data.frame(title = gsub("<[^>]+>", "", w$title %||% ""), abstract = gsub("<[^>]+>", "", w$abstractText %||% ""), authors = sub("\\.$", "", w$authorString %||% ""),
        year = as.character(w$pubYear %||% ""), journal = w$journalInfo$journal$title %||% "", doi = w$doi %||% "", pmid = w$pmid %||% "",
        keywords = paste(unlist(w$keywordList$keyword), collapse = "; "), url = if (nzchar(w$pmid %||% "")) paste0("https://europepmc.org/article/MED/", w$pmid) else "", stringsAsFactors = FALSE) }
    nx <- j$nextCursorMark; if (is.null(nx) || identical(nx, cur)) break; cur <- nx
  }
  d <- if (length(rows)) do.call(rbind, rows) else scr_blank()
  list(n = n, records = d)
}

# ---------------------------------------------------------------- sentinel articles (in PubMed)
sr_sentinel_pmid <- function(s) {
  p <- gsub("[^0-9]", "", s$pmid %||% ""); if (nzchar(p)) return(p)
  d <- trimws(s$doi %||% ""); if (nzchar(d)) { j <- jsonlite::fromJSON(sr_eutils("esearch.fcgi", list(db = "pubmed", term = sprintf('"%s"[doi]', sub("^https?://(dx\\.)?doi\\.org/", "", d)), retmode = "json")), simplifyVector = FALSE)
    x <- unlist(j$esearchresult$idlist); if (length(x) == 1) return(as.character(x)) }
  t <- trimws(s$title %||% ""); if (nchar(t) > 15) { j <- jsonlite::fromJSON(sr_eutils("esearch.fcgi", list(db = "pubmed", term = sprintf('"%s"[ti]', gsub('"', "", t)), retmode = "json")), simplifyVector = FALSE)
    x <- unlist(j$esearchresult$idlist); if (length(x) == 1) return(as.character(x)) }
  ""
}
# for each sentinel: found by the whole string? if not, which block (or the NOT, or the limits) leaves it out
sr_sentinel_test <- function(v, sentinels, lim = NULL) {
  full <- sr_string(v, "pubmed", lim)
  lapply(sentinels, function(s) {
    pm <- tryCatch(sr_sentinel_pmid(s), error = function(e) "")
    if (!nzchar(pm)) return(list(id = s$id, status = "unknown", pmid = "", blocks = list(), msg = "Not found in PubMed by its PMID, DOI or title, so it cannot be tested here."))
    hit <- function(q) isTRUE(tryCatch(sr_pubmed_count(sprintf("(%s) AND %s[uid]", q, pm))$n > 0, error = function(e) NA))
    if (hit(full)) return(list(id = s$id, status = "found", pmid = pm, blocks = list(), msg = ""))
    bad <- character()
    for (b in SR_BLOCKS) { x <- sr_block_str(v$blocks[[b$id]], "pubmed"); if (nzchar(x) && !hit(x)) bad <- c(bad, b$label) }
    nt <- unlist(lapply(Filter(sr_term_ok, v$not), sr_term_parts, db = "pubmed")); if (length(nt) && hit(paste(nt, collapse = " OR "))) bad <- c(bad, "NOT")
    if (!length(bad)) { lp <- sr_limit_parts(lim, "pubmed")$str; if (length(lp)) bad <- c(bad, "Limits (years, languages or humans)") }
    list(id = s$id, status = "missing", pmid = pm, blocks = as.list(bad),
         msg = if (length(bad)) sprintf("Left out by: %s.", paste(bad, collapse = ", ")) else "Each block finds it alone; together they do not. Check the string edited by hand.")
  })
}

# ---------------------------------------------------------------- the log of searches (PRISMA-S) and its files
sr_run_label <- function(r) {
  db <- SR_DBS[[r$db]]$name %||% r$db
  if (identical(r$status, "string")) return(sprintf("Used on %s · v%s · %s: string only, not run here", sr_day(r$at), r$v, db))
  hits <- if (is.null(r$hits) || is.na(r$hits)) "hits not reported" else sprintf("%s hits", sr_n(r$hits))
  sprintf("Used on %s · v%s · %s: %s%s", sr_day(r$at), r$v, db, hits, if (!is.null(r$imported) && !is.na(r$imported)) sprintf(", %s imported", sr_n(r$imported)) else "")
}
sr_log_df <- function(s) {
  if (!length(s$runs)) return(data.frame(Database = character(), Platform = character(), Date = character(), Version = character(), Status = character(), Hits = character(), Imported = character(), Run_by = character(), Filters = character(), Source_file = character(), Search_string = character(), stringsAsFactors = FALSE))
  do.call(rbind, lapply(s$runs, function(r) data.frame(Database = SR_DBS[[r$db]]$name %||% r$db, Platform = r$platform %||% "", Date = r$at %||% "", Version = paste0("v", r$v), Status = SR_STATUS[[r$status]] %||% r$status,
    Hits = if (is.null(r$hits) || is.na(r$hits)) "" else as.character(r$hits), Imported = if (is.null(r$imported) || is.na(r$imported)) "" else as.character(r$imported), Run_by = r$by %||% "",
    Filters = r$filters %||% "", Source_file = r$file %||% "", Search_string = r$query %||% "", stringsAsFactors = FALSE)))
}
sr_xlsx <- function(s, path) {
  wb <- openxlsx::createWorkbook(); hs <- openxlsx::createStyle(textDecoration = "bold", fgFill = "#E6EDF5", wrapText = TRUE); ws <- openxlsx::createStyle(wrapText = TRUE, valign = "top")
  L <- sr_log_df(s); openxlsx::addWorksheet(wb, "Summary")
  sm <- if (nrow(L)) L[, c("Database", "Platform", "Date", "Version", "Status", "Hits", "Imported", "Run_by")] else L
  openxlsx::writeData(wb, "Summary", sm, headerStyle = hs); openxlsx::setColWidths(wb, "Summary", 1:8, c(20, 30, 18, 9, 26, 10, 10, 18))
  for (db in unique(vapply(s$runs, `[[`, "", "db"))) {
    nm <- substr(gsub("[\\[\\]\\*\\?/\\\\:]", " ", SR_DBS[[db]]$name %||% db), 1, 31); openxlsx::addWorksheet(wb, nm)
    d <- L[L$Database == (SR_DBS[[db]]$name %||% db), , drop = FALSE]
    openxlsx::writeData(wb, nm, d, headerStyle = hs); openxlsx::setColWidths(wb, nm, seq_len(ncol(d)), c(18, 26, 17, 8, 24, 9, 9, 16, 30, 24, 90))
    openxlsx::addStyle(wb, nm, ws, rows = seq_len(nrow(d)) + 1, cols = seq_len(ncol(d)), gridExpand = TRUE)
  }
  openxlsx::saveWorkbook(wb, path, overwrite = TRUE)
}
# the appendix of searches: one section per database and run, with the exact string, as PRISMA-S asks
sr_docx <- function(s, path, title = "Search strategies") {
  run <- function(x, b = FALSE) list(list(x = x, b = b))
  B <- list(list(t = "h", l = 1, runs = run(title), nonum = TRUE),
            list(t = "p", runs = run("The searches below were recorded when they were run. Each string is the exact text used in the database, with the date, the limits and the number of records it returned (PRISMA-S).")))
  L <- sr_log_df(s)
  if (nrow(L)) B <- c(B, list(list(t = "tbl", rows = c(list(lapply(c("Database", "Platform", "Date", "Version", "Records found", "Imported"), function(h) list(runs = run(h, TRUE), head = TRUE))),
    lapply(seq_len(nrow(L)), function(i) lapply(c(L$Database[i], L$Platform[i], sr_day(L$Date[i]), L$Version[i], if (nzchar(L$Hits[i])) L$Hits[i] else "Not reported", if (nzchar(L$Imported[i])) L$Imported[i] else "-"), function(x) list(runs = run(x)))))) ))
  for (r in s$runs) {
    B <- c(B, list(list(t = "h", l = 2, runs = run(sprintf("%s, %s (v%s)", SR_DBS[[r$db]]$name %||% r$db, sr_day(r$at), r$v)), nonum = TRUE),
      list(t = "p", runs = c(run("Platform: ", TRUE), run(r$platform %||% ""))),
      list(t = "p", runs = c(run("Date of search: ", TRUE), run(sr_day(r$at)))),
      list(t = "p", runs = c(run("Limits: ", TRUE), run(if (nzchar(r$filters %||% "")) r$filters else "None"))),
      list(t = "p", runs = c(run("Records: ", TRUE), run(if (identical(r$status, "string")) "Not run here" else sprintf("%s%s", if (is.null(r$hits) || is.na(r$hits)) "Number found not reported" else paste(sr_n(r$hits), "found"), if (!is.null(r$imported) && !is.na(r$imported)) sprintf(", %s imported", sr_n(r$imported)) else "")))),
      list(t = "p", runs = run(r$query %||% ""))))
  }
  if (!length(s$runs)) B <- c(B, list(list(t = "p", runs = run("No search has been marked as used yet."))))
  wr_docx(path, B, list(font = "Calibri", size = 10, lh = 1.15, margin = 1, align = "left", pages = FALSE, lines = FALSE, numbered = FALSE), title = title)
}
# the table of the search for the manuscript (HTML, for Writing)
sr_runs_html <- function(s) {
  if (!length(s$runs)) return("")
  esc <- function(x) htmltools::htmlEscape(as.character(x))
  rows <- vapply(s$runs, function(r) sprintf("<tr><td>%s</td><td>%s</td><td>%s</td><td>%s</td><td>%s</td></tr>", esc(SR_DBS[[r$db]]$name %||% r$db), esc(r$platform %||% ""), esc(sr_day(r$at)), esc(r$query %||% ""), esc(if (identical(r$status, "string")) "Not run here" else if (is.null(r$hits) || is.na(r$hits)) sprintf("%s imported", sr_n(r$imported)) else sr_n(r$hits))), "")
  paste0("<table><thead><tr><th>Database</th><th>Platform</th><th>Date of search</th><th>Search string</th><th>Records</th></tr></thead><tbody>", paste(rows, collapse = ""), "</tbody></table>")
}

# the MeSH heading of a term: the exact heading or the heading an entry term maps to ("lumbago" gives Low Back Pain);
# a plain search is used only when NLM maps the words to a heading. NULL when there is none (nothing is guessed).
SR_MESH_CACHE <- new.env()   # the answers of NLM, kept while the app runs (a heading does not change between two clicks)
sr_mesh_lookup <- function(phrase, strict = FALSE) {
  ck <- paste(strict, tolower(trimws(phrase))); if (exists(ck, envir = SR_MESH_CACHE, inherits = FALSE)) return(get(ck, envir = SR_MESH_CACHE))
  r <- sr_mesh_lookup0(phrase, strict); assign(ck, r, envir = SR_MESH_CACHE); r
}
sr_mesh_lookup0 <- function(phrase, strict = FALSE) {
  ph <- gsub('"', "", trimws(phrase)); if (nchar(ph) < 3) return(NULL)
  one <- function(term) { j <- tryCatch(jsonlite::fromJSON(sr_eutils("esearch.fcgi", list(db = "mesh", term = term, retmode = "json")), simplifyVector = FALSE), error = function(e) NULL)
    if (is.null(j)) return(NULL); list(ids = as.character(unlist(j$esearchresult$idlist)), tr = as.character(j$esearchresult$querytranslation %||% "")) }
  r <- one(sprintf('"%s"[mh]', ph))
  if (is.null(r) || length(r$ids) != 1) {
    if (strict) return(NULL)
    # the heading PubMed itself maps the words to (Automatic Term Mapping), then that exact heading
    j <- tryCatch(jsonlite::fromJSON(sr_eutils("esearch.fcgi", list(db = "pubmed", term = ph, retmax = 0, retmode = "json")), simplifyVector = FALSE), error = function(e) NULL)
    tr <- as.character(j$esearchresult$querytranslation %||% ""); h <- regmatches(tr, regexpr('"[^"]+"\\[MeSH Terms\\]', tr))
    # only when PubMed maps the whole phrase (the phrase itself is one of the alternatives), never one word of it
    if (!length(h) || !grepl(sprintf('"%s"[All Fields]', tolower(ph)), tolower(tr), fixed = TRUE) || !startsWith(trimws(tr), h)) return(NULL)
    r <- one(sub("\\[MeSH Terms\\]$", "[mh]", h)); if (is.null(r) || length(r$ids) != 1) return(NULL)
  }
  s <- tryCatch(jsonlite::fromJSON(sr_eutils("esummary.fcgi", list(db = "mesh", id = r$ids[1], retmode = "json")), simplifyVector = FALSE), error = function(e) NULL)
  x <- s$result[[r$ids[1]]]; if (is.null(x)) return(NULL)
  t <- as.character(unlist(x$ds_meshterms)); if (!length(t) || !grepl("^[A-Z0-9]", t[1])) return(NULL)   # a lower-case name is a subheading (surgery), not a heading
  list(heading = t[1], terms = unique(t))
}

# ---------------------------------------------------------------- building the whole strategy from the PICOT (no AI needed)
# Each concept of the PICOT becomes a block of terms joined with OR: the words written, their acronyms, the MeSH heading
# with its entry terms (the synonyms NLM lists), truncated forms, and the synonyms already confirmed in Screening.
# The population is split into who (neonates, infants) and the condition or procedure (aortic surgery), two blocks joined with AND.
# The design filter is the Cochrane highly sensitive strategy for randomized trials, only when the review includes only trials.
SR_COND_RX <- "\\s+(undergoing|with|who have|who had|who|after|receiving|having|requiring|scheduled for|treated with|treated for|submitted to)\\s+"
sr_acronyms <- function(x) { m <- regmatches(x, gregexpr("\\(([A-Z][A-Za-z0-9-]{1,9})\\)", x))[[1]]; gsub("[()]", "", m) }
sr_phrases <- function(x) {
  x <- gsub("\\([^)]*\\)", " ", as.character(x %||% "")); p <- trimws(unlist(strsplit(x, "[,;/]|\\s+and\\s+|\\s+or\\s+|\\s+versus\\s+|\\s+vs\\.?\\s+", perl = TRUE)))
  p <- gsub("\\s+", " ", p); unique(p[nchar(p) >= 3])
}
sr_trunc <- function(w) {
  if (grepl("[^A-Za-z]", w) || nchar(w) < 5) return(character())
  s <- tolower(sub("(ies|es|s)$", "", w)); s <- sub("(e|y)$", "", s); if (nchar(s) < 4) character() else paste0(s, "*")
}
sr_entry_clean <- function(e, text) {
  e <- vapply(e, function(z) { p <- trimws(strsplit(z, ",")[[1]]); if (length(p) == 2) paste(p[2], p[1]) else if (length(p) > 2) "" else z }, "")
  e <- e[nzchar(e) & lengths(strsplit(e, " ")) <= 5]
  e <- ifelse(grepl("^[A-Z0-9-]{2,}$", e), e, tolower(e))
  e[!duplicated(tolower(e)) & tolower(e) != tolower(text)]
}
# a phrase with its last word truncated ("aortic surg*"), which PubMed and most databases accept inside quotes
sr_phrase_trunc <- function(phrase) { w <- strsplit(trimws(phrase), " ")[[1]]; if (length(w) < 2 || length(w) > 4) return(character()); t <- sr_trunc(w[length(w)]); if (!length(t)) character() else paste(c(tolower(w[-length(w)]), t), collapse = " ") }
SR_GENERIC_MESH <- c("Surgical Procedures, Operative", "Methods", "Therapeutics", "Patients", "Humans", "Body", "Persons", "Population", "Time", "Selection, Genetic", "Pain")
# the headings of the parts of a phrase that has none of its own ("cerebral perfusion" in "selective cerebral perfusion"): possible associations
sr_related_mesh <- function(phrase, lookup = sr_mesh_lookup) {
  w <- strsplit(tolower(trimws(phrase)), " ")[[1]]; w <- w[nchar(w) >= 3]; if (length(w) < 2) return(list())
  subs <- unique(c(if (length(w) >= 3) paste(utils::tail(w, 2), collapse = " "), paste(utils::head(w, 2), collapse = " "), utils::tail(w, 1)))
  out <- list(); for (z in subs) { m <- tryCatch(lookup(z, strict = TRUE), error = function(e) NULL); if (!is.null(m) && !(m$heading %in% SR_GENERIC_MESH)) out[[m$heading]] <- m }
  out
}
# The core concept of a phrase whose first word only narrows it ("chronic low back pain" -> low back pain, "supervised exercise" -> exercise):
# searching the long phrase alone would miss every study that does not use it word for word. Only the first word is dropped,
# and only when what is left is a MeSH heading or one of its entry terms, so the core is a real concept, not a fragment.
sr_core_phrase <- function(phrase, lookup = sr_mesh_lookup) {
  w <- strsplit(trimws(phrase), "\\s+")[[1]]; if (length(w) < 2) return(NULL)
  rest <- paste(w[-1], collapse = " "); if (nchar(rest) < 4) return(NULL)
  m <- tryCatch(lookup(rest, strict = TRUE), error = function(e) NULL); if (is.null(m) || m$heading %in% SR_GENERIC_MESH) return(NULL)
  list(core = tolower(rest), m = m)
}
sr_concept_term <- function(phrase, acr = character(), lookup = sr_mesh_lookup, strict = FALSE) {
  m <- tryCatch(lookup(phrase, strict = strict), error = function(e) NULL)
  core <- if (is.null(m) && !strict) sr_core_phrase(phrase, lookup) else NULL
  if (!is.null(core)) m <- core$m
  # the entry terms are synonyms of the heading: they are added only when the phrase (or its core) is that heading or one of its entry terms
  key <- if (!is.null(core)) core$core else phrase
  same <- !is.null(m) && tolower(key) %in% tolower(c(m$heading, m$terms, sr_entry_clean(m$terms, "")))
  syn <- c(acr, if (!is.null(core)) core$core, if (same) sr_entry_clean(m$terms, key),
           if (!grepl(" ", key)) sr_trunc(key) else sr_phrase_trunc(key), if (!grepl(" ", phrase)) sr_trunc(phrase) else sr_phrase_trunc(phrase))
  syn <- syn[!duplicated(tolower(syn)) & tolower(syn) != tolower(phrase)]
  sr_term(tolower(phrase), if (!is.null(m)) "both" else "free", "tiab", utils::head(syn, 16), mesh = if (!is.null(m)) m$heading else "")
}
sr_add_terms <- function(terms, words) {   # words become terms of their own, unless the block already has them
  have <- tolower(unlist(lapply(terms, function(t) c(t$text, unlist(t$syn)))))
  for (w in words) { w <- trimws(w); if (nchar(w) < 2 || tolower(w) %in% have) next; terms[[length(terms) + 1]] <- sr_term(if (grepl("^[A-Z0-9-]{2,}$", w)) w else tolower(w)); have <- c(have, tolower(w)) }
  terms
}
sr_syn_list <- function(q, k) { v <- trimws(strsplit(as.character(q[[paste0("syn_", k)]] %||% ""), "|", fixed = TRUE)[[1]]); v[nzchar(v)] }
SR_RCT_TERMS <- function() list(
  sr_term("randomized controlled trial", "free", "pt"), sr_term("controlled clinical trial", "free", "pt"),
  sr_term("randomized", "free", "tiab", c("randomised")), sr_term("placebo", "free", "tiab"),
  sr_term("clinical trials as topic", "ctrl", "tiab", mesh = "Clinical Trials as Topic"), sr_term("randomly", "free", "tiab"), sr_term("trial", "free", "ti"))
# a block from its phrases and its confirmed synonyms: every one looked up in MeSH, then the related headings of those without one
sr_build_block <- function(phrases, syns = character(), acr = list(), lookup = sr_mesh_lookup, tick = function() NULL) {
  terms <- list(); seen <- character()
  for (ph in unique(c(phrases, syns))) { k <- tolower(ph); if (k %in% seen || nchar(ph) < 2) next
    # the words of the PICOT get the full lookup; the synonyms from Screening only the exact heading (faster, and they are already chosen)
    t <- if (grepl("^[A-Z0-9-]{2,6}$", ph)) sr_term(ph) else sr_concept_term(ph, acr[[ph]] %||% character(), lookup = lookup, strict = !(ph %in% phrases)); tick()
    have <- tolower(unlist(lapply(terms, function(z) c(z$text, unlist(z$syn)))))
    if (k %in% have) next
    sy <- unlist(t$syn); t$syn <- as.list(sy[!tolower(sy) %in% have])   # a synonym is written once in the block
    if (nzchar(t$mesh %||% "") && t$mesh %in% vapply(terms, function(z) z$mesh %||% "", "")) { t$mesh <- ""; t$kind <- "free" }   # and a heading too
    terms[[length(terms) + 1]] <- t; seen <- c(seen, k, tolower(unlist(t$syn))) }
  heads <- vapply(terms, function(z) z$mesh %||% "", "")
  for (t in terms) if (!nzchar(t$mesh %||% "") && grepl(" ", t$text) && tolower(t$text) %in% tolower(phrases)) { rel <- sr_related_mesh(t$text, lookup = lookup); tick()
    for (h in names(rel)) if (!h %in% heads) { heads <- c(heads, h); terms[[length(terms) + 1]] <- sr_term(tolower(h), "ctrl", "tiab", mesh = h) } }
  terms
}
SR_GENERIC_WHO <- "^(adults?|patients?|people|persons?|participants?|individuals?|subjects?|men|women|humans?|adult patients?)$"
sr_autobuild <- function(q, lookup = sr_mesh_lookup, progress = NULL) {
  B <- stats::setNames(lapply(SR_BLOCKS, function(b) list(terms = list())), vapply(SR_BLOCKS, `[[`, "", "id")); notes <- character()
  step <- 0; tick <- function() { step <<- step + 1; if (is.function(progress)) progress(min(0.95, step / 40)) }
  # population: who, and the condition or procedure
  p <- trimws(q$p %||% ""); who <- p; cond <- ""
  sp <- regexpr(SR_COND_RX, tolower(p), perl = TRUE)
  if (sp > 0) { who <- substr(p, 1, sp - 1); cond <- substr(p, sp + attr(sp, "match.length"), nchar(p)) }
  cw <- unique(c(tolower(unlist(strsplit(cond, "[^A-Za-z]+"))), "surgery", "surgical", "repair", "reconstruction", "procedure", "operation", "norwood"))
  cw <- cw[nchar(cw) >= 4]
  sp_syn <- sr_syn_list(q, "p"); is_cond <- vapply(sp_syn, function(z) nzchar(cond) && any(vapply(cw, function(w) grepl(w, tolower(z), fixed = TRUE), TRUE)), TRUE)
  wph <- sr_phrases(who); generic <- length(wph) > 0 && all(grepl(SR_GENERIC_WHO, tolower(wph)))
  if (nzchar(cond) && generic) {   # "adults with low back pain": the condition is the population; age words would only lose studies
    B$p$terms <- sr_build_block(sr_phrases(cond), sp_syn, lookup = lookup, tick = tick)
    notes <- c(notes, sprintf("\"%s\" is left out: words like adults or patients are often missing from abstracts. The population block searches the condition (%s).", trimws(who), trimws(cond)))
  } else {
    B$p$terms <- sr_build_block(wph, sp_syn[!is_cond], lookup = lookup, tick = tick)
    if (nzchar(cond)) { B$s$terms <- sr_build_block(sr_phrases(cond), sp_syn[is_cond], lookup = lookup, tick = tick)
      notes <- c(notes, sprintf("The population has two concepts, who (%s) and the condition or procedure (%s): each is a block, joined with AND.", trimws(gsub("\\([^)]*\\)", "", who)), trimws(cond))) }
  }
  # intervention, with its acronyms and its confirmed synonyms; an active comparator joins it (OR)
  i <- q$i %||% ""; cc <- trimws(q$c %||% ""); active <- nzchar(cc) && !grepl("placebo|usual care|standard care|no treatment|no intervention|control|sham|waiting list|nothing", tolower(cc))
  acr <- list(); pi <- sr_phrases(i); if (length(pi)) acr[[pi[1]]] <- sr_acronyms(i)
  pc <- if (active) sr_phrases(cc) else character(); if (length(pc)) acr[[pc[1]]] <- sr_acronyms(cc)
  B$i$terms <- sr_build_block(c(pi, pc), c(sr_syn_list(q, "i"), if (active) sr_syn_list(q, "c")), acr, lookup = lookup, tick = tick)
  if (active) notes <- c(notes, sprintf("The comparator (%s) is an active treatment, so its terms are in the intervention block, joined with OR: a study that names only one of the two is still found. The comparator block stays empty.", cc))
  else if (nzchar(cc)) notes <- c(notes, "The comparator is placebo, usual care or no treatment: it is left out of the search, as the Cochrane Handbook advises, because abstracts often do not name it.")
  if (nzchar(trimws(q$o %||% ""))) notes <- c(notes, "The outcomes are left out of the search on purpose: many abstracts do not name every outcome, so searching by outcome loses studies (Cochrane Handbook, chapter 4).")
  n_rel <- sum(vapply(B, function(b) sum(vapply(b$terms, function(t) identical(t$kind, "ctrl"), TRUE)), 0L))
  if (n_rel) notes <- c(notes, sprintf("%d related MeSH %s added for words that have no heading of their own (for example, a heading for one part of a phrase). Remove any that is too broad.", n_rel, if (n_rel == 1) "heading was" else "headings were"))
  # design
  t <- tolower(q$t %||% ""); rct <- grepl("random|rct|controlled trial", t); obs <- grepl("cohort|observational|case.control|cross.sectional|registry|retrospective|prospective|non.random", t)
  if (rct && !obs) { B$d$terms <- SR_RCT_TERMS(); notes <- c(notes, "Design: the Cochrane highly sensitive search strategy for randomized trials (sensitivity-maximizing version, PubMed). In CENTRAL it is not needed and can be removed by hand.") }
  else if (rct && obs) notes <- c(notes, "Your review includes randomized and observational studies, so no design filter is used: a filter would lose eligible designs.")
  if (grepl("animal|pig|rat|mice|mouse|sheep|ovine|lamb|piglet|canine|dog", tolower(q$x %||% ""))) notes <- c(notes, "Animal studies are on your Leave out list: tick Human studies only in Protocol, section 7, instead of adding NOT terms, which would also remove human studies that mention animals.")
  if (is.function(progress)) progress(1)
  list(blocks = B, notes = notes)
}

# MeSH frequency analysis: the headings most used in the records the strategy finds (the most relevant 200 in PubMed)
# that are not in the strategy yet. Information specialists use it to find the associated terms a strategy misses.
SR_CHECKTAGS <- c("Humans", "Animals", "Male", "Female", "Aged", "Aged, 80 and over", "Adult", "Middle Aged", "Child", "Child, Preschool", "Adolescent", "Young Adult",
  "Retrospective Studies", "Prospective Studies", "Treatment Outcome", "Time Factors", "Risk Factors", "Follow-Up Studies", "Cohort Studies", "Pregnancy", "Infant", "Infant, Newborn")
sr_mesh_frequency <- function(v, n = 200, top = 15) {
  q <- sr_string(v, "pubmed"); if (!nzchar(q)) return(list())
  j <- jsonlite::fromJSON(sr_eutils("esearch.fcgi", list(db = "pubmed", term = q, retmax = n, sort = "relevance", retmode = "json")), simplifyVector = FALSE)
  ids <- as.character(unlist(j$esearchresult$idlist)); if (length(ids) < 5) return(list())
  txt <- sr_eutils("efetch.fcgi", list(db = "pubmed", id = paste(ids, collapse = ","), rettype = "medline", retmode = "text"))
  ln <- strsplit(txt, "\n", fixed = TRUE)[[1]]; recs <- cumsum(startsWith(ln, "PMID-"))
  mh <- ln[startsWith(ln, "MH  - ")]; rid <- recs[startsWith(ln, "MH  - ")]
  h <- trimws(sub("/.*$", "", gsub("\\*", "", sub("^MH  - ", "", mh))))
  d <- unique(data.frame(r = rid, h = h, stringsAsFactors = FALSE)); cnt <- sort(table(d$h), decreasing = TRUE)
  have <- unique(unlist(lapply(c(v$blocks, list(list(terms = v$not))), function(b) vapply(b$terms, function(t) t$mesh %||% "", ""))))
  cnt <- cnt[!names(cnt) %in% c(SR_CHECKTAGS, have)]
  nrec <- length(unique(recs[recs > 0])); cnt <- utils::head(cnt[cnt >= max(3, ceiling(nrec * 0.05))], top)
  lapply(names(cnt), function(x) list(heading = x, n = as.integer(cnt[[x]]), of = nrec))
}

# The frequent headings that belong to a block by their own words ("Exercise Therapy" shares "exercise" with the intervention block)
# are added to that block; the rest stay as suggestions for the person to place or leave out.
SR_ANCHOR_STOP <- c("pain", "therapy", "therapies", "disease", "diseases", "care", "patients", "patient", "treatment", "studies", "study", "trial", "trials", "methods", "outcome", "outcomes", "health", "clinical", "controlled", "randomized", "chronic", "acute", "human", "humans", "body", "time", "surgery", "surgical", "procedure", "operation", "repair", "reconstruction", "technique", "method")
sr_anchor_assoc <- function(v, assoc) {
  words <- function(x) { x <- as.character(unlist(x)); if (!length(x)) return(character()); w <- unique(tolower(unlist(strsplit(x, "[^A-Za-z]+")))); w <- sub("s$", "", w); w[nchar(w) >= 4 & !w %in% SR_ANCHOR_STOP] }
  bw <- lapply(v$blocks, function(b) words(unlist(lapply(b$terms, function(t) c(t$text, t$mesh)))))
  added <- character(); keep <- list()
  for (z in assoc) {
    hw <- words(z$heading); hit <- names(bw)[vapply(bw, function(w) length(intersect(hw, w)) > 0, TRUE)]
    hit <- setdiff(hit, "d")   # the design filter is a validated set: never extended this way
    if (length(hit) == 1) { b <- hit; v$blocks[[b]]$terms[[length(v$blocks[[b]]$terms) + 1]] <- sr_term(tolower(z$heading), "ctrl", "tiab", mesh = z$heading); added <- c(added, sprintf("%s (%d of %d records)", z$heading, z$n, z$of)) }
    else keep[[length(keep) + 1]] <- z
  }
  list(v = v, assoc = keep, added = added)
}
