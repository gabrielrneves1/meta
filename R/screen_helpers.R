# Screening: reading reference files (RIS, PubMed/MEDLINE, BibTeX, Web of Science, CSV), finding duplicates,
# combining the decisions of the reviewers and counting what the PRISMA diagram needs.
# Everything here is plain R so it can be tested without the app.

SCR_COLS <- c("title", "abstract", "authors", "year", "journal", "doi", "pmid", "keywords", "url")

scr_blank <- function() {
  df <- as.data.frame(stats::setNames(replicate(length(SCR_COLS), character(), simplify = FALSE), SCR_COLS), stringsAsFactors = FALSE)
  df
}

scr_read_lines <- function(path) {
  x <- readLines(path, warn = FALSE, encoding = "UTF-8")
  if (any(!validUTF8(x))) x <- iconv(readLines(path, warn = FALSE, encoding = "latin1"), "latin1", "UTF-8", sub = "")
  sub("^﻿", "", x)
}

.scr_first <- function(l, tags) { for (t in tags) if (!is.null(l[[t]]) && any(nzchar(l[[t]]))) return(trimws(l[[t]][nzchar(l[[t]])][1])); "" }
.scr_all <- function(l, tags, sep = "; ") { v <- unlist(l[tags], use.names = FALSE); v <- trimws(v[nzchar(trimws(v))]); paste(unique(v), collapse = sep) }
.scr_year <- function(x) { m <- regmatches(x, regexpr("(19|20)[0-9]{2}", x)); if (length(m)) m else "" }

# ---------------------------------------------------------------- RIS
scr_parse_ris <- function(lines) {
  recs <- list(); cur <- NULL; last <- NULL
  for (ln in lines) {
    m <- regmatches(ln, regexec("^([A-Z][A-Z0-9])  -(?: (.*))?$", ln, perl = TRUE))[[1]]
    if (length(m) >= 2) {
      tag <- m[2]; val <- if (length(m) >= 3) trimws(m[3]) else ""
      if (tag == "ER") { if (!is.null(cur)) recs[[length(recs) + 1]] <- cur; cur <- NULL; last <- NULL; next }
      if (tag == "TY") { if (!is.null(cur)) recs[[length(recs) + 1]] <- cur; cur <- list() }
      if (is.null(cur)) cur <- list()
      cur[[tag]] <- c(cur[[tag]], val); last <- tag
    } else if (!is.null(cur) && !is.null(last) && nzchar(trimws(ln))) {
      k <- length(cur[[last]]); cur[[last]][k] <- paste(cur[[last]][k], trimws(ln))
    }
  }
  if (!is.null(cur) && length(cur)) recs[[length(recs) + 1]] <- cur
  rows <- lapply(recs, function(l) {
    doi <- .scr_first(l, c("DO", "DI")); if (!nzchar(doi)) { u <- .scr_all(l, c("UR", "L1", "L2", "M3")); mm <- regmatches(u, regexpr("10\\.[0-9]{4,9}/[^ ;]+", u)); if (length(mm)) doi <- mm }
    data.frame(title = .scr_first(l, c("TI", "T1", "CT")), abstract = .scr_first(l, c("AB", "N2")), authors = .scr_all(l, c("AU", "A1", "A2")),
               year = .scr_year(.scr_first(l, c("PY", "Y1", "DA", "Y2"))), journal = .scr_first(l, c("JO", "JF", "T2", "JA", "J2")),
               doi = doi, pmid = "", keywords = .scr_all(l, "KW"), url = .scr_first(l, "UR"), stringsAsFactors = FALSE)
  })
  if (!length(rows)) scr_blank() else do.call(rbind, rows)
}

# ---------------------------------------------------------------- PubMed / MEDLINE (.nbib, "PubMed" format)
scr_parse_medline <- function(lines) {
  recs <- list(); cur <- NULL; last <- NULL
  for (ln in lines) {
    m <- regmatches(ln, regexec("^([A-Z][A-Z0-9]{1,3}) *- (.*)$", ln, perl = TRUE))[[1]]
    if (length(m) == 3) {
      tag <- m[2]; val <- trimws(m[3])
      if (tag == "PMID") { if (!is.null(cur)) recs[[length(recs) + 1]] <- cur; cur <- list() }
      if (is.null(cur)) cur <- list()
      cur[[tag]] <- c(cur[[tag]], val); last <- tag
    } else if (!is.null(cur) && !is.null(last) && grepl("^ {4,}", ln) && nzchar(trimws(ln))) {
      k <- length(cur[[last]]); cur[[last]][k] <- paste(cur[[last]][k], trimws(ln))
    }
  }
  if (!is.null(cur) && length(cur)) recs[[length(recs) + 1]] <- cur
  rows <- lapply(recs, function(l) {
    ids <- c(l$LID, l$AID); d <- ids[grepl("\\[doi\\]", ids)]; doi <- if (length(d)) trimws(sub("\\s*\\[doi\\].*", "", d[1])) else ""
    data.frame(title = .scr_first(l, "TI"), abstract = .scr_first(l, "AB"), authors = .scr_all(l, c("AU", "FAU")[1]),
               year = .scr_year(.scr_first(l, c("DP", "DEP", "DA"))), journal = .scr_first(l, c("TA", "JT")),
               doi = doi, pmid = .scr_first(l, "PMID"), keywords = .scr_all(l, c("OT", "MH")), url = "", stringsAsFactors = FALSE)
  })
  if (!length(rows)) scr_blank() else do.call(rbind, rows)
}

# ---------------------------------------------------------------- Web of Science tagged text ("Plain text" / "Other file formats")
scr_parse_wos <- function(lines) {
  recs <- list(); cur <- NULL; last <- NULL
  for (ln in lines) {
    if (grepl("^ER\\s*$", ln)) { if (!is.null(cur)) recs[[length(recs) + 1]] <- cur; cur <- NULL; last <- NULL; next }
    m <- regmatches(ln, regexec("^([A-Z][A-Z0-9]) (.*)$", ln, perl = TRUE))[[1]]
    if (length(m) == 3) {
      tag <- m[2]; if (tag == "PT") cur <- list(); if (is.null(cur)) cur <- list()
      cur[[tag]] <- c(cur[[tag]], trimws(m[3])); last <- tag
    } else if (!is.null(cur) && !is.null(last) && grepl("^   ", ln)) {
      cur[[last]] <- c(cur[[last]], trimws(ln))
    }
  }
  rows <- lapply(recs, function(l) {
    data.frame(title = paste(l$TI, collapse = " "), abstract = paste(l$AB, collapse = " "), authors = paste(unlist(l[c("AU")]), collapse = "; "),
               year = .scr_year(.scr_first(l, c("PY", "PD"))), journal = .scr_first(l, c("SO", "JI")), doi = .scr_first(l, "DI"), pmid = .scr_first(l, "PM"),
               keywords = paste(unlist(l[c("DE")]), collapse = " "), url = "", stringsAsFactors = FALSE)
  })
  if (!length(rows)) scr_blank() else do.call(rbind, rows)
}

# ---------------------------------------------------------------- BibTeX
scr_parse_bibtex <- function(lines) {
  txt <- paste(lines, collapse = "\n")
  parts <- strsplit(txt, "(?m)^\\s*@", perl = TRUE)[[1]]
  parts <- parts[grepl("^[A-Za-z]+\\s*[{(]", parts) & !grepl("^(comment|string|preamble)", parts, ignore.case = TRUE)]
  rx <- "([A-Za-z_]+)\\s*=\\s*(\\{(?:[^{}]++|(?2))*\\}|\"[^\"]*\"|[0-9A-Za-z]+)"
  clean <- function(v) { v <- sub("^\\{(.*)\\}$", "\\1", v, perl = TRUE); v <- sub("^\"(.*)\"$", "\\1", v); v <- gsub("[{}]", "", v); v <- gsub("\\\\&", "&", v); trimws(gsub("\\s+", " ", v)) }
  rows <- lapply(parts, function(e) {
    mm <- regmatches(e, gregexpr(rx, e, perl = TRUE))[[1]]
    f <- list(); for (x in mm) { k <- tolower(sub("\\s*=.*$", "", x)); f[[k]] <- clean(sub("^[^=]*=\\s*", "", x)) }
    g <- function(k) if (!is.null(f[[k]])) f[[k]] else ""
    au <- g("author"); if (nzchar(au)) au <- paste(trimws(strsplit(au, "\\s+and\\s+")[[1]]), collapse = "; ")
    doi <- g("doi"); if (!nzchar(doi)) { mm2 <- regmatches(g("url"), regexpr("10\\.[0-9]{4,9}/[^ ;]+", g("url"))); if (length(mm2)) doi <- mm2 }
    data.frame(title = g("title"), abstract = g("abstract"), authors = au, year = .scr_year(g("year")),
               journal = if (nzchar(g("journal"))) g("journal") else g("booktitle"), doi = doi, pmid = g("pmid"),
               keywords = g("keywords"), url = g("url"), stringsAsFactors = FALSE)
  })
  if (!length(rows)) scr_blank() else do.call(rbind, rows)
}

# ---------------------------------------------------------------- CSV / TSV (Scopus, PubMed CSV, Embase, Rayyan, Zotero exports ...)
SCR_CSV_MAP <- list(
  title = c("title", "articletitle", "ti", "documenttitle", "primarytitle", "papertitle"),
  abstract = c("abstract", "ab", "abstractnote", "abstracttext"),
  authors = c("authors", "author", "au", "authornames", "authorfullnames", "authorsfullnames"),
  year = c("year", "publicationyear", "py", "pubyear", "yearpublished", "publicationdate", "date", "pubdate"),
  journal = c("journal", "journalbook", "sourcetitle", "source", "so", "journaltitle", "publicationtitle", "secondarytitle", "publication"),
  doi = c("doi", "di", "digitalobjectidentifier"),
  pmid = c("pmid", "pubmedid", "pubmedidentifier"),
  keywords = c("keywords", "authorkeywords", "de", "mesh", "indexkeywords", "manualtags", "automatictags"),
  url = c("url", "link", "documenturl"))

scr_parse_csv <- function(path) {
  first <- readLines(path, n = 1, warn = FALSE, encoding = "UTF-8")
  sep <- c(",", ";", "\t")[which.max(c(lengths(regmatches(first, gregexpr(",", first))), lengths(regmatches(first, gregexpr(";", first))), lengths(regmatches(first, gregexpr("\t", first)))))]
  enc <- if (all(validUTF8(readLines(path, warn = FALSE, encoding = "UTF-8")))) "UTF-8" else "latin1"
  d <- utils::read.table(path, header = TRUE, sep = sep, quote = "\"", comment.char = "", fill = TRUE, check.names = FALSE,
                         stringsAsFactors = FALSE, fileEncoding = if (enc == "latin1") "latin1" else "UTF-8-BOM", colClasses = "character", na.strings = character(), strip.white = TRUE)
  key <- gsub("[^a-z0-9]", "", tolower(names(d)))
  out <- scr_blank()[rep(NA_integer_, nrow(d)), , drop = FALSE]; rownames(out) <- NULL
  for (col in SCR_COLS) {
    hit <- match(SCR_CSV_MAP[[col]], key); hit <- hit[!is.na(hit)]
    out[[col]] <- if (length(hit)) d[[hit[1]]] else ""
  }
  out$year <- vapply(out$year, .scr_year, "")
  out$doi <- ifelse(grepl("10\\.[0-9]{4,9}/", out$doi), sub("^.*(10\\.[0-9]{4,9}/\\S+).*$", "\\1", out$doi), "")
  if (!any(nzchar(out$title))) stop("No column with the titles was found. The first row must have headers such as Title, Abstract, Authors, Year, DOI.")
  out
}

# ---------------------------------------------------------------- entry point
scr_detect_format <- function(path, name = basename(path)) {
  ext <- tolower(tools::file_ext(name))
  if (ext %in% c("csv", "tsv")) return("csv")
  if (ext == "bib") return("bibtex")
  if (ext == "nbib") return("medline")
  head <- paste(utils::head(readLines(path, n = 60, warn = FALSE, encoding = "UTF-8"), 60), collapse = "\n")
  if (grepl("(^|\n)TY  - ", head)) "ris"
  else if (grepl("(^|\n)PMID- ", head)) "medline"
  else if (grepl("(^|\n)(FN|VR) ", head) && grepl("(^|\n)PT ", head)) "wos"
  else if (grepl("(^|\n)@[A-Za-z]+\\s*\\{", head)) "bibtex"
  else if (grepl(",|;|\t", head) && ext %in% c("txt", "")) "csv"
  else "unknown"
}

scr_read_file <- function(path, name = basename(path)) {
  fmt <- scr_detect_format(path, name)
  if (fmt == "unknown") stop(sprintf("Could not recognize the format of %s. Use RIS, PubMed (.nbib), BibTeX (.bib), Web of Science (.txt) or CSV.", name))
  d <- if (fmt == "csv") scr_parse_csv(path) else {
    ln <- scr_read_lines(path)
    switch(fmt, ris = scr_parse_ris(ln), medline = scr_parse_medline(ln), wos = scr_parse_wos(ln), bibtex = scr_parse_bibtex(ln))
  }
  d[] <- lapply(d, function(x) { x <- as.character(x); x[is.na(x)] <- ""; trimws(gsub("\\s+", " ", x)) })
  d <- d[nzchar(d$title) | nzchar(d$abstract), , drop = FALSE]
  if (!nrow(d)) stop(sprintf("No records were found in %s.", name))
  d$title[!nzchar(d$title)] <- "(no title)"
  d$doi <- scr_doi(d$doi)
  attr(d, "format") <- fmt
  rownames(d) <- NULL
  d
}

# ---------------------------------------------------------------- duplicates
scr_doi <- function(x) {
  x <- tolower(trimws(x)); x <- sub("^https?://(dx\\.)?doi\\.org/", "", x); x <- sub("^doi:?\\s*", "", x); x <- sub("[.,;]+$", "", x)
  ifelse(grepl("^10\\.", x), x, "")
}
scr_norm <- function(x) { y <- suppressWarnings(iconv(tolower(x), to = "ASCII//TRANSLIT", sub = "")); y[is.na(y)] <- tolower(x[is.na(y)]); gsub("[^a-z0-9]", "", y) }

# Returns one row per record that belongs to a group: id, grp, why. Records are matched on DOI, PubMed ID, identical title, or a very similar title
# (so a typo or a trailing full stop does not hide a copy). Two records with different DOIs are never joined on similarity alone.
scr_find_dups <- function(rec, ids = rec$id, fuzzy = 0.94) {
  n <- nrow(rec); if (n < 2) return(data.frame(id = integer(), grp = integer(), why = character()))
  par <- seq_len(n); reason <- rep(NA_character_, n)
  find <- function(i) { while (par[i] != i) { par[i] <<- par[par[i]]; i <- par[i] }; i }
  rank <- c("Same DOI" = 1, "Same PubMed ID" = 2, "Same title" = 3, "Similar title" = 4)
  unite <- function(a, b, why) { ra <- find(a); rb <- find(b); if (ra == rb) return(); par[rb] <<- ra
    reason[ra] <<- { r1 <- reason[ra]; r2 <- reason[rb]; c(r1, r2, why)[order(c(rank[r1], rank[r2], rank[why]))[1]] } }
  yr <- suppressWarnings(as.integer(rec$year)); tn <- scr_norm(rec$title); doi <- rec$doi
  samekey <- function(key, why, ok = rep(TRUE, n)) {
    idx <- which(nzchar(key) & ok); if (length(idx) < 2) return(invisible())
    for (g in split(idx, key[idx])) if (length(g) > 1) for (j in g[-1]) unite(g[1], j, why)
  }
  samekey(doi, "Same DOI")
  samekey(ifelse(nzchar(rec$pmid), rec$pmid, ""), "Same PubMed ID")
  samekey(tn, "Same title", ok = nchar(tn) >= 20)
  near <- function(i, j) { (is.na(yr[i]) || is.na(yr[j]) || abs(yr[i] - yr[j]) <= 1) && !(nzchar(doi[i]) && nzchar(doi[j]) && doi[i] != doi[j]) }
  for (blk in list(substr(tn, 1, 8), substring(tn, pmax(1, nchar(tn) - 7)))) {
    idx <- which(nchar(tn) >= 25); if (length(idx) < 2) next
    for (g in split(idx, blk[idx])) {
      if (length(g) < 2 || length(g) > 400) next
      m <- utils::adist(tn[g]); L <- outer(nchar(tn[g]), nchar(tn[g]), pmax); sim <- 1 - m / L
      w <- which(sim >= fuzzy & upper.tri(sim), arr.ind = TRUE)
      for (k in seq_len(nrow(w))) { a <- g[w[k, 1]]; b <- g[w[k, 2]]; if (find(a) != find(b) && near(a, b)) unite(a, b, "Similar title") }
    }
  }
  root <- vapply(seq_len(n), find, 1L); tab <- table(root); keep <- as.integer(names(tab)[tab > 1])
  if (!length(keep)) return(data.frame(id = integer(), grp = integer(), why = character()))
  sel <- which(root %in% keep)
  data.frame(id = ids[sel], grp = as.integer(factor(root[sel])), why = reason[root[sel]], stringsAsFactors = FALSE)
}

# Find the duplicates among the records and put them in groups for the reviewer. Every record that is not removed or marked
# "not a duplicate" is compared, including the ones already in a group waiting for a decision, so a copy imported later is
# always found. Decisions taken before never change: a new copy of a merged study joins its group as "pending"; when two groups
# merged before turn out to be the same study they become one, the first record kept stays kept and the other waits for a decision.
# Returns list(r = records, n = number of groups created or changed).
scr_dedup <- function(r) {
  elig <- which(!(r$state %in% c("removed", "cleared")))
  if (length(elig) < 2) return(list(r = r, n = 0L))
  res <- scr_find_dups(r[elig, , drop = FALSE], ids = r$id[elig])
  if (!nrow(res)) return(list(r = r, n = 0L))
  base <- max(c(0L, r$grp), na.rm = TRUE); n <- 0L
  for (g in unique(res$grp)) {
    mem <- res[res$grp == g, , drop = FALSE]; ix <- match(mem$id, r$id); cur <- r$grp[ix]
    if (all(!is.na(cur)) && length(unique(cur)) == 1) next   # already together
    old <- unique(cur[!is.na(cur)])
    sib <- which(r$grp %in% old & !(r$state %in% "cleared"))
    all_ix <- union(ix, sib); gid <- if (length(old)) old[1] else base + g
    fresh <- all_ix[!(r$state[all_ix] %in% c("kept", "removed", "pending"))]
    r$state[fresh] <- "pending"; r$why[fresh] <- mem$why[1]
    r$grp[all_ix] <- gid; if (!length(old)) r$why[all_ix] <- mem$why[1]
    k <- all_ix[r$state[all_ix] %in% "kept"]; if (length(k) > 1) { k <- k[order(r$id[k])]; r$state[k[-1]] <- "pending" }
    n <- n + 1L
  }
  list(r = r, n = n)
}

# which record to keep by default: the one with the longest abstract, then one that has a DOI, then the first imported
scr_suggest_keep <- function(rec) {
  o <- order(-nchar(rec$abstract), -(nzchar(rec$doi)), rec$id); rec$id[o[1]]
}

# ---------------------------------------------------------------- decisions
SCR_DEC_COLS <- c("id", "reviewer", "stage", "decision", "reason", "tags", "note", "time")
scr_dec_blank <- function() data.frame(id = integer(), reviewer = character(), stage = character(), decision = character(), reason = character(),
                                       tags = character(), note = character(), time = character(), stringsAsFactors = FALSE)

# One verdict per record: "include", "maybe", "exclude", "conflict" (one reviewer excludes, the other does not) or "pending" (waiting for a reviewer).
# "(resolved)" is the reviewer name used when a conflict is settled by hand. Maybe goes on to the full-text stage together with include.
scr_status <- function(ids, dec, stage, reviewers, n_rev = 1) {
  d <- dec[dec$stage == stage & nzchar(dec$decision) & dec$id %in% ids, , drop = FALSE]
  out <- rep("pending", length(ids)); names(out) <- ids
  if (!nrow(d)) return(out)
  res <- d[d$reviewer == "(resolved)", , drop = FALSE]
  d <- d[d$reviewer != "(resolved)", , drop = FALSE]
  if (nrow(d)) {
    by <- split(d$decision, d$id)
    st <- vapply(by, function(v) {
      if (length(v) < n_rev) return("pending")
      if (all(v == "exclude")) "exclude" else if (any(v == "exclude")) "conflict" else if (any(v == "maybe")) "maybe" else "include"
    }, "")
    out[names(st)] <- st
  }
  if (nrow(res)) out[as.character(res$id)] <- res$decision
  out
}

# the PRISMA numbers that screening can supply. ft = table with id, study, pdf, nr (full text could not be found)
scr_counts <- function(sources, rec, dec, n_rev = 1, reviewers = character(), ft = NULL) {
  active <- rec[is.na(rec$state) | rec$state != "removed", , drop = FALSE]
  st <- if (nrow(active)) scr_status(active$id, dec, "ta", reviewers, n_rev) else character()
  fwd <- names(st)[st %in% c("include", "maybe")]
  nr_ids <- if (!is.null(ft) && nrow(ft)) as.character(ft$id[ft$nr %in% TRUE]) else character()
  nr_ids <- intersect(nr_ids, fwd)
  read <- setdiff(fwd, nr_ids)
  fs <- if (length(read)) scr_status(as.integer(read), dec, "ft", reviewers, n_rev) else character()
  lv <- c("include", "maybe", "exclude", "conflict", "pending")
  list(identified = sum(sources$n), by_source = sources, removed = sum(!is.na(rec$state) & rec$state == "removed"),
       pending_groups = length(unique(rec$grp[!is.na(rec$state) & rec$state == "pending"])),
       screened = nrow(active), ta = table(factor(st, lv)),
       to_full_text = length(fwd), not_retrieved = length(nr_ids), read = length(read),
       ft = table(factor(fs, c("include", "exclude", "conflict", "pending"))), included_ids = as.integer(names(fs)[fs == "include"]),
       # a study in the meta-analysis is always in the review; a study in the review only is not in the meta-analysis
       ma_ids = { ids <- as.integer(names(fs)[fs == "include"]); if (is.null(ft) || !nrow(ft)) ids else ids[!(ids %in% ft$id[ft$ma %in% FALSE])] },
       ma_n = { ids <- as.integer(names(fs)[fs == "include"]); if (is.null(ft) || !nrow(ft)) length(ids) else sum(!(ids %in% ft$id[ft$ma %in% FALSE])) },
       review_only_n = { ids <- as.integer(names(fs)[fs == "include"]); if (is.null(ft) || !nrow(ft)) 0L else sum(ids %in% ft$id[ft$ma %in% FALSE]) },
       ft_reasons = scr_final_reasons(dec, "ft", as.integer(names(fs)[fs == "exclude"])))
}

# the reason counted for each excluded record: the one written when a conflict was settled, otherwise the first reviewer's
scr_final_reasons <- function(dec, stage, ids) {
  d <- dec[dec$stage == stage & dec$decision == "exclude" & dec$id %in% ids & nzchar(dec$reason), , drop = FALSE]
  if (!nrow(d)) return(stats::setNames(integer(), character()))
  d <- d[order(d$reviewer != "(resolved)"), , drop = FALSE]; d <- d[!duplicated(d$id), , drop = FALSE]
  missing <- length(ids) - nrow(d)
  tb <- sort(table(d$reason), decreasing = TRUE); out <- stats::setNames(as.integer(tb), names(tb))
  if (missing > 0) out <- c(out, "No reason given" = missing)
  out
}

# the name that links a record to its PDF and its data: first author's surname and year, which the user can change
scr_default_study <- function(authors, year) {
  a <- trimws(sub(";.*$", "", authors)); a <- trimws(sub(",.*$", "", a))
  if (grepl(" ", a) && !grepl(",", authors)) {
    w <- strsplit(a, " ")[[1]]
    # PubMed and MEDLINE write "Surname AB" (the initials last); other files write "First Surname"
    a <- if (length(w) > 1 && grepl("^([A-Z]\\.?-?){1,4}$", w[length(w)])) paste(w[-length(w)], collapse = " ") else w[length(w)]
  }
  nm <- trimws(paste(a, year)); if (nzchar(nm)) nm else "Study"
}

scr_tag_counts <- function(dec, stage = "ta", me = NULL) {
  d <- dec[dec$stage == stage & nzchar(dec$tags), , drop = FALSE]; if (!is.null(me)) d <- d[d$reviewer == me, , drop = FALSE]
  if (!nrow(d)) return(stats::setNames(integer(), character()))
  t <- unlist(strsplit(d$tags, "\\|")); t <- t[nzchar(t)]
  sort(table(t), decreasing = TRUE) |> (\(x) stats::setNames(as.integer(x), names(x)))()
}
scr_reason_counts <- function(dec, stage = "ta", ids = NULL) {
  d <- dec[dec$stage == stage & dec$decision == "exclude" & nzchar(dec$reason), , drop = FALSE]
  if (!is.null(ids)) d <- d[d$id %in% ids, , drop = FALSE]
  if (!nrow(d)) return(stats::setNames(integer(), character()))
  d <- d[!duplicated(d[, c("id", "reason")]), , drop = FALSE]
  sort(table(d$reason), decreasing = TRUE) |> (\(x) stats::setNames(as.integer(x), names(x)))()
}

# ---------------------------------------------------------------- saving the project
DC_FIELDS <- c("a", "b", "c", "d", "e", "f")
dc_blank_outcomes <- function() data.frame(oid = integer(), name = character(), type = character(), g1 = character(), g2 = character(), parts = character(), stringsAsFactors = FALSE)
dc_blank_data <- function() { d <- data.frame(id = integer(), oid = integer(), stringsAsFactors = FALSE); for (f in DC_FIELDS) d[[f]] <- numeric(); d$where <- character(); d$notrep <- logical(); d$raw1 <- character(); d$raw2 <- character(); d }
CHAR_FIELDS <- c(country = "Country", design = "Study design", population = "Population", intervention = "Intervention or exposure", comparator = "Comparator",
                 n = "Sample size", followup = "Follow-up", subgroup = "Subgroup (for the forest plot)", notes = "Notes")
# Table 2 (patient characteristics) starts with the usual baseline variables; percentages need no unit, continuous ones need one
DC_T2_DEFAULT <- list(p_age = c("Age", "cont", "years"), p_male = c("Male sex", "pct", ""), p_bmi = c("Body mass index", "cont", "kg/m2"), p_htn = c("Hypertension", "pct", ""),
                      p_dm = c("Diabetes mellitus", "pct", ""), p_dys = c("Dyslipidemia", "pct", ""), p_smoke = c("Current or former smoking", "pct", ""),
                      p_ckd = c("Chronic kidney disease", "pct", ""), p_mi = c("Previous myocardial infarction", "pct", ""), p_lvef = c("Left ventricular ejection fraction", "cont", "%"))
dc_blank_cols <- function() data.frame(tbl = character(), key = character(), label = character(), type = character(), unit = character(), stringsAsFactors = FALSE)
dc_default_cols <- function(tbl = c("t1", "t2")) {
  out <- dc_blank_cols()
  if ("t1" %in% tbl) out <- rbind(out, data.frame(tbl = "t1", key = names(CHAR_FIELDS), label = unname(CHAR_FIELDS), type = "text", unit = "", stringsAsFactors = FALSE))
  if ("t2" %in% tbl) out <- rbind(out, data.frame(tbl = "t2", key = names(DC_T2_DEFAULT), label = vapply(DC_T2_DEFAULT, `[`, "", 1), type = vapply(DC_T2_DEFAULT, `[`, "", 2), unit = vapply(DC_T2_DEFAULT, `[`, "", 3), stringsAsFactors = FALSE))
  rownames(out) <- NULL; out
}
dc_blank_chars <- function() { d <- data.frame(id = integer(), stringsAsFactors = FALSE); for (f in dc_default_cols()$key) d[[f]] <- character(); d }
# header text of a column: the unit of a continuous variable, or % for a percentage
dc_col_title <- function(label, type, unit) if (identical(type, "pct")) paste0(label, ", %") else if ((identical(type, "cont") || identical(type, "num")) && nzchar(unit %||% "")) paste0(label, ", ", unit) else label
ft_blank <- function() data.frame(id = integer(), study = character(), pdf = character(), nr = logical(), ma = logical(), stringsAsFactors = FALSE)

scr_project_to_json <- function(S) {
  strip <- function(df) { df[] <- lapply(df, function(x) if (is.character(x)) { x[is.na(x)] <- ""; x } else x); df }
  jsonlite::toJSON(list(app = "Ponderis screening", version = 2, project_id = S$project_id, n_rev = S$n_rev, reviewers = as.list(S$reviewers),
                        tags = as.list(S$tags), reasons = as.list(S$reasons), sources = strip(S$sources), records = strip(S$records),
                        decisions = strip(S$dec), fulltext = strip(S$ft), outcomes = strip(S$outcomes), data = strip(S$data), chars = strip(S$chars), tcols = strip(S$tcols),
                        pdfs = if (length(S$pdfs)) S$pdfs else NULL, hl = if (length(S$hl)) S$hl else NULL, question = if (length(S$q)) S$q else NULL, name = S$name %||% "", desc = S$desc %||% "", goal = as.integer(S$goal %||% 0L),
                        last = if (length(S$last)) S$last else NULL, tasks = if (nrow(S$tasks)) S$tasks else NULL, deadline = S$deadline %||% "", prospero = S$prospero %||% "", sdates = if (length(S$sdates)) S$sdates else NULL, smeta = if (length(S$smeta)) S$smeta else NULL,
                        ev_st = strip(S$ev_st), ev_notes = strip(S$ev_notes), ev_cells = strip(S$ev_cells), ev_draft = if (length(S$ev_draft)) S$ev_draft else NULL, ev_ai = if (length(S$ev_ai)) S$ev_ai else NULL, ftai = if (length(S$ftai)) S$ftai else NULL, taai = if (length(S$taai)) S$taai else NULL, mk = if (length(S$mk)) S$mk else NULL, rb = strip(S$rb), writing = if (nzchar(S$wr %||% "")) S$wr else NULL, writing_supp = if (nzchar(S$wrs %||% "")) S$wrs else NULL, forest = if (nzchar(S$fp %||% "")) S$fp else NULL, curve_figs = if (nzchar(S$cfig %||% "")) S$cfig else NULL, grade = if (nzchar(S$grade %||% "")) S$grade else NULL, protocol = if (nzchar(S$proto %||% "")) S$proto else NULL, search = if (nzchar(S$srch %||% "")) S$srch else NULL),
                   auto_unbox = TRUE, dataframe = "rows", na = "null", digits = NA)
}

scr_project_from_json <- function(txt) {
  p <- jsonlite::fromJSON(txt, simplifyDataFrame = TRUE)
  if (!identical(p$app, "Ponderis screening")) stop("This is not a Ponderis screening project.")
  df <- function(x, cols, blank) { if (is.null(x) || !length(x)) return(blank); x <- as.data.frame(x, stringsAsFactors = FALSE); for (k in setdiff(cols, names(x))) x[[k]] <- NA; x[, cols, drop = FALSE] }
  rcols <- c("id", SCR_COLS, "source", "grp", "state", "why")
  rec <- df(p$records, rcols, NULL)
  if (is.null(rec)) rec <- scr_empty_records()
  rec$id <- as.integer(rec$id); rec$grp <- as.integer(rec$grp)
  for (k in c("state", "why")) rec[[k]] <- ifelse(is.na(rec[[k]]) | !nzchar(rec[[k]]), NA_character_, rec[[k]])
  dec <- df(p$decisions, SCR_DEC_COLS, scr_dec_blank()); dec$id <- as.integer(dec$id)
  for (k in c("reviewer", "stage", "decision", "reason", "tags", "note", "time")) { dec[[k]] <- as.character(dec[[k]]); dec[[k]][is.na(dec[[k]])] <- "" }
  src <- df(p$sources, c("name", "type", "file", "n"), data.frame(name = character(), type = character(), file = character(), n = integer(), stringsAsFactors = FALSE))
  src$n <- as.integer(src$n)
  ft <- df(p$fulltext, c("id", "study", "pdf", "nr", "ma"), ft_blank()); ft$id <- as.integer(ft$id); ft$nr <- ft$nr %in% TRUE; ft$ma <- !(ft$ma %in% FALSE)
  for (k in c("study", "pdf")) { ft[[k]] <- as.character(ft[[k]]); ft[[k]][is.na(ft[[k]])] <- "" }
  oc <- df(p$outcomes, c("oid", "name", "type", "g1", "g2", "parts"), dc_blank_outcomes()); oc$oid <- as.integer(oc$oid); oc$parts <- as.character(oc$parts); oc$parts[is.na(oc$parts)] <- ""
  da <- df(p$data, c("id", "oid", DC_FIELDS, "where", "notrep", "raw1", "raw2"), dc_blank_data()); da$id <- as.integer(da$id); da$oid <- as.integer(da$oid)
  for (f in DC_FIELDS) da[[f]] <- suppressWarnings(as.numeric(da[[f]])); da$notrep <- da$notrep %in% TRUE; da$where <- ifelse(is.na(da$where), "", as.character(da$where))
  for (k in c("raw1", "raw2")) da[[k]] <- ifelse(is.na(da[[k]]), "", as.character(da[[k]]))
  tc <- if (is.null(p$tcols) || !length(p$tcols)) dc_default_cols() else { t <- as.data.frame(p$tcols, stringsAsFactors = FALSE); for (k in c("tbl", "key", "label", "type", "unit")) { if (is.null(t[[k]])) t[[k]] <- ""; t[[k]] <- as.character(t[[k]]); t[[k]][is.na(t[[k]])] <- "" }; t[, c("tbl", "key", "label", "type", "unit"), drop = FALSE] }
  ch <- if (is.null(p$chars) || !length(p$chars)) dc_blank_chars() else as.data.frame(p$chars, stringsAsFactors = FALSE)
  for (k in setdiff(c("id", tc$key), names(ch))) ch[[k]] <- NA
  ch <- ch[, c("id", tc$key), drop = FALSE]; ch$id <- as.integer(ch$id)
  for (f in tc$key) { ch[[f]] <- as.character(ch[[f]]); ch[[f]][is.na(ch[[f]])] <- "" }
  out <- list(project_id = p$project_id, n_rev = as.integer(p$n_rev %||% 1), reviewers = as.character(unlist(p$reviewers)), tags = as.character(unlist(p$tags)),
       reasons = as.character(unlist(p$reasons)), sources = src, records = rec, dec = dec, ft = ft, outcomes = oc, data = da, chars = ch, tcols = tc,
       pdfs = if (is.null(p$pdfs)) list() else as.list(p$pdfs),
       hl = if (is.null(p$hl)) list() else lapply(as.list(p$hl), as.character),
       name = as.character(p$name %||% ""), desc = as.character(p$desc %||% ""), goal = suppressWarnings(as.integer(p$goal %||% 0L)),
       last = if (is.null(p$last)) list() else as.list(p$last),
       tasks = { t <- p$tasks; if (is.null(t) || !length(t)) ov_blank_tasks() else { t <- as.data.frame(t, stringsAsFactors = FALSE); ov_task_cols(data.frame(id = as.integer(t$id), step = as.character(t$step), text = as.character(t$text), done = t$done %in% TRUE, key = as.character(t$key %||% rep("", length(t$id))), who = as.character(t$who %||% rep("", length(t$id))), due = as.character(t$due %||% rep("", length(t$id))), note = as.character(t$note %||% rep("", length(t$id))), stringsAsFactors = FALSE)) } },
       deadline = as.character(p$deadline %||% ""), prospero = as.character(p$prospero %||% ""),
       sdates = if (is.null(p$sdates)) list() else lapply(as.list(p$sdates), as.character),
       smeta = if (is.null(p$smeta)) list() else lapply(as.list(p$smeta), function(m) list(at = as.character(m$at %||% ""), str = as.character(m$str %||% ""))),
       ev_st = { e <- df(p$ev_st, names(ev_blank_studies()), ev_blank_studies())
                 for (k in c("kind", "name", "pdf", "status", "conf_by", "card", "outcomes", "added_by", "added_at", "err")) { e[[k]] <- as.character(e[[k]]); e[[k]][is.na(e[[k]])] <- "" }
                 e$eid <- as.integer(e$eid); e$rid <- as.integer(e$rid); e$confirmed <- e$confirmed %in% TRUE; e$status[e$status == "reading"] <- "new"; e },
       ev_notes = { n <- df(p$ev_notes, names(ev_blank_notes()), ev_blank_notes()); n$nid <- as.integer(n$nid); n$eid <- as.integer(n$eid); for (k in c("author", "text", "time")) { n[[k]] <- as.character(n[[k]]); n[[k]][is.na(n[[k]])] <- "" }; n },
       ev_cells = { n <- df(p$ev_cells, names(ev_blank_cells()), ev_blank_cells()); n$eid <- as.integer(n$eid); for (k in c("col", "color", "note", "author", "time")) { n[[k]] <- as.character(n[[k]]); n[[k]][is.na(n[[k]])] <- "" }; n },
       ev_draft = if (is.null(p$ev_draft)) list() else lapply(as.list(p$ev_draft), as.character),
       ev_ai = if (is.null(p$ev_ai)) list() else lapply(as.list(p$ev_ai), as.character),
       ftai = if (is.null(p$ftai)) list() else lapply(as.list(p$ftai), as.character),
       taai = if (is.null(p$taai)) list() else lapply(as.list(p$taai), as.character),
       mk = if (is.null(p$mk)) list() else lapply(as.list(p$mk), as.character),
       rb = { r <- df(p$rb, names(rb_blank()), rb_blank()); r$eid <- as.integer(r$eid); r$page <- suppressWarnings(as.integer(r$page)); for (k in c("who", "key", "value", "note")) { r[[k]] <- as.character(r[[k]]); r[[k]][is.na(r[[k]])] <- "" }; r },
       q = if (is.null(p$question)) list() else lapply(as.list(p$question), function(z) paste(as.character(z), collapse = "")),
       writing = if (is.null(p$writing)) "" else as.character(p$writing)[1], writing_supp = if (is.null(p$writing_supp)) "" else as.character(p$writing_supp)[1], forest = if (is.null(p$forest)) "" else as.character(p$forest)[1], cfig = if (is.null(p$curve_figs)) "" else as.character(p$curve_figs)[1], grade = if (is.null(p$grade)) "" else as.character(p$grade)[1],
       protocol = if (is.character(p$protocol) && length(p$protocol)) p$protocol[1] else "", search = if (is.character(p$search) && length(p$search)) p$search[1] else "")   # an empty object ({}) reads as not started
  scr_migrate_names(out)
}

# Study names made by the old default from PubMed authors ("Ng P" became "P 2026": the initials were taken for the surname).
# A name that is still exactly that old default is replaced by the corrected one, in Full text and in Evidence; names typed by the person stay.
scr_old_default_study <- function(authors, year) {
  a <- trimws(sub(";.*$", "", authors)); a <- trimws(sub(",.*$", "", a))
  if (grepl(" ", a) && !grepl(",", authors)) { w <- strsplit(a, " ")[[1]]; a <- w[length(w)] }
  nm <- trimws(paste(a, year)); if (nzchar(nm)) nm else "Study"
}
scr_migrate_names <- function(p) {
  ft <- p$ft; rec <- p$records
  if (is.null(ft) || !nrow(ft) || is.null(rec) || !nrow(rec)) return(p)
  for (i in seq_len(nrow(ft))) {
    j <- match(ft$id[i], rec$id); if (is.na(j)) next
    old <- scr_old_default_study(rec$authors[j], rec$year[j]); new <- scr_default_study(rec$authors[j], rec$year[j])
    if (identical(ft$study[i], old) && !identical(old, new)) {
      ft$study[i] <- new
      if (!is.null(p$ev_st) && nrow(p$ev_st)) { k <- which(p$ev_st$rid %in% ft$id[i] & p$ev_st$name == old); p$ev_st$name[k] <- new }
    }
  }
  p$ft <- ft; p
}

scr_empty_records <- function() {
  r <- scr_blank(); r$id <- integer(); r$source <- character(); r$grp <- integer(); r$state <- character(); r$why <- character()
  r[, c("id", SCR_COLS, "source", "grp", "state", "why")]
}

# decisions made by a colleague are merged by record id; the same reviewer name replaces older decisions for that record
scr_merge_decisions <- function(dec, other) {
  if (!nrow(other)) return(dec)
  key <- function(d) paste(d$id, d$reviewer, d$stage, sep = "\r")
  keep <- dec[!(key(dec) %in% key(other)), , drop = FALSE]
  rbind(keep, other[, names(dec), drop = FALSE])
}

# a small invented data set, so the screening can be tried without a search. Every title starts with [Example].
scr_example_ris <- function() {
  topics <- c("aortic arch replacement", "frozen elephant trunk", "cerebral perfusion", "acute type A dissection", "hemiarch repair", "total arch repair", "antegrade cerebral perfusion", "circulatory arrest")
  outc <- c("mortality", "stroke", "reoperation", "renal failure", "spinal cord injury", "length of stay")
  set.seed(7)
  rec <- lapply(1:34, function(i) list(
    ti = sprintf("[Example] %s and %s: a %s of %d patients", tools::toTitleCase(sample(topics, 1)), sample(outc, 1), sample(c("cohort study", "randomized trial", "case series", "retrospective analysis"), 1), 100 + i * 17),
    ab = sprintf("This is an invented abstract used only to try the screening. Methods: %d patients were followed for %d months. Results: %s was %s between groups. Conclusion: example text, not a real study.", 100 + i * 17, sample(6:60, 1), sample(outc, 1), sample(c("similar", "lower", "higher"), 1)),
    au = c(sprintf("Author%d, A.", i), sprintf("Author%d, B.", i + 1)), py = sample(2008:2024, 1), doi = sprintf("10.0000/example.%d", 1000 + i)))
  ris <- function(r) c("TY  - JOUR", paste0("TI  - ", r$ti), paste0("AB  - ", r$ab), paste0("AU  - ", r$au), paste0("PY  - ", r$py), "JO  - Example Journal", if (nzchar(r$doi)) paste0("DO  - ", r$doi), "ER  - ")
  A <- rec[1:24]
  dupes <- rec[c(3, 5, 8, 12, 15, 18)]
  dupes[[2]]$doi <- ""; dupes[[3]]$doi <- ""; dupes[[3]]$ti <- paste0(tolower(dupes[[3]]$ti), ".")      # copies with no DOI or a slightly different title
  dupes[[4]]$ab <- ""                                                                                        # copy with no abstract
  B <- c(dupes, rec[25:34])
  list(A = unlist(lapply(A, ris)), B = unlist(lapply(B, ris)))
}


# ---------------------------------------------------------------- data collection
# What each outcome type collects. The forest-plot columns are the ones the Forest plot tab already reads.
DC_TYPES <- c(dich = "Dichotomous (events and totals)", cont = "Continuous (mean, SD, n)", gen = "Ready-made effect (HR, OR, RR, MD...)", prop = "Single proportion")
DC_ALL <- c(DC_TYPES, curves = "Curves read from a figure (survival or cumulative incidence)")   # DC_TYPES plus the kind that is read from a figure (see cfig_module.R)
dc_spec <- function(type, g1 = "Group 1", g2 = "Group 2") switch(type,
  dich = data.frame(f = c("a", "b", "c", "d"), label = c(paste(g1, "events"), paste(g1, "total"), paste(g2, "events"), paste(g2, "total")), col = c("events_tx", "n_tx", "events_ctrl", "n_ctrl"), stringsAsFactors = FALSE),
  cont = data.frame(f = c("a", "b", "c", "d", "e", "f"), label = c(paste(g1, "mean"), paste(g1, "SD"), paste(g1, "n"), paste(g2, "mean"), paste(g2, "SD"), paste(g2, "n")), col = c("mean_tx", "sd_tx", "n_tx", "mean_ctrl", "sd_ctrl", "n_ctrl"), stringsAsFactors = FALSE),
  gen = data.frame(f = c("a", "b", "c", "d"), label = c("Effect estimate (HR, OR, RR, MD)", "CI lower limit", "CI upper limit", "Standard error, used when there is no CI (for HR, OR or RR: the SE of the log)"), col = c("effect", "ci_lower", "ci_upper", "se"), stringsAsFactors = FALSE),
  prop = data.frame(f = c("a", "b"), label = c("Events", "Total"), col = c("events", "n"), stringsAsFactors = FALSE))

dc_complete <- function(type, row) {
  v <- function(f) is.finite(row[[f]])
  if (isTRUE(row$notrep)) return("notrep")
  ok <- switch(type, dich = all(vapply(c("a", "b", "c", "d"), v, TRUE)), cont = all(vapply(DC_FIELDS, v, TRUE)),
               gen = v("a") && ((v("b") && v("c")) || v("d")), prop = v("a") && v("b"))
  if (ok) "done" else if (any(vapply(DC_FIELDS, v, TRUE))) "partial" else "empty"
}

# the table of one outcome, in the layout the Forest plot tab reads
dc_export <- function(oc, data, ft, rec, chars, tcols = NULL, ev = NULL) {
  sp <- dc_spec(oc$type); d <- data[data$oid == oc$oid & !(data$notrep %in% TRUE), , drop = FALSE]
  d <- d[d$id %in% ft$id, , drop = FALSE]
  if (!nrow(d)) return(NULL)
  out <- data.frame(study_id = ft$study[match(d$id, ft$id)], stringsAsFactors = FALSE)
  for (i in seq_len(nrow(sp))) out[[sp$col[i]]] <- d[[sp$f[i]]]
  yr <- rec$year[match(d$id, rec$id)]; if (any(nzchar(yr))) out$year <- yr
  sg <- chars$subgroup[match(d$id, chars$id)]; if (any(!is.na(sg) & nzchar(sg))) out$subgroup <- ifelse(is.na(sg), "", sg)
  # what Table 1 holds about the study (design, country...) comes along, so the Subgroups tab and the meta-regression can use it
  for (k in c("design", "country", "population", "followup")) if (!is.null(chars[[k]])) {
    v <- chars[[k]][match(d$id, chars$id)]; v <- ifelse(is.na(v), "", trimws(as.character(v)))
    if (any(nzchar(v))) out[[k]] <- v
  }
  # no design in Table 1: the design read from the paper in Evidence, so the analysis can tell when trials and observational studies are mixed
  if (is.null(out$design) && !is.null(ev) && nrow(ev)) {
    v <- vapply(d$id, function(i) { k <- which(ev$rid %in% i & ev$kind == "review"); if (!length(k)) return("")
      cd <- tryCatch(jsonlite::fromJSON(ev$card[k[1]] %||% "", simplifyVector = FALSE), error = function(e) NULL)
      x <- cd$fields$design$value %||% ""; if (is.character(x) && length(x) == 1 && !grepl("(?i)^not reported", x, perl = TRUE)) x else "" }, "")
    if (any(nzchar(v))) out$design <- v
  }
  # the variables typed for the meta-regression (numbers) and for the subgroups (groups)
  if (!is.null(tcols)) for (j in which(tcols$tbl == "mod" & tcols$key %in% names(chars))) {
    v <- chars[[tcols$key[j]]][match(d$id, chars$id)]; v <- ifelse(is.na(v), "", trimws(as.character(v)))
    nm <- dc_col_title(tcols$label[j], tcols$type[j], tcols$unit[j]); if (nm %in% names(out)) nm <- paste0(nm, " (variable)")
    if (any(nzchar(v))) out[[nm]] <- v
  }
  keep <- rowSums(!is.na(out[, sp$col, drop = FALSE])) > 0
  out[keep, , drop = FALSE]
}

# The PDF reader (www/pdfview.js): zoom, page jump and highlights. `hl` is the JSON saved for this record.
pdf_viewer_ui <- function(id, url, hl = NULL, class = NULL) {
  tags$div(class = paste(c("ponderis-pdf", class), collapse = " "), `data-id` = id, `data-url` = url, `data-hl` = if (is.null(hl) || !nzchar(hl)) "[]" else hl)
}

# Sort a records table by title or by first author (A-Z or Z-A); "orig" keeps the file order
scr_sorted <- function(d, mode) {
  mode <- mode %||% "orig"; if (!nrow(d) || identical(mode, "orig")) return(d)
  # by year: records with no year always go last
  if (grepl("^year", mode)) { y <- suppressWarnings(as.integer(substr(trimws(as.character(d$year)), 1, 4)))
    o <- order(if (identical(mode, "year_desc")) -y else y, seq_len(nrow(d)), na.last = TRUE); return(d[o, , drop = FALSE]) }
  key <- if (grepl("^au", mode)) tolower(trimws(sub("[;,].*", "", d$authors))) else tolower(trimws(gsub("^[^[:alnum:]]+", "", d$title)))
  key[is.na(key)] <- ""
  o <- order(key, decreasing = grepl("desc$", mode), method = "radix")
  # records with no author always go last when sorting by author
  if (grepl("^au", mode)) { blank <- !nzchar(key[o]); o <- c(o[!blank], o[blank]) }
  d[o, , drop = FALSE]
}

# decisions per calendar day for one reviewer (title and abstract), each record counted once per day
scr_day_counts <- function(dec, reviewer) {
  d <- dec[dec$stage == "ta" & dec$reviewer == reviewer & nzchar(dec$decision) & nzchar(dec$time), , drop = FALSE]
  if (!nrow(d)) return(stats::setNames(integer(0), character(0)))
  d$day <- substr(d$time, 1, 10); d <- d[!duplicated(paste(d$id, d$day)), , drop = FALSE]
  tb <- table(d$day); stats::setNames(as.integer(tb), names(tb))
}
# how many records today, and how many days in a row the goal was met
scr_goal_info <- function(dec, reviewer, goal, today = Sys.Date()) {
  dc <- scr_day_counts(dec, reviewer); get <- function(day) { v <- dc[format(day)]; if (is.na(v)) 0L else as.integer(v) }
  t <- get(today); streak <- 0L
  if (!is.na(goal) && goal > 0) { day <- if (t >= goal) today else today - 1; while (get(day) >= goal) { streak <- streak + 1L; day <- day - 1 } }
  list(today = t, streak = streak)
}

ov_blank_tasks <- function() data.frame(id = integer(), step = character(), text = character(), done = logical(), key = character(), who = character(), due = character(), note = character(), stringsAsFactors = FALSE)

# the parts of a combined outcome: kept as "a|b", typed as "a; b"
oc_parts_clean <- function(v) { v <- trimws(unlist(strsplit(as.character(v %||% ""), "[;|\n]|,\\s(?=[a-z])", perl = TRUE))); paste(unique(v[nzchar(v)]), collapse = "|") }
oc_parts <- function(oc) { v <- as.character(oc$parts %||% ""); if (!length(v) || is.na(v[1]) || !nzchar(v[1])) return(character()); trimws(strsplit(v[1], "|", fixed = TRUE)[[1]]) }
