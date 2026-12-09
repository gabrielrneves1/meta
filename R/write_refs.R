# References of the manuscript: the library (the records of the review, and the references you add yourself), read from
# Crossref by DOI when the details are missing, and sent to the page (www/write.js), which numbers the citations and
# writes the list in the style chosen in Format and submit (Vancouver, AMA, APA, Harvard, Chicago, IEEE, Nature, ABNT).
# Plain functions only.

# authors as written by the databases ("Kirkpatrick AW; Roberts DJ", "Kirkpatrick, Andrew W.; ...", "A. Kirkpatrick and B. Roberts")
# become a list of family name and initials
wr_parse_authors <- function(x) {
  x <- trimws(as.character(x %||% "")); if (!nzchar(x)) return(list())
  parts <- trimws(unlist(strsplit(x, "\\s*;\\s*|\\s+and\\s+|\\s*\\|\\s*", perl = TRUE)))
  parts <- parts[nzchar(parts)]
  lapply(parts, function(a) {
    if (grepl(",", a, fixed = TRUE)) {
      f <- trimws(sub(",.*$", "", a)); g <- trimws(sub("^[^,]*,", "", a))
    } else {
      w <- strsplit(a, "\\s+")[[1]]; last <- w[length(w)]
      if (length(w) > 1 && grepl("^[A-Z]{1,3}$", last)) { f <- paste(w[-length(w)], collapse = " "); g <- last }
      else if (length(w) > 1) { f <- last; g <- paste(w[-length(w)], collapse = " ") }
      else { f <- a; g <- "" }
    }
    ini <- if (grepl("^[A-Z]{1,4}$", g)) g else paste(substr(unlist(strsplit(gsub("[.]", " ", g), "[[:space:]-]+")), 1, 1), collapse = "")
    list(f = f, i = toupper(gsub("[^[:alpha:]]", "", ini)))
  })
}

# one reference from Crossref, by DOI. NULL when it cannot be read.
wr_crossref <- function(doi) {
  doi <- trimws(sub("^(https?://(dx\\.)?doi\\.org/|doi:\\s*)", "", trimws(doi %||% ""), ignore.case = TRUE))
  if (!nzchar(doi)) return(NULL)
  u <- paste0("https://api.crossref.org/works/", utils::URLencode(doi, reserved = TRUE))
  r <- tryCatch(curl::curl_fetch_memory(u, handle = curl::new_handle(timeout = 12, useragent = "Ponderis/1.0 (systematic review app)")), error = function(e) NULL)
  if (is.null(r) || r$status_code != 200) return(NULL)
  m <- tryCatch(jsonlite::fromJSON(rawToChar(r$content), simplifyVector = FALSE)$message, error = function(e) NULL)
  if (is.null(m)) return(NULL)
  one <- function(x) { x <- unlist(x); if (length(x)) as.character(x[1]) else "" }
  val <- function(x) if (is.null(x) || is.list(x) || !length(x)) "" else as.character(x[1])   # exact names: m$issue would match "issued"
  au <- lapply(m$author %||% list(), function(a) {
    if (!is.null(a$family)) list(f = as.character(a$family), i = toupper(paste(substr(unlist(strsplit(gsub("[.]", " ", as.character(a$given %||% "")), "[[:space:]-]+")), 1, 1), collapse = "")))
    else list(f = as.character(a$name %||% ""), i = "") })
  yr <- tryCatch(as.character(m[["issued"]][["date-parts"]][[1]][[1]]), error = function(e) "")
  type <- val(m[["type"]])
  list(a = au, t = gsub("<[^>]+>", "", one(m$title)), j = one(m$`container-title`), ja = one(m$`short-container-title`), y = yr %||% "",
       v = val(m[["volume"]]), n = val(m[["issue"]]), p = val(m[["page"]]), doi = if (nzchar(val(m[["DOI"]]))) val(m[["DOI"]]) else doi,
       url = "", pub = val(m[["publisher"]]), ty = if (type %in% c("book", "monograph", "edited-book")) "book" else if (grepl("journal|article", type)) "article" else "other")
}

# the library sent to the page: the studies included in the review first, then every other record of the screening,
# then the references you added. meta = the details read from Crossref for records (volume, issue, pages).
wr_ref_library <- function(records, included, own, meta) {
  out <- list()
  if (!is.null(records) && nrow(records)) {
    keep <- is.na(records$state) | records$state != "removed"
    r <- records[keep, , drop = FALSE]
    inc <- r$id %in% included
    r <- r[order(!inc), , drop = FALSE]; inc <- r$id %in% included
    col <- function(k) if (k %in% names(r)) as.character(r[[k]]) else rep("", nrow(r))
    au <- col("authors"); ti <- col("title"); jo <- col("journal"); yr <- col("year"); dois <- col("doi"); urls <- col("url"); pm <- col("pmid")
    for (i in seq_len(nrow(r))) {
      id <- paste0("r", r$id[i]); m <- meta[[id]] %||% list()
      out[[length(out) + 1]] <- list(id = id, g = if (inc[i]) "inc" else "rec", a = wr_parse_authors(au[i]), t = sub("\\.$", "", trimws(ti[i])),
        j = m$j %||% jo[i], ja = m$ja %||% jo[i], y = substr(gsub("[^0-9]", "", yr[i]), 1, 4), v = m$v %||% "", n = m$n %||% "", p = m$p %||% "",
        doi = dois[i] %||% "", url = if (nzchar(urls[i])) urls[i] else "", pmid = pm[i], ty = "article", full = isTRUE(m$ok))
    }
  }
  for (id in names(own %||% list())) { o <- own[[id]]
    out[[length(out) + 1]] <- list(id = id, g = "own", a = o$a %||% list(), t = o$t %||% "", j = o$j %||% "", ja = o$ja %||% o$j %||% "", y = o$y %||% "", v = o$v %||% "", n = o$n %||% "",
      p = o$p %||% "", doi = o$doi %||% "", url = o$url %||% "", pub = o$pub %||% "", ty = o$ty %||% "article", full = TRUE) }
  out
}
