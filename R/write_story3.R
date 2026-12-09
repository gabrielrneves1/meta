# Writing, Methods, "Information sources and search": when the review has searches marked as used in Search strategy,
# the paragraph is written from those runs (the databases, their platforms and the date of the last run) and from the
# limits and other sources of the protocol. Without runs it stays the paragraph of write_story2.R.
wr_b_search2_imports <- wr_b_search2
wr_b_search2 <- function(F) {
  sr <- tryCatch(sr_parse(F$srch %||% ""), error = function(e) NULL)
  runs <- if (is.null(sr)) list() else sr$runs
  if (!length(runs)) return(wr_b_search2_imports(F))
  dbs <- unique(vapply(runs, `[[`, "", "db"))
  nm <- wr_list(vapply(dbs, function(d) { r <- Filter(function(z) identical(z$db, d), runs)[[1]]; nmd <- SR_DBS[[d]]$name %||% d; pl <- sub(" \\(.*\\)$", "", r$platform %||% "")
    sprintf("%s%s", wr_esc(sub("^Cochrane CENTRAL$", "the Cochrane Central Register of Controlled Trials (CENTRAL)", nmd)), if (nzchar(pl) && !startsWith(pl, sub(" .*$", "", nmd)) && !grepl("API$", pl)) sprintf(" (%s)", wr_esc(pl)) else "") }, ""))
  last <- max(as.Date(substr(vapply(runs, `[[`, "", "at"), 1, 10)))
  it <- tryCatch(pr_cur(pr_parse(F$proto %||% "")), error = function(e) NULL); f <- if (is.null(it)) list() else it$f
  y1 <- sr_year(f$s_from); y2 <- sr_year(f$s_to); lg <- names(SR_LANGS)[match(as.character(unlist(f$s_langs)), SR_LANGS)]
  lim <- if (length(lg)) sprintf("limited to studies published in %s", wr_list(lg)) else "without language restrictions"
  body <- if (is.na(y1) && is.na(y2)) sprintf("We searched %s from inception to %s, %s.", nm, wr_date(last), lim) else sprintf("We searched %s on %s for records published %s, %s.", nm, wr_date(last), if (!is.na(y1) && !is.na(y2)) (if (y1 == y2) paste("in", y1) else sprintf("from %d to %d", y1, y2)) else if (!is.na(y1)) paste("from", y1) else paste("up to", y2), lim)
  oth <- trimws(pr_txt(f$s_other)); oth <- if (nzchar(oth)) sprintf(" We also searched %s.", wr_esc(sub("[.]$", "", wr_lc1(oth)))) else paste0(" ", wr_ph("We also screened the reference lists of the included studies."))
  rerun <- if (length(unique(substr(vapply(runs, `[[`, "", "at"), 1, 10))) > 1 && any(duplicated(vapply(runs, `[[`, "", "db")))) " The searches were updated before the final analysis." else ""
  sup <- wr_supp_ref(F, "search"); sup <- if (nzchar(sup)) sprintf(" The full search strategy for each database, as run, is provided in %s.", sup) else sprintf(" %s", wr_ph("The full search strategies: add the search table from Search strategy as a supplement item"))
  list(ok = TRUE, html = wr_par(body, oth, rerun, sup))
}
wr_override("m_search", wr_b_search2)
