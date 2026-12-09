# The protocol: the questions of the PROSPERO registration form (the 40 fields of the CRD guidance), in nine sections
# plus the remaining PROSPERO fields. Nothing is sent to PROSPERO: the person registers there and types the number here.
# The PICOT is not kept here: it is the PICOT of Screening (S$q), so it is typed once. Kept in one JSON string (S$proto).

PR_STAGES <- c("Preliminary searches", "Piloting of the study selection process", "Formal screening of search results against eligibility criteria",
               "Data extraction", "Risk of bias (quality) assessment", "Data analysis")
PR_SECTIONS <- list(
  list(id = "title", n = 1, label = "Review title", fields = list(
    list(k = "title_work", type = "text", label = "Working title", pros = 1, req = TRUE, help = "The title used now (for example, for funding). Ideally it names the population, the intervention or exposure, the comparator and the outcomes."),
    list(k = "title_final", type = "text", label = "Final title", pros = 40, help = "If the published title differs. PROSPERO shows it with the final report."),
    list(k = "title_orig", type = "text", label = "Title in the original language", pros = 2, help = "Only if the review is written in a language other than English."))),
  list(id = "question", n = 2, label = "Review question and PICOT", fields = list(
    list(k = "question", type = "area", label = "Review question", pros = 15, req = TRUE, help = "The question in one or two sentences, in the PICO(S) structure."),
    list(k = "condition", type = "text", label = "Condition or domain being studied", pros = 18, req = TRUE, help = "The disease, condition or health domain."),
    list(k = "p", type = "picot", label = "Population", pros = 19, req = TRUE, help = "Who is included and who is excluded."),
    list(k = "i", type = "picot", label = "Intervention or exposure", pros = 20, req = TRUE),
    list(k = "c", type = "picot", label = "Comparator or control", pros = 21, req = TRUE),
    list(k = "o", type = "picot", label = "Outcomes (summary)", help = "Each outcome is defined in section 6."),
    list(k = "t", type = "picot", label = "Types of study to be included", pros = 22, req = TRUE),
    list(k = "context", type = "area", label = "Context", pros = 23, help = "The setting, if it matters (for example, primary care or low-income countries)."))),
  list(id = "authors", n = 3, label = "Authors and contact", fields = list(
    list(k = "contact", type = "text", label = "Named contact (corresponding author)", pros = 6, req = TRUE),
    list(k = "contact_email", type = "text", label = "Email of the named contact", pros = 7, req = TRUE),
    list(k = "contact_addr", type = "text", label = "Address of the named contact", pros = 8, help = "Shown in the public record. Use an institutional address, never a home address."),
    list(k = "contact_phone", type = "text", label = "Telephone of the named contact", pros = 9, help = "Optional. Shown in the public record."),
    list(k = "org", type = "text", label = "Organizational affiliation of the review", pros = 10, req = TRUE, help = "Write None if the review has no affiliation."),
    list(k = "team", type = "rows", label = "Review team members", pros = 11, req = TRUE, cols = list(list(k = "name", label = "Name"), list(k = "aff", label = "Affiliation"), list(k = "email", label = "Email"), list(k = "country", label = "Country"), list(k = "orcid", label = "ORCID (optional)")), help = "In the order they will appear. PROSPERO asks for the email and country of each person."),
    list(k = "collab", type = "area", label = "Collaborators", pros = 14, help = "People who work on the review but are not in the team."))),
  list(id = "reg", n = 4, label = "Registration", fields = list(
    list(k = "reg_status", type = "select", label = "Status", opts = c("Not registered", "In preparation", "Registered", "Updated"), req = TRUE),
    list(k = "reg_where", type = "select", label = "Registry", opts = c("PROSPERO", "OSF", "Other")),
    list(k = "reg_other", type = "text", label = "Name of the other registry", show = "reg_where=Other"),
    list(k = "reg_id", type = "text", label = "Registration number", help = "Type the number the registry gave you (for example, CRD420261234567). Ponderis never makes one up."),
    list(k = "reg_date", type = "date", label = "Date of registration"),
    list(k = "reg_url", type = "text", label = "Link to the record"),
    list(k = "other_reg", type = "area", label = "Other registration details", pros = 33, help = "Another registry or repository of the protocol or of the data (for example, OSF or SRDR)."),
    list(k = "proto_url", type = "text", label = "Reference or link of the published protocol", pros = 34))),
  list(id = "elig", n = 5, label = "Eligibility criteria", fields = list(
    list(k = "incl", type = "rows", label = "Inclusion criteria", req = TRUE, cols = list(list(k = "what", label = "Criterion"), list(k = "why", label = "Why (short)")), help = "One criterion per row."),
    list(k = "excl", type = "rows", label = "Exclusion criteria", cols = list(list(k = "what", label = "Criterion"), list(k = "why", label = "Why (short)")), help = "They become reasons to exclude a full text in Screening."))),
  list(id = "outc", n = 6, label = "Outcomes", fields = list(
    list(k = "prim", type = "rows", label = "Main outcomes", pros = 24, req = TRUE, cols = list(list(k = "name", label = "Outcome"), list(k = "def", label = "Definition"), list(k = "measure", label = "Measure of effect"), list(k = "time", label = "Time of follow-up"))),
    list(k = "sec", type = "rows", label = "Additional outcomes", pros = 25, req = TRUE, cols = list(list(k = "name", label = "Outcome"), list(k = "def", label = "Definition"), list(k = "measure", label = "Measure of effect"), list(k = "time", label = "Time of follow-up")), help = "Write None in a row if there are no additional outcomes."))),
  list(id = "search", n = 7, label = "Searches", fields = list(
    list(k = "s_dbs", type = "checks", label = "Databases to search", pros = 16, req = TRUE, opts = "dbs"),
    list(k = "s_other", type = "area", label = "Other sources", help = "Trial registers, reference lists of included studies, contact with authors, conference proceedings."),
    list(k = "s_from", type = "text", label = "From (year)", ph = "Inception"),
    list(k = "s_to", type = "text", label = "To (year)", ph = "2026"),
    list(k = "s_langs", type = "checks", label = "Languages", opts = "langs", help = "Leave all unticked for no language limit (the recommended choice)."),
    list(k = "s_humans", type = "yesno", label = "Human studies only"),
    list(k = "limits", type = "rows", label = "Other limits", cols = list(list(k = "what", label = "Limit"), list(k = "why", label = "Why it is needed")), help = "Every limit can leave out eligible studies: say why each one is needed."),
    list(k = "s_rerun", type = "yesno", label = "Searches will be run again before the final analysis"),
    list(k = "s_unpub", type = "yesno", label = "Unpublished studies will be sought"),
    list(k = "s_url", type = "text", label = "Link to the search strategy", pros = 17, help = "The full strategy goes in a link or file, not in the Searches field."))),
  list(id = "methods", n = 8, label = "Methods", fields = list(
    list(k = "m_screen", type = "area", label = "Study selection", help = "How many reviewers screen, whether independently, and how disagreements are resolved."),
    list(k = "m_extract", type = "area", label = "Data extraction (selection and coding)", pros = 26, req = TRUE),
    list(k = "m_rob_tool", type = "checks", label = "Risk of bias tool", opts = c("RoB 2", "ROBINS-I", "ROBINS-E", "Newcastle-Ottawa Scale", "QUADAS-2", "Other")),
    list(k = "m_rob", type = "area", label = "Risk of bias (quality) assessment", pros = 27, req = TRUE),
    list(k = "m_model", type = "select", label = "Meta-analysis model", opts = c("Random effects (REML), Hartung-Knapp adjustment", "Random effects (DerSimonian-Laird)", "Common effect", "No meta-analysis (narrative synthesis)")),
    list(k = "m_synth", type = "area", label = "Strategy for data synthesis", pros = 28, req = TRUE),
    list(k = "m_sub", type = "area", label = "Analysis of subgroups or subsets", pros = 29, req = TRUE, help = "Subgroups and meta-regressions planned now, with the reason for each. Write None if there are none."),
    list(k = "m_grade", type = "yesno", label = "Certainty of the evidence rated with GRADE"),
    list(k = "m_type", type = "select", label = "Type of review", pros = 30, req = TRUE, opts = c("Intervention", "Diagnostic", "Prognostic", "Epidemiologic", "Etiology", "Prevention", "Service delivery", "Methodology", "Other")))),
  list(id = "coi", n = 9, label = "Conflicts of interest and funding", fields = list(
    list(k = "funding", type = "area", label = "Funding sources or sponsors", pros = 12, req = TRUE, help = "With grant numbers. Write None if there is no funding."),
    list(k = "coi", type = "area", label = "Conflicts of interest", pros = 13, req = TRUE, help = "For the team and for each person. Write None known if there are none."))),
  list(id = "more", n = 10, label = "Other PROSPERO fields", fields = list(
    list(k = "start", type = "date", label = "Anticipated or actual start date", pros = 3, req = TRUE),
    list(k = "end", type = "date", label = "Anticipated completion date", pros = 4, req = TRUE),
    list(k = "stage", type = "stage", label = "Stage of review at the time of this submission", pros = 5, req = TRUE),
    list(k = "language", type = "text", label = "Language", pros = 31, ph = "English"),
    list(k = "country", type = "text", label = "Country", pros = 32, req = TRUE),
    list(k = "dissem", type = "area", label = "Dissemination plans", pros = 35),
    list(k = "keywords", type = "text", label = "Keywords", pros = 36),
    list(k = "existing", type = "area", label = "Existing review of the same topic by the same authors", pros = 37),
    list(k = "status", type = "select", label = "Current review status", pros = 38, req = TRUE, opts = c("Ongoing", "Completed but not published", "Completed and published", "Completed, published and being updated", "Discontinued")),
    list(k = "addl", type = "area", label = "Any additional information", pros = 39))))

PR_PROSPERO <- c("Review title", "Original language title", "Anticipated or actual start date", "Anticipated completion date", "Stage of review at time of this submission",
  "Named contact", "Named contact email", "Named contact address", "Named contact phone number", "Organisational affiliation of the review",
  "Review team members and their organisational affiliations", "Funding sources/sponsors", "Conflicts of interest", "Collaborators", "Review question",
  "Searches", "URL to search strategy", "Condition or domain being studied", "Participants/population", "Intervention(s), exposure(s)",
  "Comparator(s)/control", "Types of study to be included", "Context", "Main outcome(s)", "Additional outcome(s)",
  "Data extraction (selection and coding)", "Risk of bias (quality) assessment", "Strategy for data synthesis", "Analysis of subgroups or subsets", "Type and method of review",
  "Language", "Country", "Other registration details", "Reference and/or URL for published protocol", "Dissemination plans",
  "Keywords", "Details of any existing review of the same topic by the same authors", "Current review status", "Any additional information", "Details of final report/publication(s)")
PR_REQUIRED <- c(1, 3:7, 10:13, 15, 16, 18:22, 24:30, 32, 38)   # the mandatory fields of the PROSPERO form

pr_blank_item <- function(name = "Protocol", by = "") list(id = paste0("p", format(Sys.time(), "%H%M%S"), sample(100:999, 1)), name = name, f = list(reg_status = "Not registered", reg_where = "PROSPERO", status = "Ongoing", m_grade = TRUE, s_rerun = TRUE, s_unpub = TRUE, s_dbs = as.list(SR_DEFAULT_DBS)),
  rows = list(team = list(), incl = list(), excl = list(), prim = list(), sec = list(), limits = list()), at = "", by = by, sug = list())
pr_parse <- function(txt) {
  p <- if (nzchar(txt %||% "")) tryCatch(jsonlite::fromJSON(txt, simplifyVector = FALSE), error = function(e) NULL) else NULL
  if (!is.list(p) || !length(p$items)) { it <- pr_blank_item(); return(list(items = list(it), cur = it$id)) }
  if (is.null(p$cur) || !p$cur %in% vapply(p$items, `[[`, "", "id")) p$cur <- p$items[[1]]$id
  p
}
pr_json <- function(p) as.character(jsonlite::toJSON(p, auto_unbox = TRUE, null = "null", na = "null", digits = NA))
pr_cur <- function(p) { for (it in p$items) if (identical(it$id, p$cur)) return(it); p$items[[1]] }
pr_set_cur <- function(p, it) { for (j in seq_along(p$items)) if (identical(p$items[[j]]$id, it$id)) p$items[[j]] <- it; p }
pr_txt <- function(x) { x <- trimws(paste(as.character(unlist(x)), collapse = ", ")); if (is.na(x)) "" else x }
pr_rows_ok <- function(rows, k) Filter(function(r) nzchar(pr_txt(r[[k]])), rows %||% list())

# the protocol counts as done with the question, the PICOT (population, intervention, outcome) and at least one inclusion criterion
pr_done <- function(it, q) nzchar(pr_txt(it$f$question)) && all(vapply(c("p", "i", "o"), function(k) nzchar(trimws(q[[k]] %||% "")), TRUE)) && length(pr_rows_ok(it$rows$incl, "what")) > 0
# started = something typed in the protocol itself (the PICOT shared with Screening does not count: a review made before this step has one)
pr_started <- function(it, q) any(nzchar(vapply(it$f[setdiff(names(it$f), c("reg_status", "reg_where", "status", "m_grade", "s_rerun", "s_unpub", "s_dbs"))], pr_txt, ""))) || length(unlist(it$rows)) > 0

# the text of each PROSPERO field, from the protocol, the PICOT and the search strategy
pr_prospero_values <- function(it, q, reg = "") {
  f <- it$f; g <- function(k) pr_txt(f[[k]]); rw <- it$rows
  rowtxt <- function(rows, ks, sep = "; ") { r <- Filter(function(z) any(nzchar(vapply(ks, function(k) pr_txt(z[[k]]), ""))), rows %||% list())
    if (!length(r)) return(""); paste(vapply(r, function(z) { v <- vapply(ks, function(k) pr_txt(z[[k]]), ""); paste(v[nzchar(v)], collapse = ", ") }, ""), collapse = sep) }
  outc <- function(rows) { r <- pr_rows_ok(rows, "name"); if (!length(r)) return("")
    paste(vapply(r, function(z) paste0(pr_txt(z$name), if (nzchar(pr_txt(z$def))) paste0(": ", pr_txt(z$def)) else "", if (nzchar(pr_txt(z$measure))) paste0(". Measure of effect: ", pr_txt(z$measure)) else "", if (nzchar(pr_txt(z$time))) paste0(". Timing: ", pr_txt(z$time)) else "", "."), ""), collapse = "\n") }
  crit <- function(rows) { r <- pr_rows_ok(rows, "what"); if (!length(r)) return(character()); vapply(r, function(z) paste0(pr_txt(z$what), if (nzchar(pr_txt(z$why))) sprintf(" (%s)", pr_txt(z$why)) else ""), "") }
  dbs <- vapply(as.character(unlist(f$s_dbs)), function(d) SR_DBS[[d]]$name %||% d, "")
  y1 <- g("s_from"); y2 <- g("s_to"); lg <- names(SR_LANGS)[match(as.character(unlist(f$s_langs)), SR_LANGS)]
  lims <- vapply(pr_rows_ok(rw$limits, "what"), function(z) paste0(pr_txt(z$what), if (nzchar(pr_txt(z$why))) sprintf(" (%s)", pr_txt(z$why)) else ""), "")
  searches <- paste0(if (length(dbs)) sprintf("We will search %s", wr_list(unname(dbs))) else "", if (nzchar(y1) || nzchar(y2)) sprintf(" from %s to %s", if (nzchar(y1)) y1 else "inception", if (nzchar(y2)) y2 else "the date of the search") else "", if (length(dbs)) "." else "",
    if (nzchar(g("s_other"))) paste0(" Other sources: ", sub("[.]$", "", g("s_other")), ".") else "",
    if (length(lg)) sprintf(" Limited to studies in %s.", paste(lg, collapse = ", ")) else " No language limits.",
    if (isTRUE(f$s_humans)) " Human studies only." else "", if (length(lims)) sprintf(" Other limits: %s.", paste(lims, collapse = "; ")) else "",
    if (isTRUE(f$s_rerun)) " The searches will be run again before the final analysis." else "", if (isTRUE(f$s_unpub)) " Unpublished studies will be sought." else "")
  pop <- paste0(trimws(q$p %||% ""), if (length(crit(rw$incl))) paste0("\nInclusion: ", paste(crit(rw$incl), collapse = "; "), ".") else "", if (length(crit(rw$excl))) paste0("\nExclusion: ", paste(crit(rw$excl), collapse = "; "), ".") else "")
  st <- f$stage %||% list(); stage <- paste(vapply(seq_along(PR_STAGES), function(i) { s <- st[[as.character(i)]] %||% list(); sprintf("%s: started %s, completed %s", PR_STAGES[i], if (isTRUE(s$s)) "yes" else "no", if (isTRUE(s$c)) "yes" else "no") }, ""), collapse = "\n")
  rob <- paste0(if (length(unlist(f$m_rob_tool))) paste0("Tool: ", paste(unlist(f$m_rob_tool), collapse = ", "), ". ") else "", g("m_rob"))
  synth <- paste0(if (nzchar(g("m_model"))) paste0("Model: ", g("m_model"), ". ") else "", g("m_synth"), if (isTRUE(f$m_grade)) " The certainty of the evidence will be rated with GRADE." else "")
  regd <- paste0(if (!nzchar(g("reg_status")) || identical(g("reg_status"), "Not registered")) "Not registered. " else paste0(g("reg_status"), if (nzchar(g("reg_where"))) paste0(" in ", if (identical(g("reg_where"), "Other")) g("reg_other") else g("reg_where")) else "", if (nzchar(g("reg_id"))) paste0(", ", g("reg_id")) else "", if (nzchar(g("reg_date"))) paste0(", on ", g("reg_date")) else "", if (nzchar(g("reg_url"))) paste0(", ", g("reg_url")) else "", ". "), g("other_reg"))
  c(g("title_work"), g("title_orig"), g("start"), g("end"), stage,
    g("contact"), g("contact_email"), g("contact_addr"), g("contact_phone"), g("org"),
    rowtxt(rw$team, c("name", "aff", "email", "country", "orcid"), "\n"), g("funding"), g("coi"), g("collab"), g("question"),
    trimws(searches), g("s_url"), g("condition"), pop, trimws(q$i %||% ""),
    trimws(q$c %||% ""), trimws(q$t %||% ""), g("context"), outc(rw$prim), outc(rw$sec),
    paste(c(g("m_screen"), g("m_extract")), collapse = if (nzchar(g("m_screen")) && nzchar(g("m_extract"))) "\n" else ""), trimws(rob), trimws(synth), g("m_sub"), g("m_type"),
    g("language"), g("country"), trimws(regd), g("proto_url"), g("dissem"),
    g("keywords"), g("existing"), g("status"), g("addl"), g("title_final"))
}
pr_markdown <- function(it, q, name = "Protocol") {
  v <- pr_prospero_values(it, q)
  paste0("# ", if (nzchar(pr_txt(it$f$title_work))) pr_txt(it$f$title_work) else name, "\n\n",
    "Protocol in the fields of the PROSPERO registration form. Fields marked * are required by PROSPERO.\n\n",
    paste(vapply(seq_along(PR_PROSPERO), function(i) sprintf("## %d. %s%s\n\n%s\n", i, PR_PROSPERO[i], if (i %in% PR_REQUIRED) " *" else "", if (nzchar(v[i])) v[i] else "_[To complete]_"), ""), collapse = "\n"))
}
pr_docx <- function(path, it, q, name = "Protocol") {
  v <- pr_prospero_values(it, q); run <- function(x, b = FALSE, i = FALSE) list(list(x = x, b = b, i = i))
  B <- list(list(t = "h", l = 1, runs = run(if (nzchar(pr_txt(it$f$title_work))) pr_txt(it$f$title_work) else name), nonum = TRUE),
            list(t = "p", runs = run("Protocol in the fields of the PROSPERO registration form. Fields marked * are required by PROSPERO.", i = TRUE)))
  for (i in seq_along(PR_PROSPERO)) {
    B[[length(B) + 1]] <- list(t = "h", l = 2, runs = run(sprintf("%d. %s%s", i, PR_PROSPERO[i], if (i %in% PR_REQUIRED) " *" else "")), nonum = TRUE)
    lines <- if (nzchar(v[i])) strsplit(v[i], "\n", fixed = TRUE)[[1]] else "[To complete]"
    for (l in lines) B[[length(B) + 1]] <- list(t = "p", runs = run(l, i = !nzchar(v[i])))
  }
  wr_docx(path, B, list(font = "Calibri", size = 11, lh = 1.15, margin = 1, align = "left", pages = FALSE, lines = FALSE, numbered = FALSE), title = "Protocol")
}
# the spec as the page needs it (the database and language lists filled in)
pr_spec_json <- function() {
  sec <- lapply(PR_SECTIONS, function(s) { s$fields <- lapply(s$fields, function(f) {
    if (identical(f$opts, "dbs")) f$opts <- lapply(SR_DB_IDS, function(d) list(v = d, l = SR_DBS[[d]]$name))
    else if (identical(f$opts, "langs")) f$opts <- lapply(names(SR_LANGS), function(n) list(v = SR_LANGS[[n]], l = n))
    else if (!is.null(f$opts)) f$opts <- lapply(f$opts, function(o) list(v = o, l = o))
    f }); s })
  jsonlite::toJSON(list(sections = sec, stages = PR_STAGES), auto_unbox = TRUE, null = "null")
}
