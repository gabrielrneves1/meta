# Writing: the journal rules, the outline of the paper (its story) and the drafts that follow it.
# The outline says what the paper argues (one main message), which outcome is primary and the order of the rest, and what
# else is reported. The skeleton below is the order of ideas of well-reported meta-analyses (PRISMA 2020 items, Cochrane
# Handbook chapter 15): each move becomes one subheading or paragraph in Write, drafted from the project when it can be.

# ---------------------------------------------------------------------------------------------- the journal rules
# every rule a template can hold, with its default; the presets in WR_PRESETS only set what differs
WR_FMT_DEFAULTS <- list(
  font = "Times New Roman", size = 12, lh = 2, margin = 1, paper = "letter", align = "left", indent = 0, pspace = 0,
  h1 = "bold", h2 = "bold-italic", h3 = "italic", numbered = FALSE, spelling = "us",
  tp_authors = TRUE, tp_affil = TRUE, tp_orcid = FALSE, tp_corr = TRUE, tp_running = TRUE, tp_kw = TRUE, tp_counts = TRUE,
  abs = "structured", abs_heads = "Background; Methods; Results; Conclusions", keypoints = FALSE,
  dec = 2, ci = "to", pstyle = "p = 0.03", lead0 = TRUE, thou = ",", abbr = "first", het = "i2tau",
  ref = "vancouver", cite = "brackets", ref_order = "cite", etal = 6, doi = TRUE,
  figs = "end", legends = "under",
  count = "words", abs_words = 300, main_words = 4000, max_figs = 0, max_tabs = 0, max_refs = 0, kw = 5,
  lines = FALSE, pages = TRUE)
wr_fmt_full <- function(f) { f <- f %||% list(); for (k in names(WR_FMT_DEFAULTS)) if (is.null(f[[k]])) f[[k]] <- WR_FMT_DEFAULTS[[k]]; f }

# ---------------------------------------------------------------------------------------------- numbers, as the journal writes them
WR_NUM <- new.env()
wr_num_style <- function(f) { f <- wr_fmt_full(f); WR_NUM$dec <- as.integer(f$dec %||% 2); WR_NUM$ci <- f$ci; WR_NUM$p <- f$pstyle; WR_NUM$lead0 <- !identical(f$lead0, FALSE); WR_NUM$thou <- f$thou; WR_NUM$het <- f$het }
wr_num_style(list())
wr_lead <- function(s) if (isFALSE(WR_NUM$lead0)) sub("^(−?)0\\.", "\\1.", s) else s
wr_ci <- function(lo, hi, d = NULL) {
  a <- wr_f(lo, d); b <- wr_f(hi, d)
  switch(WR_NUM$ci %||% "to", dash = sprintf("%s–%s", a, b), comma = sprintf("%s, %s", a, b), bracket = sprintf("[%s; %s]", a, b), sprintf("%s to %s", a, b))
}

# ---------------------------------------------------------------------------------------------- the outline
wr_outline <- function(wrs, outcomes) {
  o <- wrs$outline %||% list()
  ids <- as.character(outcomes$oid %||% character())
  ord <- as.character(unlist(o$order)); ord <- c(intersect(ord, ids), setdiff(ids, ord))
  role <- o$role %||% list()
  for (i in seq_along(ord)) if (is.null(role[[ord[i]]])) role[[ord[i]]] <- if (i == 1) "p" else "s"
  if (length(ord) && !any(unlist(role[ord]) == "p")) { first <- ord[unlist(role[ord]) != "x"][1]; if (!is.na(first)) role[[first]] <- "p" }
  rep <- modifyList(list(rob = TRUE, sens = TRUE, sub = FALSE, pb = TRUE, grade = TRUE), o$rep %||% list())
  list(msg = as.character(o$msg %||% ""), order = ord, role = role, rep = rep)
}
wr_primary <- function(OL) { p <- OL$order[vapply(OL$order, function(k) identical(OL$role[[k]], "p"), TRUE)]; if (length(p)) p[1] else NA_character_ }
wr_secondary <- function(OL) OL$order[vapply(OL$order, function(k) identical(OL$role[[k]], "s"), TRUE)]

# the skeleton: each move has a section, a title, what it should say, where its words come from, and the linked block that drafts it
wr_moves <- function(F) {
  OL <- F$outline; oc <- F$outcomes_df; nm <- function(k) { i <- match(k, as.character(oc$oid)); if (is.na(i)) k else as.character(oc$name[i]) }
  pk <- wr_primary(OL); sk <- wr_secondary(OL); rep <- OL$rep
  mv <- function(sec, id, title, say, src, block = NA_character_, prisma = "") list(sec = sec, id = id, title = title, say = say, src = src, block = block, prisma = prisma)
  out <- list(
    # Introduction (PRISMA 3 and 4)
    mv("intro", "i_problem", "Background", "The condition, how common and serious it is, and the treatments compared.", "you", prisma = "3"),
    mv("intro", "i_gap", "What is known and what is missing", "Earlier trials and reviews, where they disagree, and the gap this review fills.", "evidence", prisma = "3"),
    mv("intro", "i_obj", "Objective", "The review question and the outcomes, in one sentence.", "project", "i_obj", prisma = "4"),
    # Methods (PRISMA 5 to 15, and 24)
    mv("methods", "m_proto", "Protocol and registration", "How the review was reported and whether the protocol was registered.", "project", "m_design", prisma = "24"),
    mv("methods", "m_elig", "Eligibility criteria", "Population, intervention, comparator, outcomes and designs included; what was excluded.", "project", "m_elig", prisma = "5"),
    mv("methods", "m_srch", "Information sources and search", "The databases, the date each was searched, and the search strategy.", "project", "m_search", prisma = "6, 7"),
    mv("methods", "m_sel", "Study selection", "Who screened titles, abstracts and full texts, and how disagreements were resolved.", "project", "m_screen", prisma = "8"),
    mv("methods", "m_data", "Data collection and data items", "Who extracted the data, which study and patient characteristics, and the outcomes.", "project", "m_extract,m_outc", prisma = "9, 10"))
  if (isTRUE(rep$rob)) out <- c(out, list(mv("methods", "m_rob", "Risk of bias assessment", "The tool used for each design and who assessed it.", "project", "m_rob", prisma = "11")))
  out <- c(out, list(
    mv("methods", "m_eff", "Effect measures", "The measure of each outcome and how studies were combined.", "project", "m_effect", prisma = "12"),
    mv("methods", "m_syn", "Synthesis methods", "The model, the estimator, heterogeneity and the software.", "project", "m_stats", prisma = "13")))
  if (isTRUE(rep$sub)) out <- c(out, list(mv("methods", "m_sub", "Subgroup analysis and meta-regression", "Which characteristics were explored, and why.", "project", "m_more", prisma = "13d")))
  if (isTRUE(rep$sens)) out <- c(out, list(mv("methods", "m_sens", "Sensitivity analyses", "How robust the results are when studies are removed.", "project", "m_sensm", prisma = "13f")))
  if (isTRUE(rep$pb)) out <- c(out, list(mv("methods", "m_repb", "Reporting bias assessment", "Small-study effects: funnel plot and test, when there are enough studies.", "project", "m_repb", prisma = "14")))
  if (isTRUE(rep$grade)) out <- c(out, list(mv("methods", "m_grade", "Certainty of the evidence", "The GRADE approach.", "project", "m_grade", prisma = "15")))
  # Results (PRISMA 16 to 22)
  out <- c(out, list(
    mv("results", "r_sel", "Study selection", "Records found, screened and included, with the flow chart.", "project", "r_select", prisma = "16"),
    mv("results", "r_char", "Study characteristics", "The included studies and their patients, with Table 1.", "project", "r_chars", prisma = "17")))
  if (isTRUE(rep$rob)) out <- c(out, list(mv("results", "r_rob", "Risk of bias in studies", "How many studies were at low, some or high risk, by domain.", "project", "r_rob", prisma = "18")))
  out <- c(out, list(mv("results", "r_prim", if (is.na(pk)) "Primary outcome" else paste0("Primary outcome: ", nm(pk)), "The pooled result, its interval and heterogeneity, with the forest plot.", "project", "r_main", prisma = "19, 20")))
  if (length(sk)) out <- c(out, list(mv("results", "r_sec", "Secondary outcomes", paste0(paste(vapply(sk, nm, ""), collapse = ", "), ": one paragraph each, written the same way."), "project", "r_sec", prisma = "20")))
  if (isTRUE(rep$sub)) out <- c(out, list(mv("results", "r_subg", "Subgroup analysis and meta-regression", "Whether the effect differed between groups of studies.", "project", "r_sub,r_mr", prisma = "20c")))
  if (isTRUE(rep$sens)) out <- c(out, list(mv("results", "r_sens", "Sensitivity analyses", "The leave-one-out results.", "project", "r_sens", prisma = "20d")))
  if (isTRUE(rep$pb)) out <- c(out, list(mv("results", "r_bias", "Reporting biases", "The funnel plot and the test for small-study effects.", "project", "r_bias", prisma = "21")))
  if (isTRUE(rep$grade)) out <- c(out, list(mv("results", "r_cert", "Certainty of the evidence", "The certainty of each outcome, with the Summary of findings.", "project", "r_grade", prisma = "22")))
  # Discussion (PRISMA 23) and conclusion
  out <- c(out, list(
    mv("discussion", "d_main", "Principal findings", "The main message, with the primary result and its certainty.", "project", "d_main", prisma = "23a"),
    mv("discussion", "d_comp", "Comparison with other studies", "Earlier reviews and large trials: where they agree and where they do not.", "evidence", "d_ev", prisma = "23a"),
    mv("discussion", "d_expl", "Possible explanations", "Why the studies agree or disagree: patients, techniques, follow-up, bias.", "evidence", prisma = "23a"),
    mv("discussion", "d_lim", "Strengths and limitations of the evidence", "Risk of bias, heterogeneity, imprecision and the number of studies.", "project", "d_lim", prisma = "23b"),
    mv("discussion", "d_limr", "Limitations of the review process", "The search, the screening and the data collection.", "project", "d_limr", prisma = "23c"),
    mv("discussion", "d_impl", "Implications for practice", "What a clinician can take from these results.", "you", prisma = "23d"),
    mv("discussion", "d_impr", "Implications for research", "The trials or analyses that would answer what is still uncertain.", "you", prisma = "23d"),
    mv("conclusions", "c_main", "Conclusion", "The main message, in two or three sentences.", "project", "c_main")))
  out
}
# the subheadings the page had before this skeleton: they are renamed when the page is built again
WR_OLD_TITLES <- c("Protocol and eligibility", "Search and selection", "Data collection and risk of bias", "Outcomes and synthesis", "Characteristics and risk of bias",
                   "Subgroups and meta-regression", "Sensitivity and publication bias", "Strengths and limitations", "Implications", "What the problem is")

# ---------------------------------------------------------------------------------------------- drafts that follow the outline
# inside a sentence: "Mechanical Ventilation" becomes "mechanical ventilation"; acronyms (PCI, CTO, ME) and units stay as they are
wr_lc1 <- function(x) { x <- trimws(as.character(x %||% "")); if (!nzchar(x)) return(x)
  w <- strsplit(x, " ", fixed = TRUE)[[1]]; low <- grepl("^[A-Z][a-z]+[,.;:]?$", w) & !grepl("^[A-Z][a-z]*[A-Z]", w); w[low] <- tolower(w[low]); paste(w, collapse = " ") }
wr_oc_name <- function(F, k) { oc <- F$outcomes_df; i <- match(k, as.character(oc$oid)); if (is.na(i)) "" else as.character(oc$name[i]) }

# one outcome, written the same way for the primary and the secondary ones
wr_outcome_sentence <- function(F, k, lead = TRUE) {
  P <- F$pools[[k]]; nm <- wr_lc1(wr_oc_name(F, k))
  if (is.null(P)) return(NULL)
  eff <- WR_SM[[P$sm]] %||% "effect"; prop <- P$sm %in% c("PLOGIT", "PFT", "PAS", "PRAW", "PLN"); d <- if (prop) 3 else NULL
  sig <- is.finite(P$p) && P$p < 0.05
  oc <- F$outcomes_df; i <- match(k, as.character(oc$oid)); g1 <- if (!is.na(i)) as.character(oc$g1[i]) else ""; g2 <- if (!is.na(i)) as.character(oc$g2[i]) else ""
  arms <- if (nzchar(g1) && nzchar(g2)) sprintf("%s and %s", g1, g2) else "the groups"
  verdict <- if (prop) sprintf("the pooled %s of %s was %s (95%% CI %s)", eff, nm, wr_f(P$est, 3), wr_ci(P$lo, P$hi, 3))
    else if (sig) sprintf("%s differed in %s (%s %s; 95%% CI %s; %s)", arms, nm, eff, wr_f(P$est), wr_ci(P$lo, P$hi), wr_p(P$p))
    else sprintf("%s did not differ in %s (%s %s; 95%% CI %s; %s)", arms, nm, eff, wr_f(P$est), wr_ci(P$lo, P$hi), wr_p(P$p))
  n <- if (is.finite(P$n) && P$n > 0) sprintf(" with %s participants", wr_n(P$n)) else ""
  fk <- if (identical(k, wr_primary(F$outline))) "forest" else paste0("forest_", k)
  fig <- if (!is.null(F$figno[[fk]])) sprintf("; Figure %d", F$figno[[fk]]) else ""
  if (nzchar(fig)) verdict <- sub("\\)$", paste0(fig, ")"), verdict)
  het <- if (is.finite(P$i2) && P$k > 1) { w <- wr_het_word(P$i2); sprintf("%s heterogeneity was %s (I² = %s%%)", if (w %in% c("substantial", "considerable")) ", but" else ", and", w, wr_f(P$i2, 0)) } else ""
  sprintf("In the %s meta-analysis of %d %s%s, %s%s.", if (P$rand) "random-effects" else "common-effect", P$k, if (P$k == 1) "study" else "studies", n, verdict, het)
}
wr_b_obj <- function(F) {
  q <- F$q; g <- function(k) sub("[[:space:].;,]+$", "", trimws(q[[k]] %||% "")); pk <- wr_primary(F$outline)
  if (!nzchar(g("i"))) return(list(ok = FALSE, why = "Fill in the review question in Overview first.", html = wr_par(wr_ph("objective"))))
  cmp <- if (nzchar(g("c"))) sprintf(" with %s", wr_lc1(g("c"))) else ""
  pop <- if (nzchar(g("p"))) sprintf(" in %s", wr_lc1(g("p"))) else ""
  out <- if (!is.na(pk)) sprintf(" on %s", wr_lc1(wr_oc_name(F, pk))) else ""
  sec <- wr_secondary(F$outline); sec_t <- if (length(sec)) sprintf(", and on %s", wr_list(vapply(sec, function(k) wr_lc1(wr_oc_name(F, k)), ""))) else ""
  list(ok = TRUE, html = wr_par(sprintf("We performed a systematic review and meta-analysis to compare the effect of %s%s%s%s%s.", wr_lc1(g("i")), cmp, pop, out, sec_t)))
}
wr_outcome_par <- function(F, k) {
  nm <- wr_oc_name(F, k); s <- wr_outcome_sentence(F, k)
  if (is.null(s)) return(wr_par(sprintf("<i>%s.</i> ", wr_esc(wr_cap(nm))), wr_ph(paste("too few studies with numbers for", nm, "to pool"))))
  P <- F$pools[[k]]; f <- F$fits[[k]]; parts <- wr_esc(s)
  if (!is.null(P$pi)) parts <- paste0(parts, wr_esc(sprintf(" The 95%% prediction interval ranged from %s.", wr_ci(P$pi[1], P$pi[2]))))
  E <- tryCatch(wr_extras(f), error = function(e) list())
  if (!is.null(E$loo)) parts <- paste0(parts, wr_esc(sprintf(" In the leave-one-out analysis the estimate ranged from %s, and %s.", wr_ci(E$loo$min, E$loo$max),
    if (E$loo$any_cross == (P$lo <= wr_null(P$sm) && P$hi >= wr_null(P$sm))) "the conclusion did not change when any single study was removed" else "the conclusion changed when at least one study was removed")))
  if (P$k == 2) parts <- paste0(parts, " With only two studies, this estimate is imprecise and heterogeneity cannot be estimated reliably.")
  else if (P$k < 10) parts <- paste0(parts, sprintf(" With %d studies, small-study effects could not be assessed.", P$k))
  wr_par(sprintf("<i>%s.</i> ", wr_esc(wr_cap(nm))), parts)
}
wr_b_sec <- function(F) {
  sk <- wr_secondary(F$outline)
  if (!length(sk)) return(list(ok = FALSE, why = "Mark an outcome as secondary in the Plan.", html = wr_par(wr_ph("secondary outcomes"))))
  list(ok = TRUE, html = paste(vapply(sk, function(k) wr_outcome_par(F, k), ""), collapse = ""))
}
wr_b_moutc <- function(F) {
  pk <- wr_primary(F$outline); sk <- wr_secondary(F$outline)
  if (is.na(pk)) return(list(ok = FALSE, why = "Choose the primary outcome in the Plan.", html = wr_par(wr_ph("outcomes"))))
  sec <- if (length(sk)) sprintf(" Secondary outcomes were %s.", wr_esc(wr_list(vapply(sk, function(k) wr_lc1(wr_oc_name(F, k)), "")))) else ""
  list(ok = TRUE, html = wr_par(sprintf("The primary outcome was %s.%s", wr_esc(wr_lc1(wr_oc_name(F, pk))), sec)))
}
wr_b_grade_m <- function(F) list(ok = TRUE, html = wr_par("The certainty of the evidence for each outcome was graded with the GRADE approach as high, moderate, low or very low, considering risk of bias, inconsistency, indirectness, imprecision and publication bias."))
wr_b_grade_r <- function(F) {
  G <- F$grade %||% list(); G <- Filter(function(o) isTRUE(o$rated), G)
  if (!length(G)) return(list(ok = FALSE, why = "Rate the outcomes in GRADE first.", html = wr_par(wr_ph("certainty of the evidence"))))
  list(ok = TRUE, html = wr_par(paste(vapply(G, function(o) sprintf("The certainty of the evidence for %s was %s.", wr_esc(wr_lc1(o$name)), tolower(o$cert)), ""), collapse = " ")))
}
wr_b_dmain <- function(F) {
  pk <- wr_primary(F$outline); msg <- trimws(F$outline$msg %||% "")
  s <- if (!is.na(pk)) wr_outcome_sentence(F, pk) else NULL
  if (!nzchar(msg) && is.null(s)) return(list(ok = FALSE, why = "Write the main message in the Plan, or run the analysis of the primary outcome.", html = wr_par(wr_ph("principal findings"))))
  first <- if (nzchar(msg)) wr_esc(sub("([^.])$", "\\1.", msg)) else ""
  g <- Filter(function(o) isTRUE(o$rated) && identical(tolower(o$name), tolower(wr_oc_name(F, pk))), F$grade %||% list())
  cert <- if (length(g)) sprintf(" The certainty of this evidence was %s.", tolower(g[[1]]$cert)) else ""
  body <- if (!is.null(s)) paste0(" ", wr_esc(sub("^In the", "In our", s))) else ""
  list(ok = TRUE, html = wr_par(paste0(first, body, cert)))
}
wr_b_dlim <- function(F) {
  c <- F$cn; P <- F$pool; parts <- character()
  if (F$n_rev < 2) parts <- c(parts, "screening and data extraction were done by a single reviewer")
  if (!is.null(P) && P$k < 10) parts <- c(parts, sprintf("only %d studies contributed to the primary outcome, which limits the assessment of small-study effects", P$k))
  if (!is.null(P) && is.finite(P$i2) && P$i2 >= 50) parts <- c(parts, sprintf("heterogeneity was %s (I² = %s%%)", wr_het_word(P$i2), wr_f(P$i2, 0)))
  rbn <- length(wr_rob_done(F)); if (c$ma_n > 0 && rbn < c$ma_n) parts <- c(parts, if (rbn == 0) "the risk of bias of the included studies was not assessed" else sprintf("the risk of bias was assessed for %d of %d studies", rbn, c$ma_n))
  if (!length(parts)) return(list(ok = FALSE, why = "Nothing in the project points to a limitation yet; write this paragraph yourself.", html = wr_par(wr_ph("strengths and limitations"))))
  list(ok = TRUE, html = wr_par(sprintf("This review has limitations: %s. %s", wr_list(parts), wr_ph("add the strengths of the review and other limitations"))))
}
wr_b_cmain <- function(F) {
  msg <- trimws(F$outline$msg %||% "")
  if (!nzchar(msg)) return(list(ok = FALSE, why = "Write the main message in the Plan first.", html = wr_par(wr_ph("conclusion"))))
  list(ok = TRUE, html = wr_par(wr_esc(sub("([^.])$", "\\1.", msg)), " ", wr_ph("what it means for practice or research")))
}

WR_BLOCKS_STORY <- list(
  list(id = "i_obj", sec = "intro", title = "Objective", fun = wr_b_obj),
  list(id = "m_outc", sec = "methods", title = "Outcomes", fun = wr_b_moutc),
  list(id = "m_grade", sec = "methods", title = "Certainty of the evidence", fun = wr_b_grade_m),
  list(id = "r_sec", sec = "results", title = "Secondary outcomes", fun = wr_b_sec),
  list(id = "r_grade", sec = "results", title = "Certainty of the evidence", fun = wr_b_grade_r),
  list(id = "d_main", sec = "discussion", title = "Principal findings", fun = wr_b_dmain),
  list(id = "d_lim", sec = "discussion", title = "Strengths and limitations", fun = wr_b_dlim),
  list(id = "c_main", sec = "conclusions", title = "Conclusion", fun = wr_b_cmain))

# ---------------------------------------------------------------------------------------------- your own supplement items
WR_OWN_KIND <- c(image = "Figure", table = "Table", text = "Text", file = "File")
# every supplement item in the order of the list: built-in ones by id, your own by "u_..." id
wr_supp_items <- function(sel, own) {
  out <- lapply(as.character(sel), function(id) {
    if (startsWith(id, "u_")) { o <- own[[id]]; if (is.null(o)) return(NULL); list(id = id, kind = WR_OWN_KIND[[o$kind %||% "text"]], title = o$title %||% "Untitled", own = TRUE, o = o) }
    else { it <- Filter(function(z) z$id == id, WR_SUPP); if (!length(it)) return(NULL); c(it[[1]], list(own = FALSE)) }
  })
  Filter(Negate(is.null), out)
}
wr_supp_labels <- function(items) {
  n <- list(); out <- character()
  for (it in items) { n[[it$kind]] <- (n[[it$kind]] %||% 0L) + 1L; out[[it$id]] <- sprintf("Supplementary %s S%d", it$kind, n[[it$kind]]) }
  out
}

# ---------------------------------------------------------------------------------------------- the check of the whole set
wr_check_story <- function(F, D) {
  out <- list(); add <- function(level, where, text) out[[length(out) + 1]] <<- list(level = level, where = where, text = text)
  txt <- function(id) { x <- D$sec[[id]]; if (is.null(x)) "" else as.character(x) }
  res <- txt("results"); disc <- txt("discussion"); concl <- txt("conclusions"); allt <- paste(vapply(names(D$sec), txt, ""), collapse = "\n")
  OL <- F$outline; pk <- wr_primary(OL)
  # the order of the story
  if (!is.na(pk) && nzchar(res)) {
    pos <- function(k) { nm <- wr_oc_name(F, k); if (!nzchar(nm)) return(NA_integer_); r <- regexpr(tolower(nm), tolower(res), fixed = TRUE); if (r < 0) NA_integer_ else as.integer(r) }
    pp <- pos(pk)
    for (k in wr_secondary(OL)) { sp <- pos(k); if (!is.na(pp) && !is.na(sp) && sp < pp) { add("error", "results", sprintf("The Results present %s before %s, the primary outcome.", wr_oc_name(F, k), wr_oc_name(F, pk))); break } }
  }
  # every supplement item is cited
  items <- wr_supp_items(F$supp, F$own %||% list()); labs <- wr_supp_labels(items)
  for (id in names(labs)) { short <- sub("^Supplementary ", "", labs[[id]])
    if (!grepl(short, allt, fixed = TRUE)) { it <- Filter(function(z) z$id == id, items)[[1]]; add("warn", "results", sprintf("%s (%s) is never cited in the text.", labs[[id]], it$title)) } }
  # the Discussion and the conclusion
  if (nzchar(disc) && !grepl("(?i)limitation", disc, perl = TRUE)) add("warn", "discussion", "The Discussion has no paragraph on limitations.")
  msg <- trimws(OL$msg %||% "")
  if (nzchar(msg) && nzchar(concl)) {
    kw <- function(x) unique(tolower(regmatches(x, gregexpr("[A-Za-z]{5,}", x))[[1]])); a <- kw(msg); b <- kw(concl)
    if (length(a) >= 3 && length(intersect(a, b)) / length(a) < 0.3) add("warn", "conclusions", "The conclusion does not say what the main message of the Plan says.")
  }
  # the limits of the journal template
  fmt <- wr_fmt_full(D$fmt)
  if (as.numeric(fmt$max_figs) > 0 && D$n_fig > as.numeric(fmt$max_figs)) add("tip", "figures", sprintf("The template allows %d figures; the manuscript has %d. Move one to the supplement.", as.integer(fmt$max_figs), D$n_fig))
  if (as.numeric(fmt$max_tabs) > 0 && D$n_tab > as.numeric(fmt$max_tabs)) add("tip", "tables", sprintf("The template allows %d tables; the manuscript has %d. Move one to the supplement.", as.integer(fmt$max_tabs), D$n_tab))
  if (as.numeric(fmt$max_refs) > 0 && isTRUE(D$n_refs > as.numeric(fmt$max_refs))) add("tip", "refs", sprintf("The template allows %d references; the manuscript has %d.", as.integer(fmt$max_refs), as.integer(D$n_refs)))
  out
}

wr_size <- function(b) { b <- suppressWarnings(as.numeric(b %||% 0)); if (!is.finite(b) || b <= 0) "" else if (b < 1024^2) sprintf("%.0f KB", b / 1024) else sprintf("%.1f MB", b / 1024^2) }


# ---------------------------------------------------------------------------------------------- the authors, from the people you saved
WR_AU_FIELDS <- c(name = "Full name", degrees = "Degrees (MD, PhD)", position = "Position (Professor of Cardiology)", dept = "Department", inst = "Institution", city = "City", country = "Country",
                  aff2 = "Second affiliation (optional, written in full)", email = "Email", orcid = "ORCID")
wr_aff_of <- function(a) { x <- c(a$dept, a$inst, a$city, a$country); x <- trimws(as.character(unlist(x))); paste(x[nzchar(x)], collapse = ", ") }
wr_b_auth <- function(F) {
  A <- F$authors %||% list(); if (!length(A)) return(list(ok = FALSE, why = "Add the authors in the Authors tab of Write.", html = wr_par(wr_ph("authors"))))
  tp <- F$fmt; affs <- character()
  num <- function(x) { x <- trimws(x); if (!nzchar(x)) return(NULL); i <- match(x, affs); if (is.na(i)) { affs <<- c(affs, x); i <- length(affs) }; i }
  names_html <- vapply(A, function(a) {
    n <- c(num(wr_aff_of(a)), num(a$aff2 %||% "")); nm <- wr_esc(a$name %||% ""); dg <- trimws(a$degrees %||% "")
    paste0(nm, if (nzchar(dg)) paste0(", ", wr_esc(dg)) else "", if (length(n) && !isFALSE(tp$tp_affil)) sprintf("<sup>%s</sup>", paste(n, collapse = ",")) else "", if (isTRUE(a$corr)) "*" else "")
  }, "")
  out <- sprintf('<p class="wr-c">%s</p>', paste(names_html, collapse = "; "))
  if (!isFALSE(tp$tp_affil) && length(affs)) out <- paste0(out, paste(sprintf('<p class="wr-c wr-aff"><sup>%d</sup> %s</p>', seq_along(affs), wr_esc(affs)), collapse = ""))
  if (isTRUE(tp$tp_orcid)) { oc <- Filter(function(a) nzchar(a$orcid %||% ""), A); if (length(oc)) out <- paste0(out, sprintf('<p class="wr-c wr-aff">ORCID: %s</p>', wr_esc(paste(vapply(oc, function(a) sprintf("%s %s", a$name, a$orcid), ""), collapse = "; ")))) }
  if (!isFALSE(tp$tp_corr)) { cc <- Filter(function(a) isTRUE(a$corr), A); c1 <- if (length(cc)) cc[[1]] else A[[1]]
    out <- paste0(out, sprintf("<p>*Corresponding author: %s%s%s%s</p>", wr_esc(c1$name %||% ""), if (nzchar(trimws(c1$position %||% ""))) paste0(", ", wr_esc(c1$position)) else "", if (nzchar(wr_aff_of(c1))) paste0(". ", wr_esc(wr_aff_of(c1))) else "",
      if (nzchar(c1$email %||% "")) paste0(". Email: ", wr_esc(c1$email)) else ". Email: " %+% wr_ph("email"))) }
  list(ok = TRUE, html = out)
}
WR_BLOCKS_STORY[[length(WR_BLOCKS_STORY) + 1]] <- list(id = "t_auth", sec = "title", title = "Authors and affiliations", fun = wr_b_auth)


# ---------------------------------------------------------------------------------------------- drafts that only say what was done
# Every sentence below is built from the project: what was imported and screened, which tools were used, and the analysis of each
# outcome with the settings it was actually run with. Where the project does not know something, the draft leaves a placeholder.
wr_override <- function(id, fun) { i <- which(vapply(WR_BLOCKS, `[[`, "", "id") == id); if (length(i)) WR_BLOCKS[[i]]$fun <<- fun }

wr_b_search2 <- function(F) {
  s <- F$sources
  if (!nrow(s)) return(list(ok = FALSE, why = "Import your searches in Screening first.", html = wr_par("We searched ", wr_ph("databases"), ".")))
  dts <- vapply(s$name, function(n) { d <- F$sdates[[n]]; if (is.null(d)) NA_character_ else wr_date(d) }, "")
  each <- vapply(seq_len(nrow(s)), function(i) if (is.na(dts[i])) sprintf("%s (searched on %s)", wr_esc(s$name[i]), wr_ph("date")) else sprintf("%s (searched on %s)", wr_esc(s$name[i]), dts[i]), "")
  same <- length(unique(dts)) == 1 && !is.na(dts[1])
  body <- if (same) sprintf("We searched %s on %s.", wr_list(vapply(s$name, wr_esc, "")), dts[1]) else sprintf("We searched %s.", wr_list(each))
  sup <- wr_supp_ref(F, "search"); sup <- if (nzchar(sup)) sprintf(" The full search strategies are in %s.", sup) else sprintf(" %s", wr_ph("time span searched and the search strategy"))
  list(ok = TRUE, html = wr_par(body, sup))
}
wr_b_screen2 <- function(F) {
  n <- F$n_rev
  txt <- if (n >= 2) sprintf("After removal of duplicates, %s reviewers independently screened the titles and abstracts and then the full texts of the potentially eligible reports. %s", wr_num_word(n), wr_ph("how disagreements were resolved"))
         else "After removal of duplicates, one reviewer screened the titles and abstracts and then the full texts of the potentially eligible reports."
  list(ok = TRUE, html = wr_par(txt))
}
wr_rob_done <- function(F) Filter(function(x) (!is.null(x$overall) && !is.na(x$overall)) || (!is.null(x$nos) && is.finite(x$nos$total %||% NA)), F$rb %||% list())
wr_b_rob2 <- function(F) {
  r <- wr_rob_done(F)
  if (!length(r)) return(list(ok = FALSE, why = "Finish the risk-of-bias assessment of at least one study in Risk of bias first.", html = wr_par("The risk of bias was assessed with ", wr_ph("tool"), ".")))
  tools <- unique(vapply(r, `[[`, "", "tool"))
  d <- c(rob2 = "the Cochrane Risk of Bias 2 (RoB 2) tool for randomized trials", robins2 = "the Risk Of Bias In Non-randomized Studies of Interventions (ROBINS-I) tool", nos = "the Newcastle-Ottawa Scale")
  who <- if (F$n_rev >= 2) "Two reviewers independently assessed the risk of bias" else "One reviewer assessed the risk of bias"
  extra <- if ("nos" %in% tools) " Newcastle-Ottawa scores were taken as good (7 to 9 stars), fair (5 to 6) or poor (0 to 4)." else ""
  list(ok = TRUE, html = wr_par(sprintf("%s with %s.%s", who, wr_list(unname(d[tools])), extra)))
}
# the methods of every outcome in the paper, grouped when they share them
wr_b_stats2 <- function(F) {
  OL <- F$outline; ks <- c(wr_primary(OL), wr_secondary(OL)); ks <- ks[!is.na(ks)]
  fs <- Filter(Negate(is.null), lapply(ks, function(k) { f <- F$fits[[k]]; if (isTRUE(f$ok)) c(list(k = k, name = wr_lc1(wr_oc_name(F, k))), list(f = f)) else NULL }))
  if (!length(fs)) return(list(ok = FALSE, why = "Collect the numbers of at least two studies for an outcome first.", html = wr_par("Statistical analysis: ", wr_ph("run the analysis"))))
  meas <- vapply(fs, function(z) z$f$env$m$sm, ""); eff <- vapply(meas, function(x) WR_SM[[x]] %||% x, "")
  grp <- split(vapply(fs, `[[`, "", "name"), paste(eff, meas, sep = "|"))
  eff_txt <- paste(vapply(names(grp), function(g) { e <- strsplit(g, "|", fixed = TRUE)[[1]]; sprintf("%s as %ss (%s)", wr_list(grp[[g]]), e[1], e[2]) }, ""), collapse = "; ")
  out <- sprintf("We pooled %s, each with its 95%% confidence interval (CI).", eff_txt)
  dich <- Filter(function(z) z$f$p$type == "dich", fs)
  if (length(dich)) {
    mth <- vapply(dich, function(z) paste(z$f$p$method, z$f$p$incr), ""); u <- unique(mth)
    for (x in u) { zz <- dich[mth == x]; p <- zz[[1]]$f$p
      out <- paste0(out, sprintf(" For %s, studies were combined with the %s method%s.", wr_list(vapply(zz, `[[`, "", "name")), c(MH = "Mantel-Haenszel", Inverse = "inverse variance", Peto = "Peto")[[p$method]],
        if (p$method == "Peto") "" else if (p$incr == "all") ", adding 0.5 to all cells of every study when any study had a zero cell" else ", adding 0.5 to the cells of studies with a zero cell")) }
  }
  cont <- Filter(function(z) z$f$p$type != "dich", fs); if (length(cont)) out <- paste0(out, sprintf(" %s combined with the inverse variance method.", wr_cap(paste0(wr_list(vapply(cont, `[[`, "", "name")), if (length(cont) == 1) " was" else " were"))))
  mod <- vapply(fs, function(z) { p <- z$f$p; m <- z$f$env$m; paste(p$model, m$method.tau %||% p$tau, identical(m$method.random.ci, "HK"), isTRUE(p$pi)) }, ""); u <- unique(mod)
  for (x in u) { zz <- fs[mod == x]; p <- zz[[1]]$f$p; m <- zz[[1]]$f$env$m; who <- if (length(u) > 1) sprintf(" For %s,", wr_list(vapply(zz, `[[`, "", "name"))) else ""
    txt <- if (p$model == "common") " a common-effect model was used." else sprintf(" a random-effects model was used, with %s estimation of the between-study variance (τ²)%s%s.", WR_TAU[[m$method.tau %||% p$tau]] %||% p$tau,
      if (identical(m$method.random.ci, "HK")) " and the Hartung-Knapp adjustment of the confidence interval (with the ad hoc correction that keeps it from being narrower than the standard interval)" else "",
      if (p$model == "both") "; a common-effect model was also fitted" else "")
    out <- paste0(out, if (nzchar(who)) paste0(who, txt) else paste0(" A", substring(txt, 3)))
    if (p$model != "common" && isTRUE(p$pi)) out <- paste0(out, " A 95% prediction interval was calculated.") }
  out <- paste0(out, " Heterogeneity was assessed with Cochran's Q test, τ² and the I² statistic, described as low (below 25%), moderate (25 to 49%), substantial (50 to 74%) or considerable (75% or more).")
  loo <- Filter(function(z) z$f$k >= 3, fs); if (length(loo)) out <- paste0(out, sprintf(" A leave-one-out analysis, removing each study in turn, was done for %s.", wr_list(vapply(loo, `[[`, "", "name"))))
  big <- Filter(function(z) z$f$k >= 10, fs)
  if (length(big)) { b <- c(Egger = "Egger's", Harbord = "Harbord's", Peters = "Peters'", Begg = "Begg's", Thompson = "the Thompson-Sharp")[[big[[1]]$f$p$bias %||% "Egger"]]; out <- paste0(out, sprintf(" Small-study effects were examined with a funnel plot and %s test for %s.", b, wr_list(vapply(big, `[[`, "", "name")))) }
  small <- Filter(function(z) z$f$k < 10, fs); if (length(small)) out <- paste0(out, sprintf(" Small-study effects were not tested for %s, with fewer than 10 studies.", wr_list(vapply(small, `[[`, "", "name"))))
  out <- paste0(out, sprintf(" All analyses used R version %s with the meta package (version %s). Results with a two-sided p value below 0.05 are described as statistically significant.", F$rver, F$mver))
  list(ok = TRUE, html = wr_par(wr_esc(out)))
}
# the flow of records, as Screening counted it
wr_b_select2 <- function(F) {
  c <- F$cn
  if (!c$identified) return(list(ok = FALSE, why = "Import your searches in Screening first.", html = wr_par("Study selection: ", wr_ph("import your searches in Screening"))))
  ta_ex <- c$ta[["exclude"]]
  fig <- if (!is.null(F$figno$prisma)) sprintf(" (Figure %d)", F$figno$prisma) else ""
  inc <- c$ft[["include"]]; fex <- c$ft[["exclude"]]
  rs <- c$ft_reasons; rs <- rs[rs > 0]
  why <- if (length(rs)) sprintf(" (%s)", wr_list(vapply(seq_along(rs), function(i) sprintf("%s, n = %d", tolower(names(rs)[i]), rs[[i]]), ""))) else ""
  parts <- c(sprintf("The searches identified %s records.", wr_n(c$identified)),
    if (c$removed > 0) sprintf("After %s duplicates were removed, %s titles and abstracts were screened, and %s %s excluded at this stage.", wr_n(c$removed), wr_n(c$screened), wr_n(ta_ex), if (ta_ex == 1) "record was" else "records were")
    else sprintf("No duplicates were found; %s titles and abstracts were screened, and %s %s excluded at this stage.", wr_n(c$screened), wr_n(ta_ex), if (ta_ex == 1) "record was" else "records were"),
    if (c$not_retrieved > 0) sprintf("Of %s %s sought in full text, %s could not be retrieved and %s %s assessed for eligibility.", wr_n(c$to_full_text), if (c$to_full_text == 1) "report" else "reports", wr_n(c$not_retrieved), wr_n(c$read), if (c$read == 1) "was" else "were")
    else sprintf("%s full-text %s %s assessed for eligibility.", wr_cap(wr_num_word(c$read)), if (c$read == 1) "report" else "reports", if (c$read == 1) "was" else "were"),
    if (fex > 0) sprintf("%s %s excluded after full-text reading%s.", wr_cap(wr_num_word(fex)), if (fex == 1) "report was" else "reports were", why) else "No report was excluded after full-text reading.",
    sprintf("%s %s included in the systematic review%s%s.", wr_cap(wr_num_word(inc)), if (inc == 1) "study was" else "studies were", if (c$ma_n != inc) sprintf(", %d of them in the meta-analysis", c$ma_n) else "", fig))
  open <- c$ta[["pending"]] + c$ta[["conflict"]] + c$ft[["pending"]] + c$ft[["conflict"]]
  html <- wr_par(gsub("  +", " ", paste(parts[nzchar(parts)], collapse = " ")))
  if (open > 0) html <- paste0(html, wr_par(wr_ph(sprintf("%d screening decisions are still open in Screening; these numbers will change", open))))
  list(ok = TRUE, html = html)
}
wr_b_chars2 <- function(F) {
  c <- F$cn; pk <- wr_primary(F$outline); P <- if (!is.na(pk)) F$pools[[pk]] else F$pool
  if (!c$ma_n) return(list(ok = FALSE, why = "Include studies in Screening first.", html = wr_par(wr_ph("study characteristics"))))
  tb <- if (!is.null(F$tabno$t1)) sprintf(" Their characteristics are in Table %d", F$tabno$t1) else ""
  tb2 <- if (!is.null(F$tabno$t2)) sprintf("%s baseline patient characteristics in Table %d", if (nzchar(tb)) ", and their" else " Baseline patient characteristics are in", F$tabno$t2) else ""
  n <- if (!is.null(P) && is.finite(P$n) && P$n > 0) sprintf(" The analysis of %s included %s participants.", wr_lc1(wr_oc_name(F, pk)), wr_n(P$n)) else ""
  list(ok = TRUE, html = wr_par(sprintf("%s %s contributed to the meta-analysis.%s%s%s", wr_cap(wr_num_word(c$ma_n)), if (c$ma_n == 1) "study" else "studies", n, paste0(tb, tb2), if (nzchar(tb) || nzchar(tb2)) "." else "")))
}
wr_b_more2 <- function(F) {
  r <- wr_b_more(F); if (!isTRUE(r$ok)) return(r)
  nm <- trimws(F$an_outcome %||% ""); if (!nzchar(nm)) return(r)
  list(ok = TRUE, html = sub("^<p>", sprintf("<p>For %s: ", wr_esc(wr_lc1(nm))), r$html))
}
wr_b_grade_m2 <- function(F) {
  if (!length(Filter(function(o) isTRUE(o$rated), F$grade %||% list()))) return(list(ok = FALSE, why = "Rate at least one outcome in GRADE first.", html = wr_par(wr_ph("certainty of the evidence"))))
  wr_b_grade_m(F)
}
wr_override("m_search", wr_b_search2); wr_override("m_screen", wr_b_screen2); wr_override("m_rob", wr_b_rob2); wr_override("m_stats", wr_b_stats2)
wr_override("r_select", wr_b_select2); wr_override("r_chars", wr_b_chars2); wr_override("m_more", wr_b_more2)
WR_BLOCKS_STORY <- lapply(WR_BLOCKS_STORY, function(b) if (b$id == "m_grade") modifyList(b, list(fun = wr_b_grade_m2)) else b)


# ---------------------------------------------------------------------------------------------- Methods and Results split by PRISMA item
wr_fits_used <- function(F) {
  OL <- F$outline; ks <- c(wr_primary(OL), wr_secondary(OL)); ks <- ks[!is.na(ks)]
  Filter(Negate(is.null), lapply(ks, function(k) { f <- F$fits[[k]]; if (isTRUE(f$ok)) list(k = k, name = wr_lc1(wr_oc_name(F, k)), f = f) else NULL }))
}
wr_b_effect <- function(F) {
  fs <- wr_fits_used(F); if (!length(fs)) return(list(ok = FALSE, why = "Collect the numbers of at least two studies for an outcome first.", html = wr_par(wr_ph("effect measures"))))
  meas <- vapply(fs, function(z) z$f$env$m$sm, ""); eff <- vapply(meas, function(x) WR_SM[[x]] %||% x, "")
  key <- paste(eff, meas, sep = "|"); grp <- split(vapply(fs, `[[`, "", "name"), factor(key, levels = unique(key)))   # the primary outcome first
  out <- sprintf("We expressed %s, each with its 95%% confidence interval (CI).", paste(vapply(names(grp), function(g) { e <- strsplit(g, "|", fixed = TRUE)[[1]]; sprintf("%s as %ss (%s)", wr_list(grp[[g]]), e[1], e[2]) }, ""), collapse = "; "))
  dich <- Filter(function(z) z$f$p$type == "dich", fs)
  if (length(dich)) { mth <- vapply(dich, function(z) paste(z$f$p$method, z$f$p$incr, z$f$p$model), "")
    for (x in unique(mth)) { zz <- dich[mth == x]; p <- zz[[1]]$f$p
      # in a random-effects model the studies are weighted by inverse variance; Mantel-Haenszel or Peto give the common-effect estimate only
      mn <- c(MH = "Mantel-Haenszel", Inverse = "inverse variance", Peto = "Peto")[[p$method]]
      how <- if (p$model == "common") sprintf("studies were combined with the %s method", mn)
             else if (p$model == "both" && p$method != "Inverse") sprintf("the common-effect estimate used the %s method and the random-effects estimate inverse-variance weights", mn)
             else "the random-effects estimate weighted the studies by the inverse of their variance"
      out <- paste0(out, sprintf(" For %s, %s%s.", wr_list(vapply(zz, `[[`, "", "name")), how,
        if (p$method == "Peto") "" else if (p$incr == "all") ", adding 0.5 to all cells of every study when any study had a zero cell" else ", adding 0.5 to the cells of studies with a zero cell")) } }
  gl <- Filter(function(z) identical(z$f$p$prop_method, "GLMM"), fs)
  if (length(gl)) out <- paste0(out, sprintf(" %s pooled on the logit scale with a generalised linear mixed model (random-intercept logistic regression), which models the events of each study directly.", wr_cap(paste0(wr_list(vapply(gl, `[[`, "", "name")), if (length(gl) == 1) " was" else " were"))))
  cont <- Filter(function(z) z$f$p$type != "dich" && !identical(z$f$p$prop_method, "GLMM"), fs)
  if (length(cont)) out <- paste0(out, sprintf(" %s combined with the inverse variance method.", wr_cap(paste0(wr_list(vapply(cont, `[[`, "", "name")), if (length(cont) == 1) " was" else " were"))))
  list(ok = TRUE, html = wr_par(wr_esc(out)))
}
wr_b_synth <- function(F) {
  fs <- wr_fits_used(F); if (!length(fs)) return(list(ok = FALSE, why = "Collect the numbers of at least two studies for an outcome first.", html = wr_par(wr_ph("synthesis methods"))))
  mod <- vapply(fs, function(z) { p <- z$f$p; m <- z$f$env$m; paste(p$model, m$method.tau %||% p$tau, identical(m$method.random.ci, "HK"), isTRUE(p$pi)) }, ""); u <- unique(mod); out <- ""
  for (x in u) { zz <- fs[mod == x]; p <- zz[[1]]$f$p; m <- zz[[1]]$f$env$m; who <- if (length(u) > 1) sprintf("For %s, ", wr_list(vapply(zz, `[[`, "", "name"))) else ""
    txt <- if (p$model == "common") "a common-effect model was used." else sprintf("a random-effects model was used, with %s estimation of the between-study variance (τ²)%s%s.", WR_TAU[[m$method.tau %||% p$tau]] %||% p$tau,
      if (identical(m$method.random.ci, "HK")) " and the Hartung-Knapp adjustment of the confidence interval (with the ad hoc correction that keeps it from being narrower than the standard interval)" else if (isTRUE(p$hk) || all(vapply(zz, function(z) isTRUE(z$f$k < 3), TRUE))) "; with only two studies the Hartung-Knapp adjustment was not applied, because its interval is uninformative with one degree of freedom" else "",
      if (p$model == "both") "; a common-effect model was also fitted" else "")
    out <- paste0(out, if (nzchar(out)) " " else "", if (nzchar(who)) paste0(who, txt) else wr_cap(txt))
    if (p$model != "common" && isTRUE(p$pi)) out <- paste0(out, " A 95% prediction interval was calculated.") }
  out <- paste0(out, " Heterogeneity was assessed with Cochran's Q test, τ² and the I² statistic, described as low (below 25%), moderate (25 to 49%), substantial (50 to 74%) or considerable (75% or more).")
  out <- paste0(out, sprintf(" All analyses used R version %s with the meta package (version %s). Results with a two-sided p value below 0.05 are described as statistically significant.", F$rver, F$mver))
  list(ok = TRUE, html = wr_par(wr_esc(out)))
}
wr_b_sensm <- function(F) {
  loo <- Filter(function(z) z$f$k >= 3, wr_fits_used(F))
  if (!length(loo)) return(list(ok = FALSE, why = "A leave-one-out analysis needs an outcome with at least three studies.", html = wr_par(wr_ph("sensitivity analyses"))))
  list(ok = TRUE, html = wr_par(wr_esc(sprintf("To test the robustness of the results, a leave-one-out analysis removed each study in turn and pooled the others again, for %s.", wr_list(vapply(loo, `[[`, "", "name"))))))
}
wr_b_repb <- function(F) {
  fs <- wr_fits_used(F); if (!length(fs)) return(list(ok = FALSE, why = "Collect the numbers of at least two studies for an outcome first.", html = wr_par(wr_ph("reporting bias assessment"))))
  big <- Filter(function(z) z$f$k >= 10, fs); small <- Filter(function(z) z$f$k < 10, fs); out <- character()
  if (length(big)) { b <- BIAS_LONG[[big[[1]]$f$p$bias %||% "Egger"]]
    out <- c(out, sprintf("Small-study effects, which may reflect publication bias, were assessed by visual inspection of the funnel plot and with %s for %s.", b, wr_list(vapply(big, `[[`, "", "name")))) }
  if (length(small)) out <- c(out, sprintf("They were not assessed for %s, because fewer than 10 studies were available.", wr_list(vapply(small, `[[`, "", "name"))))
  list(ok = TRUE, html = wr_par(wr_esc(paste(out, collapse = " "))))
}
# results: the leave-one-out and the reporting bias, each in its own paragraph
wr_b_rloo <- function(F) {
  pk <- wr_primary(F$outline); fs <- Filter(function(z) z$f$k >= 3, wr_fits_used(F))
  if (!length(fs)) return(list(ok = FALSE, why = "Needs an outcome with at least three studies.", html = wr_par(wr_ph("sensitivity analyses"))))
  ps <- vapply(fs, function(z) { P <- wr_pool(z$f); E <- tryCatch(wr_extras(z$f), error = function(e) list()); if (is.null(E$loo)) return("")
    sprintf("For %s, the leave-one-out estimate ranged from %s, and %s.", z$name, wr_ci(E$loo$min, E$loo$max),
      if (E$loo$any_cross == (P$lo <= wr_null(P$sm) && P$hi >= wr_null(P$sm))) "the conclusion did not change when any single study was removed" else "the conclusion changed when at least one study was removed") }, "")
  ps <- ps[nzchar(ps)]; if (!length(ps)) return(list(ok = FALSE, why = "The leave-one-out analysis could not be run.", html = wr_par(wr_ph("sensitivity analyses"))))
  list(ok = TRUE, html = wr_par(wr_esc(paste(ps, collapse = " "))))
}
wr_b_rbias <- function(F) {
  fs <- wr_fits_used(F); big <- Filter(function(z) z$f$k >= 10, fs)
  if (!length(fs)) return(list(ok = FALSE, why = "Collect the numbers of at least two studies for an outcome first.", html = wr_par(wr_ph("reporting biases"))))
  ps <- vapply(big, function(z) { E <- tryCatch(wr_extras(z$f), error = function(e) list()); if (is.null(E$bias)) return("")
    sprintf("For %s, the %s test for small-study effects gave %s (%d studies)%s.", z$name, BIAS_NAMES[[E$bias$method]], wr_p(E$bias$p), E$bias$k,
      if (!is.null(F$figno[[if (identical(z$k, wr_primary(F$outline))) "funnel" else paste0("funnel_", z$k)]])) sprintf("; the funnel plot is in Figure %d", F$figno[[if (identical(z$k, wr_primary(F$outline))) "funnel" else paste0("funnel_", z$k)]]) else "") }, "")
  ps <- ps[nzchar(ps)]
  small <- Filter(function(z) z$f$k < 10, fs)
  if (length(small)) ps <- c(ps, sprintf("Small-study effects could not be assessed for %s, with fewer than 10 studies.", wr_list(vapply(small, `[[`, "", "name"))))
  list(ok = TRUE, html = wr_par(wr_esc(paste(ps, collapse = " "))))
}
# discussion: the limits of the evidence, and of how the review was done (only what the project shows)
wr_b_dlim2 <- function(F) {
  c <- F$cn; parts <- character(); pk <- wr_primary(F$outline); P <- if (!is.na(pk)) F$pools[[pk]] else F$pool
  rbn <- length(wr_rob_done(F)); if (c$ma_n > 0 && rbn < c$ma_n) parts <- c(parts, if (rbn == 0) "the risk of bias of the included studies was not assessed" else sprintf("the risk of bias was assessed for %d of %d studies", rbn, c$ma_n))
  if (!is.null(P) && is.finite(P$i2) && P$i2 >= 50) parts <- c(parts, sprintf("heterogeneity in %s was %s (I² = %s%%)", wr_lc1(wr_oc_name(F, pk)), wr_het_word(P$i2), wr_f(P$i2, 0)))
  if (!is.null(P) && P$k < 10) parts <- c(parts, sprintf("only %d studies contributed to %s, which limits the assessment of small-study effects", P$k, wr_lc1(wr_oc_name(F, pk))))
  few <- Filter(function(k) { Q <- F$pools[[k]]; !is.null(Q) && Q$k <= 2 }, wr_secondary(F$outline))
  if (length(few)) parts <- c(parts, sprintf("%s rested on two studies or fewer", wr_list(vapply(few, function(k) wr_lc1(wr_oc_name(F, k)), ""))))
  if (!length(parts)) return(list(ok = FALSE, why = "Nothing in the project points to a limitation of the evidence; write this paragraph yourself.", html = wr_par(wr_ph("strengths and limitations of the evidence"))))
  list(ok = TRUE, html = wr_par(wr_esc(sprintf("The evidence has limitations: %s.", wr_list(parts))), " ", wr_ph("strengths of the evidence")))
}
wr_b_dlimr <- function(F) {
  parts <- character()
  if (F$n_rev < 2) parts <- c(parts, "screening and data extraction were done by a single reviewer")
  ns <- nrow(F$sources); if (ns > 0 && ns <= 2) parts <- c(parts, sprintf("only %s %s searched (%s)", wr_num_word(ns), if (ns == 1) "database was" else "databases were", wr_list(vapply(F$sources$name, wr_esc, ""))))
  if (!length(parts)) return(list(ok = FALSE, why = "Write this paragraph yourself.", html = wr_par(wr_ph("limitations of the review process"))))
  list(ok = TRUE, html = wr_par(sprintf("The review process also has limitations: %s. %s", wr_list(parts), wr_ph("other limitations, for example the languages or the gray literature not searched"))))
}

# the old all-in-one drafts become the parts with the same place; their ids stay so pages already written keep working
wr_override("m_stats", wr_b_synth); wr_override("r_sens", wr_b_rloo)
WR_BLOCKS_STORY <- lapply(WR_BLOCKS_STORY, function(b) if (b$id == "d_lim") modifyList(b, list(fun = wr_b_dlim2, title = "Strengths and limitations of the evidence")) else b)
WR_BLOCKS_STORY <- c(WR_BLOCKS_STORY, list(
  list(id = "m_effect", sec = "methods", title = "Effect measures", fun = wr_b_effect),
  list(id = "m_sensm", sec = "methods", title = "Sensitivity analyses", fun = wr_b_sensm),
  list(id = "m_repb", sec = "methods", title = "Reporting bias assessment", fun = wr_b_repb),
  list(id = "r_bias", sec = "results", title = "Reporting biases", fun = wr_b_rbias),
  list(id = "d_limr", sec = "discussion", title = "Limitations of the review process", fun = wr_b_dlimr)))
for (z in list(c("m_stats", "Synthesis methods"), c("r_sens", "Sensitivity analyses"), c("m_search", "Information sources and search"), c("m_screen", "Study selection"), c("m_rob", "Risk of bias assessment"), c("r_rob", "Risk of bias in studies"), c("r_chars", "Study characteristics"))) {
  i <- which(vapply(WR_BLOCKS, `[[`, "", "id") == z[1]); if (length(i)) WR_BLOCKS[[i]]$title <- z[2] }
