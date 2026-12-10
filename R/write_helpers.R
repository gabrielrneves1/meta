# "Writing" mode: journal format, linked Methods/Results text, supplement, checks and the Word file.
# The text of the linked blocks is built from what was done in the app, so it can never disagree with the analysis.

WR_FONTS <- c("Times New Roman", "Arial", "Calibri", "Georgia", "Cambria", "Helvetica")

# Starting points only: journals change their rules, so the person checks them against the Instructions for Authors.
WR_PRESETS <- list(
  standard = list(label = "Standard manuscript", font = "Times New Roman", size = 12, lh = 2, margin = 1, align = "left", abs = "structured", abs_words = 300, main_words = 4000, ref = "vancouver", numbered = FALSE, lines = FALSE, pages = TRUE, figs = "end", kw = 5),
  jaha = list(label = "JAHA", font = "Times New Roman", size = 12, lh = 2, margin = 1, align = "left", abs = "structured", abs_words = 350, main_words = 5000, ref = "vancouver", numbered = FALSE, lines = FALSE, pages = TRUE, figs = "end", kw = 5),
  jacc = list(label = "JACC", font = "Times New Roman", size = 12, lh = 2, margin = 1, align = "left", abs = "structured", abs_words = 250, main_words = 5000, ref = "ama", numbered = FALSE, lines = FALSE, pages = TRUE, figs = "end", kw = 5),
  jtcvs = list(label = "J Thorac Cardiovasc Surg", font = "Times New Roman", size = 12, lh = 2, margin = 1, align = "left", abs = "structured", abs_words = 250, main_words = 3000, ref = "vancouver", numbered = FALSE, lines = TRUE, pages = TRUE, figs = "end", kw = 5),
  ats = list(label = "Ann Thorac Surg", font = "Times New Roman", size = 12, lh = 2, margin = 1, align = "left", abs = "structured", abs_words = 300, main_words = 3500, ref = "ama", numbered = FALSE, lines = TRUE, pages = TRUE, figs = "end", kw = 3),
  lancet = list(label = "The Lancet", font = "Arial", size = 11, lh = 1.5, margin = 1, align = "left", abs = "structured", abs_words = 300, main_words = 4500, ref = "vancouver", numbered = FALSE, lines = TRUE, pages = TRUE, figs = "end", kw = 0),
  bmj = list(label = "BMJ", font = "Arial", size = 11, lh = 1.5, margin = 1, align = "left", abs = "structured", abs_words = 300, main_words = 4000, ref = "vancouver", numbered = FALSE, lines = TRUE, pages = TRUE, figs = "end", kw = 0),
  apa = list(label = "APA style", font = "Times New Roman", size = 12, lh = 2, margin = 1, align = "left", abs = "unstructured", abs_words = 250, main_words = 6000, ref = "apa", numbered = FALSE, lines = FALSE, pages = TRUE, figs = "end", kw = 5),
  custom = list(label = "My own rules", font = "Times New Roman", size = 12, lh = 2, margin = 1, align = "left", abs = "structured", abs_words = 300, main_words = 4000, ref = "vancouver", numbered = FALSE, lines = FALSE, pages = TRUE, figs = "end", kw = 5))

# the sections of a manuscript: the person turns each on or off; `hint` is shown while the cursor is in it
WR_SECTIONS <- list(
  list(id = "title", title = "Title page", on = TRUE, hint = "Title, authors with affiliations, the corresponding author, a short running title and the keywords. Many journals want the word count and the registration number here too."),
  list(id = "abstract", title = "Abstract", on = TRUE, hint = "Write it last. A structured abstract has Background, Methods, Results and Conclusions. Keep the numbers identical to the Results."),
  list(id = "intro", title = "Introduction", on = TRUE, hint = "Three short paragraphs: what is known, what is missing, and what this review adds. End with the objective, written as the review question."),
  list(id = "methods", title = "Methods", on = TRUE, hint = "Use the Linked text panel: the blocks come from what you did in the app and update when it changes. Add anything the app cannot know, such as deviations from the protocol."),
  list(id = "results", title = "Results", on = TRUE, hint = "Study selection, study characteristics, risk of bias, the main result and the sensitivity analyses. Use the linked blocks for the numbers and add your own sentences between them."),
  list(id = "discussion", title = "Discussion", on = TRUE, hint = "Principal findings in one paragraph, then comparison with earlier work, possible explanations, strengths and limitations, and what it means for practice and research. Studies you tagged Discussion in Screening are good candidates to cite here."),
  list(id = "conclusions", title = "Conclusions", on = TRUE, hint = "Two or three sentences that answer the review question and go no further than the evidence. Keep the certainty of the evidence in mind."),
  list(id = "ack", title = "Acknowledgements", on = FALSE, hint = "People who helped but are not authors."),
  list(id = "funding", title = "Funding", on = FALSE, hint = "Who paid for the work, or state that there was no funding."),
  list(id = "coi", title = "Conflicts of interest", on = FALSE, hint = "Each author's relevant relationships, or a statement that there are none."),
  list(id = "data", title = "Data availability", on = FALSE, hint = "Where the extracted data and the analysis script can be found."),
  list(id = "refs", title = "References", on = TRUE, hint = "One reference per line. The numbering follows the style chosen in Journal format."),
  list(id = "tables", title = "Tables", on = TRUE, hint = "Tables from the Insert panel go here when the journal wants them at the end."),
  list(id = "figures", title = "Figures", on = TRUE, hint = "Figures from the Insert panel go here when the journal wants them at the end, each with its legend."))

WR_SECTION_IDS <- vapply(WR_SECTIONS, `[[`, "", "id")

# ---------------------------------------------------------------------------------------------- small text tools
wr_esc <- function(x) htmltools::htmlEscape(as.character(x))
wr_ph <- function(x) sprintf('<span class="wr-ph">[%s]</span>', wr_esc(x))
wr_f <- function(x, d = NULL) { if (is.null(d)) d <- if (exists("WR_NUM") && !is.null(WR_NUM$dec)) WR_NUM$dec else 2
  if (length(x) != 1 || is.na(x) || !is.finite(x)) return("NA"); s <- formatC(x, format = "f", digits = d); if (grepl("^-0\\.?0*$", s)) s <- sub("^-", "", s); s <- sub("^-", "−", s)
  if (exists("WR_NUM") && isFALSE(WR_NUM$lead0)) s <- sub("^(−?)0\\.", "\\1.", s); s }
wr_p <- function(p) { if (length(p) != 1 || is.na(p)) return(NA_character_)
  st <- if (exists("WR_NUM")) WR_NUM$p %||% "p = 0.03" else "p = 0.03"; up <- grepl("^P", st); nolead <- grepl("\\.03$", st) && !grepl("0\\.03", st); three <- grepl("0\\.030$", st)
  L <- if (up) "P" else "p"; num <- function(v, d) { x <- formatC(v, format = "f", digits = d); if (nolead) sub("^0\\.", ".", x) else x }
  if (p < 0.001) sprintf("%s < %s", L, if (nolead) ".001" else "0.001") else if (three || p < 0.01) sprintf("%s = %s", L, num(p, 3)) else sprintf("%s = %s", L, num(p, 2)) }
wr_list <- function(x, conj = "and") { x <- x[nzchar(x)]; n <- length(x); if (!n) return(""); if (n == 1) return(x); if (n == 2) return(paste(x[1], conj, x[2])); paste0(paste(x[-n], collapse = ", "), ", ", conj, " ", x[n]) }
wr_num_word <- function(n) { w <- c("zero", "one", "two", "three", "four", "five", "six", "seven", "eight", "nine", "ten"); if (n >= 0 && n <= 10) w[n + 1] else as.character(n) }
wr_cap <- function(x) paste0(toupper(substr(x, 1, 1)), substring(x, 2))
# the month in English whatever the language of the computer
wr_date <- function(x) { d <- suppressWarnings(as.Date(x)); if (is.na(d)) NA_character_ else sprintf("%d %s %s", as.integer(format(d, "%d")), month.name[as.integer(format(d, "%m"))], format(d, "%Y")) }
wr_par <- function(...) paste0("<p>", paste0(..., collapse = ""), "</p>")
wr_n <- function(x) { bm <- if (exists("WR_NUM")) WR_NUM$thou %||% "," else ","; if (identical(bm, "none")) bm <- ""; if (identical(bm, "space")) bm <- "\u2009"; format(as.integer(x), big.mark = bm) }

WR_SM <- c(RR = "risk ratio", OR = "odds ratio", HR = "hazard ratio", RD = "risk difference", MD = "mean difference", SMD = "standardized mean difference", IRR = "incidence rate ratio",
           PLOGIT = "proportion", PFT = "proportion", PAS = "proportion", PRAW = "proportion", PLN = "proportion", IR = "incidence rate", IRLN = "incidence rate", IRS = "incidence rate", IRFT = "incidence rate")
WR_TAU <- c(REML = "restricted maximum likelihood", DL = "DerSimonian-Laird", PM = "Paule-Mandel", ML = "maximum likelihood", EB = "empirical Bayes", HS = "Hunter-Schmidt", HE = "Hedges", SJ = "Sidik-Jonkman")
wr_ratio <- function(sm) sm %in% c("RR", "OR", "HR", "IRR", "IR", "IRLN")
wr_back <- function(x, m) {
  sm <- m$sm
  if (wr_ratio(sm)) return(exp(x))
  if (sm == "PLOGIT") return(stats::plogis(x))
  if (sm == "PLN") return(exp(x))
  if (sm %in% c("PFT", "PAS")) { r <- tryCatch(meta::backtransf(x, sm = sm, n = m$n), error = function(e) x); return(r) }
  x
}
wr_het_word <- function(i2) if (is.na(i2)) "" else if (i2 < 25) "low" else if (i2 < 50) "moderate" else if (i2 < 75) "substantial" else "considerable"

# what the pooled analysis says, taken from the meta object so the text is always the same as the plot
wr_pool <- function(f) {
  if (is.null(f) || !isTRUE(f$ok)) return(NULL)
  m <- f$env$m; p <- f$p; use_rand <- p$model %in% c("random", "both")
  g <- function(nm) { v <- m[[paste0(nm, if (use_rand) ".random" else ".common")]]; if (is.null(v)) NA_real_ else as.numeric(v)[1] }
  te <- g("TE"); lo <- g("lower"); hi <- g("upper")
  pr <- if (use_rand && isTRUE(p$pi) && !is.null(m$lower.predict) && is.finite(m$lower.predict[1])) c(wr_back(m$lower.predict[1], m), wr_back(m$upper.predict[1], m)) else NULL
  nn <- tryCatch({ if (!is.null(m$n.e) && !is.null(m$n.c)) sum(m$n.e + m$n.c, na.rm = TRUE) else if (!is.null(m$n)) sum(m$n, na.rm = TRUE) else NA_real_ }, error = function(e) NA_real_)
  list(rand = use_rand, sm = m$sm, est = wr_back(te, m), lo = wr_back(lo, m), hi = wr_back(hi, m), p = g("pval"), te = te, lo_raw = lo, hi_raw = hi,
       i2 = 100 * as.numeric(m$I2)[1], tau2 = as.numeric(m$tau2)[1], q = as.numeric(m$Q)[1], dfq = as.numeric(m$df.Q)[1], pq = as.numeric(m$pval.Q)[1], k = m$k, pi = pr, n = nn,
       hk = identical(m$method.random.ci, "HK"), tau = m$method.tau %||% p$tau, method = p$method, type = p$type)
}
wr_pv_plain <- function(p) { if (is.na(p)) "-" else if (p < 0.001) "<0.001" else sprintf("%.3f", p) }
wr_null <- function(sm) if (wr_ratio(sm)) 1 else 0

# extra analyses used in Results: leave-one-out range and the small-study test
wr_extras <- function(f) {
  if (is.null(f) || !isTRUE(f$ok)) return(list())
  m <- f$env$m; out <- list()
  if (isTRUE(m$k >= 3)) out$loo <- tryCatch({
    mi <- meta::metainf(m, pooled = if (f$p$model %in% c("random", "both")) "random" else "common")
    te <- mi$TE[seq_len(m$k)]; lo <- mi$lower[seq_len(m$k)]; hi <- mi$upper[seq_len(m$k)]
    est <- wr_back(te, m); nul <- wr_null(m$sm)
    list(min = min(est), max = max(est), n = length(te), any_cross = any((wr_back(lo, m) - nul) * (wr_back(hi, m) - nul) <= 0))
  }, error = function(e) NULL)
  if (isTRUE(m$k >= 10)) out$bias <- tryCatch({
    mb <- meta::metabias(m, method.bias = f$p$bias); list(p = as.numeric(mb$p.value)[1], method = f$p$bias, k = m$k)
  }, error = function(e) NULL)
  out
}

# ---------------------------------------------------------------------------------------------- the supplement catalogue
WR_SUPP <- list(
  list(id = "search", kind = "Table", title = "Search strategies", help = "The exact search you ran in each database. Paste the strings."),
  list(id = "prisma", kind = "Table", title = "PRISMA checklist", help = "The 27 items, with the section of your manuscript where each is reported."),
  list(id = "excluded", kind = "Table", title = "Studies excluded after full-text reading, with the reasons", help = "Built from Screening."),
  list(id = "chars", kind = "Table", title = "Characteristics of the included studies", help = "Table 1 and Table 2 of Data collection, if you prefer them outside the main text."),
  list(id = "rob", kind = "Table", title = "Risk-of-bias judgments by study and domain", help = "Built from Assess each study."),
  list(id = "loo", kind = "Figure", title = "Leave-one-out sensitivity analysis", help = "Drawn from the Forest plot mode."),
  list(id = "funnel", kind = "Figure", title = "Funnel plot", help = "Drawn from the Forest plot mode. Needs at least 10 studies to be useful."),
  list(id = "robfig", kind = "Figure", title = "Risk-of-bias summary figure", help = "Drawn from Risk of bias."))

wr_supp_label <- function(sel, id, own = list()) { l <- wr_supp_labels(wr_supp_items(sel, own)); if (id %in% names(l)) l[[id]] else NA_character_ }
wr_supp_ref <- function(F, id) { l <- wr_supp_label(F$supp, id, F$own %||% list()); if (is.na(l)) "" else l }

# ---------------------------------------------------------------------------------------------- linked blocks
# Each returns list(html, ok, why). `F` holds the facts of the project.
wr_b_design <- function(F) {
  reg <- if (nzchar(F$prospero)) sprintf("The protocol was registered in PROSPERO (%s).", wr_esc(F$prospero)) else sprintf("The protocol was %s.", wr_ph("registered in PROSPERO with the number CRD..., or state that it was not registered"))
  list(ok = TRUE, html = wr_par("This systematic review and meta-analysis was reported according to the Preferred Reporting Items for Systematic Reviews and Meta-Analyses (PRISMA) statement. ", reg))
}
wr_b_elig <- function(F) {
  q <- F$q; g <- function(k) sub("[[:space:].;,]+$", "", trimws(q[[k]] %||% ""))
  if (!any(nzchar(c(g("p"), g("i"), g("c"), g("o"))))) return(list(ok = FALSE, why = "Fill in the review question in Overview first.", html = wr_par("Eligibility criteria: ", wr_ph("fill in the review question in Overview"))))
  pop <- if (nzchar(g("p"))) wr_esc(wr_lc1(g("p"))) else wr_ph("population")
  ints <- if (nzchar(g("i")) && nzchar(g("c"))) sprintf("that compared %s with %s", wr_esc(wr_lc1(g("i"))), wr_esc(wr_lc1(g("c")))) else if (nzchar(g("i"))) sprintf("that evaluated %s", wr_esc(wr_lc1(g("i")))) else ""
  out <- if (nzchar(g("o"))) sprintf(" and reported %s", wr_esc(wr_lc1(g("o")))) else ""
  des <- if (nzchar(g("t"))) sprintf(" Eligible designs and follow-up: %s.", wr_esc(g("t"))) else ""
  exc <- if (nzchar(g("x"))) sprintf(" We excluded %s.", wr_esc(g("x"))) else ""
  list(ok = TRUE, html = wr_par(sprintf("We included studies of %s %s%s.%s%s", pop, ints, out, des, exc)))
}
wr_b_search <- function(F) {
  s <- F$sources
  if (!nrow(s)) return(list(ok = FALSE, why = "Import your searches in Screening first.", html = wr_par("We searched ", wr_ph("databases"), " from inception to ", wr_ph("date"), ".")))
  dts <- vapply(s$name, function(n) { d <- F$sdates[[n]]; if (is.null(d)) NA_character_ else wr_date(d) }, "")
  last <- suppressWarnings(max(as.Date(unlist(F$sdates)), na.rm = TRUE)); has_last <- is.finite(last)
  nm <- vapply(seq_len(nrow(s)), function(i) wr_esc(s$name[i]), "")
  dt <- if (has_last) sprintf(" The last search was run on %s.", wr_date(last)) else sprintf(" The last search was run on %s.", wr_ph("date, set it in Overview"))
  sup <- wr_supp_ref(F, "search"); sup <- if (nzchar(sup)) sprintf(" The full search strategies are in %s.", sup) else ""
  list(ok = TRUE, html = wr_par(sprintf("We searched %s from inception.%s%s", wr_list(nm), dt, sup)))
}
wr_b_screen <- function(F) {
  n <- F$n_rev
  txt <- if (n >= 2) "After removal of duplicates, two reviewers independently screened the titles and abstracts and then the full texts of the potentially eligible reports. Disagreements were resolved by discussion, or with a third reviewer when needed."
         else "After removal of duplicates, one reviewer screened the titles and abstracts and then the full texts of the potentially eligible reports."
  list(ok = TRUE, html = wr_par(txt, if (n < 2) " Screening by a single reviewer is a limitation that should be acknowledged." else ""))
}
wr_b_extract <- function(F) {
  n <- F$n_rev; t1 <- F$t1; t2 <- F$t2; oc <- F$outcomes
  ex <- if (n >= 2) "Two reviewers independently extracted the data into a standardized form" else "One reviewer extracted the data into a standardized form"
  a <- if (length(t1)) sprintf(" We collected study characteristics (%s)", wr_esc(wr_list(tolower(t1)))) else ""
  b <- if (length(t2)) sprintf("%s patient characteristics (%s)", if (nzchar(a)) " and" else " We collected", wr_esc(wr_list(tolower(t2)))) else ""
  o <- if (length(oc)) sprintf(" and the outcome data for %s.", wr_esc(wr_list(oc))) else if (nzchar(a) || nzchar(b)) "." else ""
  cv <- if (F$n_med > 0) sprintf(" For %d %s reported as medians with ranges or interquartile ranges, means and standard deviations were estimated with the methods of Wan et al. and Luo et al., or with the Box-Cox method of McGrath et al. when the distribution was skewed.", F$n_med, if (F$n_med == 1) "estimate" else "estimates") else ""
  cv2 <- if (F$n_se > 0) sprintf(" Standard deviations were derived from %d standard %s or confidence %s following the Cochrane Handbook.", F$n_se, if (F$n_se == 1) "error" else "errors", if (F$n_se == 1) "interval" else "intervals") else ""
  list(ok = TRUE, html = wr_par(ex, ".", a, b, o, cv, cv2))
}
wr_b_rob <- function(F) {
  r <- F$rb
  if (!length(r)) return(list(ok = FALSE, why = "Assess some studies in Risk of bias first.", html = wr_par("The risk of bias was assessed with ", wr_ph("tool"), ".")))
  tools <- unique(vapply(r, `[[`, "", "tool"))
  d <- c(rob2 = "the Cochrane Risk of Bias 2 (RoB 2) tool for randomized trials", robins2 = "the Risk Of Bias In Non-randomized Studies of Interventions (ROBINS-I) tool for non-randomized studies", nos = "the Newcastle-Ottawa Scale for observational studies")
  who <- if (F$n_rev >= 2) "Two reviewers independently assessed the risk of bias" else "One reviewer assessed the risk of bias"
  extra <- if ("nos" %in% tools) " Newcastle-Ottawa scores were taken as good (7 to 9 stars), fair (5 to 6) or poor (0 to 4)." else ""
  list(ok = TRUE, html = wr_par(sprintf("%s with %s.%s", who, wr_list(unname(d[tools])), extra)))
}
wr_b_stats <- function(F) {
  P <- F$pool
  if (is.null(P)) return(list(ok = FALSE, why = "Run the analysis in Forest plot first.", html = wr_par("Statistical analysis: ", wr_ph("run the analysis in the Forest plot mode"))))
  p <- F$fit$p; sm <- P$sm; eff <- unname(WR_SM[sm %||% ""]); if (length(eff) != 1 || is.na(eff)) eff <- "effect size"   # `[[` stops on a measure not in the list ("Other" has sm "")
  eff_txt <- sprintf("Effects were pooled as %s (%s) with 95%% confidence intervals (CIs).", eff, sm)
  if (p$model == "common") mod <- "A common-effect model was used."
  else {
    tau <- WR_TAU[[P$tau]] %||% P$tau
    mod <- sprintf("A random-effects model was used, with %s estimation of the between-study variance (τ²)%s.", tau, if (P$hk) " and the Hartung-Knapp adjustment of the confidence interval, with the ad hoc variance correction so that the interval is never narrower than the standard one" else "")
    if (p$model == "both") mod <- paste(mod, "A common-effect model was fitted for comparison.")
  }
  meth <- if (p$type == "dich") sprintf(" Dichotomous outcomes were combined with the %s method%s.", c(MH = "Mantel-Haenszel", Inverse = "inverse variance", Peto = "Peto")[[p$method]],
            if (p$method == "Peto") "" else if (p$incr == "all") ", adding 0.5 to all cells of every study when any study had a zero cell" else ", adding 0.5 to the cells of studies with a zero cell") else ""
  het <- " Heterogeneity was assessed with Cochran's Q test, τ² and the I² statistic, read as low (below 25%), moderate (25 to 49%), substantial (50 to 74%) or considerable (75% or more)."
  pi <- if (p$model != "common" && isTRUE(p$pi)) " A 95% prediction interval was calculated to show the range of effects expected in a new study." else ""
  sens <- if (P$k >= 3) " Robustness was examined with a leave-one-out analysis, in which each study was removed in turn." else ""
  pb <- if (P$k >= 10) sprintf(" Small-study effects were examined with a funnel plot and %s test.", c(Egger = "Egger's", Harbord = "Harbord's", Peters = "Peters'", Begg = "Begg's", Thompson = "Thompson-Sharp")[[p$bias]]) else " Small-study effects were not tested because fewer than 10 studies were pooled."
  gr <- if (nzchar(F$grade_txt)) " The certainty of the evidence was graded with the GRADE approach." else ""
  soft <- sprintf(" All analyses used R version %s with the meta package (version %s). Two-sided p values below 0.05 were considered statistically significant.", F$rver, F$mver)
  list(ok = TRUE, html = wr_par(eff_txt, " ", mod, meth, het, pi, sens, pb, gr, soft))
}

wr_b_select <- function(F) {
  c <- F$cn
  if (!c$identified) return(list(ok = FALSE, why = "Import your searches in Screening first.", html = wr_par("Study selection: ", wr_ph("import your searches in Screening"))))
  fig <- if (isTRUE(F$has_prisma)) sprintf(" (Figure %d)", F$figno$prisma) else ""
  inc <- c$ft[["include"]]
  rs <- c$ft_reasons; rs <- rs[rs > 0]
  why <- if (length(rs)) sprintf(", mainly because of %s", wr_list(vapply(seq_len(min(3, length(rs))), function(i) sprintf("%s (n = %d)", tolower(names(rs)[i]), rs[[i]]), ""))) else ""
  dup <- if (c$removed == 0) "No duplicates were found, and" else sprintf("After removing %s duplicates,", wr_n(c$removed))
  txt <- sprintf("The searches identified %s records. %s %s titles and abstracts were screened and %s full-text reports were assessed for eligibility. %s %s excluded%s. %s %s included in the systematic review%s%s.",
    wr_n(c$identified), dup, wr_n(c$screened), wr_n(c$read),
    wr_n(c$ft[["exclude"]]), if (c$ft[["exclude"]] == 1) "report was" else "reports were", why,
    wr_cap(wr_num_word(inc)), if (inc == 1) "study was" else "studies were",
    if (c$ma_n != inc) sprintf(", %d of them in the meta-analysis", c$ma_n) else "", fig)
  nr <- if (c$not_retrieved > 0) sprintf(" The full text could not be obtained for %d %s.", c$not_retrieved, if (c$not_retrieved == 1) "report" else "reports") else ""
  list(ok = TRUE, html = wr_par(gsub("\\.\\s*\\.", ".", txt), nr))
}
wr_b_chars <- function(F) {
  P <- F$pool; c <- F$cn
  if (is.null(P)) return(list(ok = FALSE, why = "Run the analysis in Forest plot first.", html = wr_par("Study characteristics: ", wr_ph("run the analysis in Forest plot"))))
  tb <- if (isTRUE(F$has_t1)) sprintf(" The characteristics of each study are in Table %d.", F$tabno$t1) else ""
  tb2 <- if (isTRUE(F$has_t2)) sprintf(" Baseline patient characteristics are in Table %d.", F$tabno$t2) else ""
  n <- if (is.finite(P$n) && P$n > 0) sprintf(", with %s participants in total", wr_n(P$n)) else ""
  list(ok = TRUE, html = wr_par(sprintf("The meta-analysis pooled %d %s%s.%s%s", P$k, if (P$k == 1) "study" else "studies", n, tb, tb2)))
}
wr_b_robres <- function(F) {
  r <- F$rb
  if (!length(r)) return(list(ok = FALSE, why = "Assess some studies in Risk of bias first.", html = wr_par("Risk of bias: ", wr_ph("assess the studies in Risk of bias"))))
  parts <- character()
  for (t in unique(vapply(r, `[[`, "", "tool"))) {
    z <- Filter(function(x) x$tool == t, r)
    if (t == "nos") { tot <- vapply(z, function(x) if (is.null(x$nos)) NA_real_ else x$nos$total, 0); tot <- tot[!is.na(tot)]
      if (length(tot)) parts <- c(parts, sprintf("Of %d %s assessed with the Newcastle-Ottawa Scale, %d were good quality (7 to 9 stars), %d fair (5 to 6) and %d poor (0 to 4)", length(tot), if (length(tot) == 1) "study" else "studies", sum(tot >= 7), sum(tot >= 5 & tot < 7), sum(tot < 5)))
    } else {
      ov <- vapply(z, function(x) if (is.null(x$overall) || is.na(x$overall)) NA_character_ else x$overall, ""); ov <- ov[!is.na(ov)]; if (!length(ov)) next
      lv <- if (t == "rob2") c(Low = "low risk of bias", "Some concerns" = "some concerns", High = "high risk of bias") else c(Low = "low risk", Moderate = "moderate risk", Serious = "serious risk", Critical = "critical risk")
      ov[ov == "Low*"] <- "Low"
      cnt <- vapply(names(lv), function(k) sum(ov == k), 0); cnt <- cnt[cnt > 0]
      parts <- c(parts, sprintf("Of %d %s assessed with %s, %s", length(ov), if (length(ov) == 1) "study" else "studies", RB_TOOL_NAME[[t]], wr_list(sprintf("%d had %s", cnt, lv[names(cnt)]))))
    }
  }
  if (!length(parts)) return(list(ok = FALSE, why = "Finish at least one assessment first.", html = wr_par("Risk of bias: ", wr_ph("finish the assessments"))))
  list(ok = TRUE, html = wr_par(paste0(paste(parts, collapse = ". "), ". ", if (isTRUE(F$has_robfig)) sprintf("The judgments by domain are shown in Figure %d.", F$figno$rob) else "")))
}
wr_b_main <- function(F) {
  pk <- if (!is.null(F$outline)) wr_primary(F$outline) else NA_character_
  if (!is.na(pk) && !is.null(F$pools[[pk]])) return(list(ok = TRUE, html = wr_par(wr_esc(wr_outcome_sentence(F, pk)))))
  P <- F$pool
  if (is.null(P)) return(list(ok = FALSE, why = "Run the analysis in Forest plot first.", html = wr_par("Main result: ", wr_ph("run the analysis in the Forest plot mode"))))
  nul <- wr_null(P$sm); sig <- is.finite(P$p) && P$p < 0.05
  eff <- WR_SM[[P$sm]] %||% "effect"
  mod <- if (P$rand) "random-effects" else "common-effect"
  prop <- P$sm %in% c("PLOGIT", "PFT", "PAS", "PRAW", "PLN")
  est <- if (prop) sprintf("The pooled %s was %s (95%% CI %s to %s)", eff, wr_f(P$est, 3), wr_f(P$lo, 3), wr_f(P$hi, 3)) else sprintf("The pooled %s was %s (95%% CI %s to %s; %s)", eff, wr_f(P$est), wr_f(P$lo), wr_f(P$hi), wr_p(P$p))
  pr <- if (!is.null(P$pi)) sprintf(", and the 95%% prediction interval ranged from %s to %s", wr_f(P$pi[1]), wr_f(P$pi[2])) else ""
  verdict <- if (prop) "" else if (sig) ", a statistically significant difference" else ", which is not statistically significant"
  het <- if (is.finite(P$i2) && P$k > 1) sprintf(" Heterogeneity was %s (I² = %s%%, τ² = %s, Cochran's Q %s).", wr_het_word(P$i2), wr_f(P$i2, 0), wr_f(P$tau2, 3), wr_p(P$pq)) else ""
  fig <- if (isTRUE(F$has_forest)) sprintf(" The forest plot is shown in Figure %d.", F$figno$forest) else ""
  list(ok = TRUE, html = wr_par(sprintf("In the %s meta-analysis of %d studies, %s%s%s.", mod, P$k, paste0(tolower(substr(est, 1, 1)), substring(est, 2)), verdict, pr), het, fig))
}
wr_b_sens <- function(F) {
  P <- F$pool; E <- F$extras
  if (is.null(P)) return(list(ok = FALSE, why = "Run the analysis in Forest plot first.", html = wr_par("Sensitivity analyses: ", wr_ph("run the analysis in the Forest plot mode"))))
  parts <- character()
  if (!is.null(E$loo)) parts <- c(parts, sprintf("In the leave-one-out analysis the pooled estimate ranged from %s to %s, and %s", wr_f(E$loo$min), wr_f(E$loo$max),
        if (E$loo$any_cross == (P$lo <= wr_null(P$sm) && P$hi >= wr_null(P$sm))) "the conclusion did not change when any single study was removed" else "the conclusion changed when at least one study was removed"))
  if (!is.null(E$bias)) parts <- c(parts, sprintf("The %s test for small-study effects gave %s (%d studies)", BIAS_NAMES[[E$bias$method]], wr_p(E$bias$p), E$bias$k))
  else if (P$k < 10) parts <- c(parts, "Fewer than 10 studies were pooled, so small-study effects were not tested")
  if (!length(parts)) return(list(ok = FALSE, why = "Needs at least three studies.", html = wr_par("Sensitivity analyses: ", wr_ph("at least three studies are needed"))))
  pk <- if (!is.null(F$outline)) wr_primary(F$outline) else NA_character_
  lead <- if (!is.na(pk) && length(wr_secondary(F$outline))) sprintf("For %s, ", wr_lc1(wr_oc_name(F, pk))) else ""
  if (nzchar(lead)) parts[1] <- paste0(lead, tolower(substr(parts[1], 1, 1)), substring(parts[1], 2))
  list(ok = TRUE, html = wr_par(wr_esc(paste0(paste(parts, collapse = ". "), "."))))
}

# Subgroup analysis and meta-regression: suggested text, built from what was run in the Forest plot tabs
wr_b_more <- function(F) {
  P <- F$pool; S <- F$sg; M <- F$mr
  if (is.null(P) || (is.null(S) && is.null(M))) return(list(ok = FALSE, why = "Run a subgroup analysis or a meta-regression in Forest plot first.", html = wr_par("Subgroup analysis and meta-regression: ", wr_ph("run one of them in the Forest plot mode"))))
  parts <- character()
  if (!is.null(S)) parts <- c(parts, sprintf("A subgroup analysis by %s compared %d groups (%s); %s, and the difference between subgroups was tested with a Q test.",
    wr_esc(S$name), length(S$levels), wr_esc(paste(S$levels, collapse = ", ")),
    if (isTRUE(S$tau_common)) "a common between-study variance (\u03c4\u00b2) was assumed across subgroups" else "the between-study variance (\u03c4\u00b2) was estimated separately in each subgroup"))
  if (!is.null(M)) parts <- c(parts, sprintf("A meta-regression was run with %s as a %s covariate in a mixed-effects model (metafor), with the same \u03c4\u00b2 estimator%s as the main analysis.%s",
    wr_esc(M$label), if (identical(M$kind, "number")) "continuous" else "categorical", if (isTRUE(P$hk)) " and Hartung-Knapp adjustment" else "",
    if (M$k < 10) " Because fewer than 10 studies were available, it was considered exploratory." else ""))
  list(ok = TRUE, html = wr_par(paste(parts, collapse = " ")))
}
wr_b_rsub <- function(F) {
  P <- F$pool; S <- F$sg
  if (is.null(P) || is.null(S)) return(list(ok = FALSE, why = "Run a subgroup analysis in Forest plot first.", html = wr_par("Subgroup analysis: ", wr_ph("run the subgroup analysis in the Forest plot mode"))))
  kind <- if ("random" %in% names(S$tabs)) "random" else "common"
  t <- S$tabs[[kind]]; te <- S$tests[[kind]]
  eff <- WR_SM[[P$sm]] %||% "effect"
  grp <- paste(sprintf("%s (%d %s: %s)", wr_esc(t$Subgroup), t$Studies, ifelse(t$Studies == 1, "study", "studies"), t$Estimate), collapse = "; ")
  sig <- is.finite(te$p) && te$p < 0.05
  tst <- sprintf("The test for subgroup differences %s (Q = %s, df = %s, %s).", if (sig) "showed a difference between the subgroups" else "did not show a clear difference between the subgroups", wr_f(te$q), te$df, wr_p(te$p))
  ex <- if (S$k < 10) " With fewer than 10 studies this comparison is exploratory." else ""
  list(ok = TRUE, html = wr_par(sprintf("In the subgroup analysis by %s, the pooled %s was as follows: %s. ", wr_esc(S$name), eff, grp), tst, ex))
}
wr_b_rmr <- function(F) {
  M <- F$mr
  if (is.null(F$pool) || is.null(M)) return(list(ok = FALSE, why = "Run a meta-regression in Forest plot first.", html = wr_par("Meta-regression: ", wr_ph("run the meta-regression in the Forest plot mode"))))
  list(ok = TRUE, html = wr_par(wr_esc(M$text), sprintf(" Test of moderators: QM = %s, %s.", wr_f(M$qm), wr_p(M$qm_p))))
}

# Time-to-event: the Methods and Results of the pooled analyses of reconstructed Kaplan-Meier curves (written in the Pooled analysis part)
wr_b_kmm <- function(F) {
  K <- F$km
  if (!length(K)) return(list(ok = FALSE, why = "Digitize curves and open Pooled analysis first.", html = wr_par("Time-to-event analysis: ", wr_ph("digitize the curves and pool them in the Pooled analysis"))))
  list(ok = TRUE, html = paste(vapply(K[[1]]$methods, function(x) wr_par(wr_esc(x)), ""), collapse = ""))
}
wr_b_kmr <- function(F) {
  K <- F$km; miss <- attr(K, "missing")
  if (!length(K)) return(list(ok = FALSE, why = "Digitize curves and open Pooled analysis first.", html = wr_par("Time-to-event results: ", wr_ph("digitize the curves and pool them in the Pooled analysis"))))
  html <- paste(vapply(K, function(k) {
    ps <- k$results; head <- if (length(K) > 1) wr_par("<i>", wr_esc(pool_label(k$outcome)), "</i>") else ""
    paste0(head, paste(vapply(ps, function(x) wr_par(wr_esc(x)), ""), collapse = ""))
  }, ""), collapse = "")
  if (length(miss)) html <- paste0(html, wr_par(wr_ph(paste0("not written yet for ", paste(vapply(miss, pool_label, ""), collapse = ", "), ": open it in the Pooled analysis, or press Calculate every outcome"))))
  list(ok = TRUE, html = html)
}

wr_b_ev <- function(secs, empty) function(F) {
  A <- F$ev
  if (is.null(A) || !NROW(A) || !any(A$sec %in% secs)) return(list(ok = FALSE, why = "In Evidence, open Arguments and press Add to Writing on the claims you want here.", html = wr_par(wr_ph(empty))))
  A <- A[A$sec %in% secs, , drop = FALSE]; A <- A[order(match(A$outcome, unique(A$outcome)), match(A$sec, secs)), , drop = FALSE]; multi <- length(unique(A$outcome)) > 1
  html <- paste(vapply(unique(A$outcome), function(o) {
    x <- A[A$outcome == o, , drop = FALSE]
    paste0(if (multi && nzchar(o)) wr_par("<i>", wr_esc(o), "</i>") else "", paste(vapply(seq_len(nrow(x)), function(i) wr_par(wr_esc(trimws(paste(x$claim[i], x$counter[i])))), ""), collapse = ""))
  }, ""), collapse = "")
  list(ok = TRUE, html = html)
}
wr_b_evmain <- wr_b_ev(c("main", "lit", "why"), "arguments from the Evidence step")
wr_b_evlim <- wr_b_ev("lim", "limitations from the Evidence step")
wr_b_evconc <- wr_b_ev("conc", "conclusions from the Evidence step")

WR_BLOCKS <- list(
  list(id = "m_design", sec = "methods", title = "Design and registration", fun = wr_b_design),
  list(id = "m_elig", sec = "methods", title = "Eligibility criteria", fun = wr_b_elig),
  list(id = "m_search", sec = "methods", title = "Search", fun = wr_b_search),
  list(id = "m_screen", sec = "methods", title = "Study selection", fun = wr_b_screen),
  list(id = "m_extract", sec = "methods", title = "Data extraction", fun = wr_b_extract),
  list(id = "m_rob", sec = "methods", title = "Risk of bias", fun = wr_b_rob),
  list(id = "m_stats", sec = "methods", title = "Statistical analysis", fun = wr_b_stats),
  list(id = "m_more", sec = "methods", title = "Subgroups and meta-regression", fun = wr_b_more),
  list(id = "m_km", sec = "methods", title = "Time-to-event analysis", fun = wr_b_kmm),
  list(id = "r_select", sec = "results", title = "Study selection", fun = wr_b_select),
  list(id = "r_chars", sec = "results", title = "Study characteristics", fun = wr_b_chars),
  list(id = "r_rob", sec = "results", title = "Risk of bias", fun = wr_b_robres),
  list(id = "r_main", sec = "results", title = "Main result", fun = wr_b_main),
  list(id = "r_km", sec = "results", title = "Time-to-event results", fun = wr_b_kmr),
  list(id = "r_sub", sec = "results", title = "Subgroup analysis", fun = wr_b_rsub),
  list(id = "r_mr", sec = "results", title = "Meta-regression", fun = wr_b_rmr),
  list(id = "r_sens", sec = "results", title = "Sensitivity analyses", fun = wr_b_sens),
  list(id = "d_ev", sec = "discussion", title = "Findings and explanations (Evidence)", fun = wr_b_evmain),
  list(id = "d_evlim", sec = "discussion", title = "Limitations (Evidence)", fun = wr_b_evlim),
  list(id = "c_ev", sec = "conclusions", title = "Conclusions (Evidence)", fun = wr_b_evconc))

wr_hash <- function(x) { u <- utf8ToInt(x); if (!length(u)) return("0"); sprintf("%d-%.0f", length(u), sum(as.numeric(u) * ((seq_along(u) %% 97) + 1))) }

wr_make_blocks <- function(F) {
  wr_num_style(F$fmt)
  out <- lapply(c(WR_BLOCKS, WR_BLOCKS_STORY), function(b) {
    r <- tryCatch(b$fun(F), error = function(e) list(ok = FALSE, why = paste("Could not build this text:", conditionMessage(e)), html = wr_par(wr_ph("could not build this text"))))
    list(id = b$id, sec = b$sec, title = b$title, ok = isTRUE(r$ok), why = r$why %||% "", html = r$html, hash = wr_hash(r$html))
  })
  stats::setNames(out, vapply(out, `[[`, "", "id"))
}

# ---------------------------------------------------------------------------------------------- the checker
# `D` is what the browser sends about the manuscript: text of each section, linked blocks, figures, tables, word counts.
# Returns a list of findings: level (error, warn, tip), where (section id), text.
wr_check <- function(F, D) {
  out <- list(); add <- function(level, where, text) out[[length(out) + 1]] <<- list(level = level, where = where, text = text)
  txt <- function(id) { x <- D$sec[[id]]; if (is.null(x)) "" else as.character(x) }
  allt <- paste(vapply(names(D$sec), txt, ""), collapse = "\n"); P <- F$pool
  res <- txt("results"); met <- txt("methods"); abs <- txt("abstract"); disc <- txt("discussion"); concl <- txt("conclusions")
  num <- function(x) { x <- gsub("−", "-", x); suppressWarnings(as.numeric(x)) }

  # 1. text that no longer matches the app
  det <- setdiff(vapply(WR_BLOCKS, `[[`, "", "id"), vapply(D$blocks, function(b) b$id, ""))
  if (!is.null(P)) {
    # I2 and k and the pooled estimate, wherever they are written
    # every outcome counts: a secondary outcome has its own I2 and its own number of studies
    pools <- c(list(P), F$pools %||% list())
    i2s <- unlist(lapply(pools, function(z) z$i2)); i2s <- i2s[is.finite(i2s)]
    ks_all <- unlist(lapply(pools, function(z) z$k)); ks_all <- ks_all[is.finite(ks_all)]
    for (m in regmatches(allt, gregexpr("I\\s?(2|²)\\s*[=:]\\s*[0-9.]+\\s*%", allt))[[1]]) {
      v <- num(sub("%.*$", "", sub("^.*[=:]\\s*", "", m))); if (is.finite(v) && length(i2s) && all(abs(v - i2s) >= 1)) add("error", "results", sprintf("The text says I² = %s%%, but none of your analyses gives that (%s).", wr_f(v, 0), paste(paste0(wr_f(i2s, 0), "%"), collapse = ", "))) }
    ks <- regmatches(allt, gregexpr("(?i)(?<!than )(?<!least )(?<!over )(?<!under )(?<!of )(?<!about )\\b(\\d{1,3})\\s+(randomi[sz]ed\\s+)?(studies|trials|articles|cohorts)\\b(?=\\s+(were|was)\\s+(pooled|included in the meta|in the meta))", allt, perl = TRUE))[[1]]
    for (m in ks) { v <- num(sub("^\\s*([0-9]+).*$", "\\1", m)); if (is.finite(v) && !(v %in% ks_all)) add("error", "results", sprintf("The text says %d studies were pooled, but your analyses pool %s.", v, paste(unique(ks_all), collapse = " or "))) }
    est <- sprintf("%s", wr_f(P$est));
    if (nzchar(res) && !grepl(est, res, fixed = TRUE) && !grepl(est, abs, fixed = TRUE) && length(D$blocks) && !any(vapply(D$blocks, function(b) b$id == "r_main", TRUE)))
      add("warn", "results", sprintf("The pooled estimate from your analysis (%s) does not appear in the Results. Check that the number you report is the one in the forest plot.", est))
    sig <- is.finite(P$p) && P$p < 0.05
    if (grepl("(?i)no (statistically )?significant (difference|effect|association)", paste(res, abs, concl), perl = TRUE) && sig) add("error", "results", "The text says there was no significant difference, but the pooled result is statistically significant.")
    if (grepl("(?i)(statistically )?significant(ly)? (reduc|increas|lower|higher|improv|decreas)", paste(res, abs, concl), perl = TRUE) && !sig && is.finite(P$p)) add("error", "results", sprintf("The text claims a significant effect, but the pooled result is not statistically significant (%s).", wr_p(P$p)))
    if (grepl("(?i)no heterogeneity|homogeneous", paste(res, disc), perl = TRUE) && is.finite(P$i2) && P$i2 >= 25) add("warn", "results", sprintf("The text says there was no heterogeneity, but I² is %s%%.", wr_f(P$i2, 0)))
    # methods against results
    if (grepl("(?i)egger|funnel|publication bias|small-study", res) && !grepl("(?i)egger|funnel|publication bias|small-study|reporting bias", met) && nzchar(met)) add("warn", "methods", "The Results mention publication bias or a funnel plot, but the Methods do not say how it was assessed.")
    if (grepl("(?i)leave-one-out|sensitivity", res) && !grepl("(?i)leave-one-out|sensitivity", met) && nzchar(met)) add("warn", "methods", "The Results describe a sensitivity analysis that is not described in the Methods.")
    if (grepl("(?i)(egger|funnel)", paste(met, res)) && P$k < 10) add("warn", "results", sprintf("Funnel plots and tests for small-study effects are not reliable with fewer than 10 studies, and only %d were pooled.", P$k))
    if (grepl("(?i)random.effects", met) && !P$rand) add("error", "methods", "The Methods say a random-effects model was used, but your analysis uses a common-effect model.")
    if (grepl("(?i)(common|fixed).effect", met) && !grepl("(?i)random", met) && P$rand) add("error", "methods", "The Methods say a common-effect model was used, but your analysis uses a random-effects model.")
    if (!P$rand && is.finite(P$i2) && P$i2 >= 50) add("warn", "methods", sprintf("A common-effect model is used while I² is %s%%. Explain why, or use a random-effects model.", wr_f(P$i2, 0)))
    if (P$rand && P$k < 5 && P$hk) add("tip", "methods", "With fewer than 5 studies the Hartung-Knapp interval is very wide. Say so if the interval is much wider than the fixed-effect one.")
    if (P$k < 3) add("warn", "methods", sprintf("Only %d %s in the pooled analysis. Heterogeneity and sensitivity analyses are not meaningful.", P$k, if (P$k == 1) "study is" else "studies are"))
    if (P$type == "dich" && P$method == "Inverse" && isTRUE(F$fit$p$incr == "all")) add("tip", "methods", "Adding 0.5 to every study can bias the estimate. Consider the Mantel-Haenszel method with the correction only for studies with zero cells.")
    if (nzchar(abs) && !grepl("[0-9]", abs)) add("warn", "abstract", "The Abstract has no numbers. Add the pooled estimate and its confidence interval.")
  } else if (nzchar(res) || nzchar(met)) add("tip", "results", "No analysis is running in Forest plot, so the numbers in the text cannot be checked against it.")
  c <- F$cn
  if (c$identified > 0) {
    ids <- regmatches(res, gregexpr("(?i)\\b([0-9][0-9,]{1,8})\\s+(records|citations|articles)\\s+(were\\s+)?(identified|retrieved|found)", res, perl = TRUE))[[1]]
    for (m in ids) { v <- num(gsub(",", "", sub("^\\s*([0-9,]+).*$", "\\1", m))); if (is.finite(v) && v != c$identified) add("error", "results", sprintf("The text says %s records were identified, but Screening has %s.", wr_n(v), wr_n(c$identified))) }
    inc <- regmatches(res, gregexpr("(?i)\\b([0-9]{1,4})\\s+(studies|trials|reports)\\s+(were\\s+)?included\\s+in\\s+the\\s+(systematic|review|qualitative)", res, perl = TRUE))[[1]]
    for (m in inc) { v <- num(sub("^\\s*([0-9]+).*$", "\\1", m)); if (is.finite(v) && v != c$ft[["include"]]) add("error", "results", sprintf("The text says %d studies were included in the review, but Screening has %d.", v, c$ft[["include"]])) }
  }
  # 2. the review itself
  if (F$n_rev < 2 && c$identified > 0) add("warn", "methods", "Screening was done by one reviewer. Most journals expect two independent reviewers, or a limitation statement.")
  if (!nzchar(F$prospero)) add("tip", "methods", "No PROSPERO registration number. Add it in Overview, or state that the protocol was not registered.")
  if (c$ma_n > 0 && !length(F$rb)) add("warn", "methods", "No risk-of-bias assessment yet. PRISMA requires one (items 11 and 18).")
  if (length(F$rb)) { n_done <- sum(vapply(F$rb, function(x) !is.null(x$overall) && !is.na(x$overall) || (!is.null(x$nos) && is.finite(x$nos$total)), TRUE)); if (c$ma_n > 0 && n_done < c$ma_n) add("warn", "results", sprintf("Risk of bias is assessed for %d of %d included studies.", n_done, c$ma_n)) }
  if (!nzchar(F$grade_txt) && !is.null(P)) add("tip", "methods", "No GRADE assessment yet. Journals increasingly expect the certainty of the evidence for each main outcome.")
  if (c$ft[["pending"]] + c$ft[["conflict"]] > 0) add("warn", "results", sprintf("%d full-text decisions in Screening are still open, so the study counts may change.", c$ft[["pending"]] + c$ft[["conflict"]]))
  # 3. structure
  fmt <- D$fmt
  for (s in D$empty) add("warn", s, sprintf("The section \"%s\" is empty.", D$titles[[s]] %||% s))
  unit <- if (identical(fmt$count, "chars")) "characters" else "words"
  if (!is.null(fmt$abs_words) && as.numeric(fmt$abs_words) > 0 && is.finite(D$words$abstract) && D$words$abstract > as.numeric(fmt$abs_words)) add("error", "abstract", sprintf("The Abstract has %s %s and the limit is %s.", wr_n(D$words$abstract), unit, wr_n(as.integer(fmt$abs_words))))
  if (!is.null(fmt$main_words) && as.numeric(fmt$main_words) > 0 && is.finite(D$words$main) && D$words$main > as.numeric(fmt$main_words)) add("error", "methods", sprintf("The main text has %s %s and the limit is %s.", wr_n(D$words$main), unit, wr_n(as.integer(fmt$main_words))))
  if (isTRUE(D$placeholders > 0)) add("error", "title", sprintf("%d highlighted placeholder%s in square brackets still need to be filled in.", D$placeholders, if (D$placeholders == 1) "" else "s"))
  for (i in seq_len(D$n_fig)) if (!grepl(sprintf("(?i)\\bfig(ure|\\.)?\\s*%d\\b", i), paste(res, met, disc, abs), perl = TRUE)) add("warn", "figures", sprintf("Figure %d is in the manuscript but never mentioned in the text.", i))
  for (i in seq_len(D$n_tab)) if (!grepl(sprintf("(?i)\\btable\\s*%d\\b", i), paste(res, met, disc), perl = TRUE)) add("warn", "tables", sprintf("Table %d is in the manuscript but never mentioned in the text.", i))
  for (m in unique(regmatches(allt, gregexpr("(?i)\\bfig(ure|\\.)?\\s*([0-9]+)", allt, perl = TRUE))[[1]])) { v <- num(gsub("\\D", "", m)); if (is.finite(v) && v > D$n_fig) add("error", "results", sprintf("The text mentions Figure %d but the manuscript has only %d.", v, D$n_fig)) }
  for (m in unique(regmatches(allt, gregexpr("(?i)\\btable\\s*([0-9]+)\\b", allt, perl = TRUE))[[1]])) { v <- num(gsub("\\D", "", m)); if (is.finite(v) && v > D$n_tab) add("error", "results", sprintf("The text mentions Table %d but the manuscript has only %d.", v, D$n_tab)) }
  if (isTRUE(F$prisma_avail) && !isTRUE(F$has_prisma)) add("tip", "figures", "The PRISMA flow diagram is not in the manuscript yet. Journals ask for it. Insert it from the Figures list.")
  if (!nzchar(txt("conclusions")) == FALSE && grepl("(?i)\\b(prove|proves|proven|demonstrate|demonstrates)\\b", concl)) add("tip", "conclusions", "Conclusions that say \"prove\" or \"demonstrate\" go further than a meta-analysis usually allows. Consider \"suggest\" or \"indicate\".")
  if (length(out)) { key <- vapply(out, function(z) paste(z$level, z$text), ""); out <- out[!duplicated(key)] }
  lv <- c(error = 1, warn = 2, tip = 3); if (length(out)) out <- out[order(vapply(out, function(z) lv[[z$level]], 0))]
  out
}

# ---------------------------------------------------------------------------------------------- PRISMA checklist, for the supplement
WR_PRISMA <- list(
  c("1", "Title", "Identify the report as a systematic review.", "title"), c("2", "Abstract", "See the PRISMA for Abstracts checklist.", "abstract"),
  c("3", "Rationale", "Describe the rationale for the review in the context of existing knowledge.", "intro"), c("4", "Objectives", "Provide an explicit statement of the objective(s) or question(s) the review addresses.", "intro"),
  c("5", "Eligibility criteria", "Specify the inclusion and exclusion criteria for the review and how studies were grouped for the syntheses.", "methods"),
  c("6", "Information sources", "Specify all databases, registers, websites and other sources searched, with the date last searched.", "methods"),
  c("7", "Search strategy", "Present the full search strategies for all databases, registers and websites, including any filters and limits used.", "methods"),
  c("8", "Selection process", "Specify the methods used to decide whether a study met the inclusion criteria, including how many reviewers screened each record and whether they worked independently.", "methods"),
  c("9", "Data collection process", "Specify the methods used to collect data from reports, including how many reviewers collected data and whether they worked independently.", "methods"),
  c("10a", "Data items (outcomes)", "List and define all outcomes for which data were sought.", "methods"), c("10b", "Data items (other variables)", "List and define all other variables for which data were sought.", "methods"),
  c("11", "Study risk of bias assessment", "Specify the methods used to assess risk of bias in the included studies, including the tool(s) used.", "methods"),
  c("12", "Effect measures", "Specify for each outcome the effect measure(s) used in the synthesis or presentation of results.", "methods"),
  c("13a", "Synthesis methods (eligibility for each synthesis)", "Describe the processes used to decide which studies were eligible for each synthesis.", "methods"),
  c("13b", "Synthesis methods (data preparation)", "Describe any methods required to prepare the data for presentation or synthesis, such as handling of missing summary statistics or data conversions.", "methods"),
  c("13c", "Synthesis methods (tabulation)", "Describe any methods used to tabulate or visually display results of individual studies and syntheses.", "methods"),
  c("13d", "Synthesis methods (model)", "Describe any methods used to synthesize results and provide a rationale for the choice(s), including the model and heterogeneity statistics.", "methods"),
  c("13e", "Synthesis methods (heterogeneity)", "Describe any methods used to explore possible causes of heterogeneity among study results.", "methods"),
  c("13f", "Synthesis methods (sensitivity)", "Describe any sensitivity analyses conducted to assess robustness of the synthesized results.", "methods"),
  c("14", "Reporting bias assessment", "Describe any methods used to assess risk of bias due to missing results in a synthesis.", "methods"),
  c("15", "Certainty assessment", "Describe any methods used to assess certainty (or confidence) in the body of evidence for an outcome.", "methods"),
  c("16a", "Study selection", "Describe the results of the search and selection process, ideally with a flow diagram.", "results"), c("16b", "Study selection (excluded)", "Cite studies that might appear to meet the inclusion criteria but were excluded, and explain why.", "results"),
  c("17", "Study characteristics", "Cite each included study and present its characteristics.", "results"), c("18", "Risk of bias in studies", "Present assessments of risk of bias for each included study.", "results"),
  c("19", "Results of individual studies", "For all outcomes, present for each study summary statistics for each group and an effect estimate with its precision.", "results"),
  c("20a", "Results of syntheses (characteristics)", "For each synthesis, briefly summarize the characteristics and risk of bias among contributing studies.", "results"),
  c("20b", "Results of syntheses (results)", "Present results of all statistical syntheses conducted, with the summary estimate and its precision and measures of heterogeneity.", "results"),
  c("20c", "Results of syntheses (heterogeneity)", "Present results of all investigations of possible causes of heterogeneity among study results.", "results"),
  c("20d", "Results of syntheses (sensitivity)", "Present results of all sensitivity analyses conducted to assess the robustness of the synthesized results.", "results"),
  c("21", "Reporting biases", "Present assessments of risk of bias due to missing results for each synthesis assessed.", "results"),
  c("22", "Certainty of evidence", "Present assessments of certainty in the body of evidence for each outcome assessed.", "results"),
  c("23a", "Discussion (interpretation)", "Provide a general interpretation of the results in the context of other evidence.", "discussion"), c("23b", "Discussion (evidence limitations)", "Discuss any limitations of the evidence included in the review.", "discussion"),
  c("23c", "Discussion (review limitations)", "Discuss any limitations of the review processes used.", "discussion"), c("23d", "Discussion (implications)", "Discuss implications of the results for practice, policy and future research.", "discussion"),
  c("24a", "Registration", "Provide registration information for the review, including register name and registration number, or state that the review was not registered.", "methods"),
  c("24b", "Protocol", "Indicate where the review protocol can be accessed, or state that a protocol was not prepared.", "methods"), c("24c", "Amendments", "Describe and explain any amendments to information provided at registration or in the protocol.", "methods"),
  c("25", "Support", "Describe sources of financial or non-financial support for the review.", "funding"), c("26", "Competing interests", "Declare any competing interests of review authors.", "coi"),
  c("27", "Availability of data, code and other materials", "Report which of the following are publicly available and where: template data collection forms, data extracted from included studies, data used for analyses, analytic code, any other materials used in the review.", "data"))

# ---------------------------------------------------------------------------------------------- the Word file
# The browser turns the page into a list of blocks (headings, paragraphs, lists, figures, tables); this writes them as a .docx with no extra package.
wr_xml <- function(x) { x <- gsub("&", "&amp;", x, fixed = TRUE); x <- gsub("<", "&lt;", x, fixed = TRUE); gsub(">", "&gt;", x, fixed = TRUE) }
wr_font_xml <- function(font) sprintf('<w:rFonts w:ascii="%s" w:hAnsi="%s" w:cs="%s" w:eastAsia="%s"/>', wr_xml(font), wr_xml(font), wr_xml(font), wr_xml(font))

wr_runs_xml <- function(runs, fmt, extra = "") {
  if (is.null(runs) || !length(runs)) return("")
  if (is.data.frame(runs)) runs <- lapply(seq_len(nrow(runs)), function(i) as.list(runs[i, , drop = FALSE]))
  paste(vapply(runs, function(r) {
    if (isTRUE(r$br)) return("<w:r><w:br/></w:r>")
    x <- as.character(r$x %||% ""); if (!nzchar(x)) return("")
    # the properties in the order Word requires (b, i, caps, sz, u, vertAlign), each once
    has <- function(tag) grepl(tag, extra, fixed = TRUE); szx <- regmatches(extra, regexpr('<w:sz w:val="[0-9]+"/>', extra))
    pr <- paste0(if (isTRUE(r$b) || has("<w:b/>")) "<w:b/>" else "", if (isTRUE(r$i) || has("<w:i/>")) "<w:i/>" else "", if (has("<w:caps/>")) "<w:caps/>" else "",
                 if (length(szx)) szx else "", if (isTRUE(r$u)) '<w:u w:val="single"/>' else "",
                 if (isTRUE(r$sup)) '<w:vertAlign w:val="superscript"/>' else if (isTRUE(r$sub)) '<w:vertAlign w:val="subscript"/>' else "")
    sprintf('<w:r>%s<w:t xml:space="preserve">%s</w:t></w:r>', if (nzchar(pr)) paste0("<w:rPr>", pr, "</w:rPr>") else "", wr_xml(x))
  }, ""), collapse = "")
}

wr_zip <- function(dir, file) {
  fl <- list.files(dir, recursive = TRUE, all.files = TRUE); fl <- c(intersect("[Content_Types].xml", fl), setdiff(fl, "[Content_Types].xml"))
  old <- setwd(dir); on.exit(setwd(old)); file <- normalizePath(file, mustWork = FALSE); if (file.exists(file)) unlink(file)
  if (requireNamespace("zip", quietly = TRUE)) zip::zip(file, fl, mode = "mirror")
  else if (nzchar(Sys.which("zip"))) utils::zip(file, fl, flags = "-q -X")
  else stop("Making a .docx file needs the R package zip. Install it once with install.packages(\"zip\").")
  invisible(file)
}

# fmt: font, size (pt), lh (line spacing in lines), margin (in), align, lines (line numbers), pages, numbered
wr_docx <- function(path, blocks, fmt, title = "Manuscript", footer_text = "") {
  if (is.data.frame(blocks)) blocks <- lapply(seq_len(nrow(blocks)), function(i) as.list(blocks[i, , drop = FALSE]))
  font <- fmt$font %||% "Times New Roman"; size <- as.numeric(fmt$size %||% 12); lh <- as.numeric(fmt$lh %||% 2); mar <- as.numeric(fmt$margin %||% 1)
  jc <- switch(fmt$align %||% "left", justify = "both", "left")
  tmp <- tempfile("docx"); dir.create(file.path(tmp, "_rels"), recursive = TRUE); dir.create(file.path(tmp, "word", "_rels"), recursive = TRUE); dir.create(file.path(tmp, "word", "media"), recursive = TRUE)
  rel <- character(); media <- 0L
  fmt <- wr_fmt_full(fmt); a4 <- identical(fmt$paper, "a4"); pw <- if (a4) 8.27 else 8.5; ph <- if (a4) 11.69 else 11
  pafter <- as.numeric(fmt$pspace %||% 0); ind1 <- as.integer(round(as.numeric(fmt$indent %||% 0) * 1440))
  sp <- function(l) sprintf('<w:spacing w:line="%d" w:lineRule="auto" w:before="0" w:after="%d"/>', as.integer(round(240 * l)), if (pafter > 0) as.integer(pafter * 20) else if (l >= 1.5) 0L else 120L)
  hst <- function(l) { v <- c(fmt$h1, fmt$h2, fmt$h3)[l] %||% "bold"; paste0(if (grepl("bold", v)) "<w:b/>" else "", if (grepl("italic", v)) "<w:i/>" else "", if (grepl("caps", v)) "<w:caps/>" else "") }
  P <- function(inner, ppr = "", style = NULL) sprintf("<w:p><w:pPr>%s%s%s</w:pPr>%s</w:p>", if (!is.null(style)) sprintf('<w:pStyle w:val="%s"/>', style) else "", ppr, "", inner)
  body <- character(); hn <- c(0L, 0L, 0L); lst <- 0L
  for (b in blocks) {
    t <- b$t %||% "p"
    if (t == "h") {
      l <- min(3L, max(1L, as.integer(b$l %||% 1))); txt <- b$runs
      num <- if (isTRUE(fmt$numbered) && l <= 2 && !isTRUE(b$nonum)) { hn[l] <- hn[l] + 1L; if (l == 1) hn[2] <- 0L; if (l == 1) sprintf("%d. ", hn[1]) else sprintf("%d.%d ", hn[1], hn[2]) } else ""
      sz <- c(size + 2, size + 1, size)[l]
      pre <- if (nzchar(num)) sprintf('<w:r><w:rPr><w:b/><w:sz w:val="%d"/></w:rPr><w:t xml:space="preserve">%s</w:t></w:r>', as.integer(sz * 2), wr_xml(num)) else ""
      body <- c(body, P(paste0(pre, wr_runs_xml(txt, fmt, extra = sprintf('%s<w:sz w:val="%d"/>', hst(l), as.integer(sz * 2)))), paste0('<w:keepNext/>', if (l == 1) '<w:spacing w:line="276" w:lineRule="auto" w:before="240" w:after="120"/>' else '<w:spacing w:line="276" w:lineRule="auto" w:before="160" w:after="40"/>'), style = paste0("Heading", l)))
    } else if (t == "li") {
      lst <- lst + 1L
      mark <- if (isTRUE(b$ord)) sprintf("%d.", as.integer(b$n %||% 1)) else "•"
      body <- c(body, P(paste0(sprintf('<w:r><w:t xml:space="preserve">%s\t</w:t></w:r>', mark), wr_runs_xml(b$runs, fmt)), paste0(sp(lh), '<w:ind w:left="720" w:hanging="360"/><w:jc w:val="', jc, '"/>')))
    } else if (t == "pb") {
      body <- c(body, '<w:p><w:r><w:br w:type="page"/></w:r></w:p>')
    } else if (t == "fig") {
      src <- as.character(b$src %||% "")
      if (grepl("^data:image/png;base64,", src)) {
        media <- media + 1L; fn <- sprintf("image%d.png", media)
        writeBin(jsonlite::base64_dec(gsub("[^A-Za-z0-9+/=]", "", gsub("%0[AaDd]", "", sub("^data:image/png;base64,", "", src)))), file.path(tmp, "word", "media", fn))
        rid <- sprintf("rIdImg%d", media); rel <- c(rel, sprintf('<Relationship Id="%s" Type="http://schemas.openxmlformats.org/officeDocument/2006/relationships/image" Target="media/%s"/>', rid, fn))
        wpx <- as.numeric(b$w %||% 600); hpx <- as.numeric(b$h %||% 400); maxw <- (pw - 2 * mar) * 914400; cx <- min(wpx / 96 * 914400, maxw); cy <- cx * hpx / wpx
        maxh <- (ph - 2 * mar - 1.2) * 914400; if (cy > maxh) { cx <- cx * maxh / cy; cy <- maxh }
        dr <- sprintf('<w:r><w:drawing><wp:inline distT="0" distB="0" distL="0" distR="0"><wp:extent cx="%d" cy="%d"/><wp:docPr id="%d" name="Picture %d"/><wp:cNvGraphicFramePr><a:graphicFrameLocks xmlns:a="http://schemas.openxmlformats.org/drawingml/2006/main" noChangeAspect="1"/></wp:cNvGraphicFramePr><a:graphic xmlns:a="http://schemas.openxmlformats.org/drawingml/2006/main"><a:graphicData uri="http://schemas.openxmlformats.org/drawingml/2006/picture"><pic:pic xmlns:pic="http://schemas.openxmlformats.org/drawingml/2006/picture"><pic:nvPicPr><pic:cNvPr id="%d" name="%s"/><pic:cNvPicPr/></pic:nvPicPr><pic:blipFill><a:blip r:embed="%s"/><a:stretch><a:fillRect/></a:stretch></pic:blipFill><pic:spPr><a:xfrm><a:off x="0" y="0"/><a:ext cx="%d" cy="%d"/></a:xfrm><a:prstGeom prst="rect"><a:avLst/></a:prstGeom></pic:spPr></pic:pic></a:graphicData></a:graphic></wp:inline></w:drawing></w:r>',
          as.integer(cx), as.integer(cy), media, media, media, fn, rid, as.integer(cx), as.integer(cy))
        body <- c(body, P(dr, '<w:keepNext/><w:spacing w:before="120" w:after="60"/><w:jc w:val="center"/>'))
      }
      if (!is.null(b$runs) && length(b$runs)) body <- c(body, P(wr_runs_xml(b$runs, fmt), paste0(sp(min(lh, 1.15)), '<w:jc w:val="left"/>')))
    } else if (t == "tbl") {
      if (!is.null(b$runs) && length(b$runs)) body <- c(body, P(wr_runs_xml(b$runs, fmt), paste0('<w:keepNext/>', sp(min(lh, 1.15)))))
      rows <- b$rows; if (is.data.frame(rows) || !is.list(rows)) rows <- NULL
      if (length(rows)) {
        nc <- max(vapply(rows, length, 0L)); wcell <- as.integer(round((pw - 2 * mar) * 1440 / nc))
        tr <- vapply(seq_along(rows), function(ri) { row <- rows[[ri]]; if (is.data.frame(row)) row <- lapply(seq_len(nrow(row)), function(i) as.list(row[i, , drop = FALSE]))
          cells <- vapply(row, function(cell) {
            runs <- cell$runs; hd <- isTRUE(cell$head)
            sprintf('<w:tc><w:tcPr><w:tcW w:w="%d" w:type="dxa"/>%s</w:tcPr><w:p><w:pPr><w:spacing w:before="20" w:after="20"/></w:pPr>%s</w:p></w:tc>', wcell, if (hd) '<w:shd w:val="clear" w:color="auto" w:fill="EDEDED"/>' else "",
                    wr_runs_xml(runs, fmt, extra = paste0(if (hd) "<w:b/>" else "", sprintf('<w:sz w:val="%d"/>', as.integer(max(16, (size - 2) * 2))))))
          }, "")
          sprintf("<w:tr>%s%s</w:tr>", if (ri == 1) "<w:trPr><w:tblHeader/></w:trPr>" else "", paste(cells, collapse = ""))
        }, "")
        body <- c(body, sprintf('<w:tbl><w:tblPr><w:tblW w:w="5000" w:type="pct"/><w:tblBorders><w:top w:val="single" w:sz="8" w:space="0" w:color="000000"/><w:bottom w:val="single" w:sz="8" w:space="0" w:color="000000"/><w:insideH w:val="single" w:sz="4" w:space="0" w:color="BBBBBB"/></w:tblBorders><w:tblLayout w:type="fixed"/></w:tblPr><w:tblGrid>%s</w:tblGrid>%s</w:tbl><w:p/>',
          paste(rep(sprintf('<w:gridCol w:w="%d"/>', wcell), nc), collapse = ""), paste(tr, collapse = "")))
      }
    } else {
      al <- switch(b$align %||% "", center = "center", right = "right", justify = "both", jc)
      body <- c(body, P(wr_runs_xml(b$runs, fmt, extra = if (isTRUE(b$big)) sprintf('<w:sz w:val="%d"/>', as.integer((size + 4) * 2)) else ""), paste0(sp(lh), if (isTRUE(b$hang)) '<w:ind w:left="720" w:hanging="720"/>' else if (ind1 > 0 && !(al %in% c("center", "right"))) sprintf('<w:ind w:firstLine="%d"/>', ind1) else "", '<w:jc w:val="', al, '"/>')))
    }
  }
  margin <- as.integer(round(mar * 1440))
  sect <- sprintf('<w:sectPr>%s<w:pgSz w:w="%d" w:h="%d"/><w:pgMar w:top="%d" w:right="%d" w:bottom="%d" w:left="%d" w:header="720" w:footer="720" w:gutter="0"/>%s</w:sectPr>',
    if (isTRUE(fmt$pages)) '<w:footerReference w:type="default" r:id="rIdFoot"/>' else "", if (a4) 11906L else 12240L, if (a4) 16838L else 15840L, margin, margin, margin, margin, if (isTRUE(fmt$lines)) '<w:lnNumType w:countBy="1" w:restart="continuous"/>' else "")
  ns <- 'xmlns:w="http://schemas.openxmlformats.org/wordprocessingml/2006/main" xmlns:r="http://schemas.openxmlformats.org/officeDocument/2006/relationships" xmlns:wp="http://schemas.openxmlformats.org/drawingml/2006/wordprocessingDrawing"'
  writeLines(sprintf('<?xml version="1.0" encoding="UTF-8" standalone="yes"?><w:document %s><w:body>%s%s</w:body></w:document>', ns, paste(body, collapse = ""), sect), file.path(tmp, "word", "document.xml"), useBytes = TRUE)
  styles <- sprintf('<?xml version="1.0" encoding="UTF-8" standalone="yes"?><w:styles xmlns:w="http://schemas.openxmlformats.org/wordprocessingml/2006/main"><w:docDefaults><w:rPrDefault><w:rPr>%s<w:sz w:val="%d"/><w:szCs w:val="%d"/><w:lang w:val="en-US"/></w:rPr></w:rPrDefault><w:pPrDefault><w:pPr>%s</w:pPr></w:pPrDefault></w:docDefaults><w:style w:type="paragraph" w:default="1" w:styleId="Normal"><w:name w:val="Normal"/></w:style><w:style w:type="paragraph" w:styleId="Heading1"><w:name w:val="heading 1"/><w:basedOn w:val="Normal"/><w:next w:val="Normal"/><w:qFormat/><w:pPr><w:keepNext/><w:outlineLvl w:val="0"/></w:pPr><w:rPr><w:b/></w:rPr></w:style><w:style w:type="paragraph" w:styleId="Heading2"><w:name w:val="heading 2"/><w:basedOn w:val="Normal"/><w:next w:val="Normal"/><w:qFormat/><w:pPr><w:keepNext/><w:outlineLvl w:val="1"/></w:pPr><w:rPr><w:b/></w:rPr></w:style><w:style w:type="paragraph" w:styleId="Heading3"><w:name w:val="heading 3"/><w:basedOn w:val="Normal"/><w:next w:val="Normal"/><w:qFormat/><w:pPr><w:keepNext/><w:outlineLvl w:val="2"/></w:pPr><w:rPr><w:b/><w:i/></w:rPr></w:style></w:styles>',
    wr_font_xml(font), as.integer(size * 2), as.integer(size * 2), sp(lh))
  writeLines(styles, file.path(tmp, "word", "styles.xml"), useBytes = TRUE)
  foot <- sprintf('<?xml version="1.0" encoding="UTF-8" standalone="yes"?><w:ftr %s><w:p><w:pPr><w:jc w:val="center"/></w:pPr>%s<w:r><w:fldChar w:fldCharType="begin"/></w:r><w:r><w:instrText xml:space="preserve"> PAGE </w:instrText></w:r><w:r><w:fldChar w:fldCharType="separate"/></w:r><w:r><w:t>1</w:t></w:r><w:r><w:fldChar w:fldCharType="end"/></w:r></w:p></w:ftr>', ns,
                  if (nzchar(footer_text)) sprintf('<w:r><w:t xml:space="preserve">%s  </w:t></w:r>', wr_xml(footer_text)) else "")
  writeLines(foot, file.path(tmp, "word", "footer1.xml"), useBytes = TRUE)
  writeLines(sprintf('<?xml version="1.0" encoding="UTF-8" standalone="yes"?><Relationships xmlns="http://schemas.openxmlformats.org/package/2006/relationships"><Relationship Id="rIdSty" Type="http://schemas.openxmlformats.org/officeDocument/2006/relationships/styles" Target="styles.xml"/><Relationship Id="rIdFoot" Type="http://schemas.openxmlformats.org/officeDocument/2006/relationships/footer" Target="footer1.xml"/>%s</Relationships>', paste(rel, collapse = "")), file.path(tmp, "word", "_rels", "document.xml.rels"), useBytes = TRUE)
  writeLines('<?xml version="1.0" encoding="UTF-8" standalone="yes"?><Relationships xmlns="http://schemas.openxmlformats.org/package/2006/relationships"><Relationship Id="rId1" Type="http://schemas.openxmlformats.org/officeDocument/2006/relationships/officeDocument" Target="word/document.xml"/></Relationships>', file.path(tmp, "_rels", ".rels"), useBytes = TRUE)
  writeLines('<?xml version="1.0" encoding="UTF-8" standalone="yes"?><Types xmlns="http://schemas.openxmlformats.org/package/2006/content-types"><Default Extension="rels" ContentType="application/vnd.openxmlformats-package.relationships+xml"/><Default Extension="xml" ContentType="application/xml"/><Default Extension="png" ContentType="image/png"/><Override PartName="/word/document.xml" ContentType="application/vnd.openxmlformats-officedocument.wordprocessingml.document.main+xml"/><Override PartName="/word/styles.xml" ContentType="application/vnd.openxmlformats-officedocument.wordprocessingml.styles+xml"/><Override PartName="/word/footer1.xml" ContentType="application/vnd.openxmlformats-officedocument.wordprocessingml.footer+xml"/></Types>', file.path(tmp, "[Content_Types].xml"), useBytes = TRUE)
  wr_zip(tmp, path); unlink(tmp, recursive = TRUE); invisible(path)
}
