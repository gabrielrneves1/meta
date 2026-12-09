# Writing: the drafts, rewritten to read like a well-reported meta-analysis (Cochrane Handbook, PRISMA, GRADE).
# One idea per paragraph, in a fixed order: what was done, how, what was found, how much to trust it. Every result is one full
# sentence (direction, measure and 95% CI, studies and participants, I², certainty); the verb follows the design and the certainty;
# the absolute effect goes with the relative one; nothing is said that the project does not know: the rest is left in [brackets].
# This file is read after write_story.R and replaces the drafts there, block by block.

# ---------------------------------------------------------------------------------------------- shared pieces
# heterogeneity, in the words of the Cochrane Handbook (its ranges overlap; one word is kept for each band)
wr_het_word <- function(i2) if (is.na(i2)) "" else if (i2 < 40) "low" else if (i2 < 60) "moderate" else if (i2 < 75) "substantial" else "considerable"

# the designs of the review: from the tools of Risk of bias, the design of GRADE and the words of the review question
wr_designs <- function(F) {
  tools <- unique(vapply(F$rb %||% list(), function(x) as.character(x$tool %||% ""), ""))
  t <- tolower(as.character(F$q$t %||% ""))
  gd <- vapply(F$grade %||% list(), function(o) as.character(o$design %||% ""), "")
  rct <- "rob2" %in% tools || grepl("random", t) || any(gd == GRADE_DESIGN_RCT)
  nrs <- any(c("robins2", "nos") %in% tools) || grepl("cohort|observ|case-control|registry|retrospect|prospective|non-random", t) || any(nzchar(gd) & gd != GRADE_DESIGN_RCT)
  list(rct = rct, nrs = nrs, tools = tools[nzchar(tools)])
}
wr_pop <- function(F) wr_lc1(sub("[[:space:].;,]+$", "", trimws(F$q$p %||% "")))
wr_iv <- function(F, k = NA) {
  oc <- F$outcomes_df; i <- if (!is.na(k)) match(k, as.character(oc$oid)) else NA
  g1 <- if (!is.na(i)) trimws(as.character(oc$g1[i])) else ""; g2 <- if (!is.na(i)) trimws(as.character(oc$g2[i])) else ""
  qi <- sub("[[:space:].;,]+$", "", trimws(F$q$i %||% "")); qc <- sub("[[:space:].;,]+$", "", trimws(F$q$c %||% ""))
  bad <- function(x) !nzchar(x) || grepl("^group [12]$", tolower(x))
  list(i = if (!bad(g1)) g1 else if (nzchar(qi)) wr_lc1(qi) else "the intervention", c = if (!bad(g2)) g2 else if (nzchar(qc)) wr_lc1(qc) else "the comparator")
}
wr_grade_of <- function(F, k) {
  nm <- tolower(trimws(wr_oc_name(F, k))); g <- Filter(function(o) isTRUE(o$rated) && identical(tolower(trimws(o$name)), nm), F$grade %||% list())
  if (length(g)) g[[1]] else NULL
}
# the GRADE informative statement: the verb says how sure we are
wr_grade_verb <- function(cert, dir, outcome, i, c) {
  cert <- tolower(cert %||% "")
  if (cert == "very low") return(sprintf("the evidence is very uncertain about the effect of %s on %s compared with %s", i, outcome, c))
  hedge <- switch(cert, high = "", moderate = "probably ", low = "may ", "")
  if (dir == "none") return(sprintf("%s %s%s little to no difference in %s compared with %s", i, hedge, if (nzchar(hedge)) "results in" else "results in", outcome, c))
  v <- if (dir == "down") "reduce" else "increase"; v <- if (nzchar(hedge)) v else paste0(v, "s")
  sprintf("%s %s%s %s compared with %s", i, hedge, v, outcome, c)
}
# the absolute effect per 1,000, from the median risk of the comparator arms (risk and odds ratios of event data)
wr_abs <- function(F, k, P) {
  f <- F$fits[[k]]; m <- f$env$m
  if (is.null(m) || !(P$sm %in% c("RR", "OR")) || is.null(m$event.c) || is.null(m$n.c)) return(NULL)
  cr <- stats::median(as.numeric(m$event.c) / as.numeric(m$n.c), na.rm = TRUE); if (!is.finite(cr) || cr <= 0 || cr >= 1) return(NULL)
  conv <- function(r) if (P$sm == "RR") cr * r - cr else cr * r / (1 - cr + cr * r) - cr
  d <- round(1000 * c(conv(P$est), conv(P$lo), conv(P$hi)))
  if (any(!is.finite(d))) return(NULL)
  w <- function(x) if (x < 0) sprintf("%s fewer", wr_n(abs(x))) else if (x > 0) sprintf("%s more", wr_n(x)) else "0 fewer"
  list(cr = cr, txt = sprintf("%s per 1,000 patients (95%% CI %s to %s)", w(d[1]), w(d[2]), w(d[3])))
}

# ---------------------------------------------------------------------------------------------- one outcome, the same way for every outcome
wr_outcome_sentence <- function(F, k, lead = TRUE) {
  P <- F$pools[[k]]; nm <- wr_lc1(wr_oc_name(F, k)); if (is.null(P)) return(NULL)
  eff <- WR_SM[[P$sm]] %||% "effect"; prop <- P$sm %in% c("PLOGIT", "PFT", "PAS", "PRAW", "PLN")
  fk <- if (identical(k, wr_primary(F$outline))) "forest" else paste0("forest_", k)
  fig <- if (!is.null(F$figno[[fk]])) sprintf("; Figure %d", F$figno[[fk]]) else ""
  ks <- sprintf("%s %s", if (P$k <= 10) wr_num_word(P$k) else as.character(P$k), if (P$k == 1) "study" else "studies")
  np <- if (is.finite(P$n) && P$n > 0) sprintf(", %s participants", wr_n(P$n)) else ""
  het <- if (is.finite(P$i2) && P$k > 1) sprintf("; I² = %s%%", wr_f(P$i2, 0)) else ""
  if (prop) return(sprintf("The pooled %s of %s was %s (95%% CI %s; %s%s%s%s).", eff, nm, wr_f(P$est, 3), wr_ci(P$lo, P$hi, 3), ks, np, het, fig))
  nul <- wr_null(P$sm); clear <- (P$lo - nul) * (P$hi - nul) > 0
  ab <- wr_iv(F, k); D <- wr_designs(F)
  nums <- sprintf("(%s%s; %s %s, 95%% CI %s%s%s)", ks, np, if (P$sm %in% names(WR_SM)) P$sm else eff, wr_f(P$est), wr_ci(P$lo, P$hi), het, fig)
  s <- if (!clear) sprintf("There was no clear difference in %s between %s and %s %s.", nm, ab$i, ab$c, nums)
       else { lower <- P$est < nul
         what <- if (wr_ratio(P$sm)) sprintf("a %s risk of %s", if (lower) "lower" else "higher", nm) else sprintf("%s %s", if (lower) "lower" else "higher", nm)
         verb <- if (D$nrs || !D$rct) paste("was associated with", what) else sprintf("%s %s", if (lower) "reduced" else "increased", if (wr_ratio(P$sm)) paste("the risk of", nm) else nm)
         sprintf("Compared with %s, %s %s %s.", ab$c, ab$i, verb, nums) }
  a <- wr_abs(F, k, P)
  if (!is.null(a) && clear) s <- paste0(s, sprintf(" This corresponds to %s, assuming a risk of %s%% with %s.", a$txt, wr_f(100 * a$cr, 1), ab$c))
  if (!is.null(P$pi)) { pin <- (P$pi[1] - nul) * (P$pi[2] - nul) <= 0
    s <- paste0(s, if (pin && clear) sprintf(" The 95%% prediction interval (%s) included no difference, so the effect in a new setting may vary.", wr_ci(P$pi[1], P$pi[2])) else sprintf(" The 95%% prediction interval ranged from %s.", wr_ci(P$pi[1], P$pi[2]))) }
  if (is.finite(P$i2) && P$k > 2 && P$i2 >= 60) s <- paste0(s, sprintf(" Heterogeneity was %s, so the pooled estimate should be read with caution.", wr_het_word(P$i2)))
  if (P$k == 2) s <- paste0(s, " With only two studies, this estimate is imprecise and heterogeneity cannot be estimated reliably.")
  g <- wr_grade_of(F, k)
  if (!is.null(g)) { dn <- g$down %||% character()
    s <- paste0(s, sprintf(" The certainty of the evidence was %s%s.", tolower(g$cert), if (length(dn) && tolower(g$cert) != "high") sprintf(", rated down for %s", wr_list(dn)) else "")) }
  s
}
wr_outcome_par <- function(F, k) {
  nm <- wr_oc_name(F, k); s <- wr_outcome_sentence(F, k)
  if (is.null(s)) return(wr_par(sprintf("<i>%s.</i> ", wr_esc(wr_cap(nm))), wr_ph(paste("too few studies with numbers for", nm, "to pool"))))
  wr_par(sprintf("<i>%s.</i> ", wr_esc(wr_cap(nm))), wr_esc(s))
}

# ---------------------------------------------------------------------------------------------- Introduction
wr_b_obj <- function(F) {
  qi <- trimws(F$q$i %||% ""); if (!nzchar(qi)) return(list(ok = FALSE, why = "Fill in the review question in Overview first.", html = wr_par(wr_ph("objective"))))
  ab <- wr_iv(F); pop <- wr_pop(F); pk <- wr_primary(F$outline); sk <- wr_secondary(F$outline)
  iv <- wr_lc1(sub("[[:space:].;,]+$", "", qi)); cv <- wr_lc1(sub("[[:space:].;,]+$", "", trimws(F$q$c %||% "")))
  s <- sprintf("We therefore performed a systematic review and meta-analysis to compare %s%s%s.", iv, if (nzchar(cv)) paste0(" with ", cv) else "", if (nzchar(pop)) paste0(" in ", pop) else "")
  if (!is.na(pk)) s <- paste0(s, sprintf(" The primary outcome was %s%s.", wr_lc1(wr_oc_name(F, pk)),
    if (length(sk)) sprintf("; secondary outcomes were %s", wr_list(vapply(sk, function(k) wr_lc1(wr_oc_name(F, k)), ""))) else ""))
  list(ok = TRUE, html = wr_par(wr_esc(s)))
}

# ---------------------------------------------------------------------------------------------- Methods
wr_b_design <- function(F) {
  reg <- if (nzchar(F$prospero)) sprintf("The protocol was registered in PROSPERO (%s) %s the search was run; %s.", wr_esc(F$prospero), wr_ph("before / after"), wr_ph("there were no deviations from the protocol / the deviations were …"))
         else sprintf("%s.", wr_ph("The protocol was registered in PROSPERO (CRD…), or state that it was not registered"))
  list(ok = TRUE, html = wr_par("This systematic review was conducted following the Cochrane Handbook for Systematic Reviews of Interventions and is reported according to the Preferred Reporting Items for Systematic Reviews and Meta-Analyses (PRISMA) statement. ", reg))
}
# the designs and the exclusions as words of a paper, not as search terms
wr_design_words <- function(x) {
  x <- trimws(unlist(strsplit(as.character(x %||% ""), "[,;]| and ")))
  x <- gsub("(?i)randomi[sz]ed", "randomized", x, perl = TRUE); x <- x[nzchar(x)]
  map <- function(w) { l <- tolower(w)
    if (grepl("random", l) && !grepl("non", l)) "randomized controlled trials" else if (grepl("cohort", l)) "cohort studies" else if (grepl("case.control", l)) "case-control studies"
    else if (grepl("observ", l)) "observational studies" else if (grepl("non.random", l)) "non-randomized studies" else l }
  unique(vapply(x, map, ""))
}
wr_excl_words <- function(x) {
  x <- trimws(unlist(strsplit(as.character(x %||% ""), "[,;]"))); x <- tolower(x[nzchar(x)]); if (!length(x)) return(character())
  cat <- vapply(x, function(l) {
    if (grepl("pig|rat|mice|mouse|ovine|sheep|lamb|piglet|animal|swine|porcine|canine|dog|rabbit|bovine|murine|primate", l)) "animal studies"
    else if (grepl("case report|case series", l)) "case reports" else if (grepl("meta.analys|review", l)) "reviews and meta-analyses"
    else if (grepl("experiment|in vitro|laborator", l)) "experimental studies" else if (grepl("cross.section", l)) "cross-sectional studies"
    else if (grepl("single.arm|single arm|non.comparative", l)) "single-arm studies" else if (grepl("letter|editorial|comment|abstract", l)) "letters, editorials and conference abstracts" else l }, "")
  ord <- c("case reports", "single-arm studies", "cross-sectional studies", "reviews and meta-analyses", "animal studies", "experimental studies")
  u <- unique(cat); c(intersect(ord, u), setdiff(u, ord))
}
wr_b_elig <- function(F) {
  q <- F$q; g <- function(k) sub("[[:space:].;,]+$", "", trimws(q[[k]] %||% ""))
  if (!any(nzchar(c(g("p"), g("i"), g("c"))))) return(list(ok = FALSE, why = "Fill in the review question in Overview first.", html = wr_par("Eligibility criteria: ", wr_ph("fill in the review question in Overview"))))
  des <- wr_design_words(g("t")); pop <- wr_pop(F)
  who <- if (length(des)) wr_list(des) else "studies"
  cmp <- if (nzchar(g("i")) && nzchar(g("c"))) sprintf(" and compared %s with %s", wr_lc1(g("i")), wr_lc1(g("c"))) else if (nzchar(g("i"))) sprintf(" and evaluated %s", wr_lc1(g("i"))) else ""
  s <- sprintf("We included %s that enrolled %s%s. Studies had to report at least one outcome of interest.", who, if (nzchar(pop)) pop else "[population]", cmp)
  ex <- wr_excl_words(g("x")); if (length(ex)) s <- paste0(s, sprintf(" We excluded %s.", wr_list(ex)))
  list(ok = TRUE, html = wr_par(wr_esc(s), " ", wr_ph("Language or date limits, if any.")))
}
wr_b_search2 <- function(F) {
  s <- F$sources
  if (!nrow(s)) return(list(ok = FALSE, why = "Import your searches in Screening first.", html = wr_par("We searched ", wr_ph("databases"), " from inception to ", wr_ph("date"), ".")))
  dd <- suppressWarnings(as.Date(unlist(F$sdates[s$name]))); last <- if (length(dd) && any(!is.na(dd))) max(dd, na.rm = TRUE) else NA
  nm <- wr_list(vapply(s$name, function(n) wr_esc(sub("^Cochrane$", "the Cochrane Library", n)), ""))
  body <- sprintf("We searched %s from inception to %s, %s.", nm, if (is.na(last)) wr_ph("date") else wr_date(last), wr_ph("without language restrictions"))
  sup <- wr_supp_ref(F, "search"); sup <- if (nzchar(sup)) sprintf(" The full search strategy for each database is provided in %s.", sup) else sprintf(" %s", wr_ph("The full search strategies: add them as a supplement item"))
  list(ok = TRUE, html = wr_par(body, " ", wr_ph("We also screened the reference lists of the included studies."), sup))
}
wr_b_screen2 <- function(F) {
  html <- if (F$n_rev >= 2) wr_par(sprintf("After removal of duplicates, %s reviewers independently screened titles and abstracts and then assessed the full texts of potentially eligible reports against the eligibility criteria. Disagreements were resolved %s.", wr_num_word(F$n_rev), wr_ph("by discussion or by a third reviewer")))
          else wr_par("After removal of duplicates, one reviewer screened titles and abstracts and then assessed the full texts of potentially eligible reports against the eligibility criteria. ", wr_ph("Uncertain cases were discussed with a second reviewer."))
  list(ok = TRUE, html = html)
}
wr_b_extract <- function(F) {
  who <- if (F$n_rev >= 2) "Two reviewers independently extracted data into a standardized form" else "Data were extracted into a standardized form"
  items <- unique(tolower(c(F$t1_used %||% character(), F$t2_used %||% character())))
  OL <- F$outline; ks <- c(wr_primary(OL), wr_secondary(OL)); ks <- ks[!is.na(ks)]
  ocs <- if (length(ks)) vapply(ks, function(k) wr_lc1(wr_oc_name(F, k)), "") else tolower(F$outcomes %||% character())
  rec <- if (length(items)) sprintf(" For each study we recorded %s, and the outcome data for %s.", wr_list(items), wr_list(ocs)) else if (length(ocs)) sprintf(" For each study we recorded the outcome data for %s.", wr_list(ocs)) else ""
  cv <- if (F$n_med > 0) sprintf(" For %s %s reported as medians with ranges or interquartile ranges, means and standard deviations were estimated with the methods of Wan et al. and Luo et al., or with the Box-Cox method of McGrath et al. when the distribution was skewed.", wr_num_word(F$n_med), if (F$n_med == 1) "estimate" else "estimates") else ""
  cv2 <- if (F$n_se > 0) sprintf(" Standard deviations were derived from %s standard %s or confidence %s following the Cochrane Handbook.", wr_num_word(F$n_se), if (F$n_se == 1) "error" else "errors", if (F$n_se == 1) "interval" else "intervals") else ""
  list(ok = TRUE, html = wr_par(who, " ", wr_ph("piloted on two studies"), ".", wr_esc(rec), cv, cv2, " ", wr_ph("When data were missing or unclear, the study authors were contacted / the study was left out of that analysis.")))
}
wr_b_rob2 <- function(F) {
  r <- wr_rob_done(F)
  if (!length(r)) return(list(ok = FALSE, why = "Finish the risk-of-bias assessment of at least one study in Risk of bias first.", html = wr_par("Risk of bias was assessed with ", wr_ph("tool"), ".")))
  tools <- unique(vapply(r, `[[`, "", "tool"))
  d <- c(rob2 = "the Cochrane Risk of Bias 2 (RoB 2) tool for randomized trials", robins2 = "the Risk Of Bias In Non-randomized Studies of Interventions (ROBINS-I) tool for non-randomized studies", nos = "the Newcastle-Ottawa Scale for observational studies")
  lv <- c(rob2 = "low risk, some concerns or high risk (RoB 2)", robins2 = "low, moderate, serious or critical risk (ROBINS-I)", nos = "good (7 to 9 stars), fair (5 to 6) or poor (0 to 4) quality (Newcastle-Ottawa Scale)")
  who <- if (F$n_rev >= 2) sprintf("%s reviewers independently assessed the risk of bias", wr_cap(wr_num_word(F$n_rev))) else "One reviewer assessed the risk of bias"
  s <- sprintf("%s of each study at the outcome level with %s. Overall judgments were %s, following the algorithm of each tool.", who, wr_list(unname(d[tools])), wr_list(unname(lv[tools]), "or"))
  list(ok = TRUE, html = wr_par(wr_esc(s)))
}
wr_b_grade_m <- function(F) {
  D <- wr_designs(F); st <- character()
  if (D$rct || !D$nrs) st <- c(st, "evidence from randomized trials started at high certainty")
  if ("robins2" %in% D$tools) st <- c(st, "evidence from non-randomized studies assessed with ROBINS-I also started at high certainty")
  else if (D$nrs) st <- c(st, "evidence from observational studies started at low certainty")
  s <- sprintf("The certainty of the evidence for each outcome was rated with the GRADE approach. %s, and was rated down for risk of bias, inconsistency, indirectness, imprecision or publication bias, to moderate, low or very low.", wr_cap(wr_list(st)))
  if (D$nrs) s <- paste(s, "Evidence from observational studies could be rated up for a large effect, a dose-response gradient, or when all plausible confounding would have reduced the effect.")
  list(ok = TRUE, html = wr_par(wr_esc(s)))
}
wr_b_grade_m2 <- function(F) {
  if (!length(Filter(function(o) isTRUE(o$rated), F$grade %||% list()))) return(list(ok = FALSE, why = "Rate at least one outcome in GRADE first.", html = wr_par(wr_ph("certainty of the evidence"))))
  wr_b_grade_m(F)
}
wr_b_effect2 <- function(F) {
  r <- wr_b_effect(F); if (!isTRUE(r$ok)) return(r)
  pk <- wr_primary(F$outline); P <- if (!is.na(pk)) F$pools[[pk]] else NULL
  if (!is.null(P) && P$sm %in% c("RR", "OR") && !is.null(wr_abs(F, pk, P))) {
    ab <- wr_iv(F, pk)
    r$html <- sub("</p>$", wr_esc(sprintf(" For %s, the relative effect was also expressed as an absolute difference per 1,000 patients, using the median risk of the %s groups as the baseline.</p>", wr_lc1(wr_oc_name(F, pk)), ab$c)), r$html)
    r$html <- sub("&lt;/p&gt;$", "</p>", r$html)
  }
  r
}
wr_b_synth2 <- function(F) {
  r <- wr_b_synth(F); if (!isTRUE(r$ok)) return(r)
  h <- r$html
  # why random effects: said once, at the start
  if (startsWith(h, "<p>A random-effects model was used")) h <- sub("<p>A random-effects", "<p>Because clinical and methodological differences between the studies were expected, a random-effects", h, fixed = TRUE)
  h <- sub("Heterogeneity was assessed with Cochran's Q test, τ² and the I² statistic, described as low (below 25%), moderate (25 to 49%), substantial (50 to 74%) or considerable (75% or more).",
           "Heterogeneity was quantified with τ² and the I² statistic and interpreted following the Cochrane Handbook (0–40% might not be important, 30–60% moderate, 50–90% substantial, 75–100% considerable), together with the 95% prediction interval when one was calculated.", h, fixed = TRUE)
  h <- sub(" Results with a two-sided p value below 0.05 are described as statistically significant.", "", h, fixed = TRUE)
  h <- sub("All analyses used R version", "We interpreted the results by the size and precision of the effects rather than by statistical significance alone. Analyses were done in R (version", h, fixed = TRUE)
  h <- sub(" with the meta package \\(version ([^)]+)\\)\\.", ") with the meta package (version \\1).", h)
  r$html <- h; r
}

# ---------------------------------------------------------------------------------------------- Results
wr_b_select2 <- function(F) {
  c <- F$cn
  if (!c$identified) return(list(ok = FALSE, why = "Import your searches in Screening first.", html = wr_par("Study selection: ", wr_ph("import your searches in Screening"))))
  N <- function(x) if (x <= 10) wr_num_word(x) else wr_n(x)
  fig <- if (!is.null(F$figno$prisma)) sprintf(" (Figure %d)", F$figno$prisma) else ""
  inc <- c$ft[["include"]]; fex <- c$ft[["exclude"]]
  s1 <- if (c$removed > 0) sprintf("The searches identified %s records, of which %s remained after removal of duplicates.", wr_n(c$identified), wr_n(c$screened)) else sprintf("The searches identified %s records, with no duplicates.", wr_n(c$identified))
  s2 <- if (c$not_retrieved > 0) sprintf("After screening of titles and abstracts, %s %s sought in full text; %s could not be retrieved and %s %s assessed for eligibility.", N(c$to_full_text), if (c$to_full_text == 1) "report was" else "reports were", N(c$not_retrieved), N(c$read), if (c$read == 1) "was" else "were")
        else sprintf("After screening of titles and abstracts, %s full-text %s assessed for eligibility.", N(c$read), if (c$read == 1) "report was" else "reports were")
  s3 <- sprintf("%s%s %s the eligibility criteria and %s included in the review%s%s.", if (inc > 10) "In total, " else "", if (inc > 10) N(inc) else wr_cap(N(inc)), if (inc == 1) "study met" else "studies met", if (inc == 1) "was" else "were",
    if (c$ma_n != inc) sprintf(", %s of which contributed to the meta-analysis", N(c$ma_n)) else "", fig)
  rs <- c$ft_reasons; rs <- rs[rs > 0]; sup <- wr_supp_ref(F, "excluded")
  s4 <- if (fex > 0) { if (nzchar(sup)) sprintf("The reasons for excluding the other full-text reports are listed in %s.", sup) else sprintf("Full-text reports were excluded because of %s.", wr_list(vapply(seq_along(rs), function(i) sprintf("%s (n = %d)", tolower(names(rs)[i]), rs[[i]]), ""))) } else ""
  open <- c$ta[["pending"]] + c$ta[["conflict"]] + c$ft[["pending"]] + c$ft[["conflict"]]
  html <- wr_par(wr_esc(paste(c(s1, s2, s3, s4)[nzchar(c(s1, s2, s3, s4))], collapse = " ")))
  if (open > 0) html <- paste0(html, wr_par(wr_ph(sprintf("%d screening decisions are still open in Screening; these numbers will change", open))))
  list(ok = TRUE, html = html)
}
wr_b_chars2 <- function(F) {
  c <- F$cn; pk <- wr_primary(F$outline); P <- if (!is.na(pk)) F$pools[[pk]] else F$pool
  if (!c$ma_n) return(list(ok = FALSE, why = "Include studies in Screening first.", html = wr_par(wr_ph("study characteristics"))))
  N <- function(x) if (x <= 10) wr_num_word(x) else wr_n(x)
  D <- wr_designs(F); rb <- F$rb %||% list()
  nr <- sum(vapply(rb, function(x) identical(x$tool, "rob2"), TRUE)); nn <- sum(vapply(rb, function(x) x$tool %in% c("robins2", "nos"), TRUE))
  des <- if (nr + nn == c$ma_n && nr > 0 && nn > 0) sprintf(", %s %s and %s %s,", N(nr), if (nr == 1) "randomized trial" else "randomized trials", N(nn), if (nn == 1) "non-randomized study" else "non-randomized studies")
         else if (nr == c$ma_n) if (c$ma_n == 1) ", a randomized trial," else ", all randomized trials," else if (nn == c$ma_n) if (c$ma_n == 1) ", a non-randomized study," else ", all non-randomized studies," else ""
  yr <- suppressWarnings(as.integer(F$years %||% integer())); yr <- yr[is.finite(yr)]
  when <- if (length(yr) >= 2 && min(yr) != max(yr)) sprintf(" were published between %d and %d", min(yr), max(yr)) else if (length(yr)) sprintf(" were published in %d", yr[1]) else ""
  n <- if (!is.null(P) && is.finite(P$n) && P$n > 0) sprintf("%s enrolled %s patients", if (nzchar(when)) " and" else "", wr_n(P$n)) else ""
  tb <- if (!is.null(F$tabno$t1)) sprintf(" (Table %d)", F$tabno$t1) else ""
  s <- if (nzchar(when) || nzchar(n)) sprintf("The %s %s in the meta-analysis%s%s%s%s.", N(c$ma_n), if (c$ma_n == 1) "study" else "studies", des, when, n, tb)
       else sprintf("%s %s contributed to the meta-analysis%s.", wr_cap(N(c$ma_n)), if (c$ma_n == 1) "study" else "studies", tb)
  if (!is.null(F$tabno$t2)) s <- paste0(s, sprintf(" Baseline patient characteristics are in Table %d.", F$tabno$t2))
  list(ok = TRUE, html = wr_par(wr_esc(s), " ", wr_ph("What stands out across the studies: centers, techniques, follow-up.")))
}
wr_b_main <- function(F) {
  pk <- if (!is.null(F$outline)) wr_primary(F$outline) else NA_character_
  if (!is.na(pk) && !is.null(F$pools[[pk]])) return(list(ok = TRUE, html = wr_par(wr_esc(wr_outcome_sentence(F, pk)))))
  list(ok = FALSE, why = "Run the analysis of the primary outcome first.", html = wr_par(wr_ph("primary outcome")))
}
wr_b_sec <- function(F) {
  sk <- wr_secondary(F$outline)
  if (!length(sk)) return(list(ok = FALSE, why = "Mark an outcome as secondary in the Plan.", html = wr_par(wr_ph("secondary outcomes"))))
  list(ok = TRUE, html = paste(vapply(sk, function(k) wr_outcome_par(F, k), ""), collapse = ""))
}
wr_b_grade_r <- function(F) {
  G <- Filter(function(o) isTRUE(o$rated), F$grade %||% list())
  if (!length(G)) return(list(ok = FALSE, why = "Rate the outcomes in GRADE first.", html = wr_par(wr_ph("certainty of the evidence"))))
  s <- vapply(G, function(o) { dn <- o$down %||% character()
    sprintf("The certainty of the evidence for %s was %s%s.", wr_lc1(o$name), tolower(o$cert), if (length(dn) && tolower(o$cert) != "high") sprintf(", rated down for %s", wr_list(dn)) else "") }, "")
  list(ok = TRUE, html = wr_par(wr_esc(paste(s, collapse = " ")), if (!is.null(F$tabno$sof)) sprintf(" The Summary of findings is in Table %d.", F$tabno$sof) else ""))
}

# ---------------------------------------------------------------------------------------------- Discussion and conclusion
# the main finding as a GRADE informative statement, built only from what the project knows
wr_finding <- function(F, k) {
  P <- F$pools[[k]]; if (is.null(P) || P$sm %in% c("PLOGIT", "PFT", "PAS", "PRAW", "PLN")) return(NULL)
  nul <- wr_null(P$sm); clear <- (P$lo - nul) * (P$hi - nul) > 0
  dir <- if (!clear) "none" else if (P$est < nul) "down" else "up"; ab <- wr_iv(F, k); g <- wr_grade_of(F, k); nm <- wr_lc1(wr_oc_name(F, k))
  if (!is.null(g)) return(list(txt = wr_grade_verb(g$cert, dir, nm, ab$i, ab$c), cert = tolower(g$cert), dir = dir))
  D <- wr_designs(F)
  txt <- if (dir == "none") sprintf("there was no clear difference in %s between %s and %s", nm, ab$i, ab$c)
         else if (D$nrs || !D$rct) sprintf("%s was associated with a %s %s%s than %s", ab$i, if (dir == "down") "lower" else "higher", if (wr_ratio(P$sm)) "risk of " else "", nm, ab$c)
         else sprintf("%s %s %s%s compared with %s", ab$i, if (dir == "down") "reduced" else "increased", if (wr_ratio(P$sm)) "the risk of " else "", nm, ab$c)
  list(txt = txt, cert = "", dir = dir)
}
wr_b_dmain <- function(F) {
  pk <- wr_primary(F$outline); msg <- trimws(F$outline$msg %||% ""); c <- F$cn
  f1 <- if (!is.na(pk)) wr_finding(F, pk) else NULL
  if (is.null(f1) && !nzchar(msg)) return(list(ok = FALSE, why = "Run the analysis of the primary outcome, or write the main message in the Plan.", html = wr_par(wr_ph("principal findings"))))
  N <- function(x) if (x <= 10) wr_num_word(x) else wr_n(x); pop <- wr_pop(F)
  s <- ""
  if (!is.null(f1)) {
    base <- if (c$ma_n != c$ft[["include"]]) sprintf("In this systematic review and meta-analysis of %s studies, %s of which were pooled", N(c$ft[["include"]]), N(c$ma_n)) else sprintf("In this systematic review and meta-analysis of %s studies", N(c$ma_n))
    ce <- function(z) if (nzchar(z$cert) && z$cert != "very low") sprintf(" (%s-certainty evidence)", z$cert) else ""
    s <- sprintf("%s, %s%s%s.", base, f1$txt, if (nzchar(pop)) paste0(" in ", pop) else "", ce(f1))
    for (k in wr_secondary(F$outline)) { f2 <- wr_finding(F, k); if (!is.null(f2)) s <- paste0(s, " ", wr_cap(f2$txt), ce(f2), ".") }
  }
  list(ok = TRUE, html = wr_par(wr_esc(s), if (nzchar(msg)) paste0(" ", wr_esc(sub("([^.])$", "\\1.", msg))) else paste0(" ", wr_ph("Your main message from the Plan, in one sentence."))))
}
wr_b_dlim2 <- function(F) {
  c <- F$cn; pk <- wr_primary(F$outline); P <- if (!is.na(pk)) F$pools[[pk]] else F$pool; D <- wr_designs(F); parts <- character()
  nmp <- if (!is.na(pk)) wr_lc1(wr_oc_name(F, pk)) else "the primary outcome"
  if (D$nrs) parts <- c(parts, "most studies were non-randomized, so residual confounding cannot be excluded")
  rbn <- length(wr_rob_done(F)); if (c$ma_n > 0 && rbn < c$ma_n) parts <- c(parts, if (rbn == 0) "the risk of bias of the included studies was not assessed, which limits the judgment of how far the results can be trusted" else sprintf("the risk of bias was assessed for only %s of %s studies", wr_num_word(rbn), wr_num_word(c$ma_n)))
  if (!is.null(P) && is.finite(P$i2) && P$i2 >= 60) parts <- c(parts, sprintf("heterogeneity in %s was %s (I² = %s%%), so a single pooled estimate may not apply to every setting", nmp, wr_het_word(P$i2), wr_f(P$i2, 0)))
  if (!is.null(P) && P$k < 10) parts <- c(parts, sprintf("only %s studies contributed to %s, which precluded a formal assessment of small-study effects", wr_num_word(P$k), nmp))
  few <- Filter(function(k) { Q <- F$pools[[k]]; !is.null(Q) && Q$k <= 2 }, wr_secondary(F$outline))
  if (length(few)) parts <- c(parts, sprintf("the results for %s rested on two studies or fewer and are imprecise", wr_list(vapply(few, function(k) wr_lc1(wr_oc_name(F, k)), ""))))
  ord <- c("First", "Second", "Third", "Fourth", "Fifth")
  lim <- if (length(parts)) paste0("Our findings should be interpreted in light of some limitations. ", paste(vapply(seq_along(parts), function(i) sprintf("%s, %s.", ord[min(i, 5)], parts[i]), ""), collapse = " ")) else ""
  list(ok = TRUE, html = paste0(wr_par("This review has several strengths. ", wr_ph("For example: a registered protocol, a comprehensive search, and the GRADE assessment of each outcome.")),
    wr_par(wr_esc(lim), if (nzchar(lim)) " " else "", wr_ph(if (nzchar(lim)) "Other limitations of the evidence." else "The limitations of the evidence: risk of bias, inconsistency, imprecision, the number of studies."))))
}
wr_b_dlimr <- function(F) {
  parts <- character()
  if (F$n_rev < 2) parts <- c(parts, "screening and data extraction were performed by a single reviewer, which may have introduced errors in study selection and data collection")
  ns <- nrow(F$sources); if (ns > 0 && ns <= 2) parts <- c(parts, sprintf("only %s %s searched (%s), so relevant studies may have been missed", wr_num_word(ns), if (ns == 1) "database was" else "databases were", wr_list(vapply(F$sources$name, wr_esc, ""))))
  if (!length(parts)) return(list(ok = FALSE, why = "Write this paragraph yourself.", html = wr_par(wr_ph("limitations of the review process"))))
  list(ok = TRUE, html = wr_par(wr_esc(sprintf("The review process also had limitations: %s.", wr_list(parts))), " ", wr_ph("Other limitations, for example the languages or the gray literature not searched.")))
}
wr_b_cmain <- function(F) {
  pk <- wr_primary(F$outline); msg <- trimws(F$outline$msg %||% ""); f1 <- if (!is.na(pk)) wr_finding(F, pk) else NULL
  if (is.null(f1) && !nzchar(msg)) return(list(ok = FALSE, why = "Run the analysis of the primary outcome, or write the main message in the Plan.", html = wr_par(wr_ph("conclusion"))))
  pop <- wr_pop(F); s <- ""
  if (!is.null(f1)) { s <- sprintf("%s%s", if (nzchar(pop)) paste0("In ", pop, ", ") else "", f1$txt)
    s <- paste0(wr_cap(s), if (f1$cert == "low") ", but the certainty of the evidence is low." else if (f1$cert %in% c("high", "moderate")) sprintf(" (%s-certainty evidence).", f1$cert) else ".") }
  else s <- sub("([^.])$", "\\1.", msg)
  more <- if (is.null(f1) || !(f1$cert %in% c("low", "very low", ""))) "" else if (f1$dir == "none" || f1$cert == "very low") " Adequately powered randomized trials are needed to answer this question." else " Adequately powered randomized trials are needed to confirm this finding."
  list(ok = TRUE, html = wr_par(wr_esc(s), " ", wr_ph("Implication for practice."), wr_esc(more)))
}

# ---------------------------------------------------------------------------------------------- put the new drafts in place
for (z in list(c("m_design", "wr_b_design"), c("m_elig", "wr_b_elig"), c("m_search", "wr_b_search2"), c("m_screen", "wr_b_screen2"), c("m_extract", "wr_b_extract"),
               c("m_rob", "wr_b_rob2"), c("m_stats", "wr_b_synth2"), c("r_select", "wr_b_select2"), c("r_chars", "wr_b_chars2"), c("r_main", "wr_b_main")))
  wr_override(z[1], get(z[2]))
WR_BLOCKS_STORY <- lapply(WR_BLOCKS_STORY, function(b) {
  f <- switch(b$id, i_obj = wr_b_obj, m_grade = wr_b_grade_m2, m_effect = wr_b_effect2, r_sec = wr_b_sec, r_grade = wr_b_grade_r, d_main = wr_b_dmain,
              d_lim = wr_b_dlim2, d_limr = wr_b_dlimr, c_main = wr_b_cmain, NULL)
  if (is.null(f)) b else modifyList(b, list(fun = f)) })
