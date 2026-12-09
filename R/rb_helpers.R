# Risk-of-bias appraisal while reading: RoB 2 (parallel-group trials), ROBINS-I V2 and Newcastle-Ottawa.
# Questions, response options and decision rules follow the official documents (RoB 2 template and guidance of 22 Aug 2019;
# ROBINS-I V2 cribsheet of 20 Nov 2025). Every default judgement can be overridden by the reviewer with a justification.

RB_LAB <- c(Y = "Yes", PY = "Probably yes", PN = "Probably no", N = "No", NI = "No information", WN = "Weak no", SN = "Strong no",
            SY = "Strong yes", WY = "Weak yes", "NA" = "Not applicable")
RB_SCALE <- list(
  YN  = c("Y", "PY", "PN", "N", "NI"),
  YN4 = c("Y", "PY", "PN", "N"),
  YNA = c("Y", "PY", "PN", "N", "NI", "NA"),
  YW  = c("Y", "PY", "WN", "SN", "NI"),
  SYW = c("SY", "WY", "PN", "N", "NI"))
RB_LEVELS <- list(rob2 = c("Low", "Some concerns", "High"), robins = c("Low*", "Moderate", "Serious", "Critical"))
RB_LEVEL_LAB <- c("Low*" = "Low, except for uncontrolled confounding")
RB_CLASS <- c(Low = "lo", "Low*" = "lo", "Some concerns" = "sc", Moderate = "sc", High = "hi", Serious = "hi", Critical = "cr")
rb_cls <- function(l) if (is.null(l) || length(l) != 1 || is.na(l) || !(l %in% names(RB_CLASS))) "na" else unname(RB_CLASS[l])
RB_DIR <- c("NA", "Favors experimental", "Favors comparator", "Towards null", "Away from null", "Unpredictable")
rb_lab <- function(x) { x <- as.character(x); ifelse(x %in% names(RB_LEVEL_LAB), RB_LEVEL_LAB[x], ifelse(x %in% names(RB_LAB), RB_LAB[x], x)) }

rb_q <- function(id, text, scale = "YN", when = NULL, cue = NULL) list(id = id, text = text, scale = scale, when = when, cue = cue)
# `skip` helper: returns a reason when a question does not need an answer, NULL when it does
rb_skip_unless <- function(a, q, ok, nm = q) { v <- a[q]; if (is.na(v) || !nzchar(v) || v %in% ok) NULL else sprintf("%s was %s", nm, tolower(rb_lab(v))) }
rb_in <- function(v, ...) !is.na(v) && v %in% c(...)

# ---------------------------------------------------------------- RoB 2
rb_rob2_domains <- function(variant = "assign") {
  aw <- function(a) { v <- a[c("2.1", "2.2")]; any(!is.na(v) & v %in% c("Y", "PY", "NI")) }
  d1 <- list(id = "D1", short = "D1", title = "Randomization process", name = "Risk of bias arising from the randomization process", qs = list(
    rb_q("1.1", "Was the allocation sequence random?"),
    rb_q("1.2", "Was the allocation sequence concealed until participants were enrolled and assigned to interventions?"),
    rb_q("1.3", "Did baseline differences between intervention groups suggest a problem with the randomization process?")),
    judge = function(a) {
      r <- function(...) rb_need(a, c("1.1", "1.2", "1.3")); if (!is.null(m <- r())) return(m)
      if (a["1.2"] %in% c("N", "PN")) return(rb_res("High", "Allocation sequence was not concealed."))
      if (a["1.2"] == "NI") return(if (a["1.3"] %in% c("Y", "PY")) rb_res("High", "No information on concealment and baseline imbalance suggests a problem.") else rb_res("Some concerns", "No information on concealment."))
      if (a["1.3"] %in% c("Y", "PY")) return(rb_res("Some concerns", "Concealed, but baseline differences suggest a problem."))
      if (a["1.1"] %in% c("N", "PN")) return(rb_res("Some concerns", "Concealed and no baseline problem, but the sequence was not random."))
      rb_res("Low", "Sequence concealed, no baseline problem, and random or no information on randomness.")
    })
  d2a <- list(id = "D2", short = "D2", title = "Deviations", name = "Risk of bias due to deviations from the intended interventions (effect of assignment to intervention)", qs = list(
    rb_q("2.1", "Were participants aware of their assigned intervention during the trial?"),
    rb_q("2.2", "Were carers and people delivering the interventions aware of participants' assigned intervention during the trial?"),
    rb_q("2.3", "Were there deviations from the intended intervention that arose because of the trial context?", when = function(a) if (aw(a) || is.na(a["2.1"]) || is.na(a["2.2"])) NULL else "participants and personnel were not aware"),
    rb_q("2.4", "Were these deviations likely to have affected the outcome?", when = function(a) rb_skip_unless(a, "2.3", c("Y", "PY"), "2.3")),
    rb_q("2.5", "Were these deviations from intended intervention balanced between groups?", when = function(a) if (is.na(a["2.4"]) || a["2.4"] %in% c("Y", "PY", "NI")) rb_skip_unless(a, "2.3", c("Y", "PY"), "2.3") else sprintf("2.4 was %s", tolower(rb_lab(a["2.4"])))),
    rb_q("2.6", "Was an appropriate analysis used to estimate the effect of assignment to intervention?"),
    rb_q("2.7", "Was there potential for a substantial impact (on the result) of the failure to analyze participants in the group to which they were randomized?", when = function(a) rb_skip_unless(a, "2.6", c("N", "PN", "NI"), "2.6"))),
    judge = function(a) {
      if (!is.null(m <- rb_need(a, c("2.1", "2.2", "2.6")))) return(m)
      p1 <- if (!aw(a)) rb_res("Low", "Nobody was aware of the assigned intervention.") else {
        if (!is.null(m <- rb_need(a, "2.3"))) return(m)
        if (a["2.3"] %in% c("N", "PN")) rb_res("Low", "Aware, but no deviations arose from the trial context.")
        else if (a["2.3"] == "NI") rb_res("Some concerns", "No information on deviations from the trial context.")
        else { if (!is.null(m <- rb_need(a, "2.4"))) return(m)
          if (a["2.4"] %in% c("N", "PN")) rb_res("Some concerns", "Deviations arose, but were not likely to affect the outcome.")
          else { if (!is.null(m <- rb_need(a, "2.5"))) return(m)
            if (a["2.5"] %in% c("Y", "PY")) rb_res("Some concerns", "Deviations likely affected the outcome but were balanced between groups.")
            else rb_res("High", "Deviations likely affected the outcome and were not balanced between groups.") } } }
      p2 <- if (a["2.6"] %in% c("Y", "PY")) rb_res("Low", "An appropriate analysis was used.") else {
        if (!is.null(m <- rb_need(a, "2.7"))) return(m)
        if (a["2.7"] %in% c("N", "PN")) rb_res("Some concerns", "Analysis not appropriate, but the impact was probably not substantial.") else rb_res("High", "Analysis not appropriate and the impact could be substantial.") }
      rb_worst(list(p1, p2), RB_LEVELS$rob2)
    })
  d2b <- list(id = "D2", short = "D2", title = "Deviations", name = "Risk of bias due to deviations from the intended interventions (effect of adhering to intervention)", qs = list(
    rb_q("2.1", "Were participants aware of their assigned intervention during the trial?"),
    rb_q("2.2", "Were carers and people delivering the interventions aware of participants' assigned intervention during the trial?"),
    rb_q("2.3", "Were important non-protocol interventions balanced across intervention groups?", "YNA", when = function(a) if (aw(a) || is.na(a["2.1"]) || is.na(a["2.2"])) NULL else "participants and personnel were not aware"),
    rb_q("2.4", "Were there failures in implementing the intervention that could have affected the outcome?", "YNA"),
    rb_q("2.5", "Was there non-adherence to the assigned intervention regimen that could have affected participants' outcomes?", "YNA"),
    rb_q("2.6", "Was an appropriate analysis used to estimate the effect of adhering to the intervention?", "YNA",
         when = function(a) { bad <- rb_in(a["2.4"], "Y", "PY", "NI") || rb_in(a["2.5"], "Y", "PY", "NI") || (aw(a) && !rb_in(a["2.3"], "Y", "PY", "NA")); if (bad || any(is.na(a[c("2.3", "2.4", "2.5")]))) NULL else "no problems were found in 2.3 to 2.5" })),
    judge = function(a) {
      if (!is.null(m <- rb_need(a, c("2.1", "2.2", "2.4", "2.5")))) return(m)
      if (aw(a) && !is.null(m <- rb_need(a, "2.3"))) return(m)
      ok3 <- !aw(a) || rb_in(a["2.3"], "Y", "PY", "NA"); ok4 <- rb_in(a["2.4"], "PN", "N", "NA"); ok5 <- rb_in(a["2.5"], "PN", "N", "NA")
      if (ok3 && ok4 && ok5) return(rb_res("Low", "No important non-protocol, implementation or adherence problems."))
      if (!is.null(m <- rb_need(a, "2.6"))) return(m)
      if (a["2.6"] %in% c("Y", "PY")) rb_res("Some concerns", "There were problems, but an appropriate analysis of the effect of adhering was used.")
      else rb_res("High", "There were problems and the analysis was not appropriate for the effect of adhering.")
    })
  d3 <- list(id = "D3", short = "D3", title = "Missing data", name = "Missing outcome data", qs = list(
    rb_q("3.1", "Were data for this outcome available for all, or nearly all, participants randomized?"),
    rb_q("3.2", "Is there evidence that the result was not biased by missing outcome data?", "YN4", when = function(a) rb_skip_unless(a, "3.1", c("N", "PN", "NI"), "3.1")),
    rb_q("3.3", "Could missingness in the outcome depend on its true value?", when = function(a) if (is.na(a["3.1"]) || a["3.1"] %in% c("Y", "PY")) rb_skip_unless(a, "3.1", c("N", "PN", "NI"), "3.1") else rb_skip_unless(a, "3.2", c("N", "PN"), "3.2")),
    rb_q("3.4", "Is it likely that missingness in the outcome depended on its true value?", when = function(a) rb_skip_unless(a, "3.3", c("Y", "PY", "NI"), "3.3"))),
    judge = function(a) {
      if (!is.null(m <- rb_need(a, "3.1"))) return(m)
      if (a["3.1"] %in% c("Y", "PY")) return(rb_res("Low", "Data available for all or nearly all participants."))
      if (!is.null(m <- rb_need(a, "3.2"))) return(m)
      if (a["3.2"] %in% c("Y", "PY")) return(rb_res("Low", "Evidence that the result was not biased by missing data."))
      if (!is.null(m <- rb_need(a, "3.3"))) return(m)
      if (a["3.3"] %in% c("N", "PN")) return(rb_res("Low", "Missingness could not depend on the true value."))
      if (!is.null(m <- rb_need(a, "3.4"))) return(m)
      if (a["3.4"] %in% c("N", "PN")) rb_res("Some concerns", "Missingness could depend on the true value, but this is not likely.") else rb_res("High", "Missingness likely depended on the true value.")
    })
  d4 <- list(id = "D4", short = "D4", title = "Measurement", name = "Risk of bias in measurement of the outcome", qs = list(
    rb_q("4.1", "Was the method of measuring the outcome inappropriate?"),
    rb_q("4.2", "Could measurement or ascertainment of the outcome have differed between intervention groups?"),
    rb_q("4.3", "Were outcome assessors aware of the intervention received by study participants?", when = function(a) if (rb_in(a["4.1"], "Y", "PY") || rb_in(a["4.2"], "Y", "PY")) sprintf("%s", if (rb_in(a["4.1"], "Y", "PY")) "4.1 was yes" else "4.2 was yes") else NULL),
    rb_q("4.4", "Could assessment of the outcome have been influenced by knowledge of intervention received?", when = function(a) rb_skip_unless(a, "4.3", c("Y", "PY", "NI"), "4.3")),
    rb_q("4.5", "Is it likely that assessment of the outcome was influenced by knowledge of intervention received?", when = function(a) rb_skip_unless(a, "4.4", c("Y", "PY", "NI"), "4.4"))),
    judge = function(a) {
      if (!is.null(m <- rb_need(a, c("4.1", "4.2")))) return(m)
      if (a["4.1"] %in% c("Y", "PY")) return(rb_res("High", "The method of measuring the outcome was inappropriate."))
      if (a["4.2"] %in% c("Y", "PY")) return(rb_res("High", "Measurement could have differed between groups."))
      floor_sc <- a["4.2"] == "NI"
      if (!is.null(m <- rb_need(a, "4.3"))) return(m)
      res <- if (a["4.3"] %in% c("N", "PN")) rb_res("Low", "Outcome assessors were unaware of the intervention.") else {
        if (!is.null(m <- rb_need(a, "4.4"))) return(m)
        if (a["4.4"] %in% c("N", "PN")) rb_res("Low", "Assessors were aware, but assessment could not be influenced.") else {
          if (!is.null(m <- rb_need(a, "4.5"))) return(m)
          if (a["4.5"] %in% c("N", "PN")) rb_res("Some concerns", "Assessment could have been influenced, but this is unlikely.") else rb_res("High", "Assessment was likely influenced by knowledge of the intervention.") } }
      if (floor_sc && res$level == "Low") rb_res("Some concerns", "No information on whether measurement differed between groups.") else res
    })
  d5 <- list(id = "D5", short = "D5", title = "Reported result", name = "Risk of bias in selection of the reported result", qs = list(
    rb_q("5.1", "Were the data that produced this result analyzed in accordance with a pre-specified analysis plan that was finalized before unblinded outcome data were available for analysis?"),
    rb_q("5.2", "Is the numerical result being assessed likely to have been selected, on the basis of the results, from multiple eligible outcome measurements (e.g. scales, definitions, time points) within the outcome domain?"),
    rb_q("5.3", "Is the numerical result being assessed likely to have been selected, on the basis of the results, from multiple eligible analyses of the data?")),
    judge = function(a) {
      if (!is.null(m <- rb_need(a, c("5.1", "5.2", "5.3")))) return(m)
      if (rb_in(a["5.2"], "Y", "PY") || rb_in(a["5.3"], "Y", "PY")) return(rb_res("High", "The result was likely selected from multiple outcome measurements or analyses."))
      if (a["5.1"] %in% c("Y", "PY") && a["5.2"] %in% c("N", "PN") && a["5.3"] %in% c("N", "PN")) rb_res("Low", "Pre-specified plan followed and no sign of selection.")
      else rb_res("Some concerns", "No pre-specified plan, or no information about selection of the result.")
    })
  list(d1, if (variant == "adhere") d2b else d2a, d3, d4, d5)
}

# ---------------------------------------------------------------- ROBINS-I V2
rb_robins_domains <- function(variant = "A") {
  d1a <- list(id = "D1", short = "D1", title = "Confounding", name = "Bias due to confounding (Variant A: intention-to-treat effect)", qs = list(
    rb_q("1.1", "Did the authors control for all the important confounding factors for which this was necessary?", "YW"),
    rb_q("1.2", "Were confounding factors that were controlled for (and for which control was necessary) measured validly and reliably by the variables available in this study?", "YW", when = function(a) rb_skip_unless(a, "1.1", c("Y", "PY", "WN"), "1.1")),
    rb_q("1.3", "Did the authors control for any post-intervention variables that could have been affected by the intervention?", "YN", when = function(a) rb_skip_unless(a, "1.1", c("Y", "PY", "WN"), "1.1")),
    rb_q("1.4", "Did the use of negative controls, quantitative bias analysis, or other considerations, suggest serious uncontrolled confounding?", "YN4")),
    judge = function(a) {
      if (!is.null(m <- rb_need(a, "1.1"))) return(m)
      s14 <- function(good, bad) { if (!is.null(m <- rb_need(a, "1.4"))) return(m); if (a["1.4"] %in% c("Y", "PY")) bad else good }
      if (a["1.1"] %in% c("SN", "NI")) return(s14(rb_res("Serious", "Important confounding factors were not controlled for."), rb_res("Critical", "Not controlled, and other evidence suggests serious uncontrolled confounding.")))
      if (!is.null(m <- rb_need(a, c("1.2", "1.3")))) return(m)
      if (a["1.3"] %in% c("Y", "PY")) {
        if (!is.null(m <- rb_need(a, "1.4"))) return(m)
        if (a["1.4"] %in% c("Y", "PY")) return(rb_res("Critical", "Post-intervention variables were controlled for and other evidence suggests serious uncontrolled confounding."))
        return(if (a["1.2"] %in% c("Y", "PY")) rb_res("Serious", "Controlling for post-intervention variables can introduce bias.") else rb_res("Critical", "Controlled for post-intervention variables and measurement of confounders was not valid."))
      }
      if (a["1.2"] %in% c("SN", "NI")) return(rb_res("Serious", "Confounders were not measured validly and reliably."))
      if (a["1.1"] %in% c("Y", "PY") && a["1.2"] %in% c("Y", "PY")) return(s14(rb_res("Low*", "Important factors controlled and measured validly; some uncontrolled confounding is always possible in a non-randomized study."), rb_res("Serious", "Other evidence suggests serious uncontrolled confounding.")))
      s14(rb_res("Moderate", "Most important factors were controlled, or measurement was only partly valid."), rb_res("Serious", "Other evidence suggests serious uncontrolled confounding."))
    })
  d1b <- list(id = "D1", short = "D1", title = "Confounding", name = "Bias due to confounding (Variant B: per-protocol effect)", qs = list(
    rb_q("1.1", "Did the authors use an analysis method that was appropriate to control for time-varying as well as baseline confounding?", "YN"),
    rb_q("1.2", "Did the authors control for all the important baseline and time-varying confounding factors for which this was necessary?", "YW", when = function(a) rb_skip_unless(a, "1.1", c("Y", "PY"), "1.1")),
    rb_q("1.3", "Were confounding factors that were controlled for (and for which control was necessary) measured validly and reliably by the variables available in this study?", "YW", when = function(a) if (is.na(a["1.2"]) || a["1.2"] %in% c("Y", "PY", "WN")) rb_skip_unless(a, "1.1", c("Y", "PY"), "1.1") else sprintf("1.2 was %s", tolower(rb_lab(a["1.2"])))),
    rb_q("1.4", "Did the authors control for time-varying factors or other variables measured after the start of intervention?", "YN", when = function(a) rb_skip_unless(a, "1.1", c("N", "PN", "NI"), "1.1")),
    rb_q("1.5", "Did the use of negative controls, or other considerations, suggest serious uncontrolled confounding?", "YN4")),
    judge = function(a) {
      if (!is.null(m <- rb_need(a, "1.1"))) return(m)
      s15 <- function(good, bad) { if (!is.null(m <- rb_need(a, "1.5"))) return(m); if (a["1.5"] %in% c("Y", "PY")) bad else good }
      if (a["1.1"] %in% c("N", "PN", "NI")) {
        if (!is.null(m <- rb_need(a, "1.4"))) return(m)
        if (a["1.4"] %in% c("Y", "PY")) return(rb_res("Critical", "Inappropriate method and variables measured after the start were controlled for."))
        return(s15(rb_res("Serious", "The analysis method was not appropriate for time-varying confounding."), rb_res("Critical", "Inappropriate method and other evidence of serious uncontrolled confounding.")))
      }
      if (!is.null(m <- rb_need(a, "1.2"))) return(m)
      if (a["1.2"] %in% c("SN", "NI")) return(s15(rb_res("Serious", "Important confounding factors were not controlled for."), rb_res("Critical", "Not controlled, and other evidence suggests serious uncontrolled confounding.")))
      if (!is.null(m <- rb_need(a, "1.3"))) return(m)
      if (a["1.3"] %in% c("SN", "NI")) return(rb_res("Serious", "Confounders were not measured validly and reliably."))
      if (a["1.2"] %in% c("Y", "PY") && a["1.3"] %in% c("Y", "PY")) return(s15(rb_res("Low*", "Controlled and measured validly; some uncontrolled confounding is always possible in a non-randomized study."), rb_res("Serious", "Other evidence suggests serious uncontrolled confounding.")))
      s15(rb_res("Moderate", "Most important factors were controlled, or measurement was only partly valid."), rb_res("Serious", "Other evidence suggests serious uncontrolled confounding."))
    })
  d2 <- list(id = "D2", short = "D2", title = "Classification", name = "Bias in classification of interventions", qs = list(
    rb_q("2.1", "Were the intervention strategies distinguishable at the time when follow-up would have started in the target trial?"),
    rb_q("2.2", "Did all or nearly all outcome events occur after the intervention and comparator strategies could be distinguished?", "YNA", when = function(a) rb_skip_unless(a, "2.1", c("N", "PN", "NI"), "2.1")),
    rb_q("2.3", "Did the analysis avoid problems arising from intervention strategies that are not distinguishable at the start of follow-up?", "SYW", when = function(a) if (is.na(a["2.2"]) || a["2.2"] %in% c("N", "PN", "NI")) rb_skip_unless(a, "2.1", c("N", "PN", "NI"), "2.1") else sprintf("2.2 was %s", tolower(rb_lab(a["2.2"])))),
    rb_q("2.4", "Was classification of intervention status influenced by knowledge of the outcome or risk of the outcome?", "SYW"),
    rb_q("2.5", "Were there further classification errors likely to substantially affect the result?", "YN", cue = "Further sources of classification error")),
    judge = function(a) {
      if (!is.null(m <- rb_need(a, "2.1"))) return(m)
      start <- "top"
      if (!(a["2.1"] %in% c("Y", "PY"))) {
        if (!is.null(m <- rb_need(a, "2.2"))) return(m)
        if (!(a["2.2"] %in% c("Y", "PY"))) {
          if (!is.null(m <- rb_need(a, "2.3"))) return(m)
          start <- if (a["2.3"] == "SY") "top" else if (a["2.3"] %in% c("WY", "NI")) "mid" else "bottom"
        }
      }
      if (!is.null(m <- rb_need(a, "2.4"))) return(m)
      v <- a["2.4"]
      if (start == "bottom") { if (v %in% c("SY", "WY", "NI")) return(rb_res("Critical", "Strategies were not distinguishable and the classification was influenced by the outcome."))
        row <- "low" }
      else if (start == "mid") row <- if (v %in% c("N", "PN")) "mid" else "low"
      else row <- if (v %in% c("N", "PN")) "top" else if (v %in% c("WY", "NI")) "mid" else "low"
      if (!is.null(m <- rb_need(a, "2.5"))) return(m)
      err <- a["2.5"] %in% c("Y", "PY")
      lv <- c(top = "Low", mid = "Moderate", low = "Serious")[[row]]; lv2 <- c(Low = "Moderate", Moderate = "Serious", Serious = "Critical")[[lv]]
      rb_res(if (err) lv2 else lv, "Combination of the answers to 2.1 to 2.5 following the official flowchart.")
    })
  d3 <- list(id = "D3", short = "D3", title = "Selection", name = "Bias in selection of participants into the study", qs = list(
    rb_q("3.1", "Did follow-up in the analysis begin at the start of the intervention strategies being compared?", "YW"),
    rb_q("3.2", "Were outcome events during a period of follow-up after the start of the interventions excluded from the analysis?", "YN", when = function(a) rb_skip_unless(a, "3.1", c("Y", "PY"), "3.1")),
    rb_q("3.3", "Was selection of participants into the study (or into the analysis) based on participant characteristics observed after the start of intervention?", "YN"),
    rb_q("3.4", "Were the post-intervention variables that influenced selection likely to be associated with intervention?", "YN", when = function(a) rb_skip_unless(a, "3.3", c("Y", "PY"), "3.3")),
    rb_q("3.5", "Were the post-intervention variables that influenced selection likely to be influenced by the outcome or a cause of the outcome?", "YN", when = function(a) rb_skip_unless(a, "3.4", c("Y", "PY"), "3.4")),
    rb_q("3.6", "Is it likely that the analysis corrected for all of the potential selection biases identified above?", "YN", when = function(a) rb_robins3_serious(a, 6)),
    rb_q("3.7", "Did sensitivity analyses demonstrate that the likely impact of the potential selection biases identified above was minimal?", "YN", when = function(a) if (!is.null(r <- rb_robins3_serious(a, 6))) r else rb_skip_unless(a, "3.6", c("N", "PN", "NI"), "3.6")),
    rb_q("3.8", "Were potential selection biases identified above sufficiently severe that the result should not be included in a quantitative synthesis?", "YN", when = function(a) if (!is.null(r <- rb_robins3_serious(a, 6))) r else if (!is.null(r <- rb_skip_unless(a, "3.6", c("N", "PN", "NI"), "3.6"))) r else rb_skip_unless(a, "3.7", c("N", "PN", "NI"), "3.7"))),
    judge = function(a) {
      if (!is.null(m <- rb_need(a, c("3.1", "3.3")))) return(m)
      A <- if (a["3.1"] %in% c("Y", "PY")) { if (!is.null(m <- rb_need(a, "3.2"))) return(m); if (a["3.2"] %in% c("Y", "PY")) "Moderate" else "Low" } else if (a["3.1"] %in% c("WN", "NI")) "Moderate" else "Serious"
      B <- if (a["3.3"] %in% c("N", "PN")) "Low" else if (a["3.3"] == "NI") "Moderate" else {
        if (!is.null(m <- rb_need(a, "3.4"))) return(m)
        if (a["3.4"] %in% c("N", "PN")) "Low" else if (a["3.4"] == "NI") "Moderate" else {
          if (!is.null(m <- rb_need(a, "3.5"))) return(m)
          if (a["3.5"] %in% c("Y", "PY")) "Serious" else "Moderate" } }
      w <- if ("Serious" %in% c(A, B)) "Serious" else if ("Moderate" %in% c(A, B)) "Moderate" else "Low"
      if (w == "Low") return(rb_res("Low*", "Participants were followed from the start and selection did not depend on post-intervention characteristics."))
      if (w == "Moderate") return(rb_res("Moderate", "Some concern about the start of follow-up or selection."))
      if (!is.null(m <- rb_need(a, "3.6"))) return(m)
      if (a["3.6"] %in% c("Y", "PY")) return(rb_res("Moderate", "Serious problem, but the analysis corrected for the selection biases."))
      if (!is.null(m <- rb_need(a, "3.7"))) return(m)
      if (a["3.7"] %in% c("Y", "PY")) return(rb_res("Moderate", "Sensitivity analyses showed minimal impact."))
      if (!is.null(m <- rb_need(a, "3.8"))) return(m)
      if (a["3.8"] %in% c("Y", "PY")) rb_res("Critical", "Selection biases are so severe that the result should not be synthesised.") else rb_res("Serious", "Serious selection bias that was not corrected.")
    })
  d4 <- list(id = "D4", short = "D4", title = "Missing data", name = "Bias due to missing data", qs = list(
    rb_q("4.1", "Were complete data on intervention status available for all, or nearly all, participants?"),
    rb_q("4.2", "Were complete data on the outcome available for all, or nearly all, participants?"),
    rb_q("4.3", "Were complete data on important confounding variables available for all, or nearly all, participants?"),
    rb_q("4.4", "Is the result based on a complete case analysis?", "YN", when = function(a) if (rb_all_yes(a, c("4.1", "4.2", "4.3"))) "4.1 to 4.3 were all yes" else NULL),
    rb_q("4.5", "Was exclusion from the analysis because of missing data (in intervention, confounders or the outcome) likely to be related to the true value of the outcome?", "YN", when = function(a) rb_d4_skip(a, "4.5")),
    rb_q("4.6", "Is the relationship between the outcome and missingness likely to be explained by the variables in the analysis model?", "YW", when = function(a) rb_d4_skip(a, "4.6")),
    rb_q("4.7", "Was the analysis based on imputing missing values?", "YN", when = function(a) rb_d4_skip(a, "4.7")),
    rb_q("4.8", "Is it reasonable to assume that data are missing at random (MAR) or missing completely at random (MCAR)?", "YN", when = function(a) rb_d4_skip(a, "4.8")),
    rb_q("4.9", "Was imputation performed appropriately?", "YW", when = function(a) rb_d4_skip(a, "4.9")),
    rb_q("4.10", "Was an appropriate alternative method used to correct for bias due to missing data?", "YW", when = function(a) rb_d4_skip(a, "4.10")),
    rb_q("4.11", "Is there evidence that the result was not biased by missing data?", "YN", when = function(a) rb_d4_skip(a, "4.11"))),
    judge = function(a) rb_d4_judge(a))
  d5 <- list(id = "D5", short = "D5", title = "Measurement", name = "Bias in measurement of outcomes", qs = list(
    rb_q("5.1", "Could measurement or ascertainment of the outcome have differed between intervention groups?"),
    rb_q("5.2", "Were outcome assessors aware of the intervention received by study participants?", when = function(a) rb_skip_unless(a, "5.1", c("N", "PN", "NI"), "5.1")),
    rb_q("5.3", "Could assessment of the outcome have been influenced by knowledge of the intervention received?", "SYW", when = function(a) if (is.na(a["5.2"]) || a["5.2"] %in% c("Y", "PY", "NI")) rb_skip_unless(a, "5.1", c("N", "PN", "NI"), "5.1") else "5.2 was no")),
    judge = function(a) {
      if (!is.null(m <- rb_need(a, "5.1"))) return(m)
      if (a["5.1"] %in% c("Y", "PY")) return(rb_res("Serious", "Measurement of the outcome could have differed between groups."))
      if (!is.null(m <- rb_need(a, "5.2"))) return(m)
      if (a["5.2"] %in% c("N", "PN")) return(if (a["5.1"] == "NI") rb_res("Moderate", "No information on whether measurement differed.") else rb_res("Low", "Outcome assessors were unaware of the intervention."))
      if (!is.null(m <- rb_need(a, "5.3"))) return(m)
      if (a["5.3"] == "SY") return(rb_res("Serious", "Assessment was likely influenced by knowledge of the intervention."))
      if (a["5.3"] %in% c("N", "PN") && a["5.1"] != "NI") return(rb_res("Low", "Assessors were aware, but assessment could not be influenced."))
      rb_res("Moderate", "Assessment could have been influenced by knowledge of the intervention to some degree.")
    })
  d6 <- list(id = "D6", short = "D6", title = "Reported result", name = "Bias in selection of the reported result", qs = list(
    rb_q("6.1", "Was the result reported in accordance with an available, pre-determined analysis plan?"),
    rb_q("6.2", "Was the result selected from multiple outcome measurements (e.g. scales, definitions, time points) within the outcome domain?", when = function(a) rb_skip_unless(a, "6.1", c("N", "PN", "NI"), "6.1")),
    rb_q("6.3", "Was the result selected from multiple analyses of the data?", when = function(a) rb_skip_unless(a, "6.1", c("N", "PN", "NI"), "6.1")),
    rb_q("6.4", "Was the result selected from multiple subgroups?", when = function(a) rb_skip_unless(a, "6.1", c("N", "PN", "NI"), "6.1"))),
    judge = function(a) {
      if (!is.null(m <- rb_need(a, "6.1"))) return(m)
      if (a["6.1"] %in% c("Y", "PY")) return(rb_res("Low*", "The result was reported according to a pre-determined plan."))
      if (!is.null(m <- rb_need(a, c("6.2", "6.3", "6.4")))) return(m)
      v <- a[c("6.2", "6.3", "6.4")]; ny <- sum(v %in% c("Y", "PY")); nni <- sum(v == "NI")
      if (ny >= 2) rb_res("Critical", "Two or more signs of selection of the result.")
      else if (ny == 1 || nni == 3) rb_res("Serious", "One sign of selection of the result, or no information on any.")
      else if (nni >= 1) rb_res("Moderate", "No sign of selection, but missing information on some.")
      else rb_res("Low*", "No sign of selection of the result.")
    })
  list(if (variant == "B") d1b else d1a, d2, d3, d4, d5, d6)
}
# Domain 3 helper: does the flowchart reach "at least one Serious" (so that 3.6 to 3.8 are needed)?
rb_robins3_serious <- function(a, upto) {
  if (is.na(a["3.1"]) || is.na(a["3.3"])) return("answer 3.1 and 3.3 first")
  A <- if (a["3.1"] %in% c("Y", "PY")) (if (is.na(a["3.2"])) "?" else "ok") else if (a["3.1"] == "SN") "Serious" else "ok"
  B <- if (a["3.3"] %in% c("Y", "PY") && rb_in(a["3.4"], "Y", "PY") && rb_in(a["3.5"], "Y", "PY")) "Serious" else "ok"
  if ("Serious" %in% c(A, B)) NULL else "no serious selection problem was found in 3.1 to 3.5"
}
rb_all_yes <- function(a, ids) all(!is.na(a[ids]) & a[ids] %in% c("Y", "PY"))
rb_d4_skip <- function(a, q) {
  if (rb_all_yes(a, c("4.1", "4.2", "4.3"))) return("4.1 to 4.3 were all yes")
  if (is.na(a["4.4"])) return(NULL)
  cc <- a["4.4"] %in% c("Y", "PY", "NI")
  if (q %in% c("4.5")) return(if (cc) NULL else "4.4 was no")
  if (q %in% c("4.6")) return(if (!cc) "4.4 was no" else if (is.na(a["4.5"]) || a["4.5"] %in% c("Y", "PY", "NI")) NULL else "4.5 was no")
  if (q == "4.7") return(if (cc) "4.4 was yes or no information" else NULL)
  if (q == "4.8") return(if (cc) "4.4 was yes" else if (is.na(a["4.7"]) || a["4.7"] %in% c("Y", "PY")) NULL else "4.7 was no")
  if (q == "4.9") return(if (cc) "4.4 was yes" else if (is.na(a["4.8"]) || a["4.8"] %in% c("Y", "PY")) rb_skip_unless(a, "4.7", c("Y", "PY"), "4.7") else "4.8 was no")
  if (q == "4.10") return(if (cc) "4.4 was yes" else rb_skip_unless(a, "4.7", c("N", "PN", "NI"), "4.7"))
  if (q == "4.11") { r <- rb_d4_judge(a, stop_at_411 = TRUE); return(if (identical(r, "ask")) NULL else "not needed for the path chosen") }
  NULL
}
rb_d4_judge <- function(a, stop_at_411 = FALSE) {
  n <- function(...) rb_need(a, c(...))
  if (!is.null(m <- n("4.1", "4.2", "4.3"))) return(if (stop_at_411) "wait" else m)
  if (rb_all_yes(a, c("4.1", "4.2", "4.3"))) return(if (stop_at_411) "none" else rb_res("Low*", "Complete data for intervention status, outcome and confounders."))
  if (!is.null(m <- n("4.4"))) return(if (stop_at_411) "wait" else m)
  e411 <- function(yes, no) { if (stop_at_411) return("ask"); if (!is.null(m <- n("4.11"))) return(m); if (a["4.11"] %in% c("Y", "PY")) yes else no }
  if (a["4.4"] %in% c("Y", "PY", "NI")) {
    if (!is.null(m <- n("4.5"))) return(if (stop_at_411) "wait" else m)
    if (a["4.5"] %in% c("N", "PN")) return(if (stop_at_411) "none" else rb_res("Low*", "Complete-case analysis and exclusion is not related to the outcome."))
    if (!is.null(m <- n("4.6"))) return(if (stop_at_411) "wait" else m)
    if (a["4.6"] == "SN") return(if (stop_at_411) "none" else rb_res("Serious", "Missingness related to the outcome and not explained by the model."))
    if (a["4.6"] %in% c("Y", "PY")) return(e411(rb_res("Low*", "Evidence that the result was not biased by missing data."), rb_res("Moderate", "Missingness is explained by the model, but there is no evidence of no bias.")))
    return(e411(rb_res("Moderate", "Evidence of no bias, although missingness is only partly explained."), rb_res("Serious", "Missingness only partly explained and no evidence of no bias.")))
  }
  if (!is.null(m <- n("4.7"))) return(if (stop_at_411) "wait" else m)
  if (a["4.7"] %in% c("Y", "PY")) {
    if (!is.null(m <- n("4.8"))) return(if (stop_at_411) "wait" else m)
    if (a["4.8"] %in% c("N", "PN", "NI")) return(if (stop_at_411) "none" else rb_res("Serious", "Imputation used although data may be missing not at random."))
    if (!is.null(m <- n("4.9"))) return(if (stop_at_411) "wait" else m)
    meth <- a["4.9"]
  } else { if (!is.null(m <- n("4.10"))) return(if (stop_at_411) "wait" else m); meth <- a["4.10"] }
  if (meth %in% c("Y", "PY")) return(if (stop_at_411) "none" else rb_res("Low*", "Missing data were handled with an appropriate method."))
  if (meth %in% c("WN", "NI")) return(e411(rb_res("Moderate", "Handling of missing data was weak, but there is evidence of no bias."), rb_res("Serious", "Handling of missing data was weak and there is no evidence of no bias.")))
  e411(rb_res("Serious", "Handling of missing data was inappropriate, with evidence of no bias."), rb_res("Critical", "Handling of missing data was inappropriate and there is no evidence of no bias."))
}

# ---------------------------------------------------------------- helpers for the decision rules
rb_res <- function(level, why) list(level = level, why = why, need = NULL)
# returns NULL when all answers are given, otherwise a "need" result
rb_need <- function(a, ids) { miss <- ids[is.na(a[ids]) | !nzchar(a[ids])]; if (length(miss)) list(level = NA_character_, why = sprintf("Answer %s to see the proposed judgment.", paste(miss, collapse = ", ")), need = miss) else NULL }
rb_worst <- function(parts, levels) {
  r <- vapply(parts, function(p) match(p$level, levels), 1L); w <- which.max(r)
  list(level = levels[max(r)], why = parts[[w]]$why, need = NULL)
}
rb_answers <- function(df, qs) { a <- stats::setNames(rep(NA_character_, length(qs)), qs); if (nrow(df)) { k <- intersect(df$key, qs); a[k] <- df$value[match(k, df$key)] }; a }
rb_domains <- function(tool, variant = NULL) switch(tool, rob2 = rb_rob2_domains(variant %||% "assign"), robins = rb_robins_domains(variant %||% "A"), NULL)
rb_qids <- function(dom) vapply(dom$qs, `[[`, "", "id")
# Is a question asked? Returns NULL (asked) or the reason it is not needed.
rb_q_skip <- function(dom, q, a) { if (is.null(q$when)) NULL else q$when(a) }
rb_domain_result <- function(dom, a) {
  ids <- rb_qids(dom)
  # answers of questions that are not needed must not influence the judgement
  r <- tryCatch(dom$judge(a), error = function(e) rb_res(NA_character_, "Could not compute a proposed judgment."))
  r
}
rb_overall <- function(levels, tool) {
  lv <- RB_LEVELS[[tool]]; if (!length(levels) || any(is.na(levels))) return(list(level = NA_character_, why = "Judge every domain to see the overall judgment."))
  if (tool == "robins") {
    # some ROBINS-I domains return Low / Some concerns / High, others Low* / Moderate / Serious / Critical: put them on one scale
    rk <- c(Low = 1, "Low*" = 1, "Some concerns" = 2, Moderate = 2, High = 3, Serious = 3, Critical = 4)[as.character(levels)]
    if (anyNA(rk)) return(list(level = NA_character_, why = "Judge every domain to see the overall judgment."))
    w <- c("1" = if (any(levels == "Low*")) "Low*" else "Low", "2" = "Moderate", "3" = "Serious", "4" = "Critical")[[as.character(max(rk))]]
    why <- if (w %in% c("Low", "Low*")) "Low risk of bias in all domains, except for possible uncontrolled confounding." else if (w == "Critical") "Critical risk of bias in at least one domain." else if (w == "Serious") "Serious risk of bias in at least one domain, none critical." else "Moderate risk in at least one domain, none serious or critical. Several domains at Moderate can add up to Serious."
    return(list(level = w, why = why))
  }
  r <- match(levels, lv); if (anyNA(r)) return(list(level = NA_character_, why = "Judge every domain to see the overall judgment.")); w <- lv[max(r)]
  if (tool == "rob2") why <- if (w == "Low") "Low risk of bias in all domains." else if (w == "High") "High risk of bias in at least one domain." else "Some concerns in at least one domain. Several domains with some concerns can justify High."
  else why <- if (w == "Low*") "Low risk of bias in all domains, except for possible uncontrolled confounding." else if (w == "Critical") "Critical risk of bias in at least one domain." else if (w == "Serious") "Serious risk of bias in at least one domain, none critical." else "Moderate risk in at least one domain, none serious or critical. Several domains at Moderate can add up to Serious."
  list(level = w, why = why)
}
# map to the names the figure functions use
rb_fig_level <- function(x, tool) { x <- as.character(x); if (tool == "robins") { x[x == "Low*"] <- "Low" }; x }

# ---------------------------------------------------------------- Newcastle-Ottawa
rb_nos_items <- function(design = "cohort") {
  o <- function(...) { l <- list(...); lapply(l, function(z) list(text = z[[1]], star = isTRUE(z[[2]]))) }
  if (design == "cohort") list(
    list(id = "S1", dom = "Selection", text = "Representativeness of the exposed cohort", opts = o(list("Truly representative of the average adult in the community", TRUE), list("Somewhat representative of the average adult in the community", TRUE), list("Selected group of users, e.g. nurses or volunteers", FALSE), list("No description of the derivation of the cohort", FALSE))),
    list(id = "S2", dom = "Selection", text = "Selection of the non-exposed cohort", opts = o(list("Drawn from the same community as the exposed cohort", TRUE), list("Drawn from a different source", FALSE), list("No description of the derivation of the non-exposed cohort", FALSE))),
    list(id = "S3", dom = "Selection", text = "Ascertainment of exposure", opts = o(list("Secure record (e.g. surgical records)", TRUE), list("Structured interview", TRUE), list("Written self-report", FALSE), list("No description", FALSE))),
    list(id = "S4", dom = "Selection", text = "Demonstration that the outcome of interest was not present at the start of the study", opts = o(list("Yes", TRUE), list("No", FALSE))),
    list(id = "C1", dom = "Comparability", text = "Comparability of cohorts on the basis of the design or analysis: controls for the most important factor", opts = o(list("Study controls for the most important factor (select one)", TRUE), list("Does not control for it", FALSE))),
    list(id = "C2", dom = "Comparability", text = "Comparability of cohorts: controls for any additional factor", opts = o(list("Study controls for any additional factor", TRUE), list("Does not control for an additional factor", FALSE))),
    list(id = "O1", dom = "Outcome", text = "Assessment of outcome", opts = o(list("Independent blind assessment", TRUE), list("Record linkage", TRUE), list("Self-report", FALSE), list("No description", FALSE))),
    list(id = "O2", dom = "Outcome", text = "Was follow-up long enough for outcomes to occur?", opts = o(list("Yes (select an adequate follow-up period for the outcome of interest)", TRUE), list("No", FALSE))),
    list(id = "O3", dom = "Outcome", text = "Adequacy of follow-up of cohorts", opts = o(list("Complete follow-up: all subjects accounted for", TRUE), list("Subjects lost to follow-up unlikely to introduce bias (small number lost, or description of those lost)", TRUE), list("Follow-up rate below the chosen limit and no description of those lost", FALSE), list("No statement", FALSE))))
  else list(
    list(id = "S1", dom = "Selection", text = "Is the case definition adequate?", opts = o(list("Yes, with independent validation", TRUE), list("Yes, e.g. record linkage or based on self-reports", FALSE), list("No description", FALSE))),
    list(id = "S2", dom = "Selection", text = "Representativeness of the cases", opts = o(list("Consecutive or obviously representative series of cases", TRUE), list("Potential for selection biases or not stated", FALSE))),
    list(id = "S3", dom = "Selection", text = "Selection of controls", opts = o(list("Community controls", TRUE), list("Hospital controls", FALSE), list("No description", FALSE))),
    list(id = "S4", dom = "Selection", text = "Definition of controls", opts = o(list("No history of disease (endpoint)", TRUE), list("No description of source", FALSE))),
    list(id = "C1", dom = "Comparability", text = "Comparability of cases and controls on the basis of the design or analysis: controls for the most important factor", opts = o(list("Study controls for the most important factor (select one)", TRUE), list("Does not control for it", FALSE))),
    list(id = "C2", dom = "Comparability", text = "Comparability of cases and controls: controls for any additional factor", opts = o(list("Study controls for any additional factor", TRUE), list("Does not control for an additional factor", FALSE))),
    list(id = "O1", dom = "Exposure", text = "Ascertainment of exposure", opts = o(list("Secure record (e.g. surgical records)", TRUE), list("Structured interview where blind to case or control status", TRUE), list("Interview not blinded to case or control status", FALSE), list("Written self-report or medical record only", FALSE), list("No description", FALSE))),
    list(id = "O2", dom = "Exposure", text = "Same method of ascertainment for cases and controls", opts = o(list("Yes", TRUE), list("No", FALSE))),
    list(id = "O3", dom = "Exposure", text = "Non-response rate", opts = o(list("Same rate for both groups", TRUE), list("Non-respondents described", FALSE), list("Rate different and no designation", FALSE))))
}
rb_nos_score <- function(a, design = "cohort") {
  it <- rb_nos_items(design); st <- c(Selection = 0, Comparability = 0, Outcome = 0); done <- 0
  for (x in it) {
    v <- a[x$id]; if (is.na(v) || !nzchar(v)) next; done <- done + 1
    k <- as.integer(v); dom <- if (x$dom == "Exposure") "Outcome" else x$dom
    if (!is.na(k) && k >= 1 && k <= length(x$opts) && x$opts[[k]]$star) st[dom] <- st[dom] + 1
  }
  list(sel = st[["Selection"]], comp = st[["Comparability"]], out = st[["Outcome"]], total = sum(st), done = done, n = length(it),
       quality = if (done < length(it)) NA_character_ else if (st[["Selection"]] >= 3 && st[["Comparability"]] >= 1 && st[["Outcome"]] >= 2) "Good" else if (st[["Selection"]] >= 2 && st[["Comparability"]] >= 1 && st[["Outcome"]] >= 2) "Fair" else "Poor")
}

# ---------------------------------------------------------------- storage
RB_COLS <- c("eid", "who", "key", "value", "page", "note")
rb_blank <- function() data.frame(eid = integer(0), who = character(0), key = character(0), value = character(0), page = integer(0), note = character(0), stringsAsFactors = FALSE)
rb_get <- function(rb, eid, who) rb[rb$eid == eid & rb$who == who, , drop = FALSE]
rb_val <- function(rb, eid, who, key, default = "") { i <- which(rb$eid == eid & rb$who == who & rb$key == key); if (length(i)) rb$value[i[1]] else default }
rb_set <- function(rb, eid, who, key, value = NULL, page = NULL, note = NULL) {
  i <- which(rb$eid == eid & rb$who == who & rb$key == key)
  if (!length(i)) { rb <- rbind(rb, data.frame(eid = as.integer(eid), who = who, key = key, value = "", page = NA_integer_, note = "", stringsAsFactors = FALSE)); i <- nrow(rb) }
  if (!is.null(value)) rb$value[i] <- as.character(value)
  if (!is.null(page)) rb$page[i] <- suppressWarnings(as.integer(page))
  if (!is.null(note)) rb$note[i] <- as.character(note)
  rb
}
rb_clear <- function(rb, eid, who, key) rb[!(rb$eid == eid & rb$who == who & rb$key == key), , drop = FALSE]
