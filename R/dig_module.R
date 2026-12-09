# Digitizer mode: read the points off a Kaplan-Meier figure inside the browser (www/digitizer.js),
# type the numbers at risk and arm sizes, and send everything to the Kaplan-Meier analysis.

# The saved library keeps one extra column for arms: a free label for the subgroup (never used by the analysis itself).
# (Written out in full because this file is loaded before km_helpers.R; the tests check that it agrees with KM_COLS.)
# `outcome` (the curve outcome of Data collection, "" when the figure was loaded by hand) is part of the identity of a curve: the same study and arm
# can be digitized for several outcomes. `group` is the role (treatment or control) chosen when the curve was saved.
DIG_COLS <- list(curve = c("study_id", "arm", "time", "survival", "outcome"), risk = c("study_id", "arm", "time", "n_risk", "outcome"),
                 arms = c("study_id", "arm", "group", "n_total", "total_events", "hr_published", "hr_ci_lower", "hr_ci_upper", "subgroup", "outcome"))
dig_empty <- function(which) {
  as.data.frame(setNames(replicate(length(DIG_COLS[[which]]), character(0), simplify = FALSE), DIG_COLS[[which]]),
                stringsAsFactors = FALSE)
}
# A comparison is a list of "units" (one row each of the meta-analysis); each unit has curves on the treatment side and on the control side.
dig_cmp_empty <- function() data.frame(comparison = character(0), unit = character(0), group = character(0),
                                       study_id = character(0), arm = character(0), outcome = character(0), stringsAsFactors = FALSE)
# The identity of a saved curve: outcome, study and arm (tables without an outcome column count as "no outcome")
dig_key <- function(d, outcome = NULL) {
  o <- if (!is.null(outcome)) outcome else if (is.null(d$outcome)) rep("", NROW(d)) else d$outcome
  o[is.na(o)] <- ""; paste(o, d$study_id, d$arm, sep = "\r")
}
# The comparison of one outcome, built from the roles chosen when the curves were saved: every study is one unit; its curves marked Treatment are
# one side, those marked Control the other (several on one side are pooled). Curves without patients or without a role are left out.
dig_cmp_from_arms <- function(arms, outcome = "") {
  o <- arms$outcome; o[is.na(o)] <- ""
  a <- arms[o == outcome & arms$group %in% c("treatment", "control") & !is.na(suppressWarnings(as.numeric(arms$n_total))), , drop = FALSE]
  data.frame(comparison = rep(outcome, nrow(a)), unit = a$study_id, group = a$group, study_id = a$study_id, arm = a$arm, outcome = rep(outcome, nrow(a)), stringsAsFactors = FALSE)
}
dig_key_parts <- function(k) { p <- strsplit(k, "\r", fixed = TRUE); data.frame(outcome = vapply(p, function(z) z[1], ""), study_id = vapply(p, function(z) z[2], ""), arm = vapply(p, function(z) z[3], ""), stringsAsFactors = FALSE) }

# Turn the rows of one comparison into the three tables the analysis reads. Every unit becomes a "study";
# several curves on one side are pooled by the analysis itself (their patients are rebuilt and put together).
# Returns list(error) or list(curve, risk, arms, warnings).
# Survival cannot be above 1 or below 0. Small excursions (up to 10%) come from tracing the thick line a few pixels past the axis value
# and are clipped; larger ones are left alone so a wrong calibration or scale still raises the error.
dig_clamp01 <- function(x) { x <- as.numeric(x); i <- !is.na(x) & ((x > 1 & x <= 1.1) | (x < 0 & x >= -0.1)); x[i] <- pmin(pmax(x[i], 0), 1); x }

dig_build_comparison <- function(cm, curve, risk, arms) {
  key <- dig_key
  show <- function(k) { p <- dig_key_parts(k); paste(p$study_id, p$arm, sep = " / ") }
  if (!nrow(cm)) return(list(error = "This comparison has no units yet."))
  ck <- key(cm)
  miss <- setdiff(ck, key(arms[!is.na(suppressWarnings(as.numeric(arms$n_total))), , drop = FALSE]))
  if (length(miss)) return(list(error = paste0("Still missing the patients in the arm for: ", paste(show(utils::head(miss, 4)), collapse = "; "),
                                                 ". Fill them in the Saved tab of Digitize.")))
  for (u in unique(cm$unit)) {
    g <- cm$group[cm$unit == u]
    if (!all(c("treatment", "control") %in% g))
      return(list(error = sprintf("The unit \"%s\" needs at least one curve on the treatment side and one on the control side.", u)))
    k <- ck[cm$unit == u]
    if (anyDuplicated(k)) return(list(error = sprintf("The unit \"%s\" uses the same curve twice (%s).", u, show(k[duplicated(k)][1]))))
  }
  wrn <- character(0)
  rep_k <- unique(ck[duplicated(ck)])
  if (length(rep_k)) wrn <- c(wrn, paste0("The same curve is used in more than one unit (", paste(show(utils::head(rep_k, 3)), collapse = "; "),
                                           "). Its patients are counted in each of them, so the units are not independent: the pooled confidence interval can be too narrow."))
  oc <- orr <- oa <- list()
  for (i in seq_len(nrow(cm))) {
    u <- cm$unit[i]; k <- ck[i]
    same <- cm$unit == u
    lab <- if (sum(cm$arm[same] == cm$arm[i]) == 1) cm$arm[i] else paste0(cm$arm[i], " [", cm$study_id[i], "]")
    cv <- curve[key(curve) == k, KM_COLS$curve, drop = FALSE]; cv$study_id <- u; cv$arm <- lab
    rk <- risk[key(risk) == k, KM_COLS$risk, drop = FALSE]
    if (nrow(rk)) { rk$study_id <- u; rk$arm <- lab }
    ar <- arms[key(arms) == k, KM_COLS$arms, drop = FALSE][1, , drop = FALSE]
    ar$study_id <- u; ar$arm <- lab; ar$group <- cm$group[i]
    oc[[i]] <- cv; orr[[i]] <- rk; oa[[i]] <- ar
  }
  list(curve = do.call(rbind, oc), risk = do.call(rbind, orr), arms = do.call(rbind, oa), warnings = wrn)
}

dig_btn <- function(label, ..., class = "btn-outline-primary btn-sm") tags$button(type = "button", class = paste("btn", class), ..., label)
dig_num <- function(id, label, value = "") div(class = "dig-num",
  tags$label(`for` = id, label),
  tags$input(id = id, type = "text", inputmode = "decimal", class = "form-control", value = value, autocomplete = "off"))

# A locked field: shows a name that comes from elsewhere (Full text) and cannot be typed over here
dig_lock <- function(id, ph = "Pick a figure above") div(class = "dg-lock",
  HTML('<svg width="14" height="14" viewBox="0 0 24 24" fill="none" stroke="#5A6B7C" stroke-width="2" stroke-linecap="round" stroke-linejoin="round" aria-hidden="true"><rect x="5" y="11" width="14" height="9" rx="2"></rect><path d="M8 11V8a4 4 0 018 0v3"></path></svg>'),
  tags$input(id = id, type = "text", readonly = NA, tabindex = "-1", class = "form-control dg-ro", placeholder = ph, autocomplete = "off"))
# One of the four calibration points: a number that turns into a check, the value, and its button
dig_cal_row <- function(k, label, value, num) div(class = "dg-cal",
  span(class = "dg-n", `data-cal` = k, num),
  dig_num(paste0("dig_", k, "v"), label, value),
  dig_btn(paste("Set", toupper(k)), `data-dig-mode` = paste0("cal-", k), `data-cal-btn` = k))

dig_controls_ui <- function() {
  div(class = "controls ctl-a ctl-dig",
    div(class = "ra-card", uiOutput("dig_card")),
    div(class = "ctl-tabs", role = "tablist", `aria-label` = "Steps",
      tags$button(type = "button", role = "tab", class = "ctl-tab", `data-step` = "import", "Figure"),
      tags$button(type = "button", role = "tab", class = "ctl-tab", `data-step` = "calibrate-the-axes", "Axes"),
      tags$button(type = "button", role = "tab", class = "ctl-tab", `data-step` = "trace-the-curve", "Trace"),
      tags$button(type = "button", role = "tab", class = "ctl-tab", `data-step` = "edit-a-saved-curve", "Saved")),

    step("Import", open = TRUE,
      div(class = "ctl-h", "Figure to trace"),
      div(class = "aside", "The figures you collected in Data collection. Pick one to trace its curves."),
      uiOutput("dig_fig_list"),
      div(class = "dig-num dg-study", tags$label(`for` = "dig_study", "Study"),
          dig_lock("dig_study"),
          div(class = "aside", "The name comes from Full text. To change it, edit it there.")),
      adv_box(span("Another figure ", span(class = "adv-sub", "(image, screenshot, project)")),
        tags$input(id = "dig_file", type = "file", accept = "image/*", class = "form-control"),
        div(class = "aside", "Or paste a screenshot (Cmd+V on Mac, Ctrl+V on Windows), or drop an image on the figure. It stays in your browser."),
        uiOutput("dig_study_pick_ui"),
        uiOutput("dig_outcome_pick_ui"),
        # no "open a project" here: the review is saved with its own Save; the inputs stay hidden for the home page shortcut
        div(style = "display:none", fileInput("proj_open", NULL, accept = c(".json", "application/json")), downloadButton("proj_save", "Save project")))
    ),
    step("Calibrate the axes",
      div(class = "ctl-h", "Calibrate the axes"),
      div(class = "aside dg-calhelp", tags$b(id = "dig_calstate", "0 of 4 points set."),
          " Type the value of a tick, press Set, then click that tick on the figure. Use ticks far apart. A figure with several panels (A, B)? Press Reset calibration and calibrate again for each panel."),
      dig_cal_row("x1", "X1 value", "0", "1"), dig_cal_row("x2", "X2 value", "", "2"),
      dig_cal_row("y1", "Y1 value", "0", "3"), dig_cal_row("y2", "Y2 value", "1", "4"),
      selectInput("dig_ctype", "This figure shows",
        c("Survival (falling curve)" = "survival", "Cumulative incidence (rising curve)" = "cumulative"), width = "100%"),
      adv_box(span("Axis scale ", span(class = "adv-sub", "(linear)")),
        div(class = "dig-cal-grid two",
          div(class = "dig-num", tags$label(`for` = "dig_xscale", "X axis"),
              tags$select(id = "dig_xscale", class = "form-select", tags$option(value = "linear", "Linear"), tags$option(value = "log", "Logarithmic"))),
          div(class = "dig-num", tags$label(`for` = "dig_yscale", "Y axis"),
              tags$select(id = "dig_yscale", class = "form-select", tags$option(value = "linear", "Linear"), tags$option(value = "log", "Logarithmic")))),
        div(class = "aside", "Y values are read as they appear on the figure: 0 to 1, or 0 to 100 if the axis shows percent. Kaplan-Meier curves almost always have linear axes.")),
      adv_box(span("Tip ", span(class = "adv-sub", "(how to choose the ticks)")),
        div(class = "aside", "Type the value of one tick on each axis, press its button, then click that tick on the figure. Use two ticks that are far apart, such as 0 and the last tick."))
    ),
    step("Trace the curve",
      div(class = "ctl-h", "This curve"),
      div(class = "dig-num", tags$label(`for` = "dig_study_t", "Study"), dig_lock("dig_study_t")),
      div(class = "dig-num", tags$label(`for` = "dig_outcome_t", "Outcome"), dig_lock("dig_outcome_t", "No outcome chosen")),
      div(class = "dig-num", tags$label(`for` = "dig_arm", "Arm name"),
          tags$input(id = "dig_arm", type = "text", class = "form-control", placeholder = "Intervention", autocomplete = "off")),
      uiOutput("dig_arm_chips"),
      div(class = "dig-num", tags$label("Role in the comparison"),
          div(class = "dig-tools seg dg-role", id = "dig_role",
              dig_btn("Treatment", `data-dig-role` = "treatment"), dig_btn("Control", `data-dig-role` = "control"), dig_btn("Decide later", `data-dig-role` = "")),
          div(class = "aside", "Which side of the hazard ratio this curve is on. The Pooled analysis builds the groups from it, and you can change it there or in Saved.")),
      div(class = "ctl-h ctl-h2", "Trace"),
      div(class = "dig-tools seg",
        dig_btn("Add points", `data-dig-mode` = "add"),
        dig_btn("Erase", `data-dig-mode` = "erase"),
        dig_btn("Undo", `data-dig-act` = "undo"),
        dig_btn("Clear", `data-dig-act` = "clear")),
      div(class = "dg-guide",
        div(class = "dg-guide-t", tags$b("1"), " Click along the curve"),
        div(class = "aside", "Use Add points: 4 to 10 clicks from the start to the end, more where the curve bends. Stay on the line you want, even if another curve is close."),
        div(class = "dg-guide-t", tags$b("2"), " Snap to the line"),
        div(class = "dig-tools dg-next", dig_btn("Snap to the line", `data-dig-act` = "snap", class = "btn-primary"),
            div(class = "aside", "The app follows the line that runs along your clicks and ignores everything else: other curves, a dashed line of the same color, the legend, the text. Gaps between dashes are filled in orange. Not right somewhere? Add a click there and snap again."))),
      div(class = "ctl-h ctl-h2", "Shortcut for easy curves"),
      div(class = "dig-tools dig-colour",
        dig_btn("Pick color", `data-dig-mode` = "pick"), tags$span(id = "dig_swatch", class = "dig-swatch", title = "Picked color"),
        dig_btn("Trace by color", `data-dig-act` = "trace", class = "btn-outline-primary btn-sm")),
      div(class = "aside", "One click on the curve, no points. Good for a curve with its own color; for black or crossing curves use the steps above."),
      div(class = "dig-tools dg-next", dig_btn("Same color: next curve", `data-dig-act` = "trace-next"),
          div(class = "aside", "Two curves with the same color (for example black, one continuous and one dashed)? Save the first, then press this to trace the other automatically. Or just click along it and snap.")),
      div(class = "ctl-h ctl-h2", "Numbers from the paper"),
      div(class = "dig-num", tags$label(`for` = "dig_n", "Patients in the arm"),
          tags$input(id = "dig_n", type = "text", inputmode = "decimal", class = "form-control", value = "", autocomplete = "off")),
      div(class = "dig-num", tags$label(`for` = "dig_tt", "Times in the table under the figure"),
          tags$input(id = "dig_tt", type = "text", class = "form-control", placeholder = "0, 12, 24, 36", autocomplete = "off")),
      div(class = "dig-num", tags$label(`for` = "dig_nr", "Numbers at risk"),
          tags$input(id = "dig_nr", type = "text", class = "form-control", placeholder = "250, 180, 120, 60", autocomplete = "off")),
      adv_box(span("More options ", span(class = "adv-sub", "(tolerance, subgroup, HR)")),
        dig_num("dig_tol", "Color tolerance", "60"), dig_num("dig_step", "Pixels between points", "3"),
        div(class = "dig-num", tags$label(`for` = "dig_start", "The curve begins at"),
            tags$select(id = "dig_start", class = "form-select", tags$option(value = "auto", "Follows the type of figure (recommended)"), tags$option(value = "top", "The top of the scale (survival curves)"),
                        tags$option(value = "bottom", "The bottom of the scale (cumulative incidence)"), tags$option(value = "click", "Where I clicked"))),
        tags$label(class = "dig-check", tags$input(type = "checkbox", id = "dig_mask"), " Ignore curves already saved"),
        dig_num("dig_maskw", "Ignored band (pixels, each side)", "4"),
        tip("For a dashed or overlapping curve in the same color as another: trace and save the continuous curve first, then tick this box and trace the dashed one. ",
            "Where the dashed curve hides behind the saved one, or between dashes, its position is estimated from the saved curve and those points are shown in orange: check them."),
        div(class = "dig-tools",
          dig_btn("Limit to a box", `data-dig-mode` = "box"), dig_btn("Remove box", `data-dig-act` = "clear-box", class = "btn-link btn-sm")),
        tip("Automatic tracing works best for a curve with a distinct color. Check the result and erase stray points (legend, censoring marks, other curves). ",
            "Black and gray curves: trace the continuous curve first and save it; then tick \"Ignore curves already saved\" for the dashed one. A dashed line is often fainter (gray, blurred): raise the tolerance."),
        dig_num("dig_sub", "Subgroup (optional label)"), dig_num("dig_ev", "Total events (optional)"),
        dig_num("dig_tmult", "Multiply the times by", "1"),
        tip("The multiplier puts this figure in the same time unit as your other studies, for example 12 to turn years into months. It applies to the curve and to the times of the risk table typed here."),
        div(class = "dig-hr",
          div(class = "aside", "Hazard ratio published for this arm (optional). Use it on the arm that will be the treatment; it is only compared with the reconstructed one."),
          div(class = "dig-cal-grid two", dig_num("dig_hr", "HR"), dig_num("dig_hrlo", "CI lower")),
          dig_num("dig_hrhi", "CI upper"))),
      div(class = "dig-save",
        tags$span(class = "dig-count", tags$b(id = "dig_npts", "0"), " points"),
        dig_btn("Save this curve", `data-dig-act` = "save", class = "btn-primary"))
    ),
    step("Edit a saved curve",
      div(class = "ctl-h", "Saved curves"),
      uiOutput("dig_pair_rows"),
      uiOutput("dig_pair_det")
    ),
    div(class = "ctl-foot",
      tags$button(type = "button", class = "ctl-link", `data-dig-act` = "reset-cal", "Reset calibration"),
      tags$button(type = "button", class = "ctl-link an-go", `data-go-mode` = "km", "Go to Pooled analysis →"))
  )
}

# A long explanation that stays out of the way until asked for
tip <- function(...) tags$details(class = "tip", tags$summary("Tip"), div(class = "aside", ...))

dig_page_ui <- function() {
  tb <- an_split(
    navset_underline(id = "dig_tabs",
      nav_panel("Figure", value = "fig",
    div(class = "dig-card",
      div(class = "dig-toolbar",
        div(class = "dig-tools",
          dig_btn("\u2212", `data-dig-act` = "zoom-out", `aria-label` = "Zoom out"),
          dig_btn("+", `data-dig-act` = "zoom-in", `aria-label` = "Zoom in"),
          dig_btn("Fit", `data-dig-act` = "fit")),
        div(class = "dig-readout", id = "dig_readout"),
        tags$canvas(id = "dig_loupe", width = 110, height = 110, class = "dig-loupe", title = "Magnifier")),
      div(id = "dig_status", class = "dig-status", role = "status", "Load a figure to start."),
      div(id = "dig_wrap", class = "dig-wrap",
        div(id = "dig_empty", class = "dig-empty",
          h2("Your figure appears here"),
          p("Choose an image on the right, paste a screenshot, or drop a file on this area.")),
        tags$canvas(id = "dig_canvas"))
    )
      ),
      nav_panel("Saved curves", value = "saved",
    h3("Saved curves"),
    uiOutput("dig_saved_note"),
    DTOutput("dig_tbl_curves"),
    div(class = "aside", "Each row is one saved curve. Select rows here to remove them."),
    tags$details(class = "mapping",
      tags$summary("Numbers at risk and arm sizes (details)"),
      h4("Numbers at risk"),
      DTOutput("dig_tbl_risk"),
      h4("Arms"),
      DTOutput("dig_tbl_arms")),
    div(class = "downloads",
      actionButton("dig_rm", "Remove selected rows", class = "btn-outline-primary btn-sm"),
      downloadButton("dig_dl_curve", "Curve points (CSV)", class = "btn-outline-primary btn-sm"),
      downloadButton("dig_dl_risk", "Numbers at risk (CSV)", class = "btn-outline-primary btn-sm"),
      downloadButton("dig_dl_arms", "Arms (CSV)", class = "btn-outline-primary btn-sm")),
    div(class = "aside", "Removing a row of the curve table removes that whole curve, with its numbers at risk and arm size."),
      div(class = "aside", "To pool curves, mark each one as Treatment or Control (when you save it, or in the Saved tab of the side panel), then open Pooled analysis: it builds the groups of every outcome from those roles.")
      )
    ))
  an_page("dig-ws",
    nav = tb$nav,
    strip = uiOutput("an_strip_d", class = "an-strip"),
    main = tb$pane,
    controls = dig_controls_ui())
}

dig_server <- function(input, output, session, files, file_msg) {
  dig <- reactiveValues(curve = dig_empty("curve"), risk = dig_empty("risk"), arms = dig_empty("arms"), cmp = dig_cmp_empty(), scale = "proportion", tmult = 1)

  pair_key <- dig_key
  k1 <- function(o, st, ar) { o <- if (is.null(o) || length(o) != 1 || is.na(o)) "" else as.character(o); paste(o, st, ar, sep = "\r") }

  # Numbers at risk and the arm row of one saved curve. Returns NULL, or a message when something is wrong.
  save_details <- function(study, arm, nt, ev, times_txt, nr_txt, hr, subgroup = "", group = "", tmult = 1, outcome = "") {
    key <- k1(outcome, study, arm)
    if (is.null(nt) || length(nt) != 1 || is.na(nt) || nt <= 0) return("Type the number of patients in the arm.")
    nums <- function(x) suppressWarnings(as.numeric(strsplit(gsub(",", " ", gsub(";", " ", x %||% "")), "[[:space:]]+")[[1]]))
    tt <- nums(times_txt); nr <- nums(nr_txt); tt <- tt[!is.na(tt)]; nr <- nr[!is.na(nr)]
    if (length(tt) != length(nr)) return(sprintf("There are %d times and %d numbers at risk. They must have the same length.", length(tt), length(nr)))
    tt <- tt * tmult
    r <- dig$risk; r <- r[pair_key(r) != key, , drop = FALSE]
    if (length(tt)) r <- rbind(r, data.frame(study_id = study, arm = arm, time = as.character(tt), n_risk = as.character(nr), outcome = outcome, stringsAsFactors = FALSE))
    dig$risk <- r
    has_hr <- length(hr) == 3 && !anyNA(hr)
    grp <- if (length(group) == 1 && !is.na(group) && group %in% c("treatment", "control")) group else ""
    a <- dig$arms; a <- a[pair_key(a) != key, , drop = FALSE]
    row <- data.frame(study_id = study, arm = arm, group = grp,
                      n_total = as.character(nt), total_events = if (is.null(ev) || length(ev) != 1 || is.na(ev)) NA_character_ else as.character(ev),
                      hr_published = if (has_hr) as.character(hr[1]) else NA_character_,
                      hr_ci_lower = if (has_hr) as.character(hr[2]) else NA_character_,
                      hr_ci_upper = if (has_hr) as.character(hr[3]) else NA_character_,
                      subgroup = txt(subgroup, 60), outcome = outcome, stringsAsFactors = FALSE)
    dig$arms <- rbind(a, row)
    NULL
  }
  # the role (and the outcome) of a curve whose patients are not typed yet: the arm row waits with no number of patients
  set_role <- function(outcome, study, arm, group) {
    key <- k1(outcome, study, arm); a <- dig$arms; j <- match(key, pair_key(a))
    grp <- if (length(group) == 1 && !is.na(group) && group %in% c("treatment", "control")) group else ""
    if (is.na(j)) {
      a <- rbind(a, data.frame(study_id = study, arm = arm, group = grp, n_total = NA_character_, total_events = NA_character_, hr_published = NA_character_,
                               hr_ci_lower = NA_character_, hr_ci_upper = NA_character_, subgroup = NA_character_, outcome = outcome, stringsAsFactors = FALSE))
    } else a$group[j] <- grp
    dig$arms <- a
  }

  # A curve arrives from the browser, together with the details typed beside it.
  # Whatever the figure shows (percent, cumulative incidence, other time unit) is stored as survival proportion in the analysis time unit,
  # so that curves from different figures can be used together.
  observeEvent(input$dig_save, {
    s <- input$dig_save
    tm <- as.numeric(unlist(s$time)); sv <- as.numeric(unlist(s$surv))
    if (length(tm) < 5 || length(tm) != length(sv) || anyNA(c(tm, sv))) {
      showNotification("The points could not be read. Try saving the curve again.", type = "error"); return()
    }
    study <- txt(s$study, 80); arm <- txt(s$arm, 80); oc <- txt(s$outcome %||% "", 80); role <- as.character(s$role %||% "")
    if (!nzchar(study) || !nzchar(arm)) return()
    d <- s$det
    num1 <- function(x) { v <- suppressWarnings(as.numeric(gsub(",", ".", as.character(x %||% "")))); if (length(v) != 1) NA_real_ else v }
    tmult <- num1(d$tmult); if (is.na(tmult) || tmult <= 0) tmult <- 1
    pct <- isTRUE(as.numeric(s$ymax) > 1.5)
    if (pct) sv <- sv / 100
    if (identical(input$dig_ctype, "cumulative")) sv <- 1 - sv
    sv <- dig_clamp01(sv)   # tracing slightly past the 100% / 0% line is a few pixels of drawing error, not a real value
    tm <- tm * tmult
    # A curve is identified by its study and arm name. A new curve with the same two names but another subgroup is a DIFFERENT curve:
    # keep both (the new one is named "arm (subgroup)"). Same names with the same or no subgroup is a re-trace of the same curve and replaces it.
    renamed <- FALSE; sub_new <- txt(d$sub %||% "", 60); k0 <- k1(oc, study, arm)
    if (k0 %in% pair_key(dig$curve) && nzchar(sub_new)) {
      sub_old <- dig$arms$subgroup[match(k0, pair_key(dig$arms))]
      if (length(sub_old) == 1 && !is.na(sub_old) && nzchar(sub_old) && !identical(sub_old, sub_new)) { arm <- paste0(arm, " (", sub_new, ")"); renamed <- TRUE }
    }
    replaced <- k1(oc, study, arm) %in% pair_key(dig$curve)
    new <- data.frame(study_id = study, arm = arm, time = as.character(round(tm, 4)), survival = as.character(round(sv, 6)), outcome = oc, stringsAsFactors = FALSE)
    old <- dig$curve; old <- old[pair_key(old) != k1(oc, study, arm), , drop = FALSE]
    dig$curve <- rbind(old, new)
    pair_sel(match(k1(oc, study, arm), pair_key(pairs())))   # the Saved tab opens on the curve just saved
    dig$scale <- if (pct) "percent" else "proportion"   # how THIS figure is drawn (used to draw the check overlay on it)
    dig$tmult <- tmult
    msg <- NULL; has_d <- !is.null(d) && !is.na(num1(d$n))
    if (has_d) msg <- save_details(study, arm, num1(d$n), num1(d$ev), d$tt, d$nr, c(num1(d$hr), num1(d$hrlo), num1(d$hrhi)),
                                   subgroup = d$sub, group = role, tmult = tmult, outcome = oc)
    if (!has_d || !is.null(msg)) set_role(oc, study, arm, role)
    showNotification(paste0(sprintf("Saved %d points for %s / %s", length(tm), study, arm),
                            if (renamed) " (the arm name already existed with another subgroup, so this curve was kept as a separate one)" else if (replaced) " (it replaced the curve saved before with the same study and arm name)" else "",
                            if (has_d && is.null(msg)) " and its details." else ".",
                            if (!is.null(msg)) paste0(" The details were not saved: ", msg, " Add them in the Saved tab.") else
                              if (!has_d) " Add its patients and numbers at risk in the Saved tab." else ""),
                     type = if (is.null(msg)) "message" else "warning", duration = 8)
  })

  pairs <- reactive({
    d <- dig$curve
    if (!nrow(d)) return(data.frame(study_id = character(0), arm = character(0), outcome = character(0)))
    unique(d[, c("study_id", "arm", "outcome")])
  })

  # Saved tab: one row per saved curve; the row that is picked opens its details below
  pair_sel <- reactiveVal(NA_integer_)
  pair_i <- reactive({ pr <- pairs(); i <- pair_sel(); if (!nrow(pr)) NA_integer_ else if (is.na(i) || i < 1 || i > nrow(pr)) nrow(pr) else i })
  observeEvent(input$dig_pair, { i <- suppressWarnings(as.integer(input$dig_pair)); if (!is.na(i)) pair_sel(i) }, ignoreInit = TRUE)
  n1 <- function(x) { v <- suppressWarnings(as.numeric(x)); if (length(v) != 1) NA_real_ else v }
  curve_row <- function(pr, i) {
    k <- k1(pr$outcome[i], pr$study_id[i], pr$arm[i]); j <- match(k, pair_key(dig$arms)); np <- sum(pair_key(dig$curve) == k)
    nn <- if (is.na(j)) NA_real_ else n1(dig$arms$n_total[j]); done <- !is.na(nn)
    tags$button(type = "button", class = paste("dg-row", if (identical(pair_i(), i)) "on"),
      onclick = sprintf("Shiny.setInputValue('dig_pair', %d, {priority: 'event'})", i),
      span(class = "dg-th dg-curve", HTML('<svg viewBox="0 0 56 38" aria-hidden="true"><path d="M6 6 L18 8 L24 14 L34 18 L44 24 L50 30" fill="none" stroke="#B23A48" stroke-width="1.6"/></svg>')),
      span(class = "dg-rt", tags$b(paste(pr$study_id[i], pr$arm[i], sep = " · ")),
           tags$small(paste(c(if (!is.na(pr$outcome[i]) && nzchar(pr$outcome[i])) pr$outcome[i], sprintf("%d points", np), if (done) sprintf("%s patients", format(nn, big.mark = ",")) else "patients missing"), collapse = " \u00b7 "))),
      if (!is.na(j) && dig$arms$group[j] %in% c("treatment", "control")) span(class = "dg-tag role", if (dig$arms$group[j] == "treatment") "Treatment" else "Control"),
      span(class = paste("dg-tag", if (done) "ok" else "warn"), if (done) "complete" else "add details"))
  }
  output$dig_pair_rows <- renderUI({
    pr <- pairs()
    if (!nrow(pr)) return(div(class = "dg-none", "Nothing saved yet. Trace a curve and press Save this curve: it appears here."))
    tagList(lapply(seq_len(nrow(pr)), function(i) curve_row(pr, i)))
  })
  output$dig_pair_det <- renderUI({
    pr <- pairs(); i <- pair_i(); if (!nrow(pr) || is.na(i)) return(NULL)
    study <- pr$study_id[i]; arm <- pr$arm[i]
    oc <- pr$outcome[i]; k <- k1(oc, study, arm); a <- isolate(dig$arms); j <- match(k, pair_key(a))
    rk <- isolate(dig$risk); r <- rk[pair_key(rk) == k, , drop = FALSE]; r <- r[order(suppressWarnings(as.numeric(r$time))), , drop = FALSE]
    nz <- function(x) if (is.na(j)) NA_real_ else n1(x[j])
    tagList(
      div(class = "ctl-h ctl-h2", paste0("Details of ", study, " \u00b7 ", arm, if (!is.na(oc) && nzchar(oc)) paste0(" \u00b7 ", oc))),
      selectInput("dig_group", "Role in the comparison", c("Decide later" = "", "Treatment" = "treatment", "Control" = "control"),
                  selected = if (!is.na(j) && a$group[j] %in% c("treatment", "control")) a$group[j] else "", width = "100%"),
      numericInput("dig_ntotal", "Patients in the arm", value = nz(a$n_total), min = 1, width = "100%"),
      numericInput("dig_events", "Total events (optional)", value = nz(a$total_events), min = 0, width = "100%"),
      textInput("dig_times", "Times in the table", if (nrow(r)) paste(r$time, collapse = ", ") else "", placeholder = "0, 12, 24, 36", width = "100%"),
      textInput("dig_nrisk", "Numbers at risk", if (nrow(r)) paste(r$n_risk, collapse = ", ") else "", placeholder = "250, 180, 120, 60", width = "100%"),
      adv_box(span("More options ", span(class = "adv-sub", "(subgroup, HR)")),
        textInput("dig_subgroup", "Subgroup (optional label)", if (is.na(j) || is.na(a$subgroup[j])) "" else a$subgroup[j], width = "100%"),
        div(class = "aside", "Hazard ratio published in the paper (optional, on the treatment arm)"),
        fluidRow(
          column(4, numericInput("dig_hr", "HR", value = nz(a$hr_published), width = "100%")),
          column(4, numericInput("dig_hr_lo", "CI lower", value = nz(a$hr_ci_lower), width = "100%")),
          column(4, numericInput("dig_hr_hi", "CI upper", value = nz(a$hr_ci_upper), width = "100%")))),
      div(class = "dg-actions",
        actionButton("dig_add_arm", "Save details", class = "btn-primary"),
        actionButton("dig_check", "Check against figure", class = "btn-outline-primary")),
      div(class = "dg-links",
        actionLink("dig_del_curve", "Remove this curve", class = "dg-danger"),
        dig_btn("Remove overlay", `data-dig-act` = "clear-overlay", class = "btn-link btn-sm")))
  })

  # Details of a saved curve, from the Saved tab
  observeEvent(input$dig_add_arm, {
    pr <- pairs(); i <- pair_i(); if (is.na(i)) return()
    study <- pr$study_id[i]; arm <- pr$arm[i]
    oc <- pr$outcome[i]
    msg <- save_details(study, arm, input$dig_ntotal, input$dig_events, input$dig_times, input$dig_nrisk,
                        c(input$dig_hr, input$dig_hr_lo, input$dig_hr_hi), subgroup = input$dig_subgroup, group = input$dig_group, outcome = oc)
    if (!is.null(msg)) { set_role(oc, study, arm, input$dig_group); showNotification(paste(msg, "The role was kept."), type = "warning"); return() }
    showNotification(sprintf("Saved the details of %s / %s: %d patients.", study, arm, round(input$dig_ntotal)), type = "message")
  })
  observeEvent(input$dig_del_curve, {
    pr <- pairs(); i <- pair_i(); if (is.na(i)) return()
    k <- k1(pr$outcome[i], pr$study_id[i], pr$arm[i])
    dig$curve <- dig$curve[pair_key(dig$curve) != k, , drop = FALSE]; dig$risk <- dig$risk[pair_key(dig$risk) != k, , drop = FALSE]
    dig$arms <- dig$arms[pair_key(dig$arms) != k, , drop = FALSE]; dig$cmp <- dig$cmp[pair_key(dig$cmp) != k, , drop = FALSE]
    pair_sel(NA_integer_)
    showNotification(sprintf("Removed the curve %s / %s.", pr$study_id[i], pr$arm[i]), type = "message", duration = 4)
  })

  # The study of a figure that is not in Data collection: pick one of its studies (or type a name)
  output$dig_study_pick_ui <- renderUI({
    st <- if (is.function(session$userData$cf_studies)) tryCatch(session$userData$cf_studies()$study, error = function(e) character(0)) else character(0)
    tagList(
      selectInput("dig_study_pick", "Study this figure belongs to", c("Choose a study" = "", setNames(st, st), "Not in Data collection (type a name)" = "__other"), width = "100%"),
      conditionalPanel("input.dig_study_pick == '__other'", textInput("dig_study_other", "Study name", "", placeholder = "Trial A 2012", width = "100%")))
  })
  output$dig_outcome_pick_ui <- renderUI({
    on <- if (is.function(session$userData$cf_outcomes)) tryCatch(session$userData$cf_outcomes(), error = function(e) character(0)) else character(0)
    selectInput("dig_outcome_pick", "Outcome of this figure", c("No outcome" = "", setNames(on, on)), width = "100%")
  })
  observeEvent(input$dig_outcome_pick, session$sendCustomMessage("dig_outcome", list(v = input$dig_outcome_pick %||% "")), ignoreInit = TRUE)
  study_msg <- function(v) session$sendCustomMessage("dig_study", list(v = v))
  observeEvent(input$dig_study_pick, { v <- input$dig_study_pick %||% ""; if (!identical(v, "__other")) study_msg(v) else study_msg(txt(input$dig_study_other %||% "", 80)) }, ignoreInit = TRUE)
  observeEvent(input$dig_study_other, if (identical(input$dig_study_pick, "__other")) study_msg(txt(input$dig_study_other %||% "", 80)), ignoreInit = TRUE)

  # ---- Tables
  curve_summary <- reactive({
    d <- dig$curve
    if (!nrow(d)) return(data.frame(Outcome = character(0), Study = character(0), Arm = character(0), Role = character(0), Subgroup = character(0), Patients = character(0),
                                    Events = character(0), Points = integer(0), check.names = FALSE))
    k <- pair_key(d); u <- unique(k); a <- dig$arms; ia <- match(u, pair_key(a))
    na0 <- function(x) { x <- as.character(x); x[is.na(x)] <- ""; x }
    rl <- c(treatment = "Treatment", control = "Control")[na0(a$group[ia])]; rl[is.na(rl)] <- ""
    data.frame(Outcome = na0(d$outcome[match(u, k)]), Study = d$study_id[match(u, k)], Arm = d$arm[match(u, k)], Role = unname(rl), Subgroup = na0(a$subgroup[ia]),
               Patients = na0(a$n_total[ia]), Events = na0(a$total_events[ia]),
               Points = as.integer(table(factor(k, levels = u))), check.names = FALSE)
  })
  tbl <- function(d, sel = TRUE) datatable(d, rownames = FALSE, selection = if (sel) "multiple" else "none",
                                           options = list(dom = "tip", pageLength = 6, scrollX = TRUE))
  output$dig_tbl_curves <- renderDT(tbl(curve_summary()))
  curve_sub <- function() { n <- nrow(curve_summary()); if (n == 1) "1 curve" else if (n) sprintf("%d curves", n) else "Nothing saved yet" }
  # the "Digitize curves" step shows its check only once a curve is saved (www/side.js reads data-curves)
  observe({ n <- tryCatch(nrow(curve_summary()), error = function(e) 0L); session$sendCustomMessage("dig_curves", list(n = as.integer(n %||% 0L))) })
  output$an_strip_d <- renderUI({
    cs <- curve_summary(); n <- nrow(cs); ns <- length(unique(cs$Study))
    w <- if (is.function(session$userData$cf_wait)) tryCatch(session$userData$cf_wait(), error = function(e) 0L) else 0L
    txt <- if (n) tagList(tags$b(sprintf("%d %s saved", n, if (n == 1) "curve" else "curves")), sprintf(" from %d %s.", ns, if (ns == 1) "study" else "studies"),
                          if (w > 0) sprintf(" %d %s waiting in Data collection.", w, if (w == 1) "figure" else "figures"))
           else if (w > 0) tagList(tags$b("Nothing saved yet."), sprintf(" %d %s waiting in Data collection. Pick one on the right to trace its curves.", w, if (w == 1) "figure" else "figures"))
           else tagList(tags$b("Nothing saved yet."), " Load a figure, calibrate the axes and trace the curve.")
    an_strip(txt, if (n) tags$button(type = "button", class = "an-go", `data-go-mode` = "km", "Next: Pooled analysis \u2192"))
  })
  outputOptions(output, "an_strip_d", suspendWhenHidden = FALSE)
  output$dig_card <- renderUI({
    cs <- curve_summary(); n <- nrow(cs); ns <- length(unique(cs$Study))
    div(
      div(class = "ra-top", span("DIGITIZED SO FAR")),
      if (n) div(class = "ra-main", span(class = "ra-v", sprintf("%d %s", n, if (n == 1) "curve" else "curves")), span(class = "ra-ci", sprintf("from %d %s", ns, if (ns == 1) "study" else "studies")))
      else div(class = "ra-main", span(class = "ra-ci", "Nothing saved yet")),
      if (n) div(class = "ra-chips", span(sprintf("Last saved: %s \u00b7 %s", cs$Study[n], cs$Arm[n]))))
  })
  output$dig_head_sub <- renderText(curve_sub()); output$km_head_sub <- renderText({ cv <- files$curve$data; if (!is.null(cv) && NROW(cv) > 0) { k <- length(unique(paste(cv$study_id, cv$arm))); if (k == 1) "1 curve" else sprintf("%d curves", k) } else if (NROW(dig$curve) > 0) curve_sub() else "Nothing saved yet" })
  output$dig_tbl_risk <- renderDT(tbl(dig$risk))
  output$dig_tbl_arms <- renderDT(tbl(dig$arms[, setdiff(names(dig$arms), "group"), drop = FALSE]))
  output$dig_saved_note <- renderUI({
    if (!nrow(dig$curve)) div(class = "aside", "Nothing saved yet. Each saved curve appears here.")
    else {
      have <- dig$arms[!is.na(suppressWarnings(as.numeric(dig$arms$n_total))), , drop = FALSE]
      miss <- setdiff(pair_key(unique(dig$curve[, c("study_id", "arm", "outcome")])), pair_key(have))
      if (length(miss)) { p <- dig_key_parts(miss); div(class = "notice warn", paste0("Still missing the number of patients for: ", paste(paste(p$study_id, p$arm, sep = " / "), collapse = "; "), ". Add it in the Saved tab of Digitize.")) }
    }
  })

  observeEvent(input$dig_rm, {
    ic <- input$dig_tbl_curves_rows_selected; ir <- input$dig_tbl_risk_rows_selected; ia <- input$dig_tbl_arms_rows_selected
    if (length(ir)) dig$risk <- dig$risk[-ir, , drop = FALSE]
    if (length(ia)) dig$arms <- dig$arms[-ia, , drop = FALSE]
    if (length(ic)) {   # removing a curve removes everything saved with it
      cs <- curve_summary()[ic, ]; k <- paste(cs$Outcome, cs$Study, cs$Arm, sep = "\r")
      dig$curve <- dig$curve[!pair_key(dig$curve) %in% k, , drop = FALSE]
      dig$risk <- dig$risk[!pair_key(dig$risk) %in% k, , drop = FALSE]
      dig$arms <- dig$arms[!pair_key(dig$arms) %in% k, , drop = FALSE]
      dig$cmp <- dig$cmp[!pair_key(dig$cmp) %in% k, , drop = FALSE]
    }
  })

  # ---- Check one study against its figure: rebuild the patients and draw the rebuilt curve on the image
  observeEvent(input$dig_check, {
    pr <- pairs(); i <- pair_i(); if (is.na(i)) return()
    study <- pr$study_id[i]
    arms <- dig$arms[dig$arms$study_id == study & dig$arms$outcome %in% pr$outcome[i] & !is.na(suppressWarnings(as.numeric(dig$arms$n_total))), , drop = FALSE]
    if (!nrow(arms)) { showNotification("Save the arm size (press Save these for the arm) before checking.", type = "warning"); return() }
    if (!km_available()) { showNotification("The packages IPDfromKM and survival are needed for this check.", type = "error"); return() }
    km_attach()
    ctype <- pick(input$dig_ctype, c("survival", "cumulative"))
    p <- km_params(list(scale = "proportion", curve_type = "survival"))   # the saved curves are always survival proportions
    env <- new.env(parent = environment(dig_server))
    env$curve <- dig$curve[dig$curve$study_id == study & dig$curve$outcome %in% pr$outcome[i], KM_COLS$curve, drop = FALSE]
    env$risk <- dig$risk[dig$risk$study_id == study & dig$risk$outcome %in% pr$outcome[i], KM_COLS$risk, drop = FALSE]
    env$arms <- arms[, KM_COLS$arms, drop = FALSE]
    err <- tryCatch({
      withProgress(message = "Rebuilding the patients", value = 0.5, {
        eval(parse(text = paste(km_prep_code(p), collapse = "\n")), env)
        eval(parse(text = km_reconstruct_code(p)), env)
      }); NULL
    }, error = function(e) conditionMessage(e))
    if (!is.null(err)) { showNotification(paste("The check could not run:", err), type = "error"); return() }
    curves <- lapply(seq_len(nrow(env$arms)), function(k) {
      d <- env$ipd[as.character(env$ipd$study_id) == env$arms$study_id[k] & env$ipd$arm == env$arms$arm[k], ]
      f <- survfit(Surv(time, status) ~ 1, data = d)
      sv <- f$surv; if (ctype == "cumulative") sv <- 1 - sv; if (dig$scale == "percent") sv <- 100 * sv
      list(arm = env$arms$arm[k], time = c(0, f$time) / dig$tmult, surv = c(if (dig$scale == "percent") 100 * (ctype == "survival") else as.numeric(ctype == "survival"), sv))
    })
    session$sendCustomMessage("dig_overlay", list(curves = curves))
    fd <- env$fidelity
    showNotification(HTML(paste0("Rebuilt curves are drawn on the figure (dashed).<br>", paste(sprintf("%s: mean difference from your points %.3f, largest %.3f.", fd$arm, fd$mean_abs_diff, fd$max_abs_diff), collapse = "<br>"))),
                     type = if (any(fd$mean_abs_diff > 0.02)) "warning" else "message", duration = 12)
  })

  # ---- Save and open a project
  output$proj_save <- downloadHandler(
    filename = function() paste0("ponderis-project-", format(Sys.Date(), "%Y%m%d"), ".json"),
    content = function(file) {
      st <- list(); for (n in PROJECT_SETTINGS) { v <- input[[paste0("km_", n)]]; if (!is.null(v) && length(v) == 1) st[[n]] <- v }
      kf <- list(curve = files$curve, risk = files$risk, arms = files$arms)
      proj_write(file, dig, kf, st)
    })
  observeEvent(input$proj_open, {
    f <- input$proj_open; req(f)
    r <- proj_read(f$datapath)
    if (!isTRUE(r$ok)) { showNotification(r$error, type = "error", duration = 8); return() }
    pj <- r$project
    for (w in c("curve", "risk", "arms")) dig[[w]] <- pj$digitizer[[w]]
    dig$scale <- pj$digitizer$scale
    dig$cmp <- pj$digitizer$cmp; dig$tmult <- 1
    for (w in names(pj$km_files)) files[[w]] <- pj$km_files[[w]]
    for (n in names(pj$settings)) session$sendInputMessage(paste0("km_", n), list(value = pj$settings[[n]]))
    if (length(pj$km_files)) file_msg(paste0("Project opened (saved ", r$saved %||% "earlier", "). The figure image is not part of the project: load it again to keep digitizing."))
    showNotification(paste0("Project opened (saved ", r$saved %||% "earlier", "). Load the figure image again to keep digitizing."), type = "message", duration = 8)
  })

  # ---- Downloads
  for (w in c("curve", "risk", "arms")) local({
    which <- w
    output[[paste0("dig_dl_", which)]] <- downloadHandler(
      filename = function() paste0("digitized_", which, ".csv"),
      content = function(file) utils::write.csv(dig[[which]], file, row.names = FALSE, na = ""))
  })

  invisible(dig)
}
