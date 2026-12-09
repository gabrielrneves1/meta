# Basecamp: the side menu (Basecamp, All reviews, My tasks, Team, Plans), each review's progress and tasks, and the
# one-page set-up of a new review (the question, PICOT, studies, analysis, what the AI looks for, team and dates).
# The pages are switched in the browser (www/ui.js); their content comes from the server (bc_* outputs in screen_module.R).

BC_STEPS <- c(search = "Search", screen = "Screen", ft = "Full text", data = "Data", analysis = "Analysis", bias = "Bias", grade = "GRADE", write = "Write")
# where each step opens in a project: the mode, and for Screening the tab
BC_GO <- list(search = c("screen", "import"), screen = c("screen", "auto"),   # the first Screening step not finished (Duplicates before Title & abstract) ft = c("screen", "ft"), data = c("collect", ""), analysis = c("forest", ""),
              bias = c("review", ""), grade = c("grade", ""), write = c("write", ""))
# custom tasks are saved with the overview's step names
BC_TASK_STEP <- c(import = "search", screen = "screen", ft = "ft", data = "data", quality = "bias", analysis = "analysis", grade = "grade", report = "write")

bc_icon <- function(d) HTML(sprintf('<svg viewBox="0 0 24 24" aria-hidden="true"><path d="%s"/></svg>', d))
BC_ICONS <- list(home = "M3 11l9-7 9 7v9a1 1 0 0 1-1 1h-5v-6H9v6H4a1 1 0 0 1-1-1z", all = "M4 6h16M4 12h16M4 18h16",
                 tasks = "M9 6h11M9 12h11M9 18h11M3.5 6l1.5 1.5L7.5 5M3.5 12l1.5 1.5L7.5 11M3.5 18l1.5 1.5L7.5 17",
                 team = "M9 11a3 3 0 1 0 0-6 3 3 0 0 0 0 6zM3 20c0-3.3 2.7-5.5 6-5.5s6 2.2 6 5.5M16 5.5a3 3 0 0 1 0 5.6M18 14.6c2 .7 3 2.6 3 5.4",
                 plan = "M12 3l2.6 5.6 6.1.7-4.5 4.2 1.2 6L12 16.6 6.6 19.5l1.2-6L3.3 9.3l6.1-.7z")

bc_ui <- function() {
  nav <- function(v, label, icon, badge = NULL) tags$button(type = "button", class = paste("bc-nav", if (v == "home") "on"), `data-bc` = v,
    bc_icon(BC_ICONS[[icon]]), span(label), if (!is.null(badge)) badge)
  div(class = "bc",
    tags$aside(class = "bc-side",
      nav("home", "Basecamp", "home"), nav("all", "All reviews", "all"), nav("tasks", "My tasks", "tasks", uiOutput("bc_task_n", inline = TRUE)),
      nav("team", "Team", "team"), nav("plan", "Plans", "plan"),
      tags$button(type = "button", class = "bc-new-btn", `data-bc` = "new", "+ New review")),
    div(class = "bc-main",
      div(class = "bc-view on", `data-bcv` = "home", uiOutput("bc_home")),
      div(class = "bc-view", `data-bcv` = "all", uiOutput("bc_all")),
      div(class = "bc-view", `data-bcv` = "tasks", uiOutput("bc_tasks")),
      div(class = "bc-view", `data-bcv` = "team", uiOutput("bc_team")),
      div(class = "bc-view", `data-bcv` = "plan", uiOutput("bc_plan")),
      div(class = "bc-view", `data-bcv` = "new", bc_setup_ui())))
}

# ---------------------------------------------------------------- one review in numbers, read from its saved file
bc_summary <- function(p, file = "") {
  me <- setdiff(p$reviewers, "(resolved)"); me <- if (length(me)) me[1] else "Reviewer 1"
  c <- scr_counts(p$sources, p$records, p$dec, p$n_rev %||% 1L, p$reviewers, p$ft)
  act <- p$records[is.na(p$records$state) | p$records$state != "removed", , drop = FALSE]; n <- nrow(act)
  mine <- p$dec[p$dec$stage == "ta" & p$dec$reviewer == me & nzchar(p$dec$decision) & p$dec$id %in% act$id, , drop = FALSE]
  done <- length(unique(mine$id)); left <- n - done
  today <- sum(substr(mine$time, 1, 10) == format(Sys.Date(), "%Y-%m-%d"))
  conflicts <- unname(c$ta[["conflict"]]); pend_ft <- unname(c$ft[["pending"]] + c$ft[["conflict"]]); ma <- c$ma_ids
  d <- p$data; nums <- intersect(c("a", "b", "c", "d", "e", "f"), names(d))
  with_n <- if (length(ma) && nrow(d) && length(nums)) length(unique(d$id[d$id %in% ma & rowSums(!is.na(d[, nums, drop = FALSE])) > 0])) else 0L
  has <- nrow(p$sources) > 0
  stp <- c(search = has, screen = n > 0 && left == 0 && conflicts == 0 && c$pending_groups == 0,
           ft = c$to_full_text > 0 && pend_ft == 0, data = length(ma) > 0 && nrow(p$outcomes) > 0 && with_n >= length(ma),
           analysis = FALSE, bias = nrow(p$rb) > 0, grade = FALSE, write = FALSE)
  stp[["analysis"]] <- stp[["data"]] && nzchar(p$forest %||% ""); stp[["write"]] <- stp[["analysis"]] && wr_done(p$writing)
  cur <- names(stp)[!stp][1]; if (is.na(cur)) cur <- "write"
  due <- p$deadline %||% ""; goal <- if (is.na(p$goal %||% NA)) 0L else as.integer(p$goal)
  tk <- list()
  # tasks given out in the Overview: a task given to someone else leaves your list, and its own due date wins
  ptk <- if (exists("ov_task_cols")) ov_task_cols(p$tasks) else p$tasks; asg <- if (!is.null(ptk$key)) ptk[nzchar(ptk$key), , drop = FALSE] else ptk[0, , drop = FALSE]
  add <- function(text, step, due = "", today = FALSE, key = "") { i <- if (nzchar(key)) match(key, asg$key) else NA
    own <- FALSE; if (!is.na(i)) { if (nzchar(asg$who[i]) && !identical(asg$who[i], me)) return(invisible()); if (nzchar(asg$due[i])) { due <- asg$due[i]; own <- TRUE } }
    tk[[length(tk) + 1]] <<- list(text = text, step = step, due = due, today = today, own = own) }
  if (!has) add("Import your search results", "search")
  if (c$pending_groups > 0) add(sprintf("Review %d duplicate %s", c$pending_groups, if (c$pending_groups == 1) "group" else "groups"), "screen", due, key = "dups")
  if (left > 0) { if (goal > 0 && today < goal) add(sprintf("Screen %d records, your daily goal", min(goal - today, left)), "screen", "today", TRUE, key = "ta")
                  else add(sprintf("Screen %s more %s", format(left, big.mark = ","), if (left == 1) "record" else "records"), "screen", due, key = "ta") }
  if (conflicts > 0) add(sprintf("Resolve %d screening %s", conflicts, if (conflicts == 1) "conflict" else "conflicts"), "screen", due, key = "conf")
  if (pend_ft > 0) add(sprintf("Read %d full %s", pend_ft, if (pend_ft == 1) "text" else "texts"), "ft", due, key = "ft")
  if (stp[["ft"]] && nrow(p$outcomes) == 0) add("Define the first outcome", "data", due, key = "outcome")
  if (length(ma) && nrow(p$outcomes) && with_n < length(ma)) { k <- length(ma) - with_n; add(sprintf("Fill in the numbers for %d %s", k, if (k == 1) "study" else "studies"), "data", due, key = "data") }
  ct <- ptk; if (nrow(ct)) for (i in which(!ct$done & !nzchar(ct$key %||% rep("", nrow(ct))))) { if (nzchar(ct$who[i] %||% "") && !identical(ct$who[i], me)) next
    st0 <- unname(BC_TASK_STEP[ct$step[i]]); add(ct$text[i], if (is.na(st0)) "screen" else st0, if (nzchar(ct$due[i] %||% "")) ct$due[i] else due)
    if (nzchar(ct$due[i] %||% "")) tk[[length(tk)]]$own <- TRUE }
  list(id = p$project_id, name = if (nzchar(p$name %||% "")) p$name else "Untitled review", desc = p$desc %||% "", file = file,
       n = n, done = done, left = left, today = today, goal = goal, included = length(c$included_ids), outcomes = nrow(p$outcomes), with_n = with_n, ma = length(ma),
       steps = stp, cur = cur, tasks = tk, deadline = due, reviewers = { rv <- setdiff(unlist(p$reviewers), "(resolved)"); if (length(rv)) rv else me }, me = me,
       type = trimws(p$q$review_type %||% ""), team = trimws(p$q$team %||% ""), practice = grepl("^Example review", p$name %||% ""))
}

bc_steps_ui <- function(s, labels = TRUE) {
  k <- names(BC_STEPS)
  tagList(div(class = "bc-steps", lapply(k, function(x) tags$i(class = if (isTRUE(s$steps[[x]])) "d" else if (identical(x, s$cur)) "c" else NULL))),
          if (labels) div(class = "bc-steplab", lapply(k, function(x) if (identical(x, s$cur)) tags$b(BC_STEPS[[x]]) else span(BC_STEPS[[x]]))))
}
bc_go_js <- function(id, step) { g <- BC_GO[[step]] %||% c("overview", ""); scr_js("hub_go", sprintf("{id: '%s', mode: '%s', tab: '%s', r: Math.random()}", id, g[1], g[2])) }
bc_open_js <- function(id) scr_js("hub_open", sprintf("{id: '%s', r: Math.random()}", id))
bc_av <- function(name, you = FALSE) span(class = paste("bc-av", if (you) "you"), title = name, toupper(substr(gsub("[^A-Za-z]", "", name), 1, 2)))
bc_due <- function(due, today = FALSE) {
  cal <- bc_icon("M4 5h16v15H4zM4 9.5h16M8.5 3v4M15.5 3v4")
  if (today || identical(due, "today")) return(span(class = "bc-due d-today", cal, "Due today"))
  d <- if (nzchar(due %||% "")) tryCatch(as.Date(due), error = function(e) NA) else NA; if (is.na(d)) return(span(class = "bc-due d-none", cal, "No date"))
  dd <- as.integer(d - Sys.Date()); lab <- paste0(c("Sun","Mon","Tue","Wed","Thu","Fri","Sat")[as.POSIXlt(d)$wday + 1], ", ", month.abb[as.POSIXlt(d)$mon + 1], " ", as.POSIXlt(d)$mday)
  if (dd < 0) span(class = "bc-due d-late", cal, sprintf("Overdue · was due %s", lab)) else if (dd == 0) span(class = "bc-due d-today", cal, "Due today")
  else if (dd <= 7) span(class = "bc-due d-soon", cal, paste("Due", lab)) else span(class = "bc-due d-later", cal, paste("Due", lab))
}

# ---------------------------------------------------------------- the set-up of a new review (one page, six sections)
bc_setup_ui <- function() {
  chips <- function(group, opts, on = character(), multi = TRUE) div(class = "bc-chips", `data-group` = group, `data-multi` = if (multi) "1" else "0",
    lapply(opts, function(o) tags$button(type = "button", class = paste("bc-ch", if (o %in% on) "on"), `data-v` = o, o)))
  fld <- function(label, ..., hint = NULL, key = NULL) div(class = "bc-fld", `data-key` = key, tags$label(label, if (!is.null(hint)) tags$small(paste0(" · ", hint))), ...)
  inp <- function(id, ph = "", type = "text") tags$input(id = id, type = type, class = "bc-in", placeholder = ph, autocomplete = "off")
  sec <- function(id, n, title, lead, ...) div(class = "bc-card bc-sec", id = paste0("bcs-", id), tags$h3(paste(n, "·", title)), p(class = "bc-lead", lead), ...)
  oc_row <- function() div(class = "bc-orow", inp("", "Outcome, e.g. All-cause mortality"),
    tags$select(class = "bc-in", tags$option("Primary"), tags$option("Secondary")),
    tags$select(class = "bc-in", tags$option("Binary"), tags$option("Continuous"), tags$option("Time to event"), tags$option("Proportion")),
    tags$button(type = "button", class = "bc-x", title = "Remove", `aria-label` = "Remove this outcome", "×"))
  div(class = "bc-setup",
    div(class = "bc-toc", span(class = "bc-eyebrow", "New review"),
      lapply(list(c("q", "Question"), c("p", "PICOT"), c("s", "Studies"), c("a", "Analysis"), c("ai", "For the AI"), c("t", "Team and dates")),
             function(x) tags$button(type = "button", class = paste("bc-toc-a", if (x[1] == "q") "on"), `data-sec` = x[1], span(x[2]), tags$i(class = "bc-mark")))),
    div(class = "bc-form",
      sec("q", 1, "Question", "A name for the review and the question it answers.",
        fld("Name", inp("bcq_name", "e.g. PCI versus CABG in chronic total occlusion"), key = "name"),
        fld("Review question", tags$textarea(id = "bcq_question", class = "bc-in", rows = 2, placeholder = "In adults with ..., does ... compared with ... change ...?"), hint = "one sentence", key = "question"),
        fld("Type of review", chips("type", c("Intervention", "Diagnostic accuracy", "Prognosis", "Prevalence", "Exposure or risk factor"), "Intervention", FALSE)),
        fld("Protocol", inp("bcq_prospero", "PROSPERO number, e.g. CRD42026..."), hint = "optional")),
      sec("p", 2, "PICOT", "The words that define your question. The AI uses them to screen and to find the right numbers. Separate words with commas.",
        div(class = "bc-g2", fld("Population", inp("bcq_p", "adults, chronic total occlusion, CTO"), key = "p"), fld("Intervention", inp("bcq_i", "PCI, percutaneous coronary intervention"), key = "i"),
            fld("Comparator", inp("bcq_c", "CABG, coronary artery bypass"), key = "c"), fld("Time", inp("bcq_time", "e.g. at least 12 months"), hint = "follow-up")),
        fld("Outcomes", div(class = "bc-outcomes", oc_row()), tags$button(type = "button", class = "bc-add", "+ Add an outcome"), hint = "name, role and type of data", key = "outcomes")),
      sec("s", 3, "Studies", "Which studies count. The AI screens against these rules and tells you which one a record breaks.",
        fld("Study designs to include", chips("designs", c("Randomized trials", "Cohort studies", "Case-control", "Cross-sectional", "Single-arm")), key = "designs"),
        fld("Leave out", inp("bcq_x", "case reports, reviews, children, animal studies"), hint = "separate with commas"),
        div(class = "bc-g2", fld("Languages", inp("bcq_lang", "English, Portuguese, Spanish")), fld("Years", inp("bcq_years", "e.g. 2000 to 2026")),
            fld("Minimum sample size", inp("bcq_minn", "e.g. 20 patients per group"), hint = "optional"), fld("Setting", inp("bcq_setting", "e.g. hospital, primary care"), hint = "optional"))),
      sec("a", 4, "Analysis", "The meta-analysis you plan. It decides which numbers the AI collects and how the forest plot is set up.",
        fld("Meta-analysis", chips("ma", c("Two groups compared", "Single proportions", "Hazard ratios from curves", "Diagnostic accuracy")), key = "ma"),
        div(class = "bc-g2", fld("Main effect measure", chips("measure", c("Risk ratio", "Odds ratio", "Risk difference", "Mean difference", "Standardized mean difference", "Hazard ratio"), multi = FALSE), key = "measure"),
            fld("Model", chips("model", c("Random effects", "Common effect"), "Random effects", FALSE))),
        div(class = "bc-g2", fld("Planned subgroups", inp("bcq_sub", "e.g. diabetes, multivessel disease")), fld("Sensitivity analyses", chips("sens", c("Leave-one-out", "Without high risk of bias"), c("Leave-one-out")))),
        fld("Risk-of-bias tool", chips("rob", c("RoB 2 for trials", "ROBINS-I for cohorts")))),
      sec("ai", 5, "For the AI", "How the AI reads each paper: the values it pulls out and the rules it follows. Every value it finds comes with the sentence and the page.",
        fld("Values to pull from each study", chips("pull", c("Events and totals", "Means and SDs", "Hazard ratio with CI", "Kaplan-Meier figure", "Medians and IQR", "Follow-up length", "Baseline characteristics", "Adverse events")), key = "pull"),
        fld("When a paper reports several time points", chips("timepoint", c("Use the longest follow-up", "Use the time closest to the one in the PICOT", "Ask me"), "Ask me", FALSE)),
        fld("Definitions the AI should follow", tags$textarea(id = "bcq_defs", class = "bc-in", rows = 2, placeholder = "e.g. MACCE = death, myocardial infarction, stroke or repeat revascularisation")),
        div(class = "bc-g2", fld("Words to highlight in abstracts", inp("bcq_k", "e.g. propensity, long-term")), fld("When the AI is unsure", chips("unsure", c("Flag it for me", "Leave it blank"), "Flag it for me", FALSE)))),
      sec("t", 6, "Team and dates", "Who works on the review, what each person does and by when. You can skip this and work alone.",
        fld("Colleagues", div(class = "bc-team", div(class = "bc-trow", inp("", "email of a colleague", "email"),
              tags$select(class = "bc-in", tags$option("Screening, second reviewer"), tags$option("Data collection"), tags$option("Risk of bias and GRADE"), tags$option("Statistics"), tags$option("Writing")),
              tags$button(type = "button", class = "bc-x", title = "Remove", `aria-label` = "Remove this colleague", "×"))),
            tags$button(type = "button", class = "bc-add bc-add-t", "+ Add a colleague"), hint = "they are saved with the review; invitations by email arrive with the online release"),
        fld("Deadlines", div(class = "bc-dgrid", span("Screening done"), inp("bcq_d_screen", "", "date"), span("Data collection done"), inp("bcq_d_data", "", "date"),
            span("Analysis and GRADE"), inp("bcq_d_analysis", "", "date"), span("Manuscript"), inp("bcq_d_write", "", "date")), hint = "optional"),
        fld("Daily screening goal", inp("bcq_goal", "e.g. 120", "number"), hint = "records a day, optional"))),
    div(class = "bc-brief",
      span(class = "bc-eyebrow", "For the AI"), tags$h4(span(id = "bc_ready", "Brief 0% ready")), div(class = "bc-meter", tags$i(id = "bc_meter")),
      div(class = "bc-checks", id = "bc_checks"),
      p(class = "bc-note", "You can create the review now and finish this later; the AI will work with what you filled in."),
      tags$button(type = "button", class = "bc-create", id = "bc_create_btn", "Create the review →"),
      tags$button(type = "button", class = "bc-cancel-btn", `data-bc` = "home", "Cancel")))
}

# the set-up as plain text, read by the AI before it screens or reads a paper
bc_brief <- function(s) {
  g <- function(k) { v <- s[[k]]; if (is.null(v)) "" else trimws(paste(unlist(v), collapse = ", ")) }
  oc <- s$outcomes; ocs <- if (length(oc)) paste(vapply(oc, function(o) sprintf("%s (%s, %s)", o$name %||% "", tolower(o$role %||% ""), tolower(o$type %||% "")), ""), collapse = "; ") else ""
  parts <- c(
    if (nzchar(g("type"))) paste("Type of review:", g("type")),
    if (nzchar(g("time"))) paste("Follow-up:", g("time")),
    if (nzchar(ocs)) paste("Outcomes:", ocs),
    if (nzchar(g("designs"))) paste("Study designs to include:", g("designs")),
    if (nzchar(g("lang"))) paste("Languages:", g("lang")), if (nzchar(g("years"))) paste("Years:", g("years")),
    if (nzchar(g("minn"))) paste("Minimum sample size:", g("minn")), if (nzchar(g("setting"))) paste("Setting:", g("setting")),
    if (nzchar(g("ma"))) paste("Planned meta-analysis:", g("ma")), if (nzchar(g("measure"))) paste("Main effect measure:", g("measure")),
    if (nzchar(g("pull"))) paste("Values to pull from each study:", g("pull")),
    if (nzchar(g("timepoint"))) paste("When a paper reports several time points:", g("timepoint")),
    if (nzchar(g("defs"))) paste("Definitions:", g("defs")),
    if (nzchar(g("unsure"))) paste("When unsure:", g("unsure")))
  paste(parts, collapse = "\n")
}
