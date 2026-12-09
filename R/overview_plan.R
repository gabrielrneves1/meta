OV_APP_STEPS <- c("Protocol", "Search strategy", "Screening", "Data collection", "Risk of bias", "Analysis", "GRADE", "Evidence", "Writing")
# The Overview's Today, Plan, Team (people), Progress (steps) and Results (outcomes still to define) tabs.
# Tasks: the automatic ones come from where the review stands; the ones people add are rows of S$tasks.
# A row with a key holds who does an automatic task, by when and a note; a row without a key is a task someone added.
# The people are the owner plus the colleagues kept in the set-up (S$q$setup_json$team); the date of each group of
# steps is kept there too (d_screen, d_data, d_analysis, d_write), as the set-up of a new review writes them.

OV_LANES <- list(
  list(id = "screen", name = "Screening", steps = c("import", "screen"), date = "d_screen", add = "screen"),
  list(id = "data", name = "Full text, data and quality", steps = c("ft", "data", "quality"), date = "d_data", add = "ft"),
  list(id = "analysis", name = "Analysis and GRADE", steps = c("analysis", "grade"), date = "d_analysis", add = "analysis"),
  list(id = "write", name = "Writing and reporting", steps = c("report", "write"), date = "d_write", add = "report"))
OV_ROLES <- c("Second reviewer", "Statistician", "Content expert", "Co-author", "Supervisor", "Other")

ov_lane_of <- function(step) { for (l in OV_LANES) if (step %in% l$steps) return(l$id); "screen" }
ov_lane <- function(id) Filter(function(l) identical(l$id, id), OV_LANES)[[1]]

# the task table with its newer columns (older projects have only id, step, text and done)
ov_task_cols <- function(t) {
  if (is.null(t) || !nrow(t)) t <- ov_blank_tasks()
  for (k in c("key", "who", "due", "note")) { v <- t[[k]]; v <- if (is.null(v)) rep("", nrow(t)) else as.character(v); v[is.na(v)] <- ""; t[[k]] <- v }
  t
}
ov_setup <- function(q) { j <- q$setup_json %||% ""; if (!nzchar(j)) return(list()); tryCatch(jsonlite::fromJSON(j, simplifyVector = FALSE), error = function(e) list()) }
ov_setup_json <- function(st) as.character(jsonlite::toJSON(st, auto_unbox = TRUE, null = "null"))
ov_ini <- function(x) { w <- strsplit(trimws(gsub("@.*", "", x %||% "")), "[ ._-]+")[[1]]; w <- w[nzchar(w)]
  if (!length(w)) return("?"); toupper(if (length(w) > 1) paste0(substr(w[1], 1, 1), substr(w[length(w)], 1, 1)) else substr(w[1], 1, 2)) }
ov_dfmt <- function(d) { x <- suppressWarnings(as.Date(d)); if (length(d) != 1 || is.na(x)) "" else format(x, "%d %b %Y") }
ov_late <- function(t) nzchar(t$due) && t$state != "done" && isTRUE(suppressWarnings(as.Date(t$due)) < Sys.Date())

# outcomes named in the PICOT that are not yet defined in Data collection
ov_picot_missing <- function(o, defined) {
  w <- trimws(unlist(strsplit(o %||% "", "[,;\n]"))); w <- w[nchar(w) > 2]
  d <- tolower(trimws(as.character(defined %||% character()))); d <- d[nzchar(d)]
  if (!length(w)) return(character())
  w[!vapply(tolower(w), function(x) any(startsWith(d, substr(x, 1, 8)) | startsWith(x, substr(d, 1, 8))), TRUE)]
}

ov2_server <- function(input, output, session, ctx, st, checklist, rb_done_rows) {
  S <- ctx$S; me <- ctx$me
  `%||%` <- function(a, b) if (is.null(a) || (length(a) == 1 && is.na(a))) b else a
  fmt <- function(x) format(x, big.mark = ",")
  my_name <- reactive({ u <- tryCatch(ctx$user()$name, error = function(e) NULL); if (length(u) == 1 && nzchar(u %||% "")) u else me() })

  # ---- the people of this review
  people <- reactive({
    st0 <- ov_setup(S$q); rows <- list(list(key = me(), name = my_name(), role = "Owner", email = "", you = TRUE, team = FALSE))
    for (t in st0$team %||% list()) { if (!is.list(t)) next; nm <- trimws(t$name %||% ""); em <- trimws(t$email %||% ""); k <- if (nzchar(nm)) nm else em
      if (!nzchar(k) || k %in% vapply(rows, `[[`, "", "key")) next
      rows[[length(rows) + 1]] <- list(key = k, name = k, role = t$role %||% "Colleague", email = em, you = FALSE, team = TRUE) }
    for (r in setdiff(S$reviewers, c(me(), "(resolved)", vapply(rows, `[[`, "", "key")))) rows[[length(rows) + 1]] <- list(key = r, name = r, role = "Reviewer", email = "", you = FALSE, team = FALSE)
    for (i in seq_along(rows)) rows[[i]]$col <- (i - 1) %% 4
    rows })
  person <- function(k) { for (p in people()) if (identical(p$key, k)) return(p); if (nzchar(k %||% "")) list(key = k, name = k, role = "", you = FALSE, col = 3) else NULL }
  av <- function(k, sm = TRUE) { p <- person(k); if (is.null(p)) return(span(class = paste("ov2-av none", if (sm) "sm"), "+"))
    span(class = paste0("ov2-av c", p$col, if (isTRUE(p$you)) " you", if (sm) " sm"), title = p$name, ov_ini(p$name)) }
  who_name <- function(k) { p <- person(k); if (is.null(p)) "Nobody yet" else if (isTRUE(p$you)) "You" else p$name }

  # ---- every task, automatic and added
  tasks_all <- reactive({
    s <- st(); c <- s$c; left <- s$n - s$done; no <- s$no; tk <- ov_task_cols(S$tasks)
    asg <- tk[nzchar(tk$key), , drop = FALSE]
    A <- function(key, step, txt, state = "todo", go = NULL, sub = "", act = FALSE, pct = NA_integer_) { i <- match(key, asg$key)
      list(key = key, step = step, lane = ov_lane_of(step), txt = txt, state = state, go = go, sub = sub, act = act, pct = pct, auto = TRUE, id = NA_integer_,
           who = if (is.na(i)) "" else asg$who[i], due = if (is.na(i)) "" else asg$due[i], note = if (is.na(i)) "" else asg$note[i]) }
    nq <- length(rb_done_rows()); nma <- length(s$ma); ng <- min(ov_grade_rated(S$grade), no); und <- ov_picot_missing(S$q$o, S$outcomes$name)
    two <- length(s$other) > 0 || length(people()) > 1
    L <- list(
      A("imp", "import", if (s$has) sprintf("Import %s records", fmt(c$identified)) else "Import your records", if (s$has) "done" else "todo", ov_go("screen", "import"),
        if (s$has) sprintf("%d %s", nrow(S$sources), if (nrow(S$sources) == 1) "source" else "sources") else "Your search results from each database", act = !s$has),
      if (s$has && c$pending_groups > 0) A("dups", "import", sprintf("Review %d duplicate %s", c$pending_groups, if (c$pending_groups == 1) "group" else "groups"), "todo", ov_go("screen", "dups"), "Merge the copies or keep them apart", act = TRUE),
      if (s$n) A("ta", "screen", if (left > 0) sprintf("Screen %s more %s", fmt(left), if (left == 1) "record" else "records") else "Screen every record", if (left > 0) "todo" else "done", ov_go("screen", "ta"),
        sprintf("Title & abstract · %s of %s", fmt(s$done), fmt(s$n)), act = left > 0, pct = floor(100 * s$done / s$n)),
      if (c$ta[["conflict"]] > 0) A("conf", "screen", sprintf("Resolve %d %s", c$ta[["conflict"]], if (c$ta[["conflict"]] == 1) "conflict" else "conflicts"), "todo", ov_go("screen", "ta", NULL, "conflict"), "The reviewers disagree on these records", act = TRUE),
      A("r2", "screen", "Add a second reviewer", if (two) "done" else "todo", ov_go(NULL, NULL, "team"), "Two people screening blind is the standard for a systematic review"),
      if (c$to_full_text > 0) { rd <- c$to_full_text - s$pend_ft
        A("ft", "ft", if (s$pend_ft > 0) sprintf("Read %d full %s", s$pend_ft, if (s$pend_ft == 1) "text" else "texts") else "Read every full text", if (s$pend_ft > 0) "todo" else "done", ov_go("screen", "ft"),
          sprintf("%d of %d done", rd, c$to_full_text), act = s$pend_ft > 0, pct = floor(100 * rd / c$to_full_text)) }
      else A("ft", "ft", "Read the full texts", "lock", sub = "Needs records included at title and abstract"),
      A("outcome", "data", "Define the first outcome", if (no) "done" else if (!nma) "lock" else "todo", ov_go("collect"), if (no) sprintf("%d defined", no) else if (!nma) "Needs included studies" else "In Data collection", act = !no && nma > 0),
      if (no > 0 && length(und)) A("oc_more", "data", sprintf("Define %d more %s from your PICOT", length(und), if (length(und) == 1) "outcome" else "outcomes"), "todo", ov_go("collect"), paste(utils::head(und, 3), collapse = ", ")),
      if (no == 0) A("data", "data", "Fill in the numbers", "lock", sub = "Needs an outcome")
      else A("data", "data", "Fill in the numbers", if (nma > 0 && s$rows_in >= nma) "done" else "todo", ov_go("collect"), sprintf("%d of %d studies", s$rows_in, nma), act = TRUE, pct = if (nma) floor(100 * min(s$rows_in, nma) / nma) else NA_integer_),
      if (!nma) A("rob", "quality", "Assess the risk of bias", "lock", sub = "Needs included studies")
      else A("rob", "quality", "Assess the risk of bias", if (nq >= nma) "done" else "todo", ov_go("review"), sprintf("%d of %d studies", min(nq, nma), nma), pct = floor(100 * min(nq, nma) / nma)),
      if (s$rows_in < 2) A("forest", "analysis", "Run the forest plot", "lock", sub = "Needs numbers from 2 studies")
      else A("forest", "analysis", "Run the forest plot", if (nzchar(S$fp %||% "")) "done" else "todo", ov_go("forest"), "The pooled effect and its heterogeneity", act = TRUE),
      if (s$rows_in < 2) A("grade", "grade", "Rate the certainty with GRADE", "lock", sub = "Needs the forest plot")
      else A("grade", "grade", "Rate the certainty with GRADE", if (no > 0 && ng >= no) "done" else "todo", ov_go("grade"), sprintf("%d of %d %s rated", ng, no, if (no == 1) "outcome" else "outcomes")),
      A("picot", "report", "Write the PICOT question", if (s$qfill) "done" else "todo", ov_go("protocol"), "In Protocol, section 2 (the same PICOT as Screening)"),
      A("prospero", "report", "Add the PROSPERO number", if (s$pros) "done" else "todo", ov_go(NULL, NULL, "rep"), "In Reporting, under Review question"),
      A("write", "report", "Write the manuscript", "todo", ov_go("write"), "Methods can start now; results follow the analysis"))
    L <- Filter(Negate(is.null), L)
    cu <- tk[!nzchar(tk$key), , drop = FALSE]
    for (i in seq_len(nrow(cu))) L[[length(L) + 1]] <- list(key = paste0("c", cu$id[i]), step = cu$step[i], lane = ov_lane_of(cu$step[i]), txt = cu$text[i], state = if (cu$done[i]) "done" else "todo",
      go = NULL, sub = "Added task", act = FALSE, pct = NA_integer_, auto = FALSE, id = cu$id[i], who = cu$who[i], due = cu$due[i], note = cu$note[i])
    L })
  open_tasks <- reactive(Filter(function(t) t$state != "done", tasks_all()))
  lane_due <- function(id) { st0 <- ov_setup(S$q); d <- st0[[ov_lane(id)$date]] %||% ""; if (is.list(d)) "" else as.character(d) }

  # ---- the steps of the review (Progress, header and Today)
  steps <- reactive({
    s <- st(); c <- s$c; no <- s$no; nq <- length(rb_done_rows()); nma <- length(s$ma); ng <- min(ov_grade_rated(S$grade), no)
    rd <- c$to_full_text - s$pend_ft
    ev <- S$ev_st; ev <- if (is.null(ev) || !nrow(ev)) ev else ev[ev$kind == "review", , drop = FALSE]; nev <- if (is.null(ev)) 0L else nrow(ev); nevc <- if (nev) sum(ev$confirmed %in% TRUE) else 0L
    prd <- isTRUE(tryCatch(ctx$pr$done(), error = function(e) FALSE)); prs <- isTRUE(tryCatch(ctx$pr$started(), error = function(e) FALSE))
    runs <- tryCatch(ctx$sr$runs(), error = function(e) list()); srs <- isTRUE(tryCatch(ctx$sr$started(), error = function(e) FALSE))
    rsub <- if (length(runs)) { r <- runs[[length(runs)]]; sprintf("%d %s, last on %s", length(runs), if (length(runs) == 1) "search run" else "searches run", sr_day(r$at)) } else if (srs) "Strategy started, no search marked as used" else "Not started"
    L <- list(
      list(n = "Protocol", go = ov_go("protocol"), done = prd, pct = if (prd) 100 else 0, sub = if (prd) "Question, PICOT and criteria filled in" else if (prs) "Started" else "Not started"),
      list(n = "Search strategy", go = ov_go("search"), done = length(runs) > 0, pct = if (length(runs)) 100 else 0, sub = rsub),
      list(n = "Import", go = ov_go("screen", "import"), done = s$has, pct = if (s$has) 100 else 0, sub = if (s$has) sprintf("%d %s", nrow(S$sources), if (nrow(S$sources) == 1) "source" else "sources") else "No records yet"),
      list(n = "Duplicates", go = ov_go("screen", "dups"), done = s$has && c$pending_groups == 0, pct = if (s$has && c$pending_groups == 0) 100 else 0, sub = if (!s$has) "–" else if (c$pending_groups) sprintf("%d groups left", c$pending_groups) else sprintf("%s removed", fmt(c$removed))),
      list(n = "Title & abstract", go = ov_go("screen", "ta"), done = s$ta_done, pct = if (s$n) floor(100 * s$done / s$n) else 0, sub = if (s$n) sprintf("%d%% · %s left", floor(100 * s$done / s$n), fmt(s$n - s$done)) else "–"),
      list(n = "Full text", go = ov_go("screen", "ft"), done = s$ft_done, pct = if (c$to_full_text) floor(100 * rd / c$to_full_text) else 0, sub = if (c$to_full_text) (if (s$pend_ft) sprintf("%d to read", s$pend_ft) else "all read") else "nothing yet"),
      list(n = "Data", go = ov_go("collect"), done = no > 0 && nma > 0 && s$rows_in >= nma, pct = if (nma && no) floor(100 * min(s$rows_in, nma) / nma) else 0, sub = sprintf("%d %s", no, if (no == 1) "outcome" else "outcomes")),
      list(n = "Risk of bias", go = ov_go("review"), done = nma > 0 && nq >= nma, pct = if (nma) floor(100 * min(nq, nma) / nma) else 0, sub = if (nma) sprintf("%d of %d", min(nq, nma), nma) else "not started"),
      list(n = "Analysis", go = ov_go("forest"), done = s$rows_in >= 2 && nzchar(S$fp %||% ""), pct = if (s$rows_in >= 2 && nzchar(S$fp %||% "")) 100 else 0, lock = s$rows_in < 2, sub = if (s$rows_in < 2) "needs data" else if (nzchar(S$fp %||% "")) "forest plot saved" else "ready to run"),
      list(n = "GRADE", go = ov_go("grade"), done = no > 0 && ng >= no && s$rows_in >= 2, pct = if (no) floor(100 * ng / no) else 0, lock = s$rows_in < 2, sub = if (s$rows_in < 2) "needs analysis" else sprintf("%d of %d rated", ng, no)),
      list(n = "Evidence", go = ov_go("evidence"), done = nev > 0 && nevc >= nev, pct = if (nev) floor(100 * nevc / nev) else 0, sub = if (nev) sprintf("%d of %d cards confirmed", nevc, nev) else "no studies yet"),
      list(n = "Writing", go = ov_go("write"), done = FALSE, pct = 0, sub = "any time"))
    app <- c(1, 2, 3, 3, 3, 3, 4, 5, 6, 7, 8, 9)
    for (i in seq_along(L)) { L[[i]]$app <- app[i]; L[[i]]$lab <- if (app[i] == 3) paste0("Screening: ", L[[i]]$n) else OV_APP_STEPS[app[i]] }
    cur <- setdiff(which(!vapply(L, `[[`, TRUE, "done")), if (s$has) 1:2)[1]; if (is.na(cur)) cur <- length(L)   # a review with records already imported is not sent back to the protocol
    list(L = L, cur = cur) })

  # ---- the header: one quiet line
  output$ov_head <- renderUI({
    sp <- steps(); np <- length(people()); pr <- trimws(S$prospero %||% "")
    div(class = "ov2-head",
      div(class = "ov2-eye", "REVIEW OVERVIEW"), tags$h1(S$name),
      div(class = "ov2-meta", if (nzchar(pr)) span("PROSPERO ", tags$b(pr)), if (nzchar(pr)) span(class = "sep", "·"),
        span(tags$b(np), if (np == 1) " person" else " people"), span(class = "sep", "·"),
        span(HTML(sprintf("Step <b>%d of 9</b>: %s", sp$L[[sp$cur]]$app, htmltools::htmlEscape(sp$L[[sp$cur]]$lab)))), span(class = "sep", "·"),
        tags$button(type = "button", class = "ov2-lnk", onclick = scr_js("ov_rename", "Math.random()"), "Rename")))
  })

  # where the person stopped, for the Continue button of the screening task
  resume_js <- function() { l <- S$last; if (!identical(l$mode, "screen")) return(NULL); tab <- l$tab %||% "ta"; a <- st()$a
    pos <- if (!is.null(l$rid) && !is.na(l$rid)) match(l$rid, a$id) else NA
    list(js = ov_go("screen", tab, NULL, NULL, if (identical(tab, "ta") && !is.na(pos)) l$rid else NULL), pos = pos, tab = tab) }

  # ---------------------------------------------------------------- TODAY
  output$ov_today <- renderUI({
    T <- open_tasks(); mk <- me(); sp <- steps(); s <- st()
    dueo <- function(L) L[order(vapply(L, function(t) { d <- suppressWarnings(as.Date(t$due)); if (length(t$due) != 1 || is.na(d)) Inf else as.numeric(d) }, 0))]
    mine <- dueo(Filter(function(t) identical(t$who, mk) && t$state == "todo", T))
    nobody_now <- Filter(function(t) !nzchar(t$who) && t$state == "todo" && isTRUE(t$act), T)
    focus <- if (length(mine)) mine[[1]] else if (length(nobody_now)) nobody_now[[1]] else NULL
    rest <- if (length(mine) && !is.null(focus)) Filter(function(t) !identical(t$key, focus$key), mine) else mine
    others <- dueo(Filter(function(t) nzchar(t$who) && !identical(t$who, mk), T))
    unass <- Filter(function(t) !nzchar(t$who), T); late <- Filter(ov_late, T)
    nd <- sum(vapply(OV_LANES, function(l) nzchar(lane_due(l$id)), TRUE))
    fcard <- if (is.null(focus)) div(class = "ov2-focus", div(class = "ov2-k", "TODAY"), tags$h2("Nothing waiting for you"), div(class = "ov2-q", "Every open task has someone on it, or the review is done. Open the plan to see the rest."),
        div(class = "ov2-row", tags$button(type = "button", class = "ov2-go", onclick = ov_go(NULL, NULL, "plan"), "Open the plan")))
      else { rj <- if (identical(focus$key, "ta")) resume_js() else NULL
        div(class = "ov2-focus",
          div(class = "ov2-k", if (identical(focus$who, mk)) "YOUR TASK TODAY" else "NEXT STEP OF THE REVIEW"), tags$h2(focus$txt),
          div(class = "ov2-q", paste0(focus$sub, if (!is.null(rj) && !is.na(rj$pos)) sprintf(". You stopped at record %d.", rj$pos) else "")),
          if (!is.na(focus$pct)) tagList(div(class = "ov2-bar big", tags$i(style = sprintf("width:%d%%", focus$pct))), div(class = "ov2-q", sprintf("%d%% done", focus$pct),
            if (nzchar(focus$due)) span(class = if (ov_late(focus)) "late" else "", sprintf(" · due %s", ov_dfmt(focus$due))))),
          if (nzchar(focus$note)) div(class = "ov2-note", tags$b("Note: "), focus$note),
          div(class = "ov2-row",
            if (!is.null(focus$go)) tags$button(type = "button", class = "ov2-go", onclick = if (!is.null(rj)) rj$js else focus$go, if (!is.na(focus$pct) && focus$pct > 0) "Continue" else "Start"),
            if (!nzchar(focus$who)) tags$button(type = "button", class = "ov2-btn", onclick = ov_inp("ov_task_edit", sprintf("{k:'%s',r:Math.random()}", focus$key)), "Assign"),
            tags$button(type = "button", class = "ov2-lnk", onclick = ov_go(NULL, NULL, "plan"), "See the whole plan"))) }
    row <- function(t) div(class = "ov2-mini", av(t$who), div(class = "t", tags$b(t$txt), span(paste0(who_name(t$who), if (nzchar(t$due)) paste(" · due", ov_dfmt(t$due)) else ""))),
      if (ov_late(t)) span(class = "ov2-pill crim", "Late"), tags$button(type = "button", class = "ov2-lnk", onclick = ov_inp("ov_task_edit", sprintf("{k:'%s',r:Math.random()}", t$key)), "Edit"))
    item <- function(n, ttl, sub, lab, js, hot = FALSE) div(class = "ov2-mini", span(class = paste("ov2-nb", if (hot) "hot"), n), div(class = "t", tags$b(ttl), span(sub)), tags$button(type = "button", class = "ov2-lnk", onclick = js, lab))
    cur <- sp$L[[sp$cur]]; pct_all <- floor(100 * sum(vapply(sp$L, function(z) isTRUE(z$done), TRUE)) / length(sp$L))
    div(class = "ov2-g21",
      div(fcard,
        div(class = "ow-card ov2-mt", div(class = "ov2-ch", tags$h2("Also assigned to you")),
          if (length(rest)) lapply(rest, row) else div(class = "ov2-q", "Nothing else. Tasks given to you in Plan appear here, the ones due soonest first.")),
        if (length(others)) div(class = "ow-card ov2-mt", div(class = "ov2-ch", tags$h2("With your team")), lapply(utils::head(others, 5), row),
          if (length(others) > 5) tags$button(type = "button", class = "ov2-lnk", onclick = ov_go(NULL, NULL, "plan"), sprintf("%d more in the plan", length(others) - 5)))),
      div(class = "ov2-col",
        div(class = "ow-card", div(class = "ov2-ch", tags$h2("Needs a decision")),
          item(length(unass), if (length(unass) == 1) "Task with nobody on it" else "Tasks with nobody on them", "Give each one a person and a date", "Assign", paste0(ov_inp("ov_pf", "'none'"), ";", ov_go(NULL, NULL, "plan")), length(unass) > 0),
          if (length(late)) item(length(late), if (length(late) == 1) "Late task" else "Late tasks", "Past their due date", "See", paste0(ov_inp("ov_pf", "'late'"), ";", ov_go(NULL, NULL, "plan")), TRUE),
          item(sprintf("%d/4", nd), "Step deadlines set", if (nd) "Late tasks show here" else "Add dates and Ponderis marks what is late", "Set dates", ov_go(NULL, NULL, "plan"), FALSE),
          item(length(people()), if (length(people()) == 1) "Person on this review" else "People on this review", if (length(people()) == 1) "A second reviewer makes screening blind and double" else "Roles and work in Team", if (length(people()) == 1) "Invite" else "Team", ov_go(NULL, NULL, "team"), FALSE)),
        div(class = "ow-card", div(class = "ov2-ch", tags$h2("Where the review is"), tags$button(type = "button", class = "ov2-lnk r", onclick = ov_go(NULL, NULL, "prog"), "Details")),
          div(class = "ov2-q", sprintf("Step %d of 9 · %s", cur$app, cur$lab)), div(class = "ov2-bar", tags$i(style = sprintf("width:%d%%", pct_all))),
          div(class = "ov2-q", style = "margin-top:8px", sprintf("%d %s in the review, %d in the meta-analysis · %d %s defined", s$c$ft[["include"]], if (s$c$ft[["include"]] == 1) "study" else "studies", length(s$ma), s$no, if (s$no == 1) "outcome" else "outcomes")))))
  })

  # ---------------------------------------------------------------- PLAN
  pv <- reactiveVal("step"); pf <- reactiveVal("all")
  observeEvent(input$ov_pv, pv(gsub("[^a-z]", "", input$ov_pv)))
  observeEvent(input$ov_pf, pf(gsub("[^a-z]", "", input$ov_pf)))
  output$ov_plan <- renderUI({
    T <- tasks_all(); mk <- me(); f <- pf(); v <- pv()
    keep <- function(t) switch(f, mine = identical(t$who, mk), none = !nzchar(t$who) && t$state != "done", late = ov_late(t), TRUE)
    op <- Filter(function(t) t$state != "done", T)
    cnt <- c(all = length(op), mine = sum(vapply(op, function(t) identical(t$who, mk), TRUE)), none = sum(vapply(op, function(t) !nzchar(t$who), TRUE)), late = sum(vapply(op, ov_late, TRUE)))
    seg <- function(id, val, lab, cur) tags$button(type = "button", class = if (identical(val, cur)) "on" else NULL, onclick = ov_inp(id, sprintf("'%s'", val)), lab)
    card <- function(t) {
      edit <- ov_inp("ov_task_edit", sprintf("{k:'%s',r:Math.random()}", t$key))
      div(class = paste("ov2-task", if (t$state == "lock") "lock", if (t$state == "done") "done", if (ov_late(t)) "late"),
        div(class = "ov2-tt", if (!t$auto) tags$button(type = "button", class = paste("ov2-chk", if (t$state == "done") "on"), `aria-label` = if (t$state == "done") "Mark as not done" else "Mark as done",
            onclick = ov_inp("ov_task_toggle", sprintf("{id:%d,r:Math.random()}", t$id)), if (t$state == "done") HTML("&#10003;")),
          if (!is.null(t$go) && t$state != "lock") tags$button(type = "button", class = "ov2-tb", onclick = t$go, t$txt) else tags$b(t$txt)),
        if (nzchar(t$sub)) div(class = "ov2-ts", t$sub),
        if (!is.na(t$pct) && t$state != "done") div(class = "ov2-bar", style = "margin-top:8px", tags$i(style = sprintf("width:%d%%", t$pct))),
        if (nzchar(t$note)) div(class = "ov2-ts", style = "margin-top:6px;color:#33424F", tags$b("Note: "), t$note),
        div(class = "ov2-tm", av(t$who), if (nzchar(t$who)) span(who_name(t$who)) else tags$button(type = "button", class = "ov2-asg", onclick = edit, "Assign"),
          span(class = "r", if (nzchar(t$due)) span(class = if (ov_late(t)) "late" else "", ov_dfmt(t$due)), tags$button(type = "button", class = "ov2-edit", title = "Edit, assign or set a date", `aria-label` = "Edit task", onclick = edit, "Edit")))) }
    addb <- function(lane) tags$button(type = "button", class = "ov2-addt", onclick = ov_inp("ov_task_new", sprintf("{lane:'%s',r:Math.random()}", lane)), "+ Add a task")
    sp <- steps(); now_lane <- ov_lane_of(c("import", "import", "screen", "ft", "data", "quality", "analysis", "grade", "report")[sp$cur])
    body <- if (v == "person") {
      ps <- people(); cols <- c(lapply(ps, function(p) list(k = p$key, h = tagList(av(p$key), if (isTRUE(p$you)) "You" else p$name), sub = p$role)), list(list(k = "", h = tagList(av(""), "Nobody yet"), sub = "Open tasks with no one on them")))
      div(class = "ov2-board", style = sprintf("grid-template-columns:repeat(%d,minmax(220px,1fr))", length(cols)), lapply(cols, function(cl) { x <- Filter(function(t) identical(t$who, cl$k) && t$state != "done" && keep(t), T)
        div(class = "ov2-lane", tags$h3(cl$h), div(class = "ov2-ldue", sprintf("%s · %d open", cl$sub, length(x))), if (length(x)) lapply(x, card) else div(class = "ov2-empty", "No open tasks")) }))
    } else if (v == "cal") {
      mon <- Sys.Date() - (as.integer(format(Sys.Date(), "%u")) - 1L); days <- mon + 0:34
      ev <- list(); for (t in Filter(keep, op)) if (nzchar(t$due)) ev[[length(ev) + 1]] <- list(d = as.Date(t$due), lab = paste0(t$txt, if (nzchar(t$who)) paste0(" · ", who_name(t$who)) else ""), cls = if (ov_late(t)) "late" else "", k = t$key)
      for (l in OV_LANES) { d <- lane_due(l$id); if (nzchar(d)) ev[[length(ev) + 1]] <- list(d = as.Date(d), lab = paste(l$name, "due"), cls = "dl", k = "") }
      tagList(if (!length(ev)) div(class = "ov2-note", style = "margin-bottom:10px", "No dates yet. Give tasks a due date, or set the date of each group of steps in By step, and they show here."),
        div(class = "ov2-cal", lapply(c("Mon", "Tue", "Wed", "Thu", "Fri", "Sat", "Sun"), function(d) div(class = "h", d)),
          lapply(days, function(d) { e <- Filter(function(z) isTRUE(z$d == d), ev)
            div(class = paste(if (d == Sys.Date()) "today", if (d < Sys.Date()) "past"), span(class = "dn", format(d, "%d %b")),
              lapply(e, function(z) if (nzchar(z$k)) tags$button(type = "button", class = paste("ev", z$cls), onclick = ov_inp("ov_task_edit", sprintf("{k:'%s',r:Math.random()}", z$k)), z$lab) else span(class = paste("ev", z$cls), z$lab))) })),
        { past <- Filter(function(z) z$d < mon, ev); if (length(past)) div(class = "ov2-note", style = "margin-top:10px", sprintf("%d %s before this week, not shown.", length(past), if (length(past) == 1) "date" else "dates")) })
    } else {
      div(class = "ov2-board", lapply(OV_LANES, function(l) { x <- Filter(function(t) identical(t$lane, l$id) && keep(t), T); op_x <- Filter(function(t) t$state != "done", x); dn <- Filter(function(t) t$state == "done", x)
        d <- lane_due(l$id); ld <- isTRUE(nzchar(d) && as.Date(d) < Sys.Date() && length(op_x) > 0)
        div(class = paste("ov2-lane", if (identical(l$id, now_lane)) "now"),
          tags$h3(l$name, if (identical(l$id, now_lane)) span(class = "ov2-pill teal", "now")),
          div(class = paste("ov2-ldue", if (ld) "late"), "Due ", tags$input(type = "date", class = "ov2-date", value = d, `aria-label` = paste("Date for", l$name), onchange = ov_inp("ov_lane_due", sprintf("{lane:'%s',v:this.value,r:Math.random()}", l$id)))),
          lapply(op_x, card),
          if (length(dn)) tags$details(class = "ov2-dn", tags$summary(sprintf("%d done", length(dn))), lapply(dn, card)),
          addb(l$id)) }))
    }
    tagList(
      div(class = "ov2-tool",
        div(class = "ov2-seg", seg("ov_pv", "step", "By step", v), seg("ov_pv", "person", "By person", v), seg("ov_pv", "cal", "Calendar", v)),
        div(class = "ov2-seg", seg("ov_pf", "all", sprintf("All %d", cnt[["all"]]), f), seg("ov_pf", "mine", sprintf("Mine %d", cnt[["mine"]]), f), seg("ov_pf", "none", sprintf("Nobody yet %d", cnt[["none"]]), f), seg("ov_pf", "late", sprintf("Late %d", cnt[["late"]]), f)),
        tags$button(type = "button", class = "ov2-go sm", style = "margin-left:auto", onclick = ov_inp("ov_task_new", "{lane:'',r:Math.random()}"), "+ New task")),
      body)
  })
  observeEvent(input$ov_lane_due, { l <- gsub("[^a-z]", "", input$ov_lane_due$lane %||% ""); req(l %in% vapply(OV_LANES, `[[`, "", "id"))
    v <- suppressWarnings(as.Date(as.character(input$ov_lane_due$v %||% ""))); st0 <- ov_setup(S$q); st0[[ov_lane(l)$date]] <- if (is.na(v)) "" else format(v)
    qq <- S$q; qq$setup_json <- ov_setup_json(st0); S$q <- qq
    ds <- suppressWarnings(as.Date(unlist(lapply(OV_LANES, function(z) { x <- st0[[z$date]] %||% ""; if (is.list(x) || !nzchar(x)) NA_character_ else x })))); ds <- ds[!is.na(ds)]
    if (length(ds)) S$deadline <- format(max(ds)) })

  # ---- one task: assign, date, note (and text and step for an added task)
  ed <- reactiveVal(NULL); ed_due <- reactiveVal("")
  observeEvent(input$ov_te_due_v, ed_due(as.character(input$ov_te_due_v %||% "")))
  task_dialog <- function(t, lane = "") {
    ps <- people(); new <- is.null(t); added <- new || !isTRUE(t$auto)
    lanes <- stats::setNames(vapply(OV_LANES, `[[`, "", "id"), vapply(OV_LANES, `[[`, "", "name"))
    showModal(modalDialog(title = if (new) "New task" else if (nzchar(t$who)) "Edit this task" else "Assign this task", easyClose = TRUE, class = "ov2-modal",
      if (added) textInput("ov_te_text", "Task", value = if (new) "" else t$txt, placeholder = "What needs to be done?", width = "100%") else div(class = "ov2-mt0", tags$b(t$txt), div(class = "ov2-ts", t$sub)),
      if (added) selectInput("ov_te_lane", "Step", lanes, selected = if (new) (if (nzchar(lane)) lane else "screen") else t$lane, width = "100%"),
      radioButtons("ov_te_who", "Who does it", width = "100%", selected = if (new) me() else t$who,
        choiceNames = c(lapply(ps, function(p) span(class = "ov2-who", av(p$key), if (isTRUE(p$you)) paste(p$name, "(you)") else p$name, span(class = "r", p$role))), list(span(class = "ov2-who", av(""), "Nobody yet"))),
        choiceValues = c(vapply(ps, `[[`, "", "key"), "")),
      div(class = "ov2-ts", style = "margin:-4px 0 12px", "Not on the list? ", tags$button(type = "button", class = "ov2-lnk", onclick = ov_inp("ov_person_new", "Math.random()"), "Add a person"), " in Team."),
      div(class = "form-group", tags$label(class = "control-label", `for` = "ov_te_due", "Due date"),
        tags$input(type = "date", id = "ov_te_due", class = "form-control ov2-dfield", value = if (new) "" else t$due, onchange = ov_inp("ov_te_due_v", "this.value"))),
      textAreaInput("ov_te_note", "Note (optional)", value = if (new) "" else t$note, rows = 3, width = "100%", placeholder = "Anything they should know"),
      div(class = "ov2-ts", "The task shows on that person's Basecamp, under My tasks, when they open this review."),
      footer = tagList(if (!new && added) actionButton("ov_te_del", "Delete task", class = "btn-link ov2-del"), modalButton("Cancel"), actionButton("ov_te_ok", "Save", class = "btn-primary"))))
  }
  observeEvent(input$ov_task_edit, { k <- as.character(input$ov_task_edit$k %||% ""); t <- Filter(function(z) identical(z$key, k), tasks_all()); req(length(t)); ed(k); ed_due(t[[1]]$due); task_dialog(t[[1]]) })
  observeEvent(input$ov_task_new, { ed(NULL); ed_due(""); task_dialog(NULL, gsub("[^a-z]", "", input$ov_task_new$lane %||% "")) })
  observeEvent(input$ov_te_ok, {
    k <- ed(); tk <- ov_task_cols(S$tasks); who <- as.character(input$ov_te_who %||% ""); dd <- suppressWarnings(as.Date(ed_due()))
    due <- if (length(dd) == 1 && !is.na(dd)) format(dd) else ""; note <- substr(trimws(input$ov_te_note %||% ""), 1, 500)
    nid <- if (nrow(tk)) max(tk$id) + 1L else 1L
    if (is.null(k) || startsWith(k, "c")) {
      tx <- substr(trimws(input$ov_te_text %||% ""), 1, 200); if (!nzchar(tx)) { showNotification("Write what needs to be done.", type = "warning"); return() }
      ln <- input$ov_te_lane %||% "screen"
      if (is.null(k)) tk <- rbind(tk, data.frame(id = nid, step = ov_lane(ln)$add, text = tx, done = FALSE, key = "", who = who, due = due, note = note, stringsAsFactors = FALSE))
      else { i <- match(as.integer(sub("^c", "", k)), tk$id); req(!is.na(i)); if (!identical(ov_lane_of(tk$step[i]), ln)) tk$step[i] <- ov_lane(ln)$add
        tk$text[i] <- tx; tk$who[i] <- who; tk$due[i] <- due; tk$note[i] <- note }
    } else {
      t <- Filter(function(z) identical(z$key, k), tasks_all()); req(length(t)); t <- t[[1]]; i <- match(k, tk$key)
      if (is.na(i)) tk <- rbind(tk, data.frame(id = nid, step = t$step, text = t$txt, done = FALSE, key = k, who = who, due = due, note = note, stringsAsFactors = FALSE))
      else { tk$who[i] <- who; tk$due[i] <- due; tk$note[i] <- note }
    }
    S$tasks <- tk; removeModal()
    showNotification(if (nzchar(who)) sprintf("Saved. %s %s it.", who_name(who), if (identical(who, me())) "have" else "has") else "Saved.", duration = 3)
  })
  observeEvent(input$ov_te_del, { k <- ed(); req(!is.null(k), startsWith(k, "c")); S$tasks <- ov_task_cols(S$tasks)[S$tasks$id != as.integer(sub("^c", "", k)), , drop = FALSE]; removeModal() })
  observeEvent(input$ov_task_toggle, { tk <- ov_task_cols(S$tasks); i <- match(as.integer(input$ov_task_toggle$id), tk$id); if (!is.na(i)) { tk$done[i] <- !tk$done[i]; S$tasks <- tk } })

  # ---------------------------------------------------------------- TEAM: people, their roles and their work
  output$ov_people <- renderUI({
    ps <- people(); T <- open_tasks(); s <- st(); a <- s$a; n <- s$n
    done_of <- function(k) sum(S$dec$reviewer == k & S$dec$stage == "ta" & nzchar(S$dec$decision) & S$dec$id %in% a$id)
    div(class = "ow-card ov2-ptable",
      div(class = "ov2-ch", tags$h2("People in this review"), tags$button(type = "button", class = "ov2-go sm r", onclick = ov_inp("ov_person_new", "Math.random()"), "+ Add a person")),
      div(class = "ov2-pr th", span("Person"), span("Role"), span("Open tasks"), span("Screening"), span()),
      lapply(ps, function(p) { mt <- Filter(function(t) identical(t$who, p$key), T); rv <- p$key %in% S$reviewers || isTRUE(p$you); k <- if (rv) done_of(p$key) else 0L
        div(class = "ov2-pr",
          div(class = "ov2-pn", av(p$key, FALSE), div(tags$b(if (isTRUE(p$you)) paste(p$name, "(you)") else p$name), span(if (nzchar(p$email %||% "")) p$email else if (isTRUE(p$you)) "Owner" else if (isTRUE(p$team)) "Not yet sending decisions" else "Decisions imported"))),
          span(p$role),
          div(if (length(mt)) lapply(utils::head(mt, 3), function(t) span(class = "ov2-pill navy", t$txt)) else span(class = "ov2-ts", "None"), if (length(mt) > 3) span(class = "ov2-ts", sprintf(" +%d", length(mt) - 3))),
          div(if (rv && n) tagList(div(class = "ov2-bar", tags$i(style = sprintf("width:%d%%", floor(100 * k / n)))), span(class = "ov2-ts", sprintf("%s of %s", fmt(k), fmt(n)))) else span(class = "ov2-ts", "–")),
          if (isTRUE(p$team)) tags$button(type = "button", class = "ov2-x", title = "Remove from this review", `aria-label` = paste("Remove", p$name), onclick = ov_inp("ov_person_del", sprintf("{k:%s,r:Math.random()}", jsonlite::toJSON(p$key, auto_unbox = TRUE))), HTML("&times;")) else span()) }),
      div(class = "ov2-note", style = "margin-top:12px", "Each person works in their own copy of the review. Their screening decisions come in with ", tags$b("Add a colleague's decisions"), " (in Agreement); the tasks you give them travel in the review file."))
  })
  observeEvent(input$ov_person_new, {
    showModal(modalDialog(title = "Add a person", easyClose = TRUE,
      textInput("ov_pe_name", "Name", width = "100%", placeholder = "Ana Souza"),
      textInput("ov_pe_mail", "Email (optional)", width = "100%", placeholder = "ana@university.edu"),
      selectInput("ov_pe_role", "Role", OV_ROLES, width = "100%"),
      div(class = "ov2-ts", "A second reviewer screens blind; a statistician works from Data collection on. You can give them tasks in Plan."),
      footer = tagList(modalButton("Cancel"), actionButton("ov_pe_ok", "Add", class = "btn-primary")))) })
  observeEvent(input$ov_pe_ok, {
    nm <- substr(trimws(input$ov_pe_name %||% ""), 1, 80); em <- substr(trimws(input$ov_pe_mail %||% ""), 1, 200)
    if (!nzchar(nm) && !nzchar(em)) { showNotification("Write a name or an email.", type = "warning"); return() }
    if (nzchar(em) && !grepl("^[^@ ]+@[^@ ]+$", em)) { showNotification("That email does not look right.", type = "warning"); return() }
    k <- if (nzchar(nm)) nm else em; if (k %in% vapply(people(), `[[`, "", "key")) { showNotification("That person is already on this review.", type = "warning"); return() }
    st0 <- ov_setup(S$q); tm <- Filter(is.list, st0$team %||% list()); tm[[length(tm) + 1]] <- list(name = nm, email = em, role = input$ov_pe_role %||% "Other"); st0$team <- tm
    qq <- S$q; qq$setup_json <- ov_setup_json(st0); S$q <- qq; removeModal(); showNotification(sprintf("%s added.", k), duration = 3) })
  observeEvent(input$ov_person_del, { k <- as.character(input$ov_person_del$k %||% ""); req(nzchar(k))
    st0 <- ov_setup(S$q); st0$team <- Filter(function(t) is.list(t) && !identical(if (nzchar(trimws(t$name %||% ""))) trimws(t$name) else trimws(t$email %||% ""), k), st0$team %||% list())
    qq <- S$q; qq$setup_json <- ov_setup_json(st0); S$q <- qq
    tk <- ov_task_cols(S$tasks); n0 <- sum(tk$who == k); tk$who[tk$who == k] <- ""; S$tasks <- tk
    showNotification(sprintf("%s removed.%s", k, if (n0) sprintf(" %d %s now with nobody.", n0, if (n0 == 1) "task is" else "tasks are") else ""), duration = 4) })
  output$ov_load <- renderUI({
    T <- open_tasks(); ps <- people()
    rows <- c(lapply(ps, function(p) list(k = p$key, n = sum(vapply(T, function(t) identical(t$who, p$key), TRUE)), late = sum(vapply(T, function(t) identical(t$who, p$key) && ov_late(t), TRUE)))),
              list(list(k = "", n = sum(vapply(T, function(t) !nzchar(t$who), TRUE)), late = 0L)))
    mx <- max(1, vapply(rows, `[[`, 0, "n"))
    div(class = "ow-card", div(class = "ov2-ch", tags$h2("Workload"), span(class = "ov2-ts r", "open tasks")),
      lapply(rows, function(r) div(class = "ov2-ld", av(r$k), span(class = "nm", who_name(r$k)), div(class = "ov2-bar", tags$i(class = if (!nzchar(r$k)) "gray" else "", style = sprintf("width:%d%%", floor(100 * r$n / mx)))),
        span(class = "n", r$n, if (r$late) span(class = "late", sprintf(" · %d late", r$late))))))
  })

  # ---------------------------------------------------------------- PROGRESS: the steps and the key numbers
  output$ov_steps <- renderUI({
    sp <- steps(); s <- st(); c <- s$c; und <- ov_picot_missing(S$q$o, S$outcomes$name)
    kpi <- function(k, v, sub, bar = NA) div(class = "ow-card ov2-kpi", div(class = "k", k), div(class = "v", v), if (!is.na(bar)) div(class = "ov2-bar", tags$i(style = sprintf("width:%d%%", bar))), div(class = "s", sub))
    tagList(
      div(class = "ow-card", div(class = "ov2-ch", tags$h2("The review step by step"), span(class = "ov2-ts r", "Click a step to open it")),
        div(class = "ov2-steps", lapply(seq_along(sp$L), function(i) { z <- sp$L[[i]]
          tags$button(type = "button", class = paste("ov2-step", if (z$done) "done", if (i == sp$cur) "now", if (isTRUE(z$lock)) "lock"), onclick = z$go,
            div(class = "b", tags$i(style = sprintf("width:%d%%", if (z$done) 100 else z$pct))), tags$b(z$n), span(z$sub)) }))),
      div(class = "ov2-g4", kpi("Records found", fmt(c$identified), sprintf("%d %s · %s duplicates", nrow(S$sources), if (nrow(S$sources) == 1) "source" else "sources", fmt(c$removed))),
        kpi("Screened", sprintf("%d%%", if (s$n) floor(100 * s$done / s$n) else 0L), sprintf("%s of %s", fmt(s$done), fmt(s$n)), if (s$n) floor(100 * s$done / s$n) else 0L),
        kpi("Included after full text", c$ft[["include"]], if (s$pend_ft) sprintf("%d full %s still to read", s$pend_ft, if (s$pend_ft == 1) "text" else "texts") else "every full text read"),
        kpi("Outcomes", s$no, if (length(und)) sprintf("%d more in your PICOT", length(und)) else "as in your PICOT")))
  })
  # ---------------------------------------------------------------- RESULTS: outcomes named in the PICOT but not defined yet
  output$ov_oc_todo <- renderUI({
    und <- ov_picot_missing(S$q$o, S$outcomes$name); if (!length(und)) return(NULL)
    div(class = "ov2-mt", div(class = "ow-hint", "In your PICOT, not defined as outcomes yet. Define them in Data collection and they get a results card."),
      div(class = "ow-grid3", lapply(und, function(o) div(class = "ow-card ov2-ocnew", div(class = "ov2-ch", tags$b(o), span(class = "ov2-pill r", "From PICOT")),
        div(class = "ov2-ts", "Not defined yet"), tags$button(type = "button", class = "ov2-btn", style = "margin-top:10px", onclick = ov_go("collect"), "Define this outcome")))))
  })
}
