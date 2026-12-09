# The dark side menu: the stages of a review in order, one place to go back to Basecamp, and the AI button.
# Done marks and counts are pushed from the server ("side_state"); the active item follows the mode (www/side.js).

SIDE_ITEMS <- list(
  list(id = "overview", label = "Overview", d = "M3 11l9-8 9 8v10a1 1 0 0 1-1 1h-5v-7H9v7H4a1 1 0 0 1-1-1z"),
  list(id = "protocol", label = "Protocol", d = "M7 3h8l4 4v14H7zM15 3v4h4M10 12h6M10 16h6"),
  list(id = "search", label = "Search strategy", d = "M11 4a7 7 0 1 0 0 14 7 7 0 0 0 0-14zM21 21l-5-5M8 11h6M11 8v6"),
  list(id = "screen", label = "Screening", d = "M3 4h18l-7 9v6l-4 2v-8z"),
  list(id = "collect", label = "Data collection", d = "M3 5h18v14H3zM3 10h18M9 5v14"),
  list(id = "review", label = "Risk of bias", d = "M12 3l8 3v6c0 5-3.5 8-8 9-4.5-1-8-4-8-9V6zM9 12l2 2 4-4"),
  list(id = "forest", label = "Analysis", d = "M4 20V4M4 20h16M8 16l4-5 3 3 5-7"),
  list(id = "grade", label = "GRADE", d = "M12 3v18M5 7h14M7 7l-3 7a3 3 0 0 0 6 0zM17 7l-3 7a3 3 0 0 0 6 0z"),
  list(id = "evidence", label = "Evidence", d = "M12 3l9 5-9 5-9-5zM3 13l9 5 9-5"),
  list(id = "write", label = "Writing", d = "M4 20h4L19 9l-4-4L4 16zM13 7l4 4"),
  # the reviewer's file: what was used, the tables and the code (shown under its own heading)
  list(id = "code", label = "Audit trail", d = "M8 7l-5 5 5 5M16 7l5 5-5 5M14 4l-4 16"))

side_icon <- function(d, color = "currentColor", size = 20) HTML(sprintf('<svg width="%d" height="%d" viewBox="0 0 24 24" fill="none" stroke="%s" stroke-width="1.8" stroke-linecap="round" stroke-linejoin="round" aria-hidden="true"><path d="%s"></path></svg>', size, size, color, d))

side_item <- function(it) tags$a(href = "#", class = "side-item", `data-mode` = it$id, title = it$label,
  side_icon(it$d), span(class = "side-lab", it$label), span(class = "side-badge", `data-for` = it$id),
  span(class = "side-st", `data-for` = it$id))

app_side_ui <- function() {
  tagList(
  # on a phone the side menu hides behind this bar (www/style.css, below 900px)
  div(class = "m-bar", tags$button(type = "button", class = "m-burger", `aria-label` = "Open the menu", title = "Open the menu", HTML("&#9776;")),
    tags$img(src = "site/logo.svg", alt = "Ponderis", width = "120", height = "26"), span(class = "m-sec", id = "m_sec", "")),
  div(class = "m-scrim"),
  tags$aside(class = "app-side", `aria-label` = "Review stages",
    div(class = "side-logo",
      tags$img(class = "side-wordmark", src = "site/logo.svg", alt = "Ponderis", width = "160", height = "34"),
      tags$img(class = "side-symbol", src = "site/symbol-light.svg", alt = "Ponderis", width = "34", height = "34"),
      tags$button(type = "button", class = "side-tog", `aria-label` = "Hide the side menu", title = "Hide the side menu", HTML("&laquo;"))),
    tags$button(type = "button", class = "side-open", `aria-label` = "Show the side menu", title = "Show the side menu", HTML("&raquo;")),
    tags$a(href = "#", class = "side-proj", id = "side_proj", title = "Back to Basecamp, all your reviews",
      span(class = "side-proj-t", span("\u2190 Basecamp"), tags$b(id = "side_projname", "")),
      HTML('<svg width="16" height="16" viewBox="0 0 24 24" fill="none" stroke="#9FB2C5" stroke-width="2" stroke-linecap="round" stroke-linejoin="round" aria-hidden="true"><path d="M7 9l5-5 5 5M7 15l5 5 5-5"></path></svg>')),
    side_item(SIDE_ITEMS[[1]]),
    div(class = "side-wf", "WORKFLOW"), div(class = "side-sep"),
    lapply(SIDE_ITEMS[2:10], side_item),
    div(class = "side-wf side-wf2", "FOR THE REVIEWER"), div(class = "side-sep"),
    side_item(SIDE_ITEMS[[11]]),
    div(class = "side-grow"),
    tags$button(id = "ai_open", type = "button", class = "btn action-button ai-btn", title = "Ask the AI assistant", `aria-label` = "AI features: key, consent and usage",
      HTML('<svg width="18" height="18" viewBox="0 0 24 24" fill="none" stroke="#F2B84B" stroke-width="1.8" stroke-linecap="round" stroke-linejoin="round" aria-hidden="true"><path d="M12 3l1.8 5.2L19 10l-5.2 1.8L12 17l-1.8-5.2L5 10l5.2-1.8z"></path></svg>'),
      span(class = "ai-btn-label", "Ask the AI assistant"), uiOutput("ai_badge", inline = TRUE)),
    div(class = "side-user", span(class = "side-av", id = "side_av", ""), span(class = "side-un", id = "side_un", ""),
      tags$a(href = "#", class = "side-logout", "Log out"))))
}
