# Home page (the static site in www/site/index.html, shown in a frame; its buttons call
# window.ponderisHomeAct from www/home.js) and brand mark. The older ten-page home is kept in
# www/home-boards.js, no longer loaded.

# The plumb line (the 2026 logo): four study rows, each a confidence line with its square, on one
# vertical line that ends in the pooled diamond. bar = colour of the lines and squares,
# dia = the diamond's light half (its dark half is a step deeper).
ponderis_mark <- function(bar = "#ECEFF2", dia = "#E5566B", class = "pmark") {
  dark <- if (toupper(dia) == "#B01E32") "#7F1424" else "#A8364A"
  HTML(sprintf(paste0(
    '<svg class="%s" viewBox="-8 -8 96 96" aria-hidden="true" focusable="false">',
    '<circle cx="40" cy="3.5" r="2.6" fill="%2$s"/><line x1="40" y1="3.5" x2="40" y2="58" stroke="%2$s" stroke-width="2"/>',
    '<line x1="30" y1="14" x2="50" y2="14" stroke="%2$s" stroke-width="2.4"/><rect x="34.5" y="9.5" width="9" height="9" fill="%2$s"/>',
    '<line x1="22" y1="26" x2="58" y2="26" stroke="%2$s" stroke-width="2.4"/><rect x="39.5" y="22.5" width="7" height="7" fill="%2$s"/>',
    '<line x1="14" y1="38" x2="66" y2="38" stroke="%2$s" stroke-width="2.4"/><rect x="33" y="35" width="6" height="6" fill="%2$s"/>',
    '<line x1="6" y1="50" x2="74" y2="50" stroke="%2$s" stroke-width="2.4"/><rect x="43.7" y="47.7" width="4.6" height="4.6" fill="%2$s"/>',
    '<polygon points="40,57 31,67 40,79" fill="%4$s"/><polygon points="40,57 49,67 40,79" fill="%3$s"/></svg>'),
    class, bar, dia, dark))
}

home_ui <- function() {
  div(class = "home-wrap",
    tags$iframe(class = "home-frame", src = paste0("site/index.html?v=", as.integer(file.mtime("www/site/index.html"))), title = "Ponderis home"),
    # the hidden button that "Open an example" presses
    actionButton("home_example2", "Explore without an account", style = "display:none"),
    div(id = "login-screen", class = "login-screen",
      div(class = "ls-top",
        tags$button(type = "button", class = "ls-back", id = "login-back", HTML("&larr; Back"))),
      # the Ponderis logo sits above the card, large, instead of in the corner
      div(class = "ls-body",
        div(class = "ls-logo", tags$img(src = "site/logo.svg", alt = "Ponderis", width = 280, height = 60)),
        login_card_ui())))
}
