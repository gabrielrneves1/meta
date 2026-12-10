# Site entrance, Basecamp (the project hub) and the project Overview.
# Stages: "site" (not logged in) -> "hub" (Basecamp: your projects) -> "project" (Overview, Screening, Data collection...).
# Accounts have an e-mail and a password (R/auth.R). Projects are saved as files in the "projects" folder, one folder per account.

login_card_ui <- function() {
  div(class = "login-card", id = "login_card",
    div(class = "lc-tabs",
      tags$button(type = "button", class = "lc-tab on", `data-lc` = "in", "Log in"),
      tags$button(type = "button", class = "lc-tab", `data-lc` = "up", "Create account")),
    div(class = "lc-pane", `data-lcp` = "in",
      tags$label(`for` = "lg_email", "Email"), tags$input(id = "lg_email", type = "email", class = "form-control", autocomplete = "email", placeholder = "you@university.edu"),
      tags$label(`for` = "lg_pass", "Password"), tags$input(id = "lg_pass", type = "password", class = "form-control", autocomplete = "current-password", placeholder = "Your password"),
      tags$button(type = "button", class = "btn btn-primary lc-go", `data-lcgo` = "in", "Log in")),
    div(class = "lc-pane", `data-lcp` = "up", style = "display:none",
      tags$label(`for` = "su_name", "Your name"), tags$input(id = "su_name", type = "text", class = "form-control", autocomplete = "name", placeholder = "Gabriel Neves"),
      tags$label(`for` = "su_email", "Email"), tags$input(id = "su_email", type = "email", class = "form-control", autocomplete = "email", placeholder = "you@university.edu"),
      tags$label(`for` = "su_pass", "Password"), tags$input(id = "su_pass", type = "password", class = "form-control", autocomplete = "new-password", placeholder = "At least 8 characters"),
      tags$button(type = "button", class = "btn btn-primary lc-go", `data-lcgo` = "up", "Create account")),
    div(class = "lc-or", span("or")),
    actionButton("home_example", "Explore without an account", class = "btn-outline lc-guest"),
    div(class = "lc-err", id = "lc_err", role = "alert", `aria-live` = "polite"),
    div(class = "lc-note", "Your password is kept on this server only as a salted hash. The example is shared by everyone who explores without an account."))
}

# Basecamp is built in R/basecamp.R: the side menu, the reviews, my tasks, team, plans and the set-up of a new review
hub_ui <- function() bc_ui()

overview_ui <- function() {
  div(class = "ov ow",
    uiOutput("ov_head"),
    navset_underline(id = "ov_tabs",
      nav_panel("Today", value = "today", div(class = "ow-pane", uiOutput("ov_today"))),
      nav_panel("Plan", value = "plan", div(class = "ow-pane", uiOutput("ov_plan"))),
      nav_panel("Team", value = "team",
        div(class = "ow-pane ov2-g21", div(class = "ov2-col", uiOutput("ov_people"), uiOutput("ov_activity")), div(class = "ov2-col", uiOutput("ov_team"), uiOutput("ov_load"), uiOutput("ov_pace")))),
      nav_panel("Progress", value = "prog",
        div(class = "ow-pane", uiOutput("ov_steps"), uiOutput("ov_funnel"),
          div(class = "ow-filters", uiOutput("ov_pills"), div(class = "ow-search", textInput("ov_q", NULL, placeholder = "Search studies", width = "100%"))),
          uiOutput("ov_matrix"))),
      nav_panel("Results", value = "results", div(class = "ow-pane", uiOutput("ov_results"), uiOutput("ov_oc_todo"))),
      nav_panel("Reporting", value = "rep",
        div(class = "ow-pane", div(class = "ow-twocol", uiOutput("ov_check"), uiOutput("ov_prisma")), div(class = "ow-twocol", uiOutput("ov_question"), uiOutput("ov_search")), uiOutput("ov_export")))))
}

time_ago <- function(iso) {
  t <- suppressWarnings(as.POSIXct(iso, format = "%Y-%m-%dT%H:%M:%S", tz = "UTC")); if (is.na(t)) return("")
  s <- as.numeric(difftime(Sys.time(), t, units = "secs")); if (s < 60) "just now" else if (s < 3600) sprintf("%d min ago", round(s / 60)) else if (s < 86400) sprintf("%d h ago", round(s / 3600)) else sprintf("%d days ago", round(s / 86400))
}
