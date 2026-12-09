# Analysis: one page with two kinds of analysis. The switch at the top moves between the Forest plot and the Time-to-event;
# inside Time-to-event, two steps (digitize the curves, then pool them). All the tools keep their own inputs and outputs.
analysis_bar_ui <- function() {
  step_card <- function(mode, n, title, sub) tags$button(type = "button", class = "an-step an-go", `data-go-mode` = mode,
    span(class = "an-n", n), span(class = "an-t", tags$b(title), tags$small(sub)))
  conditionalPanel("['forest','dig','km'].indexOf(input.mode) >= 0",
    div(class = "an-bar",
      tags$nav(class = "an-switch", `aria-label` = "Kind of analysis",
        tags$button(type = "button", class = "an-sw an-go", `data-an` = "forest", `data-go-mode` = "forest", "Forest plot"),
        tags$button(type = "button", class = "an-sw an-go", `data-an` = "surv", `data-go-mode` = "surv", "Time-to-event")),
      div(class = "an-steps",
        step_card("dig", "1", "Digitize curves", "Click along each published curve"),
        span(class = "an-sep", "\u203a"),
        step_card("km", "2", "Pooled analysis", "Kaplan-Meier curve and hazard ratio"))))
}

# The blue strip under the tabs: one line saying where the analysis stands, with one button
an_strip <- function(text, button = NULL) {
  tagList(
    HTML('<svg width="18" height="18" viewBox="0 0 24 24" fill="none" stroke="#1E3A5F" stroke-width="1.8" stroke-linecap="round" stroke-linejoin="round" aria-hidden="true"><path d="M12 3l1.8 5.2L19 10l-5.2 1.8L12 17l-1.8-5.2L5 10l5.2-1.8z"></path></svg>'),
    span(class = "an-strip-t", text), button)
}
