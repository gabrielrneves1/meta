# Layout of the three Analysis pages (Forest plot, Digitize, Kaplan-Meier).
# Every block is a direct child of one grid, placed by its own class, so the page does not depend on the
# wrapper elements that Shiny or bslib put around tabs and conditional panels (these differ between versions).
#
#   [ tabs                ]
#   [ blue strip, full width ]
#   [ left column          ] [ right panel ]

# Cut a bslib navset in two: the row of tab buttons and the panes. They stay linked by their ids.
# (Plain tree walk, so it needs nothing newer than htmltools itself.)
an_find <- function(x, tag, cls) {
  if (inherits(x, "shiny.tag")) {
    cl <- paste(x$attribs[names(x$attribs) == "class"], collapse = " ")
    if (identical(x$name, tag) && grepl(paste0("(^| )", cls, "( |$)"), cl)) return(x)
    kids <- x$children
  } else if (is.list(x)) kids <- x else return(NULL)
  for (k in kids) { r <- an_find(k, tag, cls); if (!is.null(r)) return(r) }
  NULL
}

an_split <- function(ns) {
  nav <- an_find(ns, "ul", "nav")
  pan <- an_find(ns, "div", "tab-content")
  if (is.null(nav) || is.null(pan)) stop("an_split: the tab set has an unexpected shape")
  dep <- htmltools::findDependencies(ns)
  list(
    nav = htmltools::attachDependencies(htmltools::tagAppendAttributes(nav, class = "an-tabs"), dep),
    pane = htmltools::tagAppendAttributes(pan, class = "an-card"))
}

an_page <- function(class = "", nav, strip, main, controls, lead = NULL) {
  div(class = paste("workspace an-ws", class),
    div(class = "an-lead", lead),
    div(class = "an-nav", nav),
    div(class = "an-top", strip),
    div(class = "an-main", main),
    controls)
}
