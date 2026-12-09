# Risk-of-bias figure drawn by the robvis package itself (McGuinness & Higgins, Res Synth Methods 2021), with its own colours,
# symbols, fonts, domain key and legends, untouched: the traffic-light plot on top and the summary bars below it.
# Uses robvis and ggplot2 when they are installed; otherwise the app falls back to the simpler base-graphics plots.

rob_has_robvis <- function() requireNamespace("robvis", quietly = TRUE) && requireNamespace("ggplot2", quietly = TRUE)

ROBVIS_TOOL <- c(rob2 = "ROB2", robins = "ROBINS-I")

# The data frame robvis expects: Study, D1.., Overall, Weight
rob_robvis_data <- function(d, tool, weight = FALSE) {
  out <- data.frame(Study = as.character(d$study), stringsAsFactors = FALSE)
  for (cn in ROB_TOOLS[[tool]]$short) out[[cn]] <- as.character(d[[cn]])
  out$Overall <- rob_overall(d, tool)
  if (weight) out$Weight <- 1   # some robvis versions require a weight column; 1 for every study gives the plain count
  out
}

# Size (inches) of the figure. Each of the two plots keeps the size robvis is meant to be saved at; the figure is the two stacked and centred.
ROB_PSIZE <- NA_real_   # kept only so older calls still work: robvis chooses its own symbol size
rob_fig_size <- function(d, tool, psize = ROB_PSIZE, bars = TRUE) {
  nd <- length(ROB_TOOLS[[tool]]$short); n <- nrow(d)
  tf_w <- 1.2 + 0.09 * max(7, nchar(d$study)) + 0.95 * (nd + 1)
  tf_h <- 2.55 + 0.5 * n
  if (!bars) return(c(w = tf_w, h = tf_h, tf_w = tf_w, tf_h = tf_h, sm_w = 0, sm_h = 0))
  sm_w <- 8; sm_h <- 1.4 + 0.3 * (nd + 1)
  c(w = max(tf_w, sm_w), h = tf_h + sm_h, tf_w = tf_w, tf_h = tf_h, sm_w = sm_w, sm_h = sm_h)
}

# Different robvis versions expect different columns, so try the plain table first and add a weight column if the package asks for one.
# No colour, symbol size or theme is passed: robvis draws its own defaults.
rob_try <- function(fun, d, tool, ...) {
  go <- function(w) do.call(fun, c(list(rob_robvis_data(d, tool, w), tool = ROBVIS_TOOL[[tool]]), list(...)))
  tryCatch(suppressWarnings(go(FALSE)), error = function(e) suppressWarnings(go(TRUE)))
}
rob_fig_traffic <- function(d, tool, psize = NULL) rob_try(robvis::rob_traffic_light, d, tool)
rob_fig_summary <- function(d, tool) {
  args <- if ("weighted" %in% names(formals(robvis::rob_summary))) list(weighted = FALSE) else list()
  do.call(rob_try, c(list(robvis::rob_summary, d, tool), args))
}

# Draw the whole figure on the current device. letter: optional panel label ("A", "B"); bars = FALSE draws the traffic light alone.
rob_fig_draw <- function(d, tool, letter = "", psize = NULL, bars = TRUE) {
  sz <- rob_fig_size(d, tool, bars = bars)
  tf <- ggplot2::ggplotGrob(rob_fig_traffic(d, tool))
  grid::grid.newpage()
  grid::grid.rect(gp = grid::gpar(fill = "white", col = NA))
  rows <- function(i, w, h, grob) {
    grid::pushViewport(grid::viewport(layout.pos.row = i))
    grid::pushViewport(grid::viewport(x = 0.5, y = 0.5, width = grid::unit(w, "in"), height = grid::unit(h, "in")))
    grid::grid.draw(grob); grid::popViewport(2)
  }
  if (bars) {
    sm <- ggplot2::ggplotGrob(rob_fig_summary(d, tool))
    grid::pushViewport(grid::viewport(layout = grid::grid.layout(2, 1, heights = grid::unit(c(sz[["tf_h"]], sz[["sm_h"]]), "in"))))
    rows(1, sz[["tf_w"]], sz[["tf_h"]], tf); rows(2, sz[["sm_w"]], sz[["sm_h"]], sm)
    grid::popViewport()
  } else grid::grid.draw(tf)
  if (nzchar(trimws(letter %||% "")))
    grid::grid.text(trimws(letter), x = grid::unit(0.012, "npc"), y = grid::unit(1, "npc") - grid::unit(0.05, "in"), just = c("left", "top"),
                    gp = grid::gpar(fontsize = 34, fontface = "bold"))
  invisible(sz)
}
