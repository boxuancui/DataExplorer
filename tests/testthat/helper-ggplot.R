is_ggplot <- if (exists("is_ggplot", envir = asNamespace("ggplot2"), inherits = FALSE)) {
  get("is_ggplot", envir = asNamespace("ggplot2"), inherits = FALSE)
} else {
  function(x) inherits(x, "ggplot")
}

## Facet labels of each page, in display order
facet_names <- function(plots) {
  lapply(plots, function(plot) {
    as.character(ggplot2::ggplot_build(plot)$layout$layout[["variable"]])
  })
}

## Levels shown in the legend of a plot (its colour or fill groups), or NULL
legend_levels <- function(plot) {
  ## ggplot2's public accessor for what a legend shows (#253), rather than the scale list inside the built plot
  for (aes in c("colour", "fill")) {
    guide <- ggplot2::get_guide_data(plot, aes)
    if (!is.null(guide)) return(as.vector(guide$.value))
  }
  ## No colour legend: the groups are drawn along a discrete x axis (boxplots)
  x_scale <- ggplot2::ggplot_build(plot)$layout$panel_scales_x[[1]]
  if (x_scale$is_discrete()) x_scale$get_limits() else NULL
}

## Labels along the axes of a plot, in display order
axis_labels <- function(plot, axis = c("x", "y")) {
  params <- ggplot2::ggplot_build(plot)$layout$panel_params[[1]]
  as.character(params[[match.arg(axis)]]$get_labels())
}

## Share of the bar (plot_bar with `by`) taken by each legend level, named by level ("NA" for missing)
legend_shares <- function(plot) {
  guide <- ggplot2::get_guide_data(plot, "fill")
  ## The bar layer, found by its geom rather than by position (#253)
  bar_layer <- which(vapply(plot$layers, function(l) inherits(l$geom, "GeomBar"), TRUE))[1L]
  bars <- ggplot2::layer_data(plot, bar_layer)
  limits <- as.vector(guide$.value)
  colours <- guide$fill
  shares <- vapply(colours, function(cl) sum(bars$ymax[bars$fill == cl] - bars$ymin[bars$fill == cl]), 0)
  stats::setNames(shares, ifelse(is.na(limits), "NA", limits))
}

## The first 2000 diamonds, built on demand so no test file computes anything at load (#253)
diamonds2000 <- function() ggplot2::diamonds[1:2000, ]

## Forget the warnings given once per session, now and again when the caller ends
local_warned_once <- function(env = parent.frame()) {
  reset <- function() rm(list = ls(.warned_once), envir = .warned_once)
  reset()
  withr::defer(reset(), envir = env)
}
