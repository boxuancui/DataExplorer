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
  scales <- ggplot2::ggplot_build(plot)$plot$scales$scales
  for (s in scales) {
    if (any(s$aesthetics %in% c("colour", "color", "fill"))) return(s$get_limits())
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
  scale <- Filter(function(s) any(s$aesthetics == "fill"), ggplot2::ggplot_build(plot)$plot$scales$scales)[[1]]
  bars <- ggplot2::layer_data(plot, 1L)
  limits <- scale$get_limits()
  colours <- scale$map(limits)
  shares <- vapply(colours, function(cl) sum(bars$ymax[bars$fill == cl] - bars$ymin[bars$fill == cl]), 0)
  stats::setNames(shares, ifelse(is.na(limits), "NA", limits))
}
