#' Create boxplot for continuous features
#'
#' This function creates boxplot for each continuous feature based on a selected feature.
#' @param data input data
#' @param by feature name to be broken down by. If selecting a continuous or date feature, boxplot will be grouped by 5 equal ranges, otherwise, all existing categories for a discrete feature.
#' @param binary_as_factor treat binary as categorical? Default is \code{TRUE}.
#' @param geom_boxplot_args a list of other arguments to \link[ggplot2]{geom_boxplot}
#' @param geom_jitter_args a list of other arguments to \link[ggplot2]{geom_jitter}. If empty, \link[ggplot2]{geom_jitter} will not be added.
#' @param scale_y scale of original y axis (before \code{coord_flip}). See \link[ggplot2]{scale_y_continuous} for all options. Default is \code{continuous}.
#' @param title plot title
#' @param ggtheme complete ggplot2 themes. The default is \link[ggplot2]{theme_gray}.
#' @param theme_config a list of configurations to be passed to \link[ggplot2]{theme}.
#' @param nrow number of rows per page
#' @param ncol number of columns per page
#' @param parallel deprecated and ignored; plots are built serially. Default is \code{FALSE}.
#' @param plotly if \code{TRUE}, convert to interactive plotly object (requires the \pkg{plotly} package). Default is \code{FALSE}.
#' @return invisibly return the named list of ggplot objects
#' @keywords plot_boxplot
#' @import data.table
#' @import ggplot2
#' @export
#' @seealso \link[ggplot2]{geom_boxplot}
#' @examples
#' plot_boxplot(iris, by = "Species", ncol = 2L)
#' plot_boxplot(iris, by = "Species", geom_boxplot_args = list("outlier.color" = "red"))
#' 
#' # Plot skewed data on log scale
#' set.seed(1)
#' skew <- data.frame(y = rep(c("a", "b"), 500), replicate(4L, rbeta(1000, 1, 5000)))
#' plot_boxplot(skew, by = "y", ncol = 2L)
#' plot_boxplot(skew, by = "y", scale_y = "log10", ncol = 2L)
#' 
#' # Plot with `geom_jitter`
#' plot_boxplot(iris, by = "Species", ncol = 2L,
#' geom_jitter_args = list(width = NULL)) # Turn on with default settings

plot_boxplot <- function(data, by,
                         binary_as_factor = TRUE,
                         geom_boxplot_args = list(),
                         geom_jitter_args = list(),
                         scale_y = "continuous",
                         title = NULL,
                         ggtheme = theme_gray(), theme_config = list(),
                         nrow = 3L, ncol = 4L,
                         parallel = FALSE, plotly = FALSE) {
  .check_parallel(parallel)
  ## Declare variable first to pass R CMD check
  variable <- by_f <- value <- NULL
  ## Set data to data.table, with columns plots cannot use converted (#219, #227)
  data <- .as_dt(data, plottable = TRUE)$dt
  ## A misspelt name stops before any note (#251)
  .check_column(data, by, "by")
  ## Stop if no continuous features
  continuous <- .select_cols(data, .col_meta(data, binary_as_factor = binary_as_factor), "continuous")
  if (ncol(continuous) == 0) .stats_skip("No Continuous Features!", sys.call(), "boxplot")
  ## Check feature to be broken down
  by_feature <- data[[by]]
  if (is.null(by_feature)) stop(paste0("Feature \"", by, "\" not found!"))
  ## The report planner has a twin of this rule, besides() in plan_sections.R: change them together
  if (all(names(continuous) == by)) .stats_skip_by(by, sys.call(), "boxplot")
  dt <- suppressWarnings(melt.data.table(data.table(continuous, "by_f" = .groupBy(by_feature)), id.vars = "by_f"))
  dt2 <- dt[variable != by]
  feature_names <- unique(dt2[["variable"]])
  ## Create list of ggplot objects
  pages <- .paginate(feature_names, nrow, ncol, function(features) {
    base_plot <- ggplot(.page_rows(dt2, features), aes(x = by_f, y = value)) +
      do.call("geom_boxplot", geom_boxplot_args) +
      do.call(paste0("scale_y_", scale_y), list()) +
      coord_flip() +
      xlab(by)
    if (!identical(geom_jitter_args, list())) base_plot <- base_plot + do.call("geom_jitter", geom_jitter_args)
    base_plot
  })
  ## Plot objects
  .present_pages(
    plots = pages$plots,
    layout = pages$layout,
    title = title,
    ggtheme = ggtheme,
    theme_config = theme_config,
    plotly = plotly,
    facet_wrap_args = list(
      "facet" = ~ variable,
      "nrow" = nrow,
      "ncol" = ncol,
      "scales" = "free_x"
    )
  )
}
