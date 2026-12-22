#' Plot QQ plot
#'
#' Plot quantile-quantile for each continuous feature
#' @param data input data
#' @param by feature name to be broken down by. If selecting a continuous or date feature, it will be grouped by 5 equal ranges, otherwise, all existing categories for a discrete feature. Default is \code{NULL}.
#' @param sampled_rows number of rows to sample if data has too many rows. Default is all rows, which means do not sample.
#' @param geom_qq_args a list of other arguments to \link[ggplot2]{geom_qq}
#' @param geom_qq_line_args a list of other arguments to \link[ggplot2]{geom_qq_line}
#' @param title plot title
#' @param ggtheme complete ggplot2 themes. Default is \link[ggplot2]{theme_gray}.
#' @param theme_config a list of configurations to be passed to \link[ggplot2]{theme}
#' @param nrow number of rows per page. Default is 3.
#' @param ncol number of columns per page. Default is 3.
#' @param parallel deprecated and ignored; plots are built serially. Default is \code{FALSE}.
#' @param plotly if \code{TRUE}, convert to interactive plotly object (requires the \pkg{plotly} package). Default is \code{FALSE}.
#' The QQ lines are then drawn as paths through each sample's range (unless \code{geom_qq_line_args} gives a \code{geom}),
#' since plotly cannot convert the default \code{abline} in these facets.
#' @return invisibly return the named list of ggplot objects
#' @keywords plot_qq
#' @import data.table
#' @import ggplot2
#' @export
#' @examples
#' plot_qq(iris)
#' plot_qq(iris, by = "Species", ncol = 2L)
#'
#' plot_qq(
#'   data = airquality,
#'   geom_qq_args = list(na.rm = TRUE),
#'   geom_qq_line_args = list(na.rm = TRUE)
#' )

plot_qq <- function(data, by = NULL, sampled_rows = nrow(data),
                    geom_qq_args = list(), geom_qq_line_args = list(),
                    title = NULL,
                    ggtheme = theme_gray(), theme_config = list(),
                    nrow = 3L, ncol = 3L,
                    parallel = FALSE, plotly = FALSE) {
  .check_parallel(parallel)
  ## Declare variable first to pass R CMD check
  variable <- value <- group <- NULL
  ## plotly converts an abline by reshaping the facet layout into a column named "variable", which the facets
  ## already have ("Names must be unique"), so draw the lines as paths for plotly (#239)
  if (plotly && is.null(geom_qq_line_args[["geom"]])) geom_qq_line_args[["geom"]] <- "path"
  ## Set data to data.table, with columns plots cannot use converted (#219, #227)
  data <- .as_dt(data, plottable = TRUE)$dt
  ## A misspelt name stops before any note (#251)
  by <- .check_column(data, by, "by")
  ## Sample data if necessary
  if (sampled_rows < nrow(data)) {
    ## Drawn outside `[`, where a column called `data` or `sampled_rows` would be read instead (#304)
    rows <- sample.int(nrow(data), sampled_rows)
    data <- data[rows]
  }
  ## Stop if no continuous features
  continuous <- .select_cols(data, .col_meta(data), "continuous")
  if (ncol(continuous) == 0) .stats_skip("No Continuous Features!", sys.call(), "qq")
  ## Check feature to be broken down
  if (!is.null(by)) {
    by_feature <- data[[by]]
    ## The report planner has a twin of this rule, besides() in plan_sections.R: change them together
    if (all(names(continuous) == by)) .stats_skip_by(by, sys.call(), "qq")
    dt <- .melt_by(continuous, .groupBy(by_feature), "group")
    dt2 <- dt[variable != by]
  } else {
    dt2 <- suppressWarnings(melt.data.table(data.table(continuous), measure.vars = names(continuous)))
  }
  feature_names <- unique(dt2[["variable"]])
  ## Count features to plot (when by is continuous it is removed from plot, so nplots is one less)
  nplots <- ncol(continuous)
  if (!is.null(by) && by %in% names(continuous)) nplots <- nplots - 1L
  ## Create list of ggplot objects
  pages <- .paginate(feature_names[seq_len(nplots)], nrow, ncol, function(features) {
    page <- .page_rows(dt2, features)
    ## ggplot2 cannot compute quantiles for panels none of which has a finite value: leave them empty (#294)
    if (!any(is.finite(page$value))) return(ggplot(page) + geom_blank())
    if (is.null(by)) {
      ggplot(page, aes(sample = value)) +
        do.call("geom_qq", geom_qq_args) +
        do.call("geom_qq_line", geom_qq_line_args)
    } else {
      ggplot(page, aes(sample = value, color = group)) +
        do.call("geom_qq", geom_qq_args) +
        do.call("geom_qq_line", geom_qq_line_args)
    }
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
      "scales" = "free_y"
    )
  )
}
