#' Plot bar chart
#'
#' Plot bar chart for each discrete feature, based on either frequency or another continuous feature.
#' @param data input data
#' @param with name of continuous feature to be summed. Default is \code{NULL}, i.e., frequency.
#' @param by discrete or date feature name to be broken down by. A date feature is grouped into 5 equal time periods.
#' @param by_position position argument in \link[ggplot2]{geom_bar} if \code{by} is supplied. Default is \code{"fill"}.
#' @param maxcat maximum categories allowed for each feature. Default is 50.
#' @param order_bar logical, indicating if bars should be ordered. Default is \code{TRUE}.
#' @param binary_as_factor treat binary as categorical? Default is \code{TRUE}.
#' @param title plot title
#' @param ggtheme complete ggplot2 themes. Default is \link[ggplot2]{theme_gray}.
#' @param theme_config a list of configurations to be passed to \link[ggplot2]{theme}
#' @param nrow number of rows per page. Default is 3.
#' @param ncol number of columns per page. Default is 3.
#' @param parallel deprecated and ignored; plots are built serially. Default is \code{FALSE}.
#' @param plotly if \code{TRUE}, convert to interactive plotly object (requires the \pkg{plotly} package). Default is \code{FALSE}.
#' @return invisibly return the named list of ggplot objects
#' @keywords plot_bar
#' @details If a discrete feature contains more categories than \code{maxcat} specifies, it will not be passed to the plotting function. The \code{by} feature is kept whatever its number of categories.
#' @details Date and date-time features are not plotted as bars. See \link{plot_histogram}.
#' @export
#' @examples
#' # Plot bar charts for diamonds dataset
#' library(ggplot2)
#' plot_bar(diamonds)
#' plot_bar(diamonds, maxcat = 5)
#'
#' # Plot bar charts with `price`
#' plot_bar(diamonds, with = "price")
#' 
#' # Plot bar charts by `cut`
#' plot_bar(diamonds, by = "cut")
#' plot_bar(diamonds, by = "cut", by_position = "dodge")
#'
#' \dontrun{
#' # Interactive plotly version (requires the plotly package)
#' # plot_bar(diamonds, plotly = TRUE)
#' }

plot_bar <- function(data, with = NULL,
                     by = NULL, by_position = "fill",
                     maxcat = 50, order_bar = TRUE, binary_as_factor = TRUE,
                     title = NULL,
                     ggtheme = theme_gray(), theme_config = list(),
                     nrow = 3L, ncol = 3L,
                     parallel = FALSE, plotly = FALSE) {
  .check_parallel(parallel)
  ## Set data to data.table, with columns plots cannot use converted (#219, #227)
  data <- .as_dt(data, plottable = TRUE)$dt
  ## A misspelt name stops before any note (#251)
  with <- .check_column(data, with, "with")
  by <- .check_column(data, by, "by")
  ## Count categories of discrete features
  meta <- .col_meta(data, binary_as_factor = binary_as_factor)
  stats <- .with_notes(.stats_bar(data, meta, with, by, maxcat, call = sys.call()), sys.call())
  ## `by` has no bars of its own: laid out, it could fill a page by itself, which fails to draw (#226)
  feature_names <- setdiff(stats$tables$features$feature, by)
  ## Label bars on a copy, leaving the statistics as they are
  dt2 <- copy(stats$tables$counts)
  ## .stats_bar() may have renamed its columns to make way for `by` (#304)
  cols <- stats$columns
  ## ggplot2 overwrites a column called PANEL with its panel numbers (#304)
  by_col <- if (!is.null(by)) .unused_names("PANEL", by)[[1L]]
  if (!is.null(by)) setnames(dt2, by, by_col)
  cols <- c(cols, .unused_names(c(by_col, cols), "facet_value"))
  set(dt2, j = cols[["facet_value"]], value = paste0(dt2[[cols[["value"]]]], "___", dt2[[cols[["variable"]]]]))
  ## With `order_bar`, the bars' names hold the feature too, but their labels do not
  category <- setNames(paste0(dt2[[cols[["value"]]]]), dt2[[cols[["facet_value"]]]])
  value <- as.name(cols[["value"]])
  frequency <- as.name(cols[["frequency"]])
  facet_value <- as.name(cols[["facet_value"]])
  ## Create list of ggplot objects
  pages <- .paginate(feature_names, nrow, ncol, function(features) {
    if (order_bar) {
      base_plot <- ggplot(.page_rows(dt2, features, cols[["variable"]]),
                          aes(x = reorder(!!facet_value, !!frequency, FUN = sum), y = !!frequency))
    } else {
      base_plot <- ggplot(.page_rows(dt2, features, cols[["variable"]]), aes(x = !!value, y = !!frequency))
    }
    if (is.null(by)) {
      base_plot2 <- base_plot +
        geom_bar(stat = "identity") +
        ylab(ifelse(is.null(with), "Frequency", toTitleCase(with)))
    } else {
      base_plot2 <- base_plot +
        geom_bar(stat = "identity", aes(fill = .data[[by_col]]), position = by_position) +
        ylab("")
      if (by_col != by) base_plot2 <- base_plot2 + labs(fill = by)
    }
    base_plot2 +
      scale_x_discrete(labels = function(x) if (order_bar) unname(category[x]) else x) +
      coord_flip() +
      xlab("")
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
      "facet" = stats::reformulate(cols[["variable"]]),
      "nrow" = nrow,
      "ncol" = ncol,
      "scales" = "free"
    )
  )
}
