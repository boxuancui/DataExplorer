#' Plot histogram
#'
#' Plot histogram for each continuous and date feature.
#' Dates and date-times are shown on their own pages with calendar axes.
#' @param data input data
#' @param by feature name to be broken down by. If \code{NULL}, no grouping. If a continuous or date feature, values are grouped into 5 equal ranges; otherwise all categories of a discrete feature are used.
#' @param binary_as_factor treat binary as categorical? Default is \code{TRUE}.
#' @param geom_histogram_args a list of other arguments to \link[ggplot2]{geom_histogram}
#' @param scale_x scale of x axis for continuous features. See \link[ggplot2]{scale_x_continuous} for all options. Default is \code{continuous}. Date features always use a calendar axis.
#' @param title plot title
#' @param ggtheme complete ggplot2 themes. The default is \link[ggplot2]{theme_gray}.
#' @param theme_config a list of configurations to be passed to \link[ggplot2]{theme}.
#' @param nrow number of rows per page. Default is 4.
#' @param ncol number of columns per page. Default is 4.
#' @param parallel deprecated and ignored; plots are built serially. Default is \code{FALSE}.
#' @param plotly if \code{TRUE}, convert to interactive plotly object (requires the \pkg{plotly} package). Default is \code{FALSE}.
#' @return invisibly return the named list of ggplot objects
#' @keywords plot_histogram
#' @import data.table
#' @import ggplot2
#' @export
#' @seealso \link[ggplot2]{geom_histogram} \link{plot_density}
#' @examples
#' # Plot iris data
#' plot_histogram(iris, ncol = 2L)
#'
#' # Plot histogram by a discrete feature
#' plot_histogram(iris, by = "Species", ncol = 2L)
#'
#' # Plot skewed data on log scale
#' set.seed(1)
#' skew <- data.frame(replicate(4L, rbeta(1000, 1, 5000)))
#' plot_histogram(skew, ncol = 2L)
#' plot_histogram(skew, scale_x = "log10", ncol = 2L)
#'
#' # Dates are plotted on a calendar axis
#' events <- data.frame(
#'   amount = rlnorm(100),
#'   date = as.Date("2025-01-01") + sample.int(365, 100, TRUE)
#' )
#' plot_histogram(events)

plot_histogram <- function(data, by = NULL, binary_as_factor = TRUE,
                           geom_histogram_args = list("bins" = 30L),
                           scale_x = "continuous",
                           title = NULL,
                           ggtheme = theme_gray(), theme_config = list(),
                           nrow = 4L, ncol = 4L,
                           parallel = FALSE, plotly = FALSE) {
  .check_parallel(parallel)
  ## Set data to data.table, with columns plots cannot use converted (#219, #227)
  data <- .as_dt(data, plottable = TRUE)$dt
  ## A misspelt name stops before any note (#251)
  by <- .check_column(data, by, "by")
  ## Create ggplot objects for each page
  stats <- .stats_distribution(data, .col_meta(data, binary_as_factor = binary_as_factor), by, call = sys.call())
  pages <- .distributionPages(
    groups = stats$tables$groups, scale_x = scale_x,
    nrow = nrow, ncol = ncol,
    FUN = function(page) {
      if (is.null(by)) {
        ggplot(page, aes(x = .data[["value"]])) +
          do.call("geom_histogram", c("na.rm" = TRUE, geom_histogram_args)) +
          ylab("Frequency")
      } else {
        ggplot(page, aes(x = .data[["value"]], fill = .data[["by_f"]])) +
          do.call("geom_histogram", c("na.rm" = TRUE, "position" = "identity", "alpha" = 0.5, geom_histogram_args)) +
          ylab("Frequency") +
          labs(fill = by)
      }
    }
  )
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
      "scales" = "free"
    )
  )
}
