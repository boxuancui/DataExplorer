#' Plot histogram
#'
#' Plot histograms for continuous features and optionally Date columns.
#' @param data input data
#' @param by feature name to be broken down by. If \code{NULL}, no grouping. If a continuous feature, values are grouped into 5 equal ranges; otherwise all categories of a discrete feature are used.
#' @param binary_as_factor treat binary as categorical? Default is \code{TRUE}.
#' @param geom_histogram_args a list of other arguments to \link[ggplot2]{geom_histogram}
#' @param scale_x scale of x axis. See \link[ggplot2]{scale_x_continuous} for all options. Default is \code{continuous}.
#' @param title plot title
#' @param ggtheme complete ggplot2 themes. The default is \link[ggplot2]{theme_gray}.
#' @param theme_config a list of configurations to be passed to \link[ggplot2]{theme}.
#' @param nrow number of rows per page. Default is 4.
#' @param ncol number of columns per page. Default is 4.
#' @param parallel enable parallel? Default is \code{FALSE}.
#' @param plotly if \code{TRUE}, convert to interactive plotly object (requires the \pkg{plotly} package). Default is \code{FALSE}.
#' @param include_dates include nonempty Date columns? Default is \code{FALSE}.
#'   Dates are shown on separate pages with calendar axes. \code{scale_x}
#'   applies to the numeric pages, and date bin widths are measured in days.
#' @details To include Date histograms in \code{create_report()}, set the
#'   histogram configuration to \code{list(include_dates = TRUE)}.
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
#' # Preserve calendar axes for Date columns
#' observations <- data.frame(level = 1:5, date = as.Date("2026-01-01") + 0:4)
#' plot_histogram(observations, include_dates = TRUE)

plot_histogram <- function(data, by = NULL, binary_as_factor = TRUE,
                           geom_histogram_args = list("bins" = 30L),
                           scale_x = "continuous",
                           title = NULL,
                           ggtheme = theme_gray(), theme_config = list(),
                           nrow = 4L, ncol = 4L,
                           parallel = FALSE, plotly = FALSE, include_dates = FALSE) {
  ## Declare variable first to pass R CMD check
  variable <- value <- by_f <- NULL
  if (!is.data.table(data)) data <- data.table(data)

  split_data <- split_columns(data, binary_as_factor = binary_as_factor)
  columns <- list(numeric = split_data$continuous)
  if (isTRUE(include_dates)) {
    date_names <- histogram_date_columns(split_data$discrete)
    columns$date <- split_data$discrete[, date_names, with = FALSE]
  }

  if (!is.null(by)) {
    by_feature <- data[[by]]
    if (is.null(by_feature)) stop(paste0("Feature \"", by, "\" not found!"))
    if (is.numeric(by_feature)) by_feature <- cut_interval(by_feature, 5)
    columns <- lapply(columns, function(features) {
      features[, setdiff(names(features), make.names(by)), with = FALSE]
    })
  }
  columns <- Filter(function(features) ncol(features) > 0L, columns)
  if (length(columns) == 0L) stop("No continuous features found!")

  plot_list <- list()
  page_layout <- list()
  for (kind in names(columns)) {
    features <- columns[[kind]]
    feature_names <- names(features)
    if (is.null(by)) {
      dt <- suppressWarnings(melt.data.table(features, measure.vars = feature_names, variable.factor = FALSE))
    } else {
      dt <- suppressWarnings(melt.data.table(data.table(features, by_f = by_feature), id.vars = "by_f", variable.factor = FALSE))
    }
    layout <- .getPageLayout(nrow, ncol, length(feature_names))
    x_scale <- if (kind == "date") "date" else scale_x
    pages <- .lapply(
      parallel = parallel,
      X = layout,
      FUN = function(x) {
        page <- dt[variable %in% feature_names[x]]
        if (is.null(by)) {
          p <- ggplot(page, aes(x = .data[["value"]])) +
            do.call("geom_histogram", c("na.rm" = TRUE, geom_histogram_args))
        } else {
          p <- ggplot(page, aes(x = .data[["value"]], fill = .data[["by_f"]])) +
            do.call("geom_histogram", c("na.rm" = TRUE, "position" = "identity", "alpha" = 0.5, geom_histogram_args)) +
            labs(fill = by)
        }
        p + do.call(paste0("scale_x_", x_scale), list()) + ylab("Frequency")
      }
    )
    plot_list <- c(plot_list, pages)
    page_layout <- c(page_layout, layout)
  }
  names(page_layout) <- paste("Page", seq_along(page_layout))
  ## Plot objects
  class(plot_list) <- c("multiple", class(plot_list))
  plotDataExplorer(
    plot_obj = plot_list,
    page_layout = page_layout,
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

histogram_date_columns <- function(data) {
  names(data)[vapply(data, function(x) inherits(x, "Date") && any(!is.na(x)), logical(1))]
}
