#' Create scatterplot for all features
#'
#' This function creates scatterplot for all features fixing on a selected feature.
#' Only continuous features are plotted against it; other features (discrete, dates and all missing) are ignored with a message.
#' @param data input data
#' @param by feature name to be fixed at
#' @param sampled_rows number of rows to sample if data has too many rows. Default is all rows, which means do not sample.
#' @param geom_point_args a list of other arguments to \link[ggplot2]{geom_point}
#' @param geom_jitter_args a list of other arguments to \link[ggplot2]{geom_jitter}. If empty, \link[ggplot2]{geom_jitter} will not be added.
#' @param scale_x scale of original x axis (before \code{coord_flip}). See \link[ggplot2]{scale_x_continuous} for all options. Default is \code{NULL}.
#' @param scale_y scale of original y axis (before \code{coord_flip}). See \link[ggplot2]{scale_y_continuous} for all options. Default is \code{NULL}.
#' @param title plot title
#' @param ggtheme complete ggplot2 themes. The default is \link[ggplot2]{theme_gray}.
#' @param theme_config a list of configurations to be passed to \link[ggplot2]{theme}.
#' @param nrow number of rows per page
#' @param ncol number of columns per page
#' @param parallel deprecated and ignored; plots are built serially. Default is \code{FALSE}.
#' @param plotly if \code{TRUE}, convert to interactive plotly object (requires the \pkg{plotly} package). Default is \code{FALSE}.
#' @return invisibly return the named list of ggplot objects
#' @keywords plot_scatterplot
#' @import data.table
#' @import ggplot2
#' @export
#' @seealso \link[ggplot2]{geom_point}
#' @examples
#' plot_scatterplot(iris, by = "Species")
#'
#' # Plot skewed data on log scale
#' set.seed(1)
#' skew <- data.frame(replicate(5L, rbeta(1000, 1, 5000)))
#' plot_scatterplot(skew, by = "X5", ncol = 2L)
#' plot_scatterplot(skew, by = "X5", scale_x = "log10",
#' scale_y = "log10", ncol = 2L)
#' 
#' # Plot with `geom_jitter`
#' plot_scatterplot(iris, by = "Species",
#' geom_jitter_args = list(width = NULL)) # Turn on with default settings
#' plot_scatterplot(iris, by = "Species",
#' geom_jitter_args = list(width = 0.1, height = 0.1))
#' 
#' \dontrun{
#' # Customize themes
#' library(ggplot2)
#' plot_scatterplot(
#'   data = mpg,
#'   by = "hwy",
#'   geom_point_args = list(size = 1L),
#'   theme_config = list("axis.text.x" = element_text(angle = 90)),
#'   ncol = 4L
#' )
#' }

plot_scatterplot <- function(data, by, sampled_rows = nrow(data),
                             geom_point_args = list(),
                             geom_jitter_args = list(),
                             scale_x = NULL,
                             scale_y = NULL,
                             title = NULL,
                             ggtheme = theme_gray(), theme_config = list(),
                             nrow = 3L, ncol = 3L,
                             parallel = FALSE, plotly = FALSE) {
  .check_parallel(parallel)
  ## Declare variable first to pass R CMD check
  variable <- kind <- name <- NULL
  ## Set data to data.table, with columns plots cannot use converted (#219, #227)
  data <- .as_dt(data, plottable = TRUE)$dt
  ## A misspelt name stops before any note (#251)
  by <- .check_column(data, by, "by")
  ## Sample data if necessary
  if (sampled_rows < nrow(data)) data <- data[sample.int(nrow(data), sampled_rows)]
  ## Plot continuous features only: melting any other column with them turned every value into text (#220)
  meta <- .col_meta(data)
  ignored <- meta[kind != "continuous" & name != by]
  if (nrow(ignored)) {
    kind_label <- c(discrete = "discrete", date = "date", datetime = "date-time", all_missing = "all missing")
    .with_notes(.stats_note(paste0(c(
      nrow(ignored), " columns ignored as not continuous.\n",
      paste0(ignored$name, ": ", kind_label[ignored$kind], "\n")
    ), collapse = "")), sys.call())
  }
  ## A `by` that is not a column is left to melt, which stops as it always has
  keep <- intersect(c(by, setdiff(.cols(meta, "continuous"), by)), names(data))
  dt <- suppressWarnings(melt.data.table(data[, keep, with = FALSE], id.vars = by))
  ## The report planner has a twin of this rule in plan_sections.R: change them together
  if (all(keep == by)) .stats_skip_by(by, sys.call(), "scatterplot")
  feature_names <- unique(dt[["variable"]])
  ## Create list of ggplot objects
  pages <- .paginate(feature_names, nrow, ncol, function(features) {
    base_plot <- ggplot(.page_rows(dt, features), aes(x = .data[[by]], y = .data[["value"]])) +
      do.call("geom_point", geom_point_args) +
      coord_flip() +
      xlab(by)
    if (!is.null(scale_x)) base_plot <- base_plot + do.call(paste0("scale_x_", scale_x), list())
    if (!is.null(scale_y)) base_plot <- base_plot + do.call(paste0("scale_y_", scale_y), list())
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
      "scales" = "free_x",
      "shrink" = FALSE
    )
  )
}
