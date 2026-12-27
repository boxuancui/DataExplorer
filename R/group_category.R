#' Group categories for discrete features
#'
#' Sometimes discrete features have sparse categories. This function will group the sparse categories for a discrete feature based on a given threshold.
#' @param data input data
#' @param feature name of the discrete feature to be collapsed.
#' @param threshold the bottom x\% categories to be grouped, e.g., if set to 20\%, categories with cumulative frequency of the bottom 20\% will be grouped
#' @param update logical, indicating if the data should be modified. The default is \code{FALSE}. Setting to \code{TRUE} will modify the input \link[data.table]{data.table} object directly. Otherwise, input class will be returned.
#' @param measure name of feature to be used as an alternative measure. Infinite values in it stop with an error; missing values are left out of its sums.
#' @param category_name name of the new category if update is set to \code{TRUE}. The default is "OTHER".
#' @param exclude categories to be excluded from grouping when update is set to \code{TRUE}.
#' @keywords group_category
#' @return If \code{update} is set to \code{FALSE}, returns the categories that would be kept, in descending order of frequency (or of \code{measure}), with their count \code{cnt}, share \code{pct} and cumulative share \code{cum_pct}. A category is kept unless it lies wholly in the bottom \code{threshold} share, so the category that crosses the \code{1 - threshold} boundary is kept too, e.g., with counts of 85, 10 and 5 and \code{threshold = 0.2}, the first is returned. The output class will match the class of input data.
#' If \code{update} is set to \code{TRUE}, updated data will be returned, and the output class will match the class of input data.
#' A vector is treated as one column named \code{data}: the categories are returned as a data.frame, and updated data as a vector. A grouped tibble comes back as a plain one.
#' @details If a continuous feature is passed to the argument \code{feature}, it will be force set to \link[base]{character}.
#' @export group_category
#' @examples
#' # Load packages
#' library(data.table)
#'
#' # Generate data
#' data <- data.table("a" = as.factor(round(rnorm(500, 10, 5))), "b" = rexp(500, 500))
#'
#' # View cumulative frequency without collpasing categories
#' group_category(data, "a", 0.2)
#'
#' # View cumulative frequency based on another measure
#' group_category(data, "a", 0.2, measure = "b")
#'
#' # Group bottom 20% categories based on cumulative frequency
#' group_category(data, "a", 0.2, update = TRUE)
#' plot_bar(data)
#'
#' # Exclude categories from being grouped
#' dt <- data.table("a" = c(rep("c1", 25), rep("c2", 10), "c3", "c4"))
#' group_category(dt, "a", 0.8, update = TRUE, exclude = c("c3", "c4"))
#' plot_bar(dt)
#'
#' # Return from non-data.table input
#' df <- data.frame("a" = as.factor(round(rnorm(50, 10, 5))), "b" = rexp(50, 10))
#' group_category(df, "a", 0.2)
#' group_category(df, "a", 0.2, measure = "b", update = TRUE)
#' group_category(df, "a", 0.2, update = TRUE)

group_category <- function(data, feature, threshold, measure, update = FALSE, category_name = "OTHER", exclude = NULL) {
  ## Declare variable first to pass R CMD check
  cnt <- pct <- cum_pct <- amount <- NULL
  ## Set data to data.table (data.table input is changed in place only if update is TRUE)
  input <- .as_dt(data)
  is_data_table <- is.data.table(data)
  data <- input$dt
  feature <- .given_names(data, feature)
  if (!missing(measure)) measure <- .given_names(data, measure)
  ## A feature or measure that is not a column would be added as one, or fail obscurely (#251)
  unknown <- setdiff(c(feature, if (!missing(measure)) measure), names(data))
  if (length(unknown) > 0L) .stop_unknown_columns(unknown)
  ## Shares of an infinite total are NaN. Stop before `data` is changed (#294)
  if (!missing(measure) && any(is.infinite(.plain_values(data[[measure]])))) {
    stop("Infinite values in ", measure, ". Replace them with NA to use it as the measure.", call. = FALSE)
  }
  ## Set feature to discrete
  if (update) set(data, j = feature, value = as.character(.plain_values(data[[feature]])))
  ## Count under names of our own: inside `[`, a column with the name of a variable here is read instead (#304)
  values <- data.table(category = as.character(.plain_values(data[[feature]])))
  if (missing(measure)) {
    ## Count frequency of each category and order in descending order
    var <- values[, list(cnt = .N), by = "category"][order(-cnt)]
  } else {
    set(values, j = "amount", value = .plain_values(data[[measure]]))
    var <- values[, list(cnt = sum(amount, na.rm = TRUE)), by = "category"][order(-cnt)]
  }
  ## Calcualte cumulative frequency for each category
  var[, pct := cnt / sum(cnt)][, cum_pct := cumsum(pct)]
  ## Identify categories not to be collapased: a category is kept if it starts below the threshold boundary
  keep <- var[["cum_pct"]] - var[["pct"]] < (1 - threshold)
  top_cat <- var[["category"]][keep]
  if (update) {
    rows <- which(!(data[[feature]] %in% c(top_cat, exclude)))
    set(data, i = rows, j = feature, value = category_name)
    if (!is_data_table) return(input$restore(data))
  } else {
    output <- var[keep]
    ## The counts make way for a feature of their name
    setnames(output, c(feature, .unused_names(feature, c("cnt", "pct", "cum_pct"))))
    return(input$table(output))
  }
}
