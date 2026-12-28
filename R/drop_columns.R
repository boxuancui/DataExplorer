#' Drop selected variables
#'
#' Quickly drop variables by either column names or positions.
#' @param data input data
#' @param ind a vector of either names or column positions of the variables to be dropped.
#' @keywords drop_columns
#' @details \bold{This function updates \link[data.table]{data.table} object directly.} A data.table read with \code{readRDS} or \code{load} cannot lose columns in place: run \link[data.table]{setDT} on it first, or the function stops. Otherwise, output data will be returned matching input object class. A vector is treated as one column named \code{data}, and returned as a vector. A grouped tibble comes back as a plain one.
#' @return The data without the columns, in the class of the input. For a \link[data.table]{data.table}, which is changed in place, \code{NULL}, invisibly.
#' @export
#' @examples
#' # Load packages
#' library(data.table)
#'
#' # Generate data
#' dt <- data.table(sapply(setNames(letters, letters), function(x) {assign(x, rnorm(10))}))
#' dt2 <- copy(dt)
#'
#' # Drop variables by name
#' names(dt)
#' drop_columns(dt, letters[2L:25L])
#' names(dt)
#'
#' # Drop variables by column position
#' names(dt2)
#' drop_columns(dt2, seq(2, 25))
#' names(dt2)
#'
#' # Return from non-data.table input
#' df <- data.frame(sapply(setNames(letters, letters), function(x) {assign(x, rnorm(10))}))
#' drop_columns(df, letters[2L:25L])

drop_columns <- function(data, ind) {
  expr <- substitute(data)
  ## Set data to data.table (data.table input is changed in place)
  input <- .as_dt(data, unique_names = FALSE)
  is_data_table <- is.data.table(data)
  given <- data
  data <- input$dt
  ## Drop columns
  data[, (ind) := NULL]
  if (is_data_table) .check_dropped(given, data, expr)
  ## Set data class back to original
  if (!is_data_table) return(input$restore(data))
}

#' Stop when the user's data.table still has the columns dropped from it
#'
#' data.table changes a copy instead when the table has lost its internal pointer, e.g., in \code{readRDS} (#353).
#' @param given the user's data.table.
#' @param data the data.table without the columns.
#' @param expr expression the user gave for the data.
#' @noRd
.check_dropped <- function(given, data, expr) {
  if (length(given) == length(data)) return(invisible())
  ## setDT() takes a name or an element of a list, but silently changes nothing deeper in a list. A pipe's `.` is no name
  is_name <- function(x) is.name(x) && !identical(x, quote(.))
  element <- is.call(expr) && identical(expr[[1L]], quote(`$`)) && is_name(expr[[2L]])
  name <- if (is_name(expr) || element) deparse1(expr, backtick = TRUE)
  stop(
    "The columns are still in ", if (is.null(name)) "the data" else paste0("`", gsub("`", "", name, fixed = TRUE), "`"), ": data.table cannot drop columns of a table read with ",
    "readRDS() or load(), or made without data.table(). ",
    if (is.null(name)) "Give the data a name of its own, run data.table::setDT() on that name" else paste0("Run data.table::setDT(", name, ") first"),
    ", then try again.", call. = FALSE
  )
}
