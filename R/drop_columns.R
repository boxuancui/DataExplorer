#' Drop selected variables
#'
#' Quickly drop variables by either column names or positions.
#' @param data input data
#' @param ind a vector of either names or column positions of the variables to be dropped.
#' @keywords drop_columns
#' @details \bold{This function updates \link[data.table]{data.table} object directly.} Otherwise, output data will be returned matching input object class. A vector is treated as one column named \code{data}, and returned as a vector.
#' @import data.table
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
  ## Set data to data.table (data.table input is changed in place)
  input <- .as_dt(data, unique_names = FALSE)
  is_data_table <- is.data.table(data)
  data <- input$dt
  ## Drop columns
  data[, (ind) := NULL]
  ## Set data class back to original
  if (!is_data_table) return(input$restore(data))
}
