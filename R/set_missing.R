#' Set all missing values to indicated value
#'
#' Quickly set all missing values to indicated value.
#' @param data input data, in \link[data.table]{data.table} format only.
#' @param value a single value or a list of two values to be set to. See 'Details'.
#' @param exclude column index or name to be excluded.
#' @keywords set_missing
#' @details The class of \code{value} will determine what type of columns to be set, e.g., if \code{value} is 0, then missing values for continuous features will be set.
#' Each type of value fills only these column types: a number fills double columns, and integer columns only if it is a whole number; a character value fills character and factor columns (a factor gains the value as a new level when it is not one already, and the message says so); a logical value fills logical columns; a \link[base]{Date} value fills Date columns.
#' Other columns, e.g., date-time (POSIXct) and difftime columns, and columns a value does not fit, are left unchanged and not reported.
#' When supplying a list of two values, only one numeric and one non-numeric is allowed.
#' @details \bold{This function updates \link[data.table]{data.table} object directly.} Otherwise, output data will be returned matching input object class. A vector is treated as one column named \code{data}, and returned as a vector.
#' @import data.table
#' @export
#' @examples
#' # Load packages
#' library(data.table)
#'
#' # Generate missing values in iris data
#' dt <- data.table(iris)
#' for (j in 1:4) set(dt, i = sample.int(150, j * 30), j, value = NA_integer_)
#' set(dt, i = sample.int(150, 25), 5L, value = NA_character_)
#'
#' # Set all missing values to 0L and unknown
#' dt2 <- copy(dt)
#' set_missing(dt2, list(0L, "unknown"))
#'
#' # Set missing numerical values to 0L
#' dt3 <- copy(dt)
#' set_missing(dt3, 0L)
#'
#' # Set missing discrete values to unknown
#' dt4 <- copy(dt)
#' set_missing(dt4, "unknown")
#'
#' # Set missing values excluding some columns
#' dt5 <- copy(dt)
#' set_missing(dt4, 0L, 1L:2L)
#' set_missing(dt4, 0L, names(dt5)[3L:4L])
#'
#' # Return from non-data.table input
#' set_missing(airquality, 999999L)

set_missing <- function(data, value, exclude = NULL) {
  if (!(length(value) %in% seq(2))) stop("Please specify one single value or a list of two values!")
  ## Set data to data.table (data.table input is changed in place)
  input <- .as_dt(data, unique_names = FALSE)
  is_data_table <- is.data.table(data)
  data <- input$dt

  if (!is.numeric(exclude)) {
    exclude_ind <- which(names(data) %in% exclude)
  } else {
    exclude_ind <- exclude
  }

  if (length(value) == 1) {
    if (is.numeric(value)) {
      col_ind <- which(sapply(data, is.numeric))
    } else {
      col_ind <- which(!sapply(data, is.numeric))
    }
    for (j in setdiff(col_ind, exclude_ind)) .fill_missing(data, j, value)
  } else {
    if (!is.list(value)) stop("Value must be a list of two!")
    val_ind <- sapply(value, is.numeric)
    if (val_ind[1] == val_ind[2]) stop("Please set one numerical value!")
    val_c <- value[[which(val_ind)]]
    val_d <- value[[which(!val_ind)]]
    col_c <- which(sapply(data, is.numeric))
    col_d <- which(!sapply(data, is.numeric))
    for (j in setdiff(col_c, exclude_ind)) .fill_missing(data, j, val_c)
    for (j in setdiff(col_d, exclude_ind)) .fill_missing(data, j, val_d)
  }
  ## Set data class back to original
  if (!is_data_table) return(input$restore(data))
}

#' Fill the missing values of one column, if the value fits its type
#'
#' Integer columns accept only integer-valued numbers; character and factor columns accept a character value;
#' logical and Date columns accept a value of their own type. Other columns are left alone.
#' @param data data.table, changed in place.
#' @param j column index.
#' @param value single value.
#' @return number of values set, invisibly.
#' @noRd
.fill_missing <- function(data, j, value) {
  col <- data[[j]]
  fits <- if (is.numeric(value)) {
    is.numeric(col) && (is.double(col) || (is.finite(value) && value == round(value) && abs(value) <= .Machine$integer.max))
  } else if (is.character(value)) {
    is.character(col) || is.factor(col)
  } else if (is.logical(value)) {
    is.logical(col)
  } else {
    inherits(value, "Date") && inherits(col, "Date")
  }
  na_ind <- which(is.na(col))
  if (!fits || length(na_ind) == 0L) return(invisible(0L))
  ## A character value fills a factor by adding it as a level, which the message says (#251)
  new_level <- is.factor(col) && !(value %in% levels(col))
  set(data, i = na_ind, j = j, value = value)
  message(paste0("Column [", names(data)[j], "]: Set ", length(na_ind), " missing values to ", value,
                 if (new_level) " (added as a new level)" else ""))
  invisible(length(na_ind))
}
