#' Set all missing values to indicated value
#'
#' Quickly set all missing values to indicated value.
#' @param data input data
#' @param value a single value or a list of two values to be set to. See 'Details'.
#' @param exclude column index or name to be excluded.
#' @keywords set_missing
#' @details The class of \code{value} will determine what type of columns to be set, e.g., if \code{value} is 0, then missing values for continuous features will be set.
#' Each type of value fills only these column types: a number fills double columns, and integer columns only if it is a whole number; a character value fills character and factor columns and list columns that hold only text (a factor gains the value as a new level when it is not one already, and the message says so); a logical value fills logical columns; a \link[base]{Date}, date-time (\link[base]{POSIXct}), \link[base]{difftime} or complex value fills columns of its type. A factor is read as its label.
#' A message names the columns left missing that you may expect to be filled: integer columns, when the number is not whole or too large; text columns, for a logical value; list columns that do not hold only text, for a character value; and date-time columns for a date, or the reverse. A missing \code{value} fills nothing. Other columns are left unchanged and not reported.
#' When supplying a list of two values, only one numeric and one non-numeric is allowed.
#' @details \bold{This function updates \link[data.table]{data.table} object directly.} Otherwise, output data will be returned matching input object class. A vector is treated as one column named \code{data}, and returned as a vector. A grouped tibble comes back as a plain one.
#' @return The data with its missing values set, in the class of the input. For a \link[data.table]{data.table}, which is changed in place, \code{NULL}, invisibly.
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
  ## A date-time in parts is a list of them, and a list of one is its value
  if (inherits(value, "POSIXlt")) value <- as.POSIXct(value)
  if (is.list(value) && length(value) == 1L) value <- value[[1L]]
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

  col_ind <- setdiff(seq_along(data), exclude_ind)
  is_number <- vapply(data, is.numeric, TRUE)[col_ind]
  if (length(value) == 1) {
    left <- .fill_columns(data, col_ind[is_number == is.numeric(value)], value)
  } else {
    if (!is.list(value)) stop("Value must be a list of two!")
    val_ind <- sapply(value, is.numeric)
    if (val_ind[1] == val_ind[2]) stop("Please set one numerical value!")
    left <- c(
      .fill_columns(data, col_ind[is_number], value[[which(val_ind)]]),
      .fill_columns(data, col_ind[!is_number], value[[which(!val_ind)]])
    )
  }
  if (length(left)) message(paste(unique(left), collapse = "\n"))
  ## Set data class back to original
  if (!is_data_table) return(input$restore(data))
}

#' Fill the missing values of columns with a value of their type
#'
#' Columns of another type are left alone. Those a user may expect to be filled are named in the result (#353).
#' @param data data.table, changed in place.
#' @param columns column indices.
#' @param value single value. A factor is read as its label.
#' @return a sentence for each reason why columns with missing values were not filled.
#' @noRd
.fill_columns <- function(data, columns, value) {
  if (is.factor(value)) value <- as.character(value)
  if (inherits(value, "POSIXlt")) value <- as.POSIXct(value)
  if (length(value) == 1L && is.na(value)) return(paste0("Nothing is filled with ", value, ", since it is a missing value."))
  left <- reasons <- character()
  for (j in columns) {
    col <- data[[j]]
    na_ind <- which(.is_na(col))
    if (length(na_ind) == 0L) next
    fill <- value
    ## A column holds its differences in time in units of its own
    if (inherits(fill, "difftime") && inherits(col, "difftime")) units(fill) <- units(col)
    shown <- if (inherits(fill, "difftime")) format(fill) else as.character(fill)
    reason <- .why_not_filled(col, fill, shown)
    if (is.null(reason)) {
      ## A character value fills a factor by adding it as a level, which the message says (#251)
      new_level <- is.factor(col) && !(fill %in% levels(col))
      set(data, i = na_ind, j = j, value = fill)
      message(paste0("Column [", names(data)[j], "]: Set ", length(na_ind), " missing values to ", shown,
                     if (new_level) " (added as a new level)" else ""))
    } else if (nzchar(reason)) {
      left <- c(left, paste0(.valid_text(names(data)[j]), " (", length(na_ind), " missing)"))
      reasons <- c(reasons, reason)
    }
  }
  vapply(unique(reasons), function(reason) sprintf(reason, toString(left[reasons == reason])), "", USE.NAMES = FALSE)
}

#' Why a value does not fill a column
#'
#' A value is never changed to fit, so an integer column takes only whole numbers (#228).
#' @param col a column with missing values.
#' @param value single value, neither missing nor a factor.
#' @param shown \code{value} as text.
#' @return \code{NULL} when it does; otherwise a sentence with \code{\%s} for the columns, or \code{""} when nobody would
#' expect it to.
#' @noRd
.why_not_filled <- function(col, value, shown) {
  type <- function(x) {
    if (is.numeric(x)) return("number")
    if (is.character(x) || is.factor(x)) return("text")
    if (is.list(x)) return(if (all(vapply(x[!is.na(x)], is.character, TRUE))) "text" else "list")
    if (is.logical(x)) return("logical")
    if (is.complex(x)) return("complex")
    c(intersect(c("Date", "POSIXct", "difftime"), class(x)), "other")[1L]
  }
  types <- c(type(value), type(col))
  if (types[1L] == types[2L] && types[1L] != "other") {
    if (types[1L] %in% c("text", "logical", "complex") || (is.double(col) && !inherits(col, "integer64"))) return(NULL)
    number <- as.numeric(value)
    largest <- if (inherits(col, "integer64")) 2^63 else .Machine$integer.max
    if (number == round(number) && abs(number) <= largest) return(NULL)
    return(paste0("Not filled, since integer columns cannot hold ", shown, ": %s. ",
                  if (number == round(number)) "Make them numeric first." else "Give a whole number, or make them numeric first."))
  }
  switch(
    paste(types, collapse = " "),
    "logical text" = paste0("Not filled, since ", shown, " is logical: %s. To fill text, give \"", shown, "\" as text."),
    "text list" = "Not filled, since these list columns do not hold only text: %s.",
    "Date POSIXct" = paste0("Not filled, since ", shown, " is a date: %s. To fill date-times, give a POSIXct."),
    "POSIXct Date" = paste0("Not filled, since ", shown, " is a date-time: %s. To fill dates, give a Date."),
    ""
  )
}
