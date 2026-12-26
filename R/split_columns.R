#' Split data into discrete and continuous parts
#'
#' This function splits the input data into two \link[data.table]{data.table} objects: discrete and continuous. A feature is continuous if \code{is.numeric} returns \code{TRUE}.
#' @param data input data
#' @param binary_as_factor treat binary as categorical? Default is \code{FALSE}.
#' @keywords split_columns
#' @details Features with all missing values will be dropped from the output data, but will be counted towards the column count.
#' @details A vector is treated as one column named \code{data}: it is returned as \code{discrete} or \code{continuous}, and the other is an empty vector of its type.
#' @details The elements in the output list will have the same class as the input data, except that a grouped tibble gives plain ones.
#' @details Column names are passed through \link{make.names}, e.g., \code{"a b"} becomes \code{"a.b"}.
#' @return \code{discrete} all discrete features
#' @return \code{continous} all continuous features
#' @return \code{num_discrete} number of discrete features
#' @return \code{num_continuous} number of continuous features
#' @return \code{num_all_missing} number of features with no observations (all values are missing)
#' @export
#' @examples
#' output <- split_columns(iris)
#' output$discrete
#' output$continuous
#' output$num_discrete
#' output$num_continuous
#' output$num_all_missing

split_columns <- function(data, binary_as_factor = FALSE) {
  input <- .as_dt(data)
  meta <- .col_meta(input$dt, binary_as_factor = binary_as_factor, unique = binary_as_factor)
  ## Dates are discrete here
  continuous <- .select_cols(input$dt, meta, "continuous")
  discrete <- .select_cols(input$dt, meta, c("discrete", "date", "datetime"))
  ## Names are passed through make.names, as split_columns has always returned them (other functions keep them, #222)
  setnames(continuous, make.names(.valid_names(names(continuous))))
  setnames(discrete, make.names(.valid_names(names(discrete))))
  ## Set return object
  list(
    "discrete" = input$restore(discrete),
    "continuous" = input$restore(continuous),
    "num_discrete" = ncol(discrete),
    "num_continuous" = ncol(continuous),
    "num_all_missing" = sum(meta$kind == "all_missing")
  )
}
