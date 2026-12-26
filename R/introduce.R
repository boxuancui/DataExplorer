#' Describe basic information
#'
#' Describe basic information for input data.
#' @param data input data
#' @keywords introduce
#' @return Describe basic information in input data class (a data.frame for a vector, a plain tibble for a grouped one):
#' \itemize{
#'   \item{rows: number of rows}
#'   \item{columns: number of columns}
#'   \item{discrete_columns: number of discrete columns}
#'   \item{continuous_columns: number of continuous columns}
#'   \item{all_missing_columns: number of columns with everything missing}
#'   \item{total_missing_values: number of missing observations}
#'   \item{complete_rows: number of rows without missing values. See \link[stats]{complete.cases}.}
#'   \item{total_observations: total number of observations}
#'   \item{memory_usage: estimated memory allocation in bytes. See \link[utils]{object.size}.}
#' }
#' @export introduce
#' @examples
#' introduce(mtcars)

introduce <- function(data) {
	input <- .as_dt(data)
	stats <- .stats_intro(input$dt, .col_meta(input$dt, unique = FALSE))
	## A table in the input's class, or a data.frame for a vector (#244)
	input$table(stats$tables$intro)
}
