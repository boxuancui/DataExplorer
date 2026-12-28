#' Profile missing values
#'
#' Analyze missing value profile
#' @param data input data
#' @keywords profile_missing
#' @return the number and share of missing values of each feature, in input data class (a data.frame for a vector, a plain tibble for a grouped one).
#' @export profile_missing
#' @seealso \link{plot_missing}
#' @examples
#' profile_missing(airquality)

profile_missing <- function(data) {
	input <- .as_dt(data)
	## Only missing counts are needed: skip the distinct-value pass
	stats <- .stats_missing(input$dt, .col_meta(input$dt, unique = FALSE))
	## A table in the input's class, or a data.frame for a vector (#237, #244)
	input$table(stats$tables$profile)
}
