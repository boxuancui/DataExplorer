#' Profile missing values
#'
#' Analyze missing value profile
#' @param data input data
#' @keywords profile_missing
#' @return missing value profile, such as frequency, percentage and suggested action.
#' @import data.table
#' @export profile_missing
#' @seealso \link{plot_missing}
#' @examples
#' profile_missing(airquality)

profile_missing <- function(data) {
	## A vector is profiled as a data frame with one column, data: setting a vector's class on the profile, as other
	## inputs have theirs set, would not give a table (#237)
	if (is.null(dim(data)) && !is.list(data)) data <- data.frame(data = data)
	input <- .as_dt(data)
	## Only missing counts are needed: skip the distinct-value pass
	stats <- .stats_missing(input$dt, .col_meta(input$dt, unique = FALSE))
	## Set data class back to original
	input$restore(stats$tables$profile)
}
