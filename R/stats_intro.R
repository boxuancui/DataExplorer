#' Introduction statistics
#'
#' Count rows, columns by kind, missing values and memory usage.
#' @param dt input data.table.
#' @param meta output of \code{.col_meta(dt)}.
#' @return a \code{de_stats} object with table \code{intro}, the one row \link{introduce} returns.
#' @noRd
#' @import data.table
#' @importFrom utils object.size
.stats_intro <- function(dt, meta) {
	intro <- data.table(
		"rows" = nrow(dt),
		"columns" = ncol(dt),
		"discrete_columns" = length(.cols(meta, c("discrete", "date", "datetime"))),
		"continuous_columns" = length(.cols(meta, "continuous")),
		"all_missing_columns" = length(.cols(meta, "all_missing")),
		"total_missing_values" = sum(meta$n_missing),
		"complete_rows" = sum(.complete_cases(dt)),
		"total_observations" = .count_values(nrow(dt), ncol(dt)),
		"memory_usage" = as.numeric(object.size(dt))
	)
	new_de_stats("intro", tables = list(intro = intro))
}

#' Count the values of a table
#'
#' As a double first: 5 million rows of 430 columns have more values than the largest integer (#321).
#' @param rows,columns the numbers of rows and columns.
#' @return their product, as an integer when it fits into one.
#' @noRd
.count_values <- function(rows, columns) {
	n <- as.numeric(rows) * columns
	if (n <= .Machine$integer.max) as.integer(n) else n
}
