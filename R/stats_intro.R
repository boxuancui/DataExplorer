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
		"total_missing_values" = .count_values(meta$n_missing),
		"complete_rows" = sum(.complete_cases(dt)),
		"total_observations" = .count_values(nrow(dt), ncol(dt)),
		"memory_usage" = as.numeric(object.size(dt))
	)
	new_de_stats("intro", tables = list(intro = intro))
}

#' Count values
#'
#' As doubles: 5 million rows of 430 columns have more values than the largest integer (#321).
#' @param n a number of values, or one for each column.
#' @param times how many times to count them.
#' @return their total, as an integer when it fits into one.
#' @noRd
.count_values <- function(n, times = 1L) {
	total <- sum(as.numeric(n) * times)
	if (total <= .Machine$integer.max) as.integer(total) else total
}
