#' Introduction statistics
#'
#' Count rows, columns by kind, missing values and memory usage.
#' @param dt input data.table.
#' @param meta output of \code{.col_meta(dt)}.
#' @return a \code{de_stats} object with table \code{intro}, the one row \link{introduce} returns.
#' @noRd
#' @import data.table
#' @importFrom stats complete.cases
#' @importFrom utils object.size
.stats_intro <- function(dt, meta) {
	intro <- data.table(
		"rows" = nrow(dt),
		"columns" = ncol(dt),
		"discrete_columns" = length(.cols(meta, c("discrete", "date", "datetime"))),
		"continuous_columns" = length(.cols(meta, "continuous")),
		"all_missing_columns" = length(.cols(meta, "all_missing")),
		"total_missing_values" = sum(meta$n_missing),
		"complete_rows" = sum(complete.cases(dt)),
		"total_observations" = nrow(dt) * ncol(dt),
		"memory_usage" = as.numeric(object.size(dt))
	)
	new_de_stats("intro", tables = list(intro = intro))
}
