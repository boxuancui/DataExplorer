#' Missing value statistics
#'
#' Count missing values in each column.
#' @param dt input data.table.
#' @param meta output of \code{.col_meta(dt)}; only \code{n_missing} is used, so \code{unique = FALSE} is enough.
#' @return a \code{de_stats} object with table \code{profile}: one row per column with \code{feature} (a factor whose
#' levels run from most to least missing), \code{num_missing} and \code{pct_missing}.
#' @noRd
#' @import data.table
.stats_missing <- function(dt, meta) {
	## Declare variable first to pass R CMD check
	feature <- num_missing <- pct_missing <- NULL
	## With no columns, profile_missing has always stopped with an error in `num_missing / nrow(data)` (the counts
	## used to come from sapply, which gives list() then); list() and the name `data` keep that error as it was
	data <- dt
	missing_value <- data.table(
		"feature" = names(data),
		"num_missing" = if (ncol(data)) meta$n_missing else list()
	)
	missing_value[, feature := factor(feature, levels = feature[order(-rank(num_missing))])]
	missing_value[, pct_missing := num_missing / nrow(data)][]
	new_de_stats("missing", tables = list(profile = missing_value))
}
