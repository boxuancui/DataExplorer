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
	## With no columns there is nothing to profile, and profile_missing and plot_missing have always stopped with
	## this error (it came from `num_missing / nrow(data)`); raise it as it was (#252)
	if (ncol(dt) == 0) stop(simpleError("non-numeric argument to binary operator", quote(num_missing / nrow(data))))
	missing_value <- data.table("feature" = names(dt), "num_missing" = meta$n_missing)
	missing_value[, feature := factor(feature, levels = feature[order(-rank(num_missing))])]
	missing_value[, pct_missing := num_missing / nrow(dt)][]
	new_de_stats("missing", tables = list(profile = missing_value))
}
