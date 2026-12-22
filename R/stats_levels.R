#' Level statistics
#'
#' Summarise the levels of each discrete column in one row: how many, the most common, the rare ones.
#' @param dt input data.table.
#' @param meta output of \code{.col_meta(dt)}.
#' @param maxcat maximum levels before a column counts as high cardinality.
#' @return a \code{de_stats} object with table \code{discrete}: one row per discrete column with \code{feature},
#' \code{n} (non-missing values), \code{n_missing}, \code{n_levels} (\code{NA} is not a level), \code{top_level}
#' (character), \code{top_share}, \code{n_rare} (levels with a share below
#' \code{.agent_thresholds$rare_level}), \code{rare_share} (their combined share) and \code{high_cardinality} (more levels than \code{maxcat}, or than
#' \code{.agent_thresholds$high_cardinality} times \code{n}). Shares are of \code{n}. Skips when there are no discrete columns.
#' @noRd
#' @import data.table
.stats_levels <- function(dt, meta, maxcat = .agent_thresholds$bar_maxcat) {
	features <- .cols(meta, "discrete")
	if (!length(features)) .stats_skip("No discrete features!", section = "levels")
	rows <- lapply(features, function(f) {
		x <- dt[[f]]
		x <- x[!.is_na(x)]
		n <- length(x)
		counts <- data.table(v = x)[, .N, by = "v"]
		n_levels <- nrow(counts)
		top <- which.max(counts$N)
		rare <- counts$N / n < .agent_thresholds$rare_level
		list(
			feature = f, n = n, n_missing = meta$n_missing[match(f, meta$name)], n_levels = n_levels,
			top_level = as.character(counts$v[top]), top_share = counts$N[top] / n,
			n_rare = sum(rare), rare_share = sum(counts$N[rare]) / n,
			high_cardinality = n_levels > maxcat || n_levels > .agent_thresholds$high_cardinality * n
		)
	})
	tbl <- rbindlist(rows)
	for (j in c("n", "n_levels", "n_rare")) set(tbl, j = j, value = as.integer(tbl[[j]]))
	new_de_stats("levels", tables = list(discrete = tbl))
}
