#' Missing-value pattern statistics
#'
#' Find columns that are missing together, and missingness that goes with the target.
#' @param dt input data.table.
#' @param meta output of \code{.col_meta(dt)}.
#' @param target \code{NULL}, or the name of the target column.
#' @return a \code{de_stats} object with tables \code{together}: pairs of columns with at least 5\% missing
#' (all-missing columns excluded) and \code{jaccard} (rows missing in both over rows missing in either) of at
#' least 0.5, sorted descending; and, when \code{target} is given, \code{by_target}: for each other column with
#' at least 1\% missing (of all rows) and both missing and present values among the rows where the target is
#' present, \code{feature}, \code{pct_missing}, \code{target_when_missing}, \code{target_when_present},
#' \code{difference} and \code{p_adjusted}. For a numeric target (dates count as numbers) the two values are means and \code{difference}
#' is their absolute difference over the target's standard deviation; for a discrete target they are the share of
#' its most common level, and \code{difference} is the total variation distance between the two class distributions.
#' \code{p_adjusted} tests whether the rows differ at all, by the target's ranks or its classes (see
#' \code{.p_two_groups} and \code{.p_two_mixes}), adjusted over the columns in the table.
#' @noRd
#' @import data.table
.stats_missing_pattern <- function(dt, meta, target = NULL) {
	jaccard <- NULL
	if (!is.null(target)) .check_target(dt, target)
	n_rows <- nrow(dt)
	share <- meta$n_missing / n_rows
	pair_cols <- meta$name[share >= 0.05 & meta$kind != "all_missing"]
	na_of <- function(f) .is_na(dt[[f]])
	together <- data.table(feature_1 = character(), feature_2 = character(), jaccard = numeric())
	if (length(pair_cols) > 1L) {
		nas <- lapply(pair_cols, na_of)
		pairs <- utils::combn(length(pair_cols), 2L)
		jac <- apply(pairs, 2L, function(p) {
			both <- sum(nas[[p[1L]]] & nas[[p[2L]]])
			either <- meta$n_missing[match(pair_cols[p[1L]], meta$name)] + meta$n_missing[match(pair_cols[p[2L]], meta$name)] - both
			both / either
		})
		keep <- which(jac >= 0.5)
		if (length(keep)) {
			together <- data.table(feature_1 = pair_cols[pairs[1L, keep]], feature_2 = pair_cols[pairs[2L, keep]], jaccard = jac[keep])
			together <- together[order(-jaccard)]
		}
	}
	tables <- list(together = together)
	if (!is.null(target)) tables$by_target <- .missing_by_target(dt, meta, target, share)
	new_de_stats("missing_pattern", tables = tables)
}

#' Missingness against the target
#' @inheritParams .stats_missing_pattern
#' @param share share missing of each column.
#' @noRd
.missing_by_target <- function(dt, meta, target, share) {
	out <- data.table(
		feature = character(), pct_missing = numeric(), target_when_missing = numeric(),
		target_when_present = numeric(), difference = numeric(), p_adjusted = numeric()
	)
	row <- match(target, meta$name)
	tg <- .assoc_column(dt[[target]], meta$kind[row], meta$n_unique[row])
	present <- which(!tg$na)
	if (!length(present)) return(out)
	y <- tg$value[present]
	if (tg$discrete) {
		counts <- tabulate(y, tg$levels)
		top <- which.max(counts)
	} else {
		spread <- stats::sd(y)
		ranks <- rank(y)
	}
	features <- meta$name[meta$name != target & share >= 0.01]
	rows <- lapply(features, function(f) {
		miss <- .is_na(dt[[f]])[present]
		n_miss <- sum(miss)
		n_present <- length(miss) - n_miss
		if (n_miss == 0L || n_present == 0L) return(NULL)
		if (tg$discrete) {
			counts_miss <- tabulate(y[miss], tg$levels)
			pm <- counts_miss / n_miss
			pp <- (counts - counts_miss) / n_present
			list(feature = f, pct_missing = share[match(f, meta$name)], target_when_missing = pm[top],
				target_when_present = pp[top], difference = 0.5 * sum(abs(pm - pp)),
				p_adjusted = .p_two_mixes(counts_miss, counts - counts_miss))
		} else {
			mm <- mean(y[miss])
			mp <- mean(y[!miss])
			list(feature = f, pct_missing = share[match(f, meta$name)], target_when_missing = mm,
				target_when_present = mp, difference = if (is.finite(spread) && spread > 0) abs(mm - mp) / spread else NA_real_,
				p_adjusted = .p_two_groups(ranks, miss))
		}
	})
	rows <- rows[!vapply(rows, is.null, TRUE)]
	if (!length(rows)) return(out)
	out <- rbindlist(rows)
	set(out, j = "p_adjusted", value = .adjust_p(out$p_adjusted))
	out
}
