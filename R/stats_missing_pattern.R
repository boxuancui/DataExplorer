#' Missing-value pattern statistics
#'
#' Find columns that are missing together, and missingness that goes with the target.
#' @param dt input data.table.
#' @param meta output of \code{.col_meta(dt)}.
#' @param target \code{NULL}, or the name of the target column.
#' @return a \code{de_stats} object with tables \code{together}: pairs of columns with a share missing of at least
#' \code{.agent_thresholds$missing_together_share} (all-missing columns excluded) and \code{jaccard} (rows missing in both
#' over rows missing in either) of at least \code{.agent_thresholds$missing_together}, sorted descending; and, when
#' \code{target} is given, \code{by_target}: for each other column with at least
#' \code{.agent_thresholds$missing_by_target_share} missing (of all rows) and both missing and present values among the
#' rows where the target is present, \code{feature}, \code{pct_missing}, \code{target_when_missing},
#' \code{target_when_present}, and \code{difference}. For a numeric target (dates count as numbers) the two values are
#' means and \code{difference} is their absolute difference over the target's standard deviation; for a discrete target
#' they are the share of its most common level, and \code{difference} is the total variation distance between the two
#' class distributions.
#' @noRd
#' @import data.table
.stats_missing_pattern <- function(dt, meta, target = NULL) {
	jaccard <- NULL
	if (!is.null(target)) .check_target(dt, target)
	n_rows <- nrow(dt)
	share <- meta$n_missing / n_rows
	pair_cols <- meta$name[share >= .agent_thresholds$missing_together_share & meta$kind != "all_missing"]
	na_of <- function(f) .is_na(dt[[f]])
	together <- data.table(feature_1 = character(), feature_2 = character(), jaccard = numeric())
	if (length(pair_cols) > 1L) {
		both <- .rows_missing_both(lapply(pair_cols, na_of))
		counts <- diag(both)
		## The pairs below the diagonal, column by column: 1 and 2, 1 and 3, ...
		pairs <- which(lower.tri(both), arr.ind = TRUE)
		first <- pairs[, "col"]
		second <- pairs[, "row"]
		jac <- both[pairs] / (counts[first] + counts[second] - both[pairs])
		keep <- which(jac >= .agent_thresholds$missing_together)
		if (length(keep)) {
			together <- data.table(feature_1 = pair_cols[first[keep]], feature_2 = pair_cols[second[keep]], jaccard = jac[keep])
			together <- together[order(-jaccard)]
		}
	}
	tables <- list(together = together)
	if (!is.null(target)) tables$by_target <- .missing_by_target(dt, meta, target, share)
	new_de_stats("missing_pattern", tables = tables)
}

#' Count the rows missing in both of two columns
#' @param nas a list of logical vectors, one for each column: is the row missing?
#' @param block the number of rows counted at a time, as the matrix of all rows would take much memory (720 MB for
#' 300,000 rows of 300 columns).
#' @return a matrix with a row and a column for each column; its diagonal has the rows missing in one.
#' @noRd
.rows_missing_both <- function(nas, block = 5000L) {
	n <- length(nas[[1L]])
	both <- matrix(0, length(nas), length(nas))
	for (start in seq(1L, n, by = block)) {
		rows <- start:min(n, start + block - 1L)
		both <- both + crossprod(matrix(unlist(lapply(nas, function(x) as.numeric(x[rows]))), ncol = length(nas)))
	}
	both
}

#' Missingness against the target
#' @inheritParams .stats_missing_pattern
#' @param share share missing of each column.
#' @noRd
.missing_by_target <- function(dt, meta, target, share) {
	out <- data.table(
		feature = character(), pct_missing = numeric(), target_when_missing = numeric(),
		target_when_present = numeric(), difference = numeric()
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
	}
	features <- meta$name[meta$name != target & share >= .agent_thresholds$missing_by_target_share]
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
				target_when_present = pp[top], difference = 0.5 * sum(abs(pm - pp)))
		} else {
			mm <- mean(y[miss])
			mp <- mean(y[!miss])
			list(feature = f, pct_missing = share[match(f, meta$name)], target_when_missing = mm,
				target_when_present = mp, difference = if (is.finite(spread) && spread > 0) abs(mm - mp) / spread else NA_real_)
		}
	})
	rows <- rows[!vapply(rows, is.null, TRUE)]
	if (!length(rows)) return(out)
	rbindlist(rows)
}

#' Could a column's missingness go with the target by chance?
#'
#' Tests whether the target differs at all where a column is missing, by its ranks (\code{.p_two_groups}) or its classes
#' (\code{.p_table}). Only for differences large enough to report: a target of many classes makes each test slow.
#' @inheritParams .stats_missing_pattern
#' @param by_target the table of \code{.stats_missing_pattern}.
#' @param least the least difference to test.
#' @return a p-value for each row of \code{by_target}, adjusted over all of them as if those not tested had larger
#' ones; \code{NA} where not tested.
#' @noRd
.missing_p <- function(dt, meta, target, by_target, least) {
	row <- match(target, meta$name)
	tg <- .assoc_column(dt[[target]], meta$kind[row], meta$n_unique[row])
	y <- tg$value[!tg$na]
	p <- rep(NA_real_, nrow(by_target))
	test <- which(by_target$difference >= least)
	p[test] <- vapply(by_target$feature[test], function(f) {
		miss <- .is_na(dt[[f]])[!tg$na]
		if (!tg$discrete) return(.p_two_groups(y, miss))
		.p_table(rbind(tabulate(y[miss], tg$levels), tabulate(y[!miss], tg$levels)))
	}, 0)
	stats::p.adjust(p, "BH", n = nrow(by_target))
}
