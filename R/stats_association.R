#' Stop for a target that is not a column
#' @param dt input data.table.
#' @param target name of the target.
#' @noRd
.check_target <- function(dt, target) {
	if (!is.character(target) || length(target) != 1L || is.na(target) || !target %in% names(dt)) {
		stop("`target` is not a column: ", paste(format(target), collapse = ", "), call. = FALSE)
	}
	invisible(target)
}

#' Read a column as numeric or discrete
#'
#' Discrete columns (and numeric ones with at most two distinct values) become integer codes, numeric columns
#' (and dates and date-times) become doubles.
#' @param x a column.
#' @param kind its kind in \code{.col_meta}.
#' @param n_unique its number of distinct values.
#' @return a list with \code{discrete} (logical), \code{value} (codes or doubles), \code{na} (missing, or an
#' infinite number?) and \code{levels} (number of codes).
#' @noRd
.assoc_column <- function(x, kind, n_unique) {
	na <- .is_na(x)
	if (kind == "discrete" || (kind == "continuous" && n_unique <= 2L)) {
		if (is.list(x)) x <- vapply(x, function(e) paste(format(e), collapse = ","), "")
		u <- unique(x[!na])
		list(discrete = TRUE, value = match(x, u), na = na, levels = length(u))
	} else {
		## An infinite number or date has no mean or correlation: it counts as missing
		x <- as.numeric(x)
		list(discrete = FALSE, value = x, na = na | is.infinite(x), levels = NA_integer_)
	}
}

#' Bring huge or tiny values near 1, for a correlation
#'
#' A correlation does not depend on the scale, but the squares of values from about 1e154 on are infinite, and those of
#' values under about 1e-162 are 0 (#307).
#' @param x a numeric vector.
#' @return \code{x}, divided by its largest absolute value when that is above 1e150, or below 1e-150 and not 0.
#' @noRd
.near_one <- function(x) {
	if (!is.double(x) || !length(x)) return(x)
	most <- suppressWarnings(max(abs(as.numeric(x)), na.rm = TRUE))
	if (is.finite(most) && (most > 1e150 || (most > 0 && most < 1e-150))) x / most else x
}

#' Correlation ratio
#'
#' The square root of epsilon squared: eta squared (the share of the variance between groups) corrected for what
#' groups explain by chance, which grows with their number.
#' @param x numeric vector without missing values.
#' @param g integer group codes (no missing values), from 1.
#' @param absorbed degrees of freedom already taken out of \code{x}, such as the days' means.
#' @return \code{.eta} gives the ratio, in [0, 1], and \code{.eta_test} a list of it (\code{value}) and the p-value
#' of the one-way F test (\code{p}). \code{NA} when \code{x} is constant or has no more values than groups.
#' @noRd
.eta <- function(x, g, absorbed = 0) .eta_test(x, g, absorbed)$value

#' @noRd
.eta_test <- function(x, g, absorbed = 0) {
	none <- list(value = NA_real_, p = NA_real_)
	x <- .near_one(x)
	x <- x - mean(x)
	total <- sum(x^2)
	if (!is.finite(total) || total <= 0) return(none)
	s <- rowsum(x, g)[, 1L]
	n <- rowsum(rep(1, length(x)), g)[, 1L]
	k <- length(n)
	df <- length(x) - k - absorbed
	if (df <= 0) return(none)
	eta2 <- min(1, max(0, sum(s^2 / n) / total))
	list(value = sqrt(max(0, 1 - (1 - eta2) * (df + k - 1) / df)), p = .p_ratio(eta2, length(x), k, absorbed))
}

#' Cramer's V, corrected for bias
#'
#' Bergsma's (2013) correction: without it, V grows with the number of levels whether or not the columns are related.
#' No continuity correction.
#' @param a,b integer codes (no missing values), from 1.
#' @param na,nb number of codes.
#' @return \code{.cramers_v} gives V, in [0, 1], and \code{.cramers_v_test} a list of it (\code{value}), the p-value of
#' the chi-squared test (\code{p}, see \code{.p_table}) and V without the correction (\code{uncorrected}, only with
#' at least \code{.agent_thresholds$leakage_level_rows} rows per level of the first column). \code{NA} for
#' a column with one level, or as many levels as rows.
#' @noRd
.cramers_v <- function(a, b, na, nb) .cramers_v_test(a, b, na, nb)$value

#' @noRd
.cramers_v_test <- function(a, b, na, nb) {
	n <- length(a)
	tab <- matrix(tabulate(a + (b - 1L) * na, na * nb), na, nb)
	tab <- tab[rowSums(tab) > 0, colSums(tab) > 0, drop = FALSE]
	rows <- nrow(tab)
	cols <- ncol(tab)
	if (min(rows, cols) < 2L || n <= max(rows, cols)) return(list(value = NA_real_, p = NA_real_, uncorrected = NA_real_))
	expected <- outer(rowSums(tab), colSums(tab)) / n
	x2 <- sum((tab - expected)^2 / expected)
	phi2 <- max(0, x2 / n - (rows - 1) * (cols - 1) / (n - 1))
	size <- min(rows - (rows - 1)^2 / (n - 1), cols - (cols - 1)^2 / (n - 1)) - 1
	## With few rows per level V is high by itself
	uncorrected <- if (n / rows >= .agent_thresholds$leakage_level_rows) sqrt(min(1, x2 / n / (min(rows, cols) - 1))) else NA_real_
	list(value = sqrt(min(1, phi2 / size)), p = .p_table(tab), uncorrected = uncorrected)
}

#' Correlations within groups
#'
#' Of several columns with one, from the sums of each group: all the columns are added up in one pass per grouping.
#' @param x a numeric matrix, \code{NA} where missing.
#' @param y a numeric vector, \code{NA} where missing. Both should have about mean 0 and standard deviation 1, or the
#' squares lose digits.
#' @param groups a list of integer group codes, from 1 and \code{NA} where missing: one or more groupings.
#' @param least fewest pairs of values of a group that counts; smaller ones are left out.
#' @return for each grouping a list with, for each column of \code{x}, \code{groups} (how many count), \code{pairs} (the
#' pairs of values in them), \code{min} and \code{max} of their correlations (\code{NA} when one of them cannot be
#' computed), \code{within}, the pooled one: the correlation of what is left of both columns after taking out the
#' groups' means, and \code{across}, the correlation of all the rows of those groups together.
#' @noRd
.within_correlations <- function(x, y, groups, least) {
	there <- !is.na(x) & !is.na(y)
	x[!there] <- 0
	y[is.na(y)] <- 0
	## Complete columns share their counts and the sums of y
	if (all(there)) there <- there[, 1L, drop = FALSE]
	parts <- list(n = there + 0, x = x, y = there * y, xx = x^2, yy = there * y^2, xy = x * y)
	lapply(groups, function(g) {
		here <- !is.na(g)
		if (all(here)) here <- TRUE
		s <- lapply(parts, function(part) {
			s <- rowsum(if (isTRUE(here)) part else part[here, , drop = FALSE], g[here], reorder = FALSE)
			if (ncol(s) < ncol(x)) matrix(s, nrow(s), ncol(x)) else s
		})
		counts <- s$n >= least
		## What is left of a constant column is rounding error
		spread <- function(squares, sum) {
			v <- squares - sum^2 / pmax(s$n, 1)
			ifelse(v <= 1e-12 * squares, 0, v)
		}
		xx <- spread(s$xx, s$x)
		yy <- spread(s$yy, s$y)
		xy <- s$xy - s$x * s$y / pmax(s$n, 1)
		r <- ifelse(xx > 0 & yy > 0, pmax(-1, pmin(1, xy / sqrt(xx * yy))), NA_real_)
		extreme <- function(sign) {
			sign * apply(ifelse(counts, sign * r, -Inf), 2L, max)
		}
		counted <- lapply(s, function(part) colSums(part * counts))
		n <- pmax(counted$n, 1)
		across <- (counted$xy - counted$x * counted$y / n) /
			sqrt(pmax(0, counted$xx - counted$x^2 / n) * pmax(0, counted$yy - counted$y^2 / n))
		list(
			groups = colSums(counts), pairs = colSums(s$n * counts), min = extreme(-1), max = extreme(1),
			within = colSums(xy * counts) / sqrt(colSums(xx * counts) * colSums(yy * counts)),
			across = across
		)
	})
}

#' P-value of an association on ranks
#' @param a,b two columns from \code{.assoc_column}, not both discrete.
#' @return the p-value of the test \code{.stats_association} runs, on the ranks of the numeric columns.
#' @noRd
.p_ranks <- function(a, b) {
	keep <- !a$na & !b$na
	x <- a$value[keep]
	y <- b$value[keep]
	if (a$discrete) .p_rank_ratio(y, x) else if (b$discrete) .p_rank_ratio(x, y) else .p_spearman(x, y)
}

#' Association statistics
#'
#' Measure how strongly each feature goes with the target: Pearson correlation for two numeric columns, the
#' correlation ratio for a numeric and a discrete one, Cramer's V for two discrete ones, the last two corrected for
#' the number of levels.
#' @param dt input data.table.
#' @param meta output of \code{.col_meta(dt)}.
#' @param target name of the target column.
#' @param maxcat discrete features with more levels are ignored.
#' @return a \code{de_stats} object with table \code{association}: \code{feature}, \code{measure}, \code{value}
#' (in [0, 1]; the absolute correlation for \code{pearson}), \code{n} (rows where both are present), \code{sign}
#' (+1 or -1 for \code{pearson}, \code{NA} otherwise), \code{p_adjusted} (the p-value of the t, F or chi-squared
#' test, adjusted over all the features in the table; see \code{.adjust_p}) and \code{uncorrected} (Cramer's V without
#' the correction, \code{NA} for the other measures and for features with too few rows per level). A few extreme
#' values can make the t and F tests significant by chance: where the same test on ranks, adjusted too, is not
#' significant, its p-value is given instead. Sorted by \code{value} descending, ties in column order.
#' Features whose value cannot be computed are left out. Skips when no feature qualifies.
#' @noRd
#' @import data.table
.stats_association <- function(dt, meta, target, maxcat = .agent_thresholds$bar_maxcat) {
	value <- NULL
	.check_target(dt, target)
	row <- match(target, meta$name)
	if (meta$kind[row] %in% c("all_missing")) {
		.stats_skip(paste0("No features to compare with ", target, "."), section = "association")
	}
	tg <- .assoc_column(dt[[target]], meta$kind[row], meta$n_unique[row])
	ok <- meta$name != target & !meta$kind %in% c("date", "datetime", "all_missing") & !(meta$constant %in% TRUE)
	ok <- ok & !(meta$kind == "discrete" & meta$n_unique > maxcat)
	ok <- ok & !(meta$kind == "continuous" & meta$n_unique <= 2L & meta$n_unique > maxcat)
	features <- meta$name[ok]
	if (!length(features)) .stats_skip(paste0("No features to compare with ", target, "."), section = "association")
	column <- function(f) {
		i <- match(f, meta$name)
		.assoc_column(dt[[f]], meta$kind[i], meta$n_unique[i])
	}
	rows <- lapply(features, function(f) {
		ft <- column(f)
		keep <- !ft$na & !tg$na
		n <- sum(keep)
		out <- list(feature = f, measure = NA_character_, value = NA_real_, n = n, sign = NA_real_, p_adjusted = NA_real_,
		            uncorrected = NA_real_)
		if (n < 2L) return(out)
		fv <- ft$value[keep]
		tv <- tg$value[keep]
		if (ft$discrete && tg$discrete) {
			out$measure <- "cramers_v"
			out[c("value", "p_adjusted", "uncorrected")] <- .cramers_v_test(fv, tv, ft$levels, tg$levels)
		} else if (ft$discrete || tg$discrete) {
			out$measure <- "eta"
			out[c("value", "p_adjusted")] <- if (ft$discrete) .eta_test(tv, fv) else .eta_test(fv, tv)
		} else {
			out$measure <- "pearson"
			r <- suppressWarnings(stats::cor(.near_one(fv), .near_one(tv)))
			out$value <- abs(r)
			out$sign <- sign(r)
			out$p_adjusted <- .p_correlation(r, n)
		}
		out
	})
	tbl <- rbindlist(rows)
	tbl <- tbl[!is.na(value)]
	tbl <- tbl[order(-value)]
	set(tbl, j = "n", value = as.integer(tbl$n))
	set(tbl, j = "p_adjusted", value = .adjust_p(tbl$p_adjusted))
	i <- which(.beyond_chance(tbl$p_adjusted) & tbl$measure != "cramers_v")
	p <- vapply(tbl$feature[i], function(f) .p_ranks(column(f), tg), 0)
	set(tbl, j = "p_adjusted", value = .confirm_p(tbl$p_adjusted, i, p))
	new_de_stats("association", tables = list(association = tbl))
}
