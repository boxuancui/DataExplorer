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
#' @param dt input data.table.
#' @param meta output of \code{.col_meta(dt)}.
#' @param name name of the column.
#' @return a list with \code{discrete} (logical), \code{value} (codes or doubles), \code{na} (missing, or an
#' infinite number?) and \code{levels} (number of codes).
#' @noRd
.assoc_column <- function(dt, meta, name) {
	x <- dt[[name]]
	na <- .is_na(x)
	if (.assoc_discrete(meta, name)) {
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

#' P-value of Welch's test
#'
#' The one-way test that does not assume equal variances, as \code{oneway.test}. Where a small group varies more than the others
#' the F test, and that of the ranks, call equal means different several times as often as they should.
#' @param x,g as in \code{.eta_test}.
#' @return the p-value; \code{NA} when a group has one value, or no spread.
#' @noRd
.p_welch <- function(x, g) {
	if (!length(x)) return(NA_real_)
	x <- .near_one(x)
	x <- x - mean(x)
	sums <- rowsum(cbind(rep(1, length(x)), x, x^2), g)
	n <- sums[, 1L]
	if (length(n) < 2L) return(NA_real_)
	m <- sums[, 2L] / n
	k <- length(n)
	v <- (sums[, 3L] - n * m^2) / (n - 1)
	## What is left of equal values is rounding error
	if (any(n < 2) || any(v <= 1e-12 * sums[, 3L] / n) || !all(is.finite(v))) return(NA_real_)
	w <- n / v
	lost <- sum((1 - w / sum(w))^2 / (n - 1)) / (k^2 - 1)
	f <- sum(w * (m - sum(w * m) / sum(w))^2) / ((k - 1) * (1 + 2 * (k - 2) * lost))
	stats::pf(f, k - 1, 1 / (3 * lost), lower.tail = FALSE)
}

#' P-value of Welch's test where some groups are tiny
#'
#' A group of 2 rows says next to nothing about its own spread, and Welch's test of all the groups then misses what two large
#' ones show. So it runs twice, on the groups of at least \code{.agent_thresholds$welch_rows} rows and on all those of 2 or
#' more: the first sees what the large ones show, the second what a small one does.
#' @param x,g as in \code{.eta_test}.
#' @return the smaller p-value, times the number of tests; \code{NA} when neither can run.
#' @noRd
.p_unequal <- function(x, g) {
	rows <- tabulate(g)
	least <- .agent_thresholds$welch_rows
	if (all(rows == 0L | rows >= least)) return(.p_welch(x, g))
	p <- vapply(c(least, 2L), function(n) {
		keep <- rows[g] >= n
		.p_welch(x[keep], g[keep])
	}, 0)
	p <- p[!is.na(p)]
	if (length(p)) min(1, length(p) * min(p)) else NA_real_
}

#' How well a number separates two classes
#' @param x a numeric vector without missing values.
#' @param g class codes, 1 or 2.
#' @return the rank-biserial correlation, |2 AUC - 1|: 0 when the number is as often larger in one class as in the other, 1 when
#' always. Unlike the correlation ratio, it does not depend on how rare a class is. \code{NA} when a class is empty.
#' \code{.p_biserial} gives its p-value, which is about the ranks too: the tests of averages see little of a skewed number.
#' It is the larger one of the F test's, close to Wilcoxon's test and right in few rows, and of Welch's, right when the classes
#' differ in spread.
#' @noRd
.rank_biserial <- function(x, g) {
	first <- g == 1L
	n <- sum(first)
	pairs <- as.numeric(n) * (length(x) - n)
	if (pairs == 0) return(NA_real_)
	auc <- (sum(frank(x)[first]) - n * (n + 1) / 2) / pairs
	abs(2 * auc - 1)
}

#' @noRd
.p_biserial <- function(x, g) max(.p_rank_ratio(x, g), .p_unequal(frank(x), g), na.rm = TRUE)

#' Cramer's V, corrected for bias
#'
#' Bergsma's (2013) correction: without it, V grows with the number of levels whether or not the columns are related.
#' No continuity correction.
#' @param a,b integer codes (no missing values), from 1.
#' @param na,nb number of codes.
#' @return a list of V, in [0, 1] (\code{value}), the p-value of the chi-squared test (\code{p}, see \code{.p_table}) and V
#' without the correction (\code{uncorrected}, only with at least \code{.agent_thresholds$leakage_level_rows} rows per level
#' of the first column). \code{NA} for a column with one level, or as many levels as rows.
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

#' Read a numeric column of few values as classes
#' @param a output of \code{.assoc_column}.
#' @return \code{a} with a code for each value, or \code{NULL} for a discrete column, or one with fewer than 3 values or more
#' than \code{.agent_thresholds$classes}, the most that the baseline takes for classes.
#' @noRd
.as_classes <- function(a) {
	if (a$discrete) return(NULL)
	u <- unique(a$value[!a$na])
	if (length(u) < 3L || length(u) > .agent_thresholds$classes) return(NULL)
	list(discrete = TRUE, value = match(a$value, u), na = a$na, levels = length(u))
}

#' Measure one association
#' @param a,b two columns from \code{.assoc_column} or \code{.as_classes}.
#' @return a list with \code{measure}, \code{value}, \code{sign}, \code{p} and \code{uncorrected} (see
#' \code{.stats_association}).
#' @noRd
.associate <- function(a, b) {
	keep <- !a$na & !b$na
	x <- a$value[keep]
	y <- b$value[keep]
	out <- list(measure = NA_character_, value = NA_real_, sign = NA_real_, p = NA_real_, uncorrected = NA_real_)
	if (length(x) < 2L) return(out)
	if (a$discrete && b$discrete) {
		out$measure <- "cramers_v"
		out[c("value", "p", "uncorrected")] <- .cramers_v_test(x, y, a$levels, b$levels)
	} else if (a$discrete || b$discrete) {
		out$measure <- "eta"
		number <- if (a$discrete) y else x
		group <- if (a$discrete) x else y
		out[c("value", "p")] <- .eta_test(number, group)
		out$p <- max(out$p, .p_unequal(number, group), na.rm = !is.na(out$p))
	} else {
		out$measure <- "pearson"
		r <- suppressWarnings(stats::cor(.near_one(x), .near_one(y)))
		out[c("value", "sign", "p")] <- list(abs(r), sign(r), .p_correlation(r, length(x)))
	}
	out
}

#' Association statistics
#'
#' Measure how strongly each feature goes with the target: Pearson correlation for two numeric columns, the
#' correlation ratio for a numeric and a discrete one, Cramer's V for two discrete ones, the last two corrected for
#' the number of levels. A number of few values can be a code for classes, whose order says nothing: where reading it so
#' gives an association higher by \code{.agent_thresholds$classes_gain}, that one is given.
#' @param dt input data.table.
#' @param meta output of \code{.col_meta(dt)}.
#' @param target name of the target column.
#' @param maxcat discrete features with more levels are ignored.
#' @return a \code{de_stats} object with table \code{association}: \code{feature}, \code{measure}, \code{value}
#' (in [0, 1]; the absolute correlation for \code{pearson}), \code{n} (rows where both are present), \code{sign}
#' (+1 or -1 for \code{pearson}, \code{NA} otherwise), \code{p_adjusted} (the p-value of the t, F or chi-squared
#' test, adjusted over all the features in the table; see \code{.adjust_p}) and \code{uncorrected} (Cramer's V without
#' the correction, \code{NA} for the other measures and for features with too few rows per level), \code{separation} (see
#' \code{.rank_biserial}, for a numeric feature and a target of two classes, where it is higher than \code{value}),
#' \code{p_separated} (\code{p_adjusted}, with the p-values of these) and \code{classes} (the name of a numeric column
#' read as classes, or \code{NA}). The F test is confirmed by Welch's: the larger p-value counts. A few extreme
#' values can make the t and F tests significant by chance: where the same test on ranks, adjusted too, is not
#' significant, its p-value is given instead. Sorted by \code{value} descending, ties in column order.
#' Features whose value cannot be computed are left out. Skips when no feature qualifies.
#' @noRd
.stats_association <- function(dt, meta, target, maxcat = .agent_thresholds$bar_maxcat) {
	value <- NULL
	.check_target(dt, target)
	if (target %in% .cols(meta, "all_missing")) .stats_skip(paste0("No features to compare with ", target, "."))
	tg <- .assoc_column(dt, meta, target)
	ok <- meta$name != target & !meta$kind %in% c("date", "datetime", "all_missing") & !(meta$constant %in% TRUE)
	ok <- ok & !(meta$kind == "discrete" & meta$n_unique > maxcat)
	features <- meta$name[ok]
	if (!length(features)) .stats_skip(paste0("No features to compare with ", target, "."))
	few <- meta$name[meta$n_unique <= .agent_thresholds$classes]
	classes_of <- function(a, name) if (name %in% few) .as_classes(a)
	tg_classes <- classes_of(tg, target)
	rows <- lapply(features, function(f) {
		ft <- .assoc_column(dt, meta, f)
		best <- .associate(ft, tg)
		## The other column can be a number too, or discrete; two codes at once are left to their correlation
		others <- list(if (!is.null(tg_classes)) .associate(ft, tg_classes), if (!is.null(k <- classes_of(ft, f))) .associate(k, tg))
		tried <- 1L + sum(lengths(others) > 0L)
		read <- NA_character_
		for (i in which(lengths(others) > 0L)) {
			if (isTRUE(others[[i]]$value > best$value + if (is.na(read)) .agent_thresholds$classes_gain else 0)) {
				best <- others[[i]]
				read <- c(target, f)[i]
			}
		}
		## For the measures tried, also when the first is kept: the larger one was taken
		best$p <- min(1, best$p * tried)
		keep <- !ft$na & !tg$na
		two <- tg$discrete && tg$levels == 2L && best$measure %in% "eta"
		separation <- if (two) .rank_biserial(ft$value[keep], tg$value[keep]) else NA_real_
		if (!isTRUE(separation > best$value)) separation <- NA_real_
		list(
			feature = f, measure = best$measure, value = best$value, n = sum(keep), sign = best$sign, p_adjusted = best$p,
			uncorrected = best$uncorrected, separation = separation,
			p_separated = if (is.na(separation)) best$p else .p_biserial(ft$value[keep], tg$value[keep]), classes = read
		)
	})
	tbl <- rbindlist(rows)
	tbl <- tbl[!is.na(value)]
	tbl <- tbl[order(-value)]
	on_ranks <- function(j) {
		a <- .assoc_column(dt, meta, tbl$feature[j])
		.p_ranks(if (tbl$classes[j] %in% tbl$feature[j]) .as_classes(a) else a, if (tbl$classes[j] %in% target) tg_classes else tg)
	}
	settle <- function(p) {
		p <- .adjust_p(p)
		i <- which(.beyond_chance(p) & tbl$measure != "cramers_v")
		.confirm_p(p, i, vapply(i, on_ranks, 0))
	}
	set(tbl, j = "p_adjusted", value = settle(tbl$p_adjusted))
	set(tbl, j = "p_separated", value = if (all(is.na(tbl$separation))) tbl$p_adjusted else settle(tbl$p_separated))
	new_de_stats(list(association = tbl))
}
