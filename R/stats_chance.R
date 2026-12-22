## Could it be chance? The p-values behind the claims of a relationship, computed from the statistics in hand, and
## the guard the agent report's rules share.

#' P-value of a correlation
#'
#' The t test of a Pearson correlation, as \code{cor.test}; for a Spearman correlation the same test, as
#' \code{cor.test(exact = FALSE)}.
#' @param r correlations.
#' @param n the number of pairs of values behind each.
#' @return the two-sided p-values; \code{NA} without a correlation or with under 3 pairs.
#' @noRd
.p_correlation <- function(r, n) {
	df <- rep_len(n, length(r)) - 2
	ok <- is.finite(r) & df >= 1
	p <- rep(NA_real_, length(r))
	a <- pmin(1, abs(r[ok]))
	## A perfect correlation has an infinite t and a p-value of 0
	p[ok] <- 2 * stats::pt(-a * sqrt(df[ok] / ((1 - a) * (1 + a))), df[ok])
	p
}

#' P-value of a correlation ratio
#'
#' The one-way F test, as \code{oneway.test(var.equal = TRUE)}.
#' @param eta2 the share of the variance between groups (eta squared, not corrected for bias).
#' @param n the number of values.
#' @param k the number of groups.
#' @param absorbed degrees of freedom already taken out of the values, such as the days' means.
#' @return the p-value; \code{NA} when there is nothing to test (one group, or no value beyond one per group).
#' @noRd
.p_ratio <- function(eta2, n, k, absorbed = 0) {
	df1 <- k - 1
	df2 <- n - k - absorbed
	if (!is.finite(eta2) || df1 < 1 || df2 < 1) return(NA_real_)
	stats::pf((eta2 / df1) / ((1 - eta2) / df2), df1, df2, lower.tail = FALSE)
}

#' P-value of a table's chi-squared statistic
#' @param x2 the statistic, without continuity correction.
#' @param rows,cols the table's dimensions, without empty rows and columns.
#' @return the p-value; \code{NA} for a table with a single row or column.
#' @noRd
.p_chisq <- function(x2, rows, cols) {
	df <- (rows - 1) * (cols - 1)
	if (!is.finite(x2) || df < 1) NA_real_ else stats::pchisq(x2, df, lower.tail = FALSE)
}

#' Do two groups differ in a number?
#'
#' The t test on ranks (the Wilcoxon test's question): a few rows against many is the usual case for missing values,
#' where Welch's test calls a handful of equal values, such as zeros, significant.
#' @param ranks the ranks of the values, all groups together.
#' @param group \code{TRUE} for the values of one group.
#' @return the p-value; \code{NA} when all values are equal or one group is empty.
#' @noRd
.p_two_groups <- function(ranks, group) {
	.p_correlation(suppressWarnings(stats::cor(ranks, as.numeric(group))), length(ranks))
}

#' Do two groups differ in their mix of classes?
#'
#' The chi-squared test; when a count of under 5 is expected in a cell, where it says little, its p-value is
#' simulated with a fixed seed.
#' @param counts1,counts2 each group's counts of the classes.
#' @return the p-value, or \code{NA} with a single class.
#' @noRd
.p_two_mixes <- function(counts1, counts2) {
	tab <- rbind(counts1, counts2)
	tab <- tab[, colSums(tab) > 0, drop = FALSE]
	if (ncol(tab) < 2L || any(rowSums(tab) == 0)) return(NA_real_)
	sparse <- any(outer(rowSums(tab), colSums(tab)) / sum(tab) < 5)
	test <- if (sparse) {
		.with_seed(1L, stats::chisq.test(tab, simulate.p.value = TRUE, B = 9999L))
	} else {
		stats::chisq.test(tab, correct = FALSE)
	}
	test$p.value
}

#' P-value of a rise in loss
#'
#' The one-sided paired t test, as \code{t.test(alternative = "greater")}. The loss of a model with a column that has
#' nothing to do with the response rises by 0 on average when the column is shuffled, whatever its coefficient.
#' @param rise each held-out row's loss with a column shuffled, minus its loss without.
#' @return the p-value; 1 when no row's loss changes, \code{NA} with one row or an infinite loss.
#' @noRd
.p_rise <- function(rise) {
	if (length(rise) < 2L || !all(is.finite(rise))) return(NA_real_)
	m <- mean(rise)
	s <- stats::sd(rise)
	if (s == 0) return(if (m > 0) 0 else 1)
	stats::pt(m / (s / sqrt(length(rise))), length(rise) - 1, lower.tail = FALSE)
}

#' Adjust p-values for the number of comparisons
#' @param p the p-values of a family: every comparison made, not only those of interest.
#' @return the Benjamini-Hochberg adjusted p-values; missing ones stay missing and do not count.
#' @noRd
.adjust_p <- function(p) stats::p.adjust(p, "BH")

#' The guard: is it beyond chance?
#'
#' A rule that claims a relationship needs this besides its effect-size cut-off.
#' @param p_adjusted adjusted p-values.
#' @return \code{TRUE} where the p-value is at most \code{.agent_thresholds$fdr}; \code{FALSE} where it is missing.
#' @noRd
.beyond_chance <- function(p_adjusted) !is.na(p_adjusted) & p_adjusted <= .agent_thresholds$fdr
