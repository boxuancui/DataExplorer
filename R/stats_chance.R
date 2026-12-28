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

#' Are the rows and the columns of a table related?
#'
#' The chi-squared test. When a count under \code{chance_expected} (\code{.agent_thresholds}) is expected in a cell its
#' p-value can be far too small, so the statistic is compared with those of tables with the same margins: first with a
#' gamma distribution of their exact mean and variance, and when that gives at most \code{chance_p}, with tables drawn at
#' random (see \code{.p_drawn}). A table of so many cells that \code{chance_first} draws would handle over
#' \code{chance_numbers} is not drawn: there the gamma distribution has to do.
#' @param tab a matrix of counts.
#' @return the p-value, or \code{NA} with a single row or column.
#' @noRd
.p_table <- function(tab) {
	tab <- tab[rowSums(tab) > 0, colSums(tab) > 0, drop = FALSE]
	if (min(dim(tab)) < 2L) return(NA_real_)
	a <- rowSums(tab)
	b <- colSums(tab)
	n <- sum(a)
	expected <- outer(a, b) / n
	x2 <- sum((tab - expected)^2 / expected)
	if (all(expected >= .agent_thresholds$chance_expected)) return(stats::pchisq(x2, (length(a) - 1) * (length(b) - 1), lower.tail = FALSE))
	p <- .p_gamma(x2, a, b)
	if (p > .agent_thresholds$chance_p) return(p)
	.p_drawn(function(draws) {
		vapply(stats::r2dtable(draws, a, b), function(t) sum((t - expected)^2 / expected), 0)
	}, x2, length(tab), .p_cells(tab), p)
}

#' P-value of a chi-squared statistic from its moments
#'
#' The mean and variance over all tables with the same margins are exact (those of the trace of two projections, one
#' randomly permuted: Kazi-Aoual and others, 1995).
#' @param x2 the statistic.
#' @param a,b the table's row and column sums.
#' @return the upper tail of the gamma distribution with that mean and variance; 1 when every such table has the same
#' statistic.
#' @noRd
.p_gamma <- function(x2, a, b) {
	n <- sum(a)
	if (n < 4) return(1)
	t <- length(a) - 1
	u <- length(b) - 1
	squares <- function(x) sum(1 / x) - 2 * length(x) / n + 1 / n
	spread <- function(x, t) n * (n + 1) * squares(x) - (n - 1) * (t^2 + 2 * t)
	m <- n * t * u / (n - 1)
	v <- n^2 * (2 * t * (n - 1 - t) * u * (n - 1 - u) / ((n - 1)^2 * (n + 1) * (n - 2)) +
		spread(a, t) * spread(b, u) / ((n + 1) * n * (n - 1) * (n - 2) * (n - 3)))
	if (v <= 1e-8 * m^2) return(1)
	stats::pgamma(x2, m^2 / v, m / v, lower.tail = FALSE)
}

#' P-value by drawing at random
#'
#' Up to \code{chance_draws} (\code{.agent_thresholds}) with a fixed seed, stopping after \code{chance_first} when at
#' least \code{chance_reached} of them reach the statistic. The number of draws alone would keep the p-value from going
#' under 1 / (\code{chance_draws} + 1), and then no column could pass the adjustment among hundreds, so an exact bound
#' that is smaller is given instead.
#' @param draw a function of a number of draws giving their statistics.
#' @param observed the data's statistic.
#' @param cost the numbers handled in a draw; at most \code{chance_numbers} are over all draws.
#' @param bound a p-value that is never too small.
#' @param otherwise the p-value when a draw costs too much for \code{chance_first} of them.
#' @noRd
.p_drawn <- function(draw, observed, cost, bound, otherwise) {
	th <- .agent_thresholds
	most <- min(th$chance_draws, th$chance_numbers %/% cost)
	if (bound < 1 / (th$chance_draws + 1)) return(bound)
	if (most < th$chance_first) return(otherwise)
	.with_seed(1L, {
		reach <- function(draws) sum(draw(draws) >= observed * (1 - 1e-9))
		draws <- th$chance_first
		k <- reach(draws)
		if (k < th$chance_reached && most > draws) {
			k <- k + reach(most - draws)
			draws <- most
		}
		(k + 1) / (draws + 1)
	})
}

#' A p-value from a table's fullest cell
#' @param tab a matrix of counts.
#' @return twice the smallest upper tail of the cells' hypergeometric distributions, times the number of cells
#' (Bonferroni; in a 2 x 2 table opposite cells are the same test): never too small, and without a floor.
#' @noRd
.p_cells <- function(tab) {
	a <- rowSums(tab)[row(tab)]
	b <- colSums(tab)[col(tab)]
	tests <- if (all(dim(tab) == 2L)) 2 else length(tab)
	min(1, 2 * tests * min(stats::phyper(tab - 1, a, sum(tab) - a, b, lower.tail = FALSE)))
}

#' Are two columns related, by their ranks?
#'
#' The t test of the Spearman correlation. For two columns mostly of one value, such as zero, it goes by the few rows
#' where neither has that value, and calls a couple of them significant; when under \code{chance_expected} are expected
#' its p-value is drawn instead (see \code{.p_drawn}).
#' @param x,y two numeric vectors without missing values, or their ranks.
#' @return the two-sided p-value; \code{NA} when one of them is constant or with under 3 rows.
#' @noRd
.p_spearman <- function(x, y) {
	n <- length(x)
	x <- frank(x)
	y <- frank(y)
	p <- .p_correlation(suppressWarnings(stats::cor(x, y)), n)
	if (is.na(p) || p > .agent_thresholds$chance_p) return(p)
	fx <- .few_values(x)
	fy <- .few_values(y)
	if (as.numeric(length(fx$rows)) * length(fy$rows) / n >= .agent_thresholds$chance_expected) return(p)
	few <- fx
	other <- y - mean(y)
	if (length(fy$rows) < length(fx$rows)) {
		few <- fy
		other <- x - mean(x)
	}
	k <- length(few$rows)
	tab <- table(factor(seq_len(n) %in% fx$rows, c(FALSE, TRUE)), factor(seq_len(n) %in% fy$rows, c(FALSE, TRUE)))
	.p_drawn(function(draws) {
		abs(colSums(matrix(few$value * other[.draw_rows(n, k, draws)], k)))
	}, abs(sum(few$value * other[few$rows])), k, .p_cells(tab), p)
}

#' Are two columns related within groups, by their ranks?
#'
#' The groups' Spearman correlations averaged, each weighted by its rows less one. Ranks are taken within each group and
#' scaled to one standard deviation, so a group that varies more does not count for more, and the t test holds. When under
#' \code{chance_expected} of the few rows away from both columns' most common value are expected together, over all the
#' groups, the p-value is drawn by shuffling within groups instead (see \code{.p_spearman}).
#' @param x,y two numeric vectors without missing values.
#' @param g integer group codes.
#' @return a list with the correlation (\code{value}), its two-sided p-value (\code{p}) and each group's correlation
#' (\code{groups}, by code; 0 for a group where a column has one value).
#' @noRd
.spearman_within <- function(x, y, g) {
	## One ranking by group and value gives each group's ranks, further on by the rows of the groups before
	x <- frank(list(g, x))
	y <- frank(list(g, y))
	groups <- lapply(split(seq_along(g), g), function(rows) {
		a <- .unit_ranks(x[rows])
		b <- .unit_ranks(y[rows])
		n <- length(rows)
		few <- if (length(b$rows) < length(a$rows)) b else a
		other <- if (length(b$rows) < length(a$rows)) a$rank else b$rank
		list(n = n, few = few, other = other, sum = sum(few$value * other[few$rows]), a = a$rows, b = b$rows,
		     both = as.numeric(length(a$rows)) * length(b$rows) / n)
	})
	total <- function(part) sum(vapply(groups, function(s) as.numeric(s[[part]]), 0))
	n <- total("n")
	k <- length(groups)
	r <- total("sum") / (n - k)
	each <- vapply(groups, function(s) s$sum / (s$n - 1), 0, USE.NAMES = FALSE)
	## A degree of freedom goes to each group's mean, beside the one a correlation always has
	p <- .p_correlation(r, n - k + 1)
	if (is.na(p) || p > .agent_thresholds$chance_p || total("both") >= .agent_thresholds$chance_expected) {
		return(list(value = r, p = p, groups = each))
	}
	bound <- min(1, k * min(vapply(groups, function(s) {
		.p_cells(table(factor(seq_len(s$n) %in% s$a, c(FALSE, TRUE)), factor(seq_len(s$n) %in% s$b, c(FALSE, TRUE))))
	}, 0)))
	p <- .p_drawn(function(draws) {
		abs(Reduce(`+`, lapply(groups, function(s) {
			few <- length(s$few$rows)
			colSums(matrix(s$few$value * s$other[.draw_rows(s$n, few, draws)], few, draws))
		})))
	}, abs(total("sum")), sum(vapply(groups, function(s) length(s$few$rows), 0L)), bound, p)
	list(value = r, p = p, groups = each)
}

#' Ranks with mean 0 and standard deviation 1
#' @param x ranks, or ranks plus a whole number.
#' @return a list with the \code{rank}s (all 0 when \code{x} has one value) and those away from its most common value:
#' their \code{rows} and \code{value}, how far each is from it (see \code{.few_values}).
#' @noRd
.unit_ranks <- function(x) {
	x <- x - min(x) + 1
	few <- .few_values(x)
	s <- if (length(few$rows)) stats::sd(x) else 1
	list(rank = (x - mean(x)) / s, rows = few$rows, value = few$value / s)
}

#' Do groups differ in a number, by its ranks?
#'
#' The one-way F test on ranks. When most rows have one value, such as zero, and under \code{chance_expected} of the
#' others are expected in the smallest group, its p-value is drawn instead (see \code{.p_drawn}).
#' @param x a numeric vector without missing values.
#' @param g integer group codes, from 1.
#' @return the p-value; \code{NA} when there is nothing to test.
#' @noRd
.p_rank_ratio <- function(x, g) {
	n <- length(x)
	x <- frank(x)
	p <- .eta_test(x, g)$p
	if (is.na(p) || p > .agent_thresholds$chance_p) return(p)
	few <- .few_values(x)
	k <- length(few$rows)
	size <- tabulate(g)
	if (k > n / 2 || as.numeric(k) * min(size[size > 0]) / n >= .agent_thresholds$chance_expected) return(p)
	groups <- length(size)
	between <- function(rows, draws) {
		cell <- g[rows] + groups * rep(seq_len(draws) - 1, each = k)
		s <- rowsum(rep(few$value, draws), cell)
		cell <- as.numeric(rownames(s)) - 1
		rowsum(s[, 1L]^2 / size[cell %% groups + 1], cell %/% groups)[, 1L]
	}
	other <- logical(n)
	other[few$rows] <- TRUE
	.p_drawn(function(draws) between(.draw_rows(n, k, draws), draws), between(few$rows, 1), 2 * k,
	         .p_cells(cbind(tabulate(g[other], groups), tabulate(g[!other], groups))), p)
}

#' The rows without a column's most common value
#' @param x ranks.
#' @return a list with \code{rows} and \code{value}, how far each is from the most common value.
#' @noRd
.few_values <- function(x) {
	## Twice a rank is a whole number, also for ties
	d <- x - which.max(tabulate(2 * x)) / 2
	rows <- which(d != 0)
	list(rows = rows, value = d[rows])
}

#' Draw rows at random
#' @param n the number of rows.
#' @param k how many of them a draw takes, without repeating any.
#' @param draws how many times.
#' @return the rows' numbers, draw after draw.
#' @noRd
.draw_rows <- function(n, k, draws) unlist(lapply(seq_len(draws), function(i) sample.int(n, k, useHash = k <= n / 2)))

#' Do two groups differ in a number?
#'
#' The Wilcoxon test's question, by \code{.p_spearman}: a few rows against many is the usual case for missing values,
#' where Welch's test calls a handful of equal values, such as zeros, significant.
#' @param x the values, all groups together, or their ranks.
#' @param group \code{TRUE} for the values of one group.
#' @return the p-value; \code{NA} when all values are equal or one group is empty.
#' @noRd
.p_two_groups <- function(x, group) .p_spearman(x, as.numeric(group))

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

#' Confirm on ranks
#'
#' A few extreme values can make a t or F test significant by chance.
#' @param p_adjusted the adjusted p-values of a family.
#' @param i which of them were tested again.
#' @param p their p-values on ranks.
#' @return \code{p_adjusted}, with the p-value on ranks instead where it is not significant once adjusted, as if those
#' not tested again had larger ones.
#' @noRd
.confirm_p <- function(p_adjusted, i, p) {
	p <- stats::p.adjust(p, "BH", n = sum(!is.na(p_adjusted)))
	chance <- !.beyond_chance(p)
	p_adjusted[i[chance]] <- p[chance]
	p_adjusted
}

#' The guard: is it beyond chance?
#'
#' A rule that claims a relationship needs this besides its effect-size cut-off.
#' @param p_adjusted adjusted p-values.
#' @return \code{TRUE} where the p-value is at most \code{.agent_thresholds$fdr}; \code{FALSE} where it is missing.
#' @noRd
.beyond_chance <- function(p_adjusted) !is.na(p_adjusted) & p_adjusted <= .agent_thresholds$fdr
