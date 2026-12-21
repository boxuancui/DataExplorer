## Rules of the missing, distribution and categories sections: one finding per column (per pair for
## missing_together). They read the statistics through ctx$stats and quote data values only when ctx$values.

#' A table of the report's statistics
#' @param ctx the report's context.
#' @param stat name of the statistics (see \code{.agent_context}).
#' @param table name of the table.
#' @return the table as a data.table, or \code{NULL} when the statistics are skipped.
#' @noRd
.agent_table <- function(ctx, stat, table) {
	if (!ncol(ctx$dt)) return(NULL)
	s <- ctx$stats(stat)
	if (is.character(s)) NULL else s$tables[[table]]
}

#' The shape table without flags
#' @param ctx the report's context.
#' @return the \code{.stats_shape} table for numeric columns with more than 2 distinct values (the plots treat
#' those with at most 2 as discrete, and they are flags, not distributions), or \code{NULL}.
#' @noRd
.shape_table <- function(ctx) {
	t <- .agent_table(ctx, "shape", "numeric")
	if (is.null(t)) NULL else t[t$n_unique > 2L]
}

#' Round a number for a statement
#' @param x a number.
#' @return the number to 3 significant digits, in full.
#' @noRd
.num <- function(x) format(signif(x, 3), scientific = FALSE, trim = TRUE, drop0trailing = TRUE)

#' Findings of one rule, one per row of a table
#' @param t the table; rows are the findings' columns.
#' @param make a function of a row's index giving that row's finding.
#' @return a data.table of findings.
#' @noRd
.per_row <- function(t, make) {
	if (is.null(t) || !nrow(t)) return(.no_findings())
	rbindlist(lapply(seq_len(nrow(t)), make))
}

## Missing

.rule_missing_heavy <- function(ctx) {
	p <- .agent_table(ctx, "missing", "profile")
	if (is.null(p)) return(.no_findings())
	p <- p[p$pct_missing >= .agent_thresholds$missing_heavy & p$num_missing < nrow(ctx$dt)]
	.per_row(p, function(i) {
		col <- as.character(p$feature[i])
		.finding(
			"missing", "missing_heavy", p$pct_missing[i],
			paste0(col, " is ", .pct(p$pct_missing[i]), " missing."),
			list(missing = p$num_missing[i], pct_missing = p$pct_missing[i]), col,
			call = .finding_call("plot_missing", ctx, col)
		)
	})
}

.rule_missing_together <- function(ctx) {
	.per_row(.missing_pairs(ctx), function(i) {
		pairs <- .missing_pairs(ctx)
		cols <- c(pairs$feature_1[i], pairs$feature_2[i])
		.finding(
			"missing", "missing_together", 0.5 * pairs$jaccard[i],
			paste0(cols[1L], " and ", cols[2L], " are missing in the same rows (", .pct(pairs$jaccard[i]),
			       " of the rows missing either)."),
			list(jaccard = pairs$jaccard[i]), cols,
			call = .finding_call("plot_missing", ctx, cols)
		)
	})
}

#' Pairs of columns missing together
#' @param ctx the report's context.
#' @return the pairs of \code{.stats_missing_pattern} that \code{missing_together} reports, or \code{NULL}.
#' @noRd
.missing_pairs <- function(ctx) {
	ctx$memo("missing_pairs", function() {
		t <- .agent_table(ctx, "missing_pattern", "together")
		p <- .agent_table(ctx, "missing", "profile")
		if (is.null(t) || is.null(p)) return(NULL)
		th <- .agent_thresholds
		share <- stats::setNames(p$pct_missing, as.character(p$feature))
		t[t$jaccard >= th$missing_together & share[t$feature_1] >= th$missing_together_share &
		  	share[t$feature_2] >= th$missing_together_share]
	})
}

## Distribution

.rule_skewed <- function(ctx) {
	t <- .shape_table(ctx)
	if (is.null(t)) return(.no_findings())
	t <- t[is.finite(t$skewness) & abs(t$skewness) >= .agent_thresholds$skewed & t$n_unique >= .agent_thresholds$skewed_unique]
	.per_row(t, function(i) {
		col <- t$feature[i]
		.finding(
			"distribution", "skewed", min(1, abs(t$skewness[i]) / 5) * 0.6,
			paste0(col, " is skewed to the ", if (t$skewness[i] > 0) "right" else "left", " (skewness ", .num(t$skewness[i]), ")."),
			list(skewness = t$skewness[i], unique_values = t$n_unique[i]), col,
			call = .finding_call("plot_histogram", ctx, col)
		)
	})
}

.rule_heavy_tails <- function(ctx) {
	t <- .shape_table(ctx)
	if (is.null(t)) return(.no_findings())
	t <- t[is.finite(t$kurtosis) & t$kurtosis >= .agent_thresholds$heavy_tails]
	.per_row(t, function(i) {
		col <- t$feature[i]
		.finding(
			"distribution", "heavy_tails", 0.4,
			paste0(col, " has heavy tails (excess kurtosis ", .num(t$kurtosis[i]), ")."),
			list(kurtosis = t$kurtosis[i]), col,
			call = .finding_call("plot_qq", ctx, col)
		)
	})
}

.rule_outliers <- function(ctx) {
	t <- .shape_table(ctx)
	if (is.null(t)) return(.no_findings())
	t <- t[!is.na(t$pct_outlier) & t$pct_outlier >= .agent_thresholds$outliers]
	.per_row(t, function(i) {
		col <- t$feature[i]
		statement <- paste0(col, " has ", .pct(t$pct_outlier[i]), " outliers, beyond 3 IQR from the quartiles")
		evidence <- list(pct_outlier = t$pct_outlier[i], outliers = as.integer(round(t$pct_outlier[i] * t$n[i])))
		if (isTRUE(ctx$values)) {
			x <- as.numeric(ctx$dt[[col]])
			fence <- 3 * (t$q3[i] - t$q1[i])
			x <- x[!is.na(x) & (x < t$q1[i] - fence | x > t$q3[i] + fence)]
			if (length(x)) {
				extreme <- x[which.max(abs(x))]
				statement <- paste0(statement, "; the most extreme is ", .num(extreme))
				evidence$extreme <- extreme
			}
		}
		.finding(
			"distribution", "outliers", min(1, 0.3 + t$pct_outlier[i]), paste0(statement, "."), evidence, col,
			call = .finding_call("plot_histogram", ctx, col)
		)
	})
}

.rule_many_zeros <- function(ctx) {
	t <- .shape_table(ctx)
	if (is.null(t)) return(.no_findings())
	t <- t[!is.na(t$pct_zero) & t$pct_zero >= .agent_thresholds$many_zeros]
	.per_row(t, function(i) {
		col <- t$feature[i]
		.finding(
			"distribution", "many_zeros", 0.5 * t$pct_zero[i],
			paste0(col, " is ", .pct(t$pct_zero[i]), " zeros."),
			list(pct_zero = t$pct_zero[i]), col,
			call = .finding_call("plot_histogram", ctx, col)
		)
	})
}

.rule_date_range <- function(ctx) {
	t <- .agent_table(ctx, "time", "dates")
	if (is.null(t)) return(.no_findings())
	t <- t[!is.na(t$span_days)]
	.per_row(t, function(i) {
		col <- t$feature[i]
		evidence <- list(span_days = t$span_days[i], unique_values = t$n_unique[i])
		statement <- if (isTRUE(ctx$values)) {
			evidence$min <- as.character(t$min[i])
			evidence$max <- as.character(t$max[i])
			paste0(col, " runs from ", evidence$min, " to ", evidence$max, " (", .num(t$span_days[i]), " days).")
		} else {
			paste0(col, " spans ", .num(t$span_days[i]), " days.")
		}
		.finding(
			"distribution", "date_range", 0.35, statement, evidence, col,
			call = .finding_call("plot_histogram", ctx, col)
		)
	})
}

.rule_date_gaps <- function(ctx) {
	t <- .agent_table(ctx, "time", "dates")
	if (is.null(t)) return(.no_findings())
	t <- t[!is.na(t$n_gaps) & t$n_gaps >= 1L]
	.per_row(t, function(i) {
		col <- t$feature[i]
		.finding(
			"distribution", "date_gaps", 0.5,
			paste0(col, " has ", .count(t$n_gaps[i]), " gaps in time, the longest ", .num(t$longest_gap_days[i]), " days."),
			list(gaps = t$n_gaps[i], longest_gap_days = t$longest_gap_days[i], step_days = t$step_days[i]), col,
			call = .finding_call("plot_histogram", ctx, col)
		)
	})
}

## Categories

#' Levels table without the identifier-like columns
#' @param ctx the report's context.
#' @return the \code{.stats_levels} table without the columns the structure section flags \code{id_like}, or
#' \code{NULL}.
#' @noRd
.levels_not_id <- function(ctx) {
	t <- .agent_table(ctx, "levels", "discrete")
	if (is.null(t)) return(NULL)
	s <- .agent_structure(ctx)
	t[!(t$feature %in% s$name[s$id_like])]
}

#' Call drawing a discrete column, when plot_bar keeps it
#' @noRd
.bar_call <- function(ctx, col, n_levels) {
	if (n_levels > .agent_thresholds$bar_maxcat) NA_character_ else .finding_call("plot_bar", ctx, col)
}

.rule_dominant_level <- function(ctx) {
	t <- .agent_table(ctx, "levels", "discrete")
	if (is.null(t)) return(.no_findings())
	t <- t[!is.na(t$top_share) & t$top_share >= .agent_thresholds$dominant_level & t$n_levels >= 2L]
	.per_row(t, function(i) {
		col <- t$feature[i]
		evidence <- list(top_share = t$top_share[i], levels = t$n_levels[i])
		statement <- if (isTRUE(ctx$values)) {
			evidence$top_level <- t$top_level[i]
			paste0(col, " is ", .pct(t$top_share[i]), " '", t$top_level[i], "'.")
		} else {
			paste0(col, " has one level covering ", .pct(t$top_share[i]), " of rows.")
		}
		.finding("categories", "dominant_level", t$top_share[i] * 0.6, statement, evidence, col,
		         call = .bar_call(ctx, col, t$n_levels[i]))
	})
}

.rule_high_cardinality <- function(ctx) {
	t <- .levels_not_id(ctx)
	if (is.null(t)) return(.no_findings())
	t <- t[t$high_cardinality %in% TRUE & t$n >= .agent_thresholds$id_min_rows]
	.per_row(t, function(i) {
		col <- t$feature[i]
		.finding(
			"categories", "high_cardinality", 0.45,
			paste0(col, " has ", .count(t$n_levels[i]), " levels (", .pct(t$n_levels[i] / t$n[i]), " of its values are distinct)."),
			list(levels = t$n_levels[i], share = t$n_levels[i] / t$n[i]), col
		)
	})
}

.rule_rare_levels <- function(ctx) {
	t <- .levels_not_id(ctx)
	if (is.null(t)) return(.no_findings())
	th <- .agent_thresholds
	t <- t[!is.na(t$rare_share) & (t$rare_share >= th$rare_share | t$n_rare >= th$rare_levels)]
	.per_row(t, function(i) {
		col <- t$feature[i]
		.finding(
			"categories", "rare_levels", 0.35,
			paste0(col, " has ", .count(t$n_rare[i]), " rare levels (under 1% of rows each) holding ", .pct(t$rare_share[i]),
			       " of rows; group_category() can pool them."),
			list(rare_levels = t$n_rare[i], rare_share = t$rare_share[i], levels = t$n_levels[i]), col,
			call = .bar_call(ctx, col, t$n_levels[i])
		)
	})
}

## Section numbers

.numbers_missing <- function(ctx) {
	p <- .agent_table(ctx, "missing", "profile")
	if (is.null(p)) return(data.frame())
	p <- data.frame(feature = as.character(p$feature), n_missing = p$num_missing, pct_missing = p$pct_missing,
	                stringsAsFactors = FALSE)
	pairs <- .missing_pairs(ctx)
	with <- vapply(p$feature, function(f) {
		if (is.null(pairs)) return("")
		partners <- c(pairs$feature_2[pairs$feature_1 == f], pairs$feature_1[pairs$feature_2 == f])
		paste(partners, collapse = ", ")
	}, "", USE.NAMES = FALSE)
	p$missing_with <- with
	p[match(names(ctx$dt), p$feature), , drop = FALSE]
}

.numbers_distribution <- function(ctx) {
	s <- .agent_table(ctx, "shape", "numeric")
	d <- .agent_table(ctx, "time", "dates")
	parts <- list()
	if (!is.null(s)) parts$s <- cbind(data.table(kind = rep("continuous", nrow(s))), s)
	if (!is.null(d)) {
		d <- copy(d)
		set(d, j = "date_min", value = as.character(d$min))
		set(d, j = "date_max", value = as.character(d$max))
		d[, c("min", "max") := NULL]
		parts$d <- cbind(data.table(kind = rep("date", nrow(d))), d)
	}
	if (!length(parts)) return(data.frame())
	out <- as.data.frame(rbindlist(parts, fill = TRUE))
	if (!isTRUE(ctx$values)) out <- out[setdiff(names(out), c("min", "q1", "median", "q3", "max", "date_min", "date_max"))]
	out
}

.numbers_categories <- function(ctx) {
	t <- .agent_table(ctx, "levels", "discrete")
	if (is.null(t)) return(data.frame())
	t <- as.data.frame(t)
	if (!isTRUE(ctx$values)) t$top_level <- NULL
	t
}
