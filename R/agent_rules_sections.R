## Rules of the missing, distribution, categories, correlation, pca and response sections, and their numbers. They read the
## statistics through ctx$stats and quote data values only when ctx$values. Rules about bad values, in the same sections, are
## in agent_rules_values.R.

## Missing

.rule_missing_heavy <- function(ctx) {
	p <- .agent_table(ctx, "missing", "profile")
	if (is.null(p)) return(.no_findings())
	p <- p[p$pct_missing >= .agent_thresholds$missing_heavy & p$num_missing < nrow(ctx$dt)]
	.per_row(p, function(i) {
		col <- as.character(p$feature[i])
		.finding(
			"missing", "missing_heavy", .score("missing_heavy", p$pct_missing[i]),
			paste0(col, " is ", .pct(p$pct_missing[i]), " missing."),
			list(missing = p$num_missing[i], pct_missing = p$pct_missing[i]), col,
			call = .finding_call("plot_missing", ctx, col)
		)
	})
}

.rule_missing_together <- function(ctx) {
	groups <- .missing_groups(ctx)
	if (!length(groups)) return(.no_findings())
	## The index is high in every group: those missing in the most rows are the worst
	p <- .agent_table(ctx, "missing", "profile")
	share <- vapply(groups, function(g) max(p$pct_missing[p$feature %in% g$columns]), 0)
	jaccard <- vapply(groups, `[[`, 0, "jaccard")
	rbindlist(lapply(groups[order(-share, -jaccard)], function(g) {
		cols <- g$columns
		statement <- if (length(cols) == 2L) {
			paste0(cols[1L], " and ", cols[2L], " are missing in the same rows (", .pct(g$jaccard), " of the rows missing either).")
		} else {
			paste0(.some_names(cols), " are missing in the same rows (for each pair, at least ", .pct(g$jaccard),
			       " of the rows missing either).")
		}
		evidence <- if (length(cols) == 2L) list(jaccard = g$jaccard) else list(columns = length(cols), jaccard = g$jaccard)
		.finding(
			"missing", "missing_together", .score("missing_together"), statement, evidence, cols,
			call = .finding_call("plot_missing", ctx, cols)
		)
	}))
}

#' Pairs of columns missing together
#' @param ctx the report's context.
#' @return the pairs of \code{.stats_missing_pattern}, which reads the sample, whose shares missing in all the data reach
#' \code{.agent_thresholds$missing_together_share} too, or \code{NULL}.
#' @noRd
.missing_pairs <- function(ctx) {
	t <- .agent_table(ctx, "missing_pattern", "together")
	p <- .agent_table(ctx, "missing", "profile")
	if (is.null(t) || is.null(p)) return(NULL)
	th <- .agent_thresholds
	share <- stats::setNames(p$pct_missing, as.character(p$feature))
	t[share[t$feature_1] >= th$missing_together_share & share[t$feature_2] >= th$missing_together_share]
}

#' Groups of columns missing together
#'
#' Columns are joined into groups in which every pair is one of \code{.missing_pairs} (complete linkage): pairs are
#' taken from the highest Jaccard index down, and two groups merge only when all their cross pairs qualify. So a
#' chain (a with b, b with c, but not a with c) is not one group.
#' @param ctx the report's context.
#' @return a list of groups of at least two columns, each a list with \code{columns} (in the data's order) and
#' \code{jaccard}, the least Jaccard index of its pairs; groups are in the order of their first column.
#' @noRd
.missing_groups <- function(ctx) {
	ctx$memo("missing_groups", function() {
		pairs <- .missing_pairs(ctx)
		if (is.null(pairs) || !nrow(pairs)) return(list())
		## A pair's key: its columns' positions, the smaller first
		key <- function(a, b) {
			i <- match(a, names(ctx$dt))
			j <- match(b, names(ctx$dt))
			paste(pmin(i, j), pmax(i, j))
		}
		jaccard <- stats::setNames(pairs$jaccard, key(pairs$feature_1, pairs$feature_2))
		group <- list()
		of <- character()
		for (i in seq_len(nrow(pairs))) {
			a <- pairs$feature_1[i]
			b <- pairs$feature_2[i]
			ga <- if (a %in% names(of)) of[[a]] else a
			gb <- if (b %in% names(of)) of[[b]] else b
			if (ga == gb) next
			ma <- if (is.null(group[[ga]])) a else group[[ga]]
			mb <- if (is.null(group[[gb]])) b else group[[gb]]
			cross <- key(rep(ma, each = length(mb)), rep(mb, times = length(ma)))
			if (!all(cross %in% names(jaccard))) next
			members <- c(ma, mb)
			group[[ga]] <- members
			group[[gb]] <- NULL
			of[members] <- ga
		}
		out <- lapply(unname(group), function(cols) {
			cols <- cols[order(match(cols, names(ctx$dt)))]
			within <- utils::combn(cols, 2L)
			list(columns = cols, jaccard = min(jaccard[key(within[1L, ], within[2L, ])]))
		})
		out[order(vapply(out, function(g) match(g$columns[1L], names(ctx$dt)), 0L))]
	})
}

## Distribution

#' The shape table, when a rule can check something in it
#' @param ctx the report's context.
#' @param column the column the rule reads.
#' @return the \code{.stats_shape} table for numeric columns with more than 2 distinct values (the plots treat
#' those with at most 2 as discrete, and they are flags, not distributions), or \code{.not_checked} when there is none or no
#' column has that number.
#' @noRd
.shape_to_check <- function(ctx, column) {
	t <- .agent_table(ctx, "shape", "numeric")
	if (!is.null(t)) t <- t[t$n_unique > 2L]
	if (any(is.finite(t[[column]]))) return(t)
	.not_checked("No date column, and no numeric column with 3 or more distinct values and enough of them to describe.")
}

#' Which columns does a rule on the shape report?
#'
#' By rule, a function of the shape table giving \code{TRUE} for the columns it reports. \code{.only_lone} asks them again
#' without a few values.
#' @noRd
.shape_flags <- list(
	skewed = function(t) {
		is.finite(t$skewness) & abs(t$skewness) >= .agent_thresholds$skewed & t$n_unique >= .agent_thresholds$skewed_unique
	},
	heavy_tails = function(t) is.finite(t$kurtosis) & t$kurtosis >= .agent_thresholds$heavy_tails,
	## With equal quartiles these are the rows without the column's one common value: few of them say that it hardly varies
	outliers = function(t) !is.na(t$pct_outlier) & t$pct_outlier >= ifelse(t$q1 < t$q3, .agent_thresholds$outliers, 1e-12),
	## A numeric response; lone_values has no finding on one with two values, which counts as classes
	target_balance = function(t) is.finite(t$skewness) & abs(t$skewness) >= .agent_thresholds$target_skew
)

.rule_skewed <- function(ctx) {
	t <- .shape_to_check(ctx, "skewness")
	if (.is_not_checked(t)) return(t)
	t <- t[.shape_flags$skewed(t)]
	## The most skewed first, also among those with the highest score
	t <- t[order(-abs(t$skewness))]
	.per_row(t, function(i) {
		col <- t$feature[i]
		.finding(
			"distribution", "skewed", .score("skewed", abs(t$skewness[i]) / .agent_thresholds$skewed_full),
			paste0(col, " is skewed to the ", if (t$skewness[i] > 0) "right" else "left", " (skewness ", .num(t$skewness[i]), ")."),
			list(skewness = t$skewness[i], unique_values = t$n_unique[i]), col,
			call = .finding_call("plot_histogram", ctx, col)
		)
	})
}

.rule_heavy_tails <- function(ctx) {
	t <- .shape_to_check(ctx, "kurtosis")
	if (.is_not_checked(t)) return(t)
	t <- t[.shape_flags$heavy_tails(t)]
	t <- t[order(-t$kurtosis)]
	.per_row(t, function(i) {
		col <- t$feature[i]
		.finding(
			"distribution", "heavy_tails", .score("heavy_tails"),
			paste0(col, " has heavy tails (excess kurtosis ", .num(t$kurtosis[i]), ")."),
			list(kurtosis = t$kurtosis[i]), col,
			call = .finding_call("plot_qq", ctx, col)
		)
	})
}

.rule_outliers <- function(ctx) {
	t <- .shape_to_check(ctx, "pct_outlier")
	if (.is_not_checked(t)) return(t)
	## many_zeros has a finding for each of these
	t <- t[.shape_flags$outliers(t) & !.only_zeros(t)]
	iqr <- .agent_thresholds$outlier_iqr
	sampled <- nrow(ctx$sample) < nrow(ctx$dt)
	.per_row(t, function(i) {
		col <- t$feature[i]
		if (t$q1[i] == t$q3[i]) return(.mostly_one_value(ctx, t[i]))
		statement <- paste0(col, " has ", .pct(t$pct_outlier[i]), " outliers, beyond ", iqr, " IQR from the quartiles")
		evidence <- list(pct_outlier = t$pct_outlier[i])
		## A sample's share gives no count of all the rows
		if (!sampled) evidence$outliers <- as.integer(round(t$pct_outlier[i] * t$n[i]))
		if (isTRUE(ctx$values)) {
			x <- as.numeric(ctx$dt[[col]])
			fence <- iqr * (t$q3[i] - t$q1[i])
			## How far each value is beyond the nearer fence
			beyond <- pmax(t$q1[i] - fence - x, x - t$q3[i] - fence)
			far <- which(is.finite(x) & beyond > 0)
			if (length(far)) {
				extreme <- x[far[which.max(beyond[far])]]
				statement <- paste0(statement, "; the most extreme is ", .lone_text(extreme))
				evidence$extreme <- .in_full(extreme)
			}
		}
		.finding(
			"distribution", "outliers", .score("outliers", plus = t$pct_outlier[i]), paste0(statement, "."), evidence, col,
			call = .finding_call("plot_histogram", ctx, col)
		)
	})
}

#' Words for a share of the rows with a value
#' @param n_missing the column's rows without a value.
#' @return "" when there are none.
#' @noRd
.among_values <- function(n_missing) if (n_missing > 0L) " among the rows with a value" else ""

#' The rows a share is of, for the evidence
#' @param t a row of a table with \code{n} and \code{n_missing}.
#' @return a list with \code{rows_with_value}, empty when all rows have one.
#' @noRd
.with_value <- function(t) if (t$n_missing > 0L) list(rows_with_value = t$n) else list()

#' What makes each of several levels rare, in words
#' @param n_missing the column's rows without a value.
#' @noRd
.each_rare <- function(n_missing) {
	few <- .pct(.agent_thresholds$rare_level)
	if (n_missing > 0L) paste("each under", few, "of the rows with a value") else paste("under", few, "of rows each")
}

#' What to do with rare levels made up of digits, instead of pooling them
#' @noRd
.digits_advice <- "they look like numbers or dates, so check that before pooling them"

#' Are both quartiles of a column 0?
#'
#' Then at least half of its values are 0, and many_zeros says so.
#' @param t rows of the shape table.
#' @noRd
.only_zeros <- function(t) t$q1 %in% 0 & t$q3 %in% 0

#' The ends of the values that differ from a column's most common one
#' @param ctx the report's context.
#' @param col the column.
#' @param value its most common value.
#' @return a list with \code{value}, \code{other_min} and \code{other_max}, the least and greatest of the other finite values in all
#' the data; empty when there are none.
#' @noRd
.other_range <- function(ctx, col, value) {
	x <- as.numeric(ctx$dt[[col]])
	x <- x[is.finite(x) & x != value]
	if (length(x)) list(value = value, other_min = min(x), other_max = max(x)) else list()
}

#' Numbers for the evidence, with the digits that tell them apart
#' @param v a list of numbers.
#' @return the list, each number as \code{.in_full} gives it.
#' @noRd
.apart_in_full <- function(v) {
	digits <- function(more) min(17L, 7L + more)
	more <- .digits_apart(unique(unlist(v)), function(x, more) as.character(.in_full(x, digits(more))))
	lapply(v, .in_full, digits(more))
}

#' The finding of outliers on a column whose quartiles are equal
#'
#' At least half of its values are then the same, and every other one is beyond any number of IQRs, which are 0. So it says
#' how common the value is, and where the others lie (#340).
#' @param ctx the report's context.
#' @param t the column's row of the shape table.
#' @return a finding.
#' @noRd
.mostly_one_value <- function(ctx, t) {
	col <- t$feature
	x <- ctx$sample[[col]]
	infinite <- if (is.double(x)) sum(is.infinite(x)) / sum(!is.na(x)) else 0
	of <- paste0(" in ", .pct(1 - t$pct_outlier - infinite), " of its ", .rows_words(t$n_missing))
	evidence <- list(pct_outlier = t$pct_outlier)
	if (nrow(ctx$sample) == nrow(ctx$dt)) evidence$other_rows <- as.integer(round(t$pct_outlier * t$n))
	others <- if (isTRUE(ctx$values)) .other_range(ctx, col, t$q1)
	statement <- if (length(others)) {
		evidence <- c(evidence, .apart_in_full(others))
		ends <- c(others$other_min, others$other_max)
		## As many digits as tell them from the value, or the sentence would contradict itself
		more <- .digits_apart(unique(c(t$q1, ends)), .lone_text)
		text <- function(v) .lone_text(v, more)
		## Infinite values are neither of the two
		paste0(
			col, " is ", text(t$q1), of, "; ", if (infinite > 0) "another " else "the other ", .pct(t$pct_outlier),
			if (ends[1L] == ends[2L]) paste0(" are ", text(ends[1L])) else paste0(" run from ", text(ends[1L]), " to ", text(ends[2L]))
		)
	} else {
		paste0(col, " has the same value", of)
	}
	.finding(
		"distribution", "outliers", .score("outliers", plus = t$pct_outlier), paste0(statement, "."), evidence, col,
		call = .finding_call("plot_histogram", ctx, col)
	)
}

.rule_many_zeros <- function(ctx) {
	t <- .shape_to_check(ctx, "pct_zero")
	if (.is_not_checked(t)) return(t)
	t <- t[!is.na(t$pct_zero) & t$pct_zero >= .agent_thresholds$many_zeros]
	.per_row(t, function(i) {
		col <- t$feature[i]
		evidence <- c(list(pct_zero = t$pct_zero[i]), .with_value(t[i]))
		## The numbers that outliers leaves to this finding; none when the others are infinite
		others <- if (isTRUE(ctx$values) && .only_zeros(t[i])) .other_range(ctx, col, 0)
		if (length(others)) evidence <- c(evidence, .apart_in_full(others)[c("other_min", "other_max")])
		.finding(
			"distribution", "many_zeros", .score("many_zeros", t$pct_zero[i]),
			paste0(col, " is ", .pct(t$pct_zero[i]), " zeros", .among_values(t$n_missing[i]), "."),
			evidence, col,
			call = .finding_call("plot_histogram", ctx, col)
		)
	})
}

.rule_date_range <- function(ctx) {
	t <- .agent_table(ctx, "time", "dates")
	t <- t[!is.na(t$span_days)]
	if (NROW(t) == 0L) return(.not_checked("No date column with values."))
	.per_row(t, function(i) {
		col <- t$feature[i]
		evidence <- list(span_days = t$span_days[i], unique_values = t$n_unique[i])
		statement <- if (isTRUE(ctx$values)) {
			evidence$min <- as.character(t$min[i])
			evidence$max <- as.character(t$max[i])
			paste0(col, " runs from ", evidence$min, " to ", evidence$max, " (", .days(t$span_days[i]), ")")
		} else {
			paste0(col, " spans ", .days(t$span_days[i]))
		}
		placeholder <- .placeholder_dates(ctx$dt[[col]])
		if (length(placeholder)) {
			if (isTRUE(ctx$values)) evidence$placeholder <- names(placeholder)
			evidence$placeholder_rows <- unname(placeholder)
			statement <- paste0(statement, "; ", .placeholder_words(evidence))
		}
		statement <- paste0(statement, ".")
		.finding(
			"distribution", "date_range", .score("date_range"), statement, evidence, col,
			call = .finding_call("plot_histogram", ctx, col)
		)
	})
}

#' Ends of a date column that may stand for missing
#' @param x a date or date-time column.
#' @return the rows of its first and its last date, named by the date, for those that are one of
#' \code{.agent_thresholds$placeholder_dates} and further from the other dates than these are apart.
#' @noRd
.placeholder_dates <- function(x) {
	x <- x[!is.na(x)]
	if (!length(x)) return(integer())
	ends <- range(x)
	tz <- attr(x, "tzone")[1L]
	days <- if (inherits(x, "Date")) as.Date(ends) else as.Date(ends, tz = if (is.null(tz)) "" else tz)
	at <- match(days, as.Date(.agent_thresholds$placeholder_dates))
	ends <- as.numeric(ends)
	x <- as.numeric(x)
	others <- x[!(x %in% ends[!is.na(at)])]
	if (!length(others)) return(integer())
	others <- range(others)
	far <- !is.na(at) & c(others[1L] - ends[1L], ends[2L] - others[2L]) > diff(others)
	stats::setNames(vapply(ends[far], function(v) sum(x == v), 0L), .agent_thresholds$placeholder_dates[at[far]])
}

#' Such dates in words
#' @param evidence the evidence of date_range, with \code{placeholder} (the dates, unless values are left out) and
#' \code{placeholder_rows}.
#' @return the words, or \code{NULL} when it has none.
#' @noRd
.placeholder_words <- function(evidence) {
	rows <- evidence$placeholder_rows
	if (is.null(rows)) return(NULL)
	one <- length(rows) == 1L
	dates <- evidence[["placeholder"]]
	who <- if (!is.null(dates)) dates else if (one) "one of its ends" else c("its first date", "its last date")
	paste0(.join_words(paste0(who, " (", .n_of(rows, "row"), ")")), if (one) " is" else " are",
	       " far from the other dates and may stand for missing")
}

.rule_date_gaps <- function(ctx) {
	t <- .dates_table(ctx)
	t <- t[!is.na(t$regular)]
	if (NROW(t) == 0L) return(.not_checked("No date column with steps."))
	## Not where n_gaps is NA: without a usual step, as in a log of events, nothing is missing
	t <- t[which(t$n_gaps >= 1L)]
	t <- t[order(-t$longest_gap_days)]
	.per_row(t, function(i) {
		col <- t$feature[i]
		w <- .gap_words(ctx, t[i])
		.finding(
			"distribution", "date_gaps", .score("date_gaps"),
			paste0(col, " has ", .n_of(t$n_gaps[i], "gap"), " in time", w$within, w$weekends, ", ", if (t$n_gaps[i] == 1L) "of ", w$longest, "."),
			w$evidence, col,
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

#' Does plot_bar keep a discrete column?
#'
#' It leaves out a column with more than \code{.agent_thresholds$bar_maxcat} categories, and counts a missing value as
#' one (#308), so its own count is used.
#' @param ctx the report's context.
#' @param col the column.
#' @noRd
.bar_keeps <- function(ctx, col) {
	.n_categories(ctx$dt[, col, with = FALSE])[[1L]] <= .agent_thresholds$bar_maxcat
}

#' Call drawing discrete columns, those plot_bar keeps
#' @param ctx the report's context.
#' @param cols the columns.
#' @return a call, or \code{NA} when \code{plot_bar} keeps none.
#' @noRd
.bar_call <- function(ctx, cols) {
	cols <- cols[vapply(cols, function(col) .bar_keeps(ctx, col), TRUE)]
	if (length(cols)) .finding_call("plot_bar", ctx, cols) else NA_character_
}

.rule_dominant_level <- function(ctx) {
	t <- .agent_table(ctx, "levels", "discrete")
	if (!any(t$n_levels >= 2L)) return(.not_checked("No discrete column has two or more categories."))
	t <- t[!is.na(t$top_share) & t$top_share >= .agent_thresholds$dominant_level & t$n_levels >= 2L]
	.per_row(t, function(i) {
		col <- t$feature[i]
		evidence <- c(list(top_share = t$top_share[i], levels = t$n_levels[i]), .with_value(t[i]))
		statement <- if (isTRUE(ctx$values)) {
			evidence$top_level <- .short_level(t$top_level[i])
			paste0(col, " is ", .pct(t$top_share[i]), " '", evidence$top_level, "'", .among_values(t$n_missing[i]), ".")
		} else {
			paste0(col, " has one level covering ", .pct(t$top_share[i]), " of ", .rows_words(t$n_missing[i]), ".")
		}
		.finding("categories", "dominant_level", .score("dominant_level", t$top_share[i]), statement, evidence, col,
		         call = .bar_call(ctx, col))
	})
}

.rule_high_cardinality <- function(ctx) {
	t <- .levels_not_id(ctx)
	t <- t[t$n >= .agent_thresholds$id_min_rows & t$n_levels >= 2L]
	if (NROW(t) == 0L) return(.not_checked("No discrete column has two or more categories and enough values."))
	t <- t[t$high_cardinality %in% TRUE]
	t <- t[order(-t$n_levels)]
	.per_row(t, function(i) {
		col <- t$feature[i]
		.finding(
			"categories", "high_cardinality", .score("high_cardinality"),
			paste0(col, " has ", .count(t$n_levels[i]), " levels (", .pct(t$n_levels[i] / t$n[i]), " of its values are distinct)."),
			list(levels = t$n_levels[i], share = t$n_levels[i] / t$n[i]), col
		)
	})
}

.rule_rare_levels <- function(ctx) {
	t <- .levels_not_id(ctx)
	if (!any(t$n_levels >= 2L)) return(.not_checked("No discrete column has two or more categories."))
	th <- .agent_thresholds
	t <- t[!is.na(t$rare_share) & (t$rare_share >= th$rare_share | t$n_rare >= th$rare_levels)]
	t <- t[order(-t$rare_share)]
	.per_row(t, function(i) {
		col <- t$feature[i]
		digits <- .digit_levels(ctx, col)
		.finding(
			"categories", "rare_levels", .score("rare_levels"),
			paste0(col, " has ", .n_of(t$n_rare[i], "rare level"), " (", .each_rare(t$n_missing[i]), ") holding ", .pct(t$rare_share[i]),
			       " of ", .rows_words(t$n_missing[i]), "; ", if (digits) .digits_advice else "group_category() can pool them", "."),
			c(list(rare_levels = t$n_rare[i], rare_share = t$rare_share[i], levels = t$n_levels[i]), .with_value(t[i]),
			  if (digits) list(digit_levels = TRUE)), col,
			call = .bar_call(ctx, col)
		)
	})
}

## Section numbers

.numbers_missing <- function(ctx) {
	p <- .agent_table(ctx, "missing", "profile")
	if (is.null(p)) return(data.frame())
	p <- data.frame(feature = as.character(p$feature), n_missing = p$num_missing, pct_missing = p$pct_missing)
	groups <- .missing_groups(ctx)
	with <- vapply(p$feature, function(f) {
		for (g in groups) if (f %in% g$columns) return(paste(setdiff(g$columns, f), collapse = ", "))
		""
	}, "", USE.NAMES = FALSE)
	p$missing_with <- with
	## NA where a column's type has no such check
	codes <- .coded_values(ctx)
	p$n_coded <- ifelse(p$feature %in% .cols(ctx$meta, "continuous"), 0L, NA_integer_)
	i <- match(names(codes), p$feature)
	p$n_coded[i] <- vapply(codes, function(found) sum(found$codes$rows), 0L)
	each <- function(name) vapply(codes, function(found) paste(vapply(found$codes[[name]], .count, ""), collapse = ", "), "")
	if (isTRUE(ctx$values)) {
		p$code <- NA_character_
		p$code[i] <- each("code")
	}
	p$code_rows <- NA_character_
	p$code_rows[i] <- each("rows")
	texts <- vapply(.missing_texts(ctx), function(t) sum(t$n), 0L)
	p$n_missing_text <- unname(texts[p$feature])
	invalid <- attr(ctx$dt, "invalid_text", exact = TRUE)
	p$n_invalid_text <- ifelse(p$feature %in% names(texts), 0L, NA_integer_)
	p$n_invalid_text[match(names(invalid), p$feature)] <- invalid
	## Few data sets have such a name, so the others go without the column
	invalid_name <- p$feature %in% .invalid_names(ctx)
	if (any(invalid_name)) p$invalid_name <- invalid_name
	p[match(names(ctx$dt), p$feature), , drop = FALSE]
}

.numbers_distribution <- function(ctx) {
	s <- .agent_table(ctx, "shape", "numeric")
	d <- .dates_table(ctx)
	parts <- list()
	if (!is.null(s)) {
		parts$s <- cbind(data.table(kind = rep("continuous", nrow(s))), s)
		set(parts$s, j = "n_infinite", value = unname(.infinite_counts(ctx)[s$feature]))
		## NA for columns that were not looked at
		lone <- .lone_values(ctx)
		set(parts$s, j = "n_lone", value = unname(vapply(lone, function(found) length(found$values), 0L)[s$feature]))
		set(parts$s, j = "lone_values", value = vapply(lone[s$feature], function(found) {
			if (is.null(found)) return(NA_character_)
			digits <- .lone_digits(found)
			paste(vapply(found$values, function(v) format(.in_full(v, digits)), ""), collapse = ", ")
		}, "", USE.NAMES = FALSE))
	}
	if (!is.null(d)) {
		d <- copy(d)
		set(d, j = "date_min", value = as.character(d$min))
		set(d, j = "date_max", value = as.character(d$max))
		d[, c("min", "max", "min_step_days", "max_step_days") := NULL]
		parts$d <- cbind(data.table(kind = rep("date", nrow(d))), d)
	}
	if (!length(parts)) return(data.frame())
	out <- as.data.frame(rbindlist(parts, fill = TRUE))
	from_data <- c("min", "q1", "median", "q3", "max", "lone_values", "date_min", "date_max")
	if (isTRUE(ctx$values)) return(out)
	## The mean of a single value is that value
	if (!is.null(out$mean)) out$mean[out$n_unique %in% 1L] <- NA_real_
	out[setdiff(names(out), from_data)]
}

.numbers_categories <- function(ctx) {
	t <- .agent_table(ctx, "levels", "discrete")
	if (is.null(t)) return(data.frame())
	t <- as.data.frame(t)
	if (isTRUE(ctx$values)) t$top_level <- .shown_text(t$top_level, .agent_thresholds$cell_chars) else t$top_level <- NULL
	## NA for columns that were not looked at
	variants <- .spelling_variants(ctx)
	t$variant_groups <- unname(vapply(variants, function(v) length(unique(v$key)), 0L)[t$feature])
	t$variant_rows <- unname(vapply(variants, function(v) sum(v$n), 0L)[t$feature])
	## high_cardinality and rare_levels leave these columns out
	s <- .agent_structure(ctx)
	t$id_like <- t$feature %in% s$name[s$id_like]
	t
}

## Correlation

#' Pairs of numeric columns with their correlation
#' @param ctx the report's context.
#' @return a data.frame with \code{feature_1}, \code{feature_2}, \code{r} and \code{p_adjusted} (its t test on the
#' pair's own complete rows, adjusted over all the pairs; for a correlation a rule could report, the test on ranks when
#' that one is not significant), each pair once, in column order (pairs whose correlation
#' cannot be computed are left out), or \code{NULL} when the statistics are skipped.
#' @noRd
.correlation_pairs <- function(ctx) {
	ctx$memo("correlation_pairs", function() {
		m <- .agent_table(ctx, "correlation", "matrix")
		if (is.null(m)) return(NULL)
		m <- as.matrix(m)
		i <- which(upper.tri(m), arr.ind = TRUE)
		p <- data.frame(feature_1 = rownames(m)[i[, 1L]], feature_2 = colnames(m)[i[, 2L]], r = m[i],
		                p_adjusted = .p_correlation(m[i], .pair_rows(.without_codes(ctx), colnames(m))[i]))
		p <- p[is.finite(p$r), , drop = FALSE]
		p$p_adjusted <- .adjust_p(p$p_adjusted)
		i <- which(abs(p$r) >= min(.agent_thresholds$strong_correlation, .agent_thresholds$correlated_groups) &
			.beyond_chance(p$p_adjusted))
		p$p_adjusted <- .confirm_p(p$p_adjusted, i, .p_rank_pairs(.without_codes(ctx), p[i, ]))
		p[order(match(p$feature_1, colnames(m)), match(p$feature_2, colnames(m))), , drop = FALSE]
	})
}

#' Which pairs have one of some columns?
#' @param p pairs of \code{.correlation_pairs}.
#' @param columns names of columns.
#' @noRd
.pairs_with <- function(p, columns) p$feature_1 %in% columns | p$feature_2 %in% columns

#' Which pairs are near duplicates?
#'
#' One of two near duplicates can be left out. A column that the clustering leaves out anyway repeats nothing in it, so to
#' cluster by its pairs are only strongly correlated, however strong the correlation (#323).
#' @param ctx the report's context.
#' @param p pairs of \code{.correlation_pairs}.
#' @noRd
.near_duplicates <- function(ctx, p) {
	near <- abs(p$r) >= .agent_thresholds$near_duplicate
	if (.when_cluster(ctx)) near & !.pairs_with(p, .cluster_left_out(ctx)) else near
}

#' P-values of pairs of columns on ranks
#'
#' All at once by the t test, on each column's own ranks; the few it may be wrong for (see \code{.p_spearman}) one at a
#' time.
#' @param dt a data.table.
#' @param pairs a data.frame with \code{feature_1} and \code{feature_2}.
#' @noRd
.p_rank_pairs <- function(dt, pairs) {
	if (!nrow(pairs)) return(numeric())
	cols <- unique(c(pairs$feature_1, pairs$feature_2))
	ranks <- vapply(cols, function(col) frank(as.numeric(dt[[col]]), na.last = "keep"), numeric(nrow(dt)))
	few <- vapply(cols, function(col) length(.few_values(ranks[!is.na(ranks[, col]), col])$rows), 0L)
	i <- cbind(match(pairs$feature_1, cols), match(pairs$feature_2, cols))
	n <- .pair_rows(dt, cols)[i]
	p <- .p_correlation(suppressWarnings(stats::cor(ranks, use = "pairwise.complete.obs"))[i], n)
	th <- .agent_thresholds
	for (k in which(p <= th$chance_p & as.numeric(few[i[, 1L]]) * few[i[, 2L]] / n < th$chance_expected)) {
		both <- stats::complete.cases(ranks[, i[k, ]])
		p[k] <- .p_spearman(ranks[both, i[k, 1L]], ranks[both, i[k, 2L]])
	}
	p
}

#' Rows where both columns of each pair are present
#' @param dt a data.table.
#' @param columns names of its columns.
#' @return a matrix of counts, a row and a column for each of \code{columns}.
#' @noRd
.pair_rows <- function(dt, columns) {
	out <- matrix(nrow(dt), length(columns), length(columns))
	missing <- lapply(columns, function(col) which(.is_na(dt[[col]])))
	some <- which(lengths(missing) > 0L)
	if (!length(some)) return(out)
	## Only the columns with missing values are multiplied, so complete data costs nothing
	na <- matrix(0, nrow(dt), length(some))
	for (j in seq_along(some)) na[missing[[some[j]]], j] <- 1
	n_missing <- as.numeric(lengths(missing))
	out <- out - outer(n_missing, n_missing, `+`)
	out[some, some] <- out[some, some] + crossprod(na)
	out
}

#' Why no pair of columns was tested for a correlation
#' @param ctx the report's context.
#' @return a sentence.
#' @noRd
.no_pairs <- function(ctx) {
	if (length(.cols(ctx$meta, "continuous")) < 2L) return("Fewer than two numeric columns.")
	infinite <- .infinite_counts(ctx)
	infinite <- names(infinite)[infinite > 0L]
	paste0("No two numeric columns ", if (length(infinite)) paste0("without infinite values (", .name_list(infinite), if (length(infinite) == 1L) " has" else " have", " some) "),
	       "have enough rows in common, and values that vary in them, to test a correlation.")
}

#' Findings of a correlation rule
#'
#' Of 500 columns that go together there are over 100,000 pairs, and a finding for each takes many seconds, though only the
#' strongest are named. So findings are made for these, and for the pairs with the response, which another rule's finding may
#' stand for (see \code{.agent_repeats}). The others are counted.
#' @param ctx the report's context.
#' @param rule the rule's id.
#' @param keep a function of the pairs of \code{.correlation_pairs} telling which the rule reports.
#' @param score a function of the absolute correlations giving scores.
#' @param describe the words after the two columns, with the correlation.
#' @return a data.table of findings, the strongest first, with the attribute \code{more} when some pairs have none: a list of the
#' \code{columns} of each (see \code{.cap_rule}).
#' @noRd
.correlation_rule <- function(ctx, rule, keep, score, describe) {
	p <- .correlation_pairs(ctx)
	if (!any(!is.na(p$p_adjusted))) return(.not_checked(.no_pairs(ctx)))
	p <- p[keep(p) & .beyond_chance(p$p_adjusted), , drop = FALSE]
	p <- p[order(-abs(p$r)), , drop = FALSE]
	with_response <- .pairs_with(p, ctx$response)
	made <- with_response | cumsum(!with_response) <= .agent_thresholds$per_rule
	more <- p[!made, , drop = FALSE]
	p <- p[made, , drop = FALSE]
	f <- .per_row(p, function(i) {
		cols <- c(p$feature_1[i], p$feature_2[i])
		## The plot's own settings, so it shows the same r, but for the codes for missing
		call <- .finding_call("plot_correlation", ctx, cols, list(type = "continuous", cor_args = list(use = "pairwise.complete.obs")))
		.finding(
			"correlation", rule, score(abs(p$r[i])),
			paste0(cols[1L], " and ", cols[2L], " ", describe, " (r = ", .num(p$r[i]), .without_codes_words(ctx, cols, !is.na(call)), ")."),
			list(r = p$r[i]), cols,
			call = call
		)
	})
	if (nrow(more)) setattr(f, "more", Map(c, more$feature_1, more$feature_2, USE.NAMES = FALSE))
	f
}

.rule_strong_correlation <- function(ctx) {
	strong <- function(p) abs(p$r) >= .agent_thresholds$strong_correlation & !.near_duplicates(ctx, p)
	.correlation_rule(ctx, "strong_correlation", strong, function(r) .score("strong_correlation", r), "are strongly correlated")
}

.rule_near_duplicate <- function(ctx) {
	.correlation_rule(ctx, "near_duplicate", function(p) .near_duplicates(ctx, p), function(r) .score("near_duplicate"),
	                  "are almost perfectly correlated")
}

## Principal components

#' The features of the principal components, with their source columns
#' @param ctx the report's context.
#' @return a data.frame with a row per row of the rotation: \code{source}, the column of the data, and \code{label}, the name
#' the report uses. For a level of a category it is the column and the level, such as "Species_setosa", cut to
#' \code{.agent_thresholds$level_chars} characters, with the column again when another feature has that name. With
#' \code{values = FALSE} it is the column and the
#' level's index, such as "Species [level 1]", as levels are values from the data. \code{NULL} when the statistics are skipped.
#' @noRd
.pca_features <- function(ctx) {
	ctx$memo("pca_features", function() {
		rot <- .pca_table(ctx, "rotation")
		if (is.null(rot)) return(NULL)
		source <- ctx$stats("prcomp")$features$source
		coded <- !is.na(ctx$stats("prcomp")$features$level)
		label <- source
		label[coded] <- if (isTRUE(ctx$values)) {
			.short_level(rot$Feature[coded])
		} else {
			paste0(source[coded], " [level ", stats::ave(which(coded), source[coded], FUN = seq_along), "]")
		}
		same <- coded & label %in% label[duplicated(label)]
		label[same] <- paste0(label[same], " (a category of ", source[same], ")")
		data.frame(source = source, label = label)
	})
}

#' A table of the principal component statistics
#'
#' Tells the engine when they are skipped (the plan kept the section, but \code{prcomp} cannot run).
#' @noRd
.pca_table <- function(ctx, table) {
	s <- ctx$stats("prcomp")
	if (is.character(s)) {
		reason <- trimws(s)
		if (startsWith(reason, "Consider passing")) reason <- "Infinite or missing values stop prcomp."
		if (!grepl("[.!?]$", reason)) reason <- paste0(reason, ".")
		ctx$skip("pca", paste0(reason, " Skipping principal component analysis."))
		return(NULL)
	}
	s$tables[[table]]
}

#' Call drawing the principal components
#'
#' \code{plot_prcomp} stops at missing values, so the call omits them, and leaves out what \code{.pca_left_out} names. Its
#' warning on columns without variance names the level of a discrete one, which is a value.
#' @noRd
.prcomp_call <- function(ctx) {
	out <- .pca_left_out(ctx)
	cols <- if (isFALSE(ctx$select)) NULL else setdiff(names(ctx$dt), out)
	quiet <- function(call) {
		if (isTRUE(ctx$values)) return(call)
		used <- stats::na.omit(if (is.null(cols)) ctx$sample else ctx$sample[, cols, with = FALSE])
		one_level <- .n_categories(used[, intersect(names(used), .cols(ctx$meta, "discrete")), with = FALSE]) == 1
		if (any(one_level)) paste0("suppressWarnings(", call, ")") else call
	}
	## The analysis needs every other column: past the columns a call names, it drops those left out instead
	call <- if (length(out) && length(cols) > .agent_thresholds$call_columns) {
		.finding_call("plot_prcomp", ctx, drop = out)
	} else {
		.finding_call("plot_prcomp", ctx, if (length(out)) cols)
	}
	if (!any(vapply(if (is.null(cols)) ctx$dt else ctx$dt[, cols, with = FALSE], anyNA, TRUE))) return(quiet(call))
	data <- sub("^DataExplorer::plot_prcomp\\((.*)\\)$", "\\1", call)
	data <- .plain_expr(ctx, data, if (is.null(cols)) names(ctx$dt) else cols)
	quiet(paste0("DataExplorer::plot_prcomp(stats::na.omit(", data, "))"))
}

#' Components plot_prcomp keeps
#' @param v the \code{variance} table of \code{.stats_prcomp}.
#' @return how many components explain at most \code{.agent_thresholds$pca_variance} of the variance, at least 1.
#' @noRd
.pca_kept <- function(v) max(1L, sum(v$cum_pct <= .agent_thresholds$pca_variance))

#' How much of the variance the kept components explain
#' @param ctx the report's context.
#' @param v the variance of every component.
#' @return a list with \code{words}, such as "2 of 4 components explain 95.8% of the variance", and the \code{evidence}. When under
#' \code{.agent_thresholds$pca_rows} of the rows are complete, both say how many the components are of.
#' @noRd
.pca_explained <- function(ctx, v) {
	k <- .pca_kept(v)
	words <- paste0(k, " of ", nrow(v), " components explain ", .pct(v$cum_pct[k]), " of the variance")
	evidence <- list(components = k, total = nrow(v), variance_share = v$cum_pct[k])
	rows <- ctx$stats("prcomp")$rows
	share <- rows / nrow(ctx$sample)
	if (share < .agent_thresholds$pca_rows) {
		## Columns that are not analysed can have missing values in these rows
		out <- .pca_left_out(ctx)
		aside <- if (rows > sum(stats::complete.cases(ctx$sample))) out[vapply(out, function(col) anyNA(ctx$sample[[col]]), TRUE)]
		words <- paste0(words, ", in the ", .pct(share), " of the rows without a missing value", if (length(aside)) {
			paste0(", ", .some_names(aside), " aside")
		})
		evidence <- c(evidence, list(rows = rows, rows_share = share))
	}
	list(words = words, evidence = evidence)
}

.rule_pca_compact <- function(ctx) {
	v <- .pca_table(ctx, "variance")
	if (is.null(v)) return(.no_findings())
	explained <- .pca_explained(ctx, v)
	.finding(
		"pca", "pca_compact", .score("pca_compact"), paste0(explained$words, "."), explained$evidence,
		call = .prcomp_call(ctx)
	)
}

.rule_pca_drivers <- function(ctx) {
	v <- .pca_table(ctx, "variance")
	rot <- .pca_table(ctx, "rotation")
	feat <- .pca_features(ctx)
	if (is.null(v) || is.null(rot)) return(.no_findings())
	th <- .agent_thresholds
	## Of two features every component has both
	if (nrow(rot) < 3L) return(.no_findings())
	pcs <- seq_len(min(th$pca_components, ncol(rot) - 1L))
	## A component without variance is rounding: its loadings mean nothing
	pcs <- pcs[v$pct[pcs] > 1e-12]
	rbindlist(lapply(pcs, function(j) {
		load <- rot[[j + 1L]]
		top <- order(-abs(load), seq_along(load))[seq_len(min(th$pca_features, length(load)))]
		top <- top[abs(load[top]) >= th$pca_loading * abs(load[top[1L]])]
		labels <- feat$label[top]
		.finding(
			"pca", "pca_drivers", .score("pca_drivers"),
			paste0("PC", j, " (", .pct(v$pct[j]), " of the variance) loads most on ", paste(labels, collapse = ", "), "."),
			list(variance_share = v$pct[j], features = paste(labels, collapse = ", "), loadings = load[top]),
			unique(feat$source[top]),
			call = .prcomp_call(ctx)
		)
	}))
}

## Response

#' Is a column discrete as the association statistics read it?
#' @noRd
.assoc_discrete <- function(meta, col) {
	i <- match(col, meta$name)
	meta$kind[i] == "discrete" | (meta$kind[i] == "continuous" & meta$n_unique[i] <= 2L)
}

#' Call drawing a feature against the response
#' @param ctx the report's context.
#' @param f the feature.
#' @return a call that runs and draws, or \code{NA}.
#' @noRd
.response_call <- function(ctx, f) {
	y <- ctx$response
	cols <- c(f, y)
	fd <- .assoc_discrete(ctx$meta, f)
	yd <- .assoc_discrete(ctx$meta, y)
	maxcat <- .agent_thresholds$bar_maxcat
	n_levels <- function(col) ctx$meta$n_unique[match(col, ctx$meta$name)]
	by <- function(col) list(by = col)
	if (!fd && !yd) {
		.finding_call("plot_scatterplot", ctx, cols, by(y))
	} else if (!fd && yd) {
		.finding_call("plot_boxplot", ctx, cols, by(y))
	} else if (fd && yd) {
		if (.bar_keeps(ctx, f)) .finding_call("plot_bar", ctx, cols, by(y)) else NA_character_
	} else {
		## A boxplot cannot draw a date against a discrete feature
		if (n_levels(f) > maxcat || .when_date_response(ctx)) NA_character_ else .finding_call("plot_boxplot", ctx, cols, by(f))
	}
}

#' The association of each feature with the response
#' @param ctx the report's context.
#' @return the \code{.stats_association} table, or \code{NULL} without a response or when skipped.
#' @noRd
.response_table <- function(ctx) {
	if (is.null(ctx$response)) return(NULL)
	.agent_table(ctx, "association", "association")
}

#' Words naming the association measures
#' @noRd
.agent_measure_words <- c(pearson = "correlation", eta = "correlation ratio", cramers_v = "Cramer's V", rank_biserial = "AUC")

#' An association in words
#' @param ctx the report's context.
#' @param t rows of the association table.
#' @param charted see \code{.without_codes_words}.
#' @return the measure and its signed value, one string per row, e.g. "correlation -0.41", and how the columns were read.
#' @noRd
.association_words <- function(ctx, t, charted = FALSE) {
	r <- ifelse(t$measure == "pearson", t$sign * t$value, ifelse(t$measure == "rank_biserial", (1 + t$value) / 2, t$value))
	words <- paste(.agent_measure_words[t$measure], vapply(r, .num, ""))
	## A leak by the uncorrected V alone gives both
	leak <- which(t$uncorrected >= .agent_thresholds$leakage & t$value < .agent_thresholds$leakage & .leaks(t))
	words[leak] <- paste0(.agent_measure_words["cramers_v"], " ", vapply(t$uncorrected[leak], .num, ""), ", or ",
	                      vapply(r[leak], .num, ""), " corrected for the number of levels")
	paste0(
		words, vapply(t$feature, function(f) .without_codes_words(ctx, c(f, ctx$response), charted), "", USE.NAMES = FALSE),
		ifelse(is.na(t$classes), "", paste0(", reading the values of ", t$classes, " as classes"))
	)
}

#' Evidence of an association
#' @param t rows of the association table.
#' @param i the row.
#' @param compared the number of columns compared with the response, or \code{NULL} to leave it out.
#' @noRd
.association_evidence <- function(t, i, compared = NULL) {
	evidence <- list(measure = t$measure[i], value = t$value[i], n = t$n[i])
	if (t$measure[i] == "pearson") evidence$sign <- t$sign[i]
	if (.leaks(t)[i] && t$value[i] < .agent_thresholds$leakage) evidence$uncorrected <- t$uncorrected[i]
	evidence$compared <- compared
	evidence
}

#' The response's associations, for a rule to check
#' @param ctx the report's context.
#' @param t the table of \code{.response_table} or \code{.predictor_table}.
#' @return \code{t}, or \code{.not_checked} when no column was tested against the response.
#' @noRd
.associations_to_check <- function(ctx, t = .response_table(ctx)) {
	if (any(!is.na(t$p_adjusted))) return(t)
	left <- .not_compared(ctx, t, ids = TRUE)
	.not_checked(if (!length(left)) {
		paste0("No other column has values that vary, to compare with ", ctx$response, ".")
	} else if (all(names(left) == "a date")) {
		paste0("There is no column besides dates to compare with ", ctx$response, ".")
	} else {
		paste0("No column could be tested against ", ctx$response, ": ", .not_compared_words(left), ".")
	})
}

#' Columns that were not compared with the response
#' @param ctx the report's context.
#' @param t the association table.
#' @param ids count identifiers too?
#' @return the names of the columns with values that vary that are not in the table, named by the reason.
#' @noRd
.not_compared <- function(ctx, t, ids = FALSE) {
	meta <- ctx$meta[ctx$meta$kind != "all_missing" & !(ctx$meta$constant %in% TRUE)]
	s <- .agent_structure(ctx)
	meta <- meta[!(meta$name %in% c(ctx$response, t$feature, if (!ids) s$name[s$id_like]))]
	maxcat <- .agent_thresholds$bar_maxcat
	why <- ifelse(
		meta$kind %in% c("date", "datetime"), "a date",
		ifelse(meta$kind == "discrete" & meta$n_unique > maxcat, paste("over", maxcat, "levels"),
		       paste("too few different values where", ctx$response, "has one"))
	)
	stats::setNames(meta$name, why)
}

#' Such columns in words
#' @param left output of \code{.not_compared}.
#' @return e.g. "closed (a date), store, city (over 50 levels)".
#' @noRd
.not_compared_words <- function(left) {
	paste(vapply(unique(names(left)), function(why) {
		columns <- left[names(left) == why]
		paste0(.name_list(columns), " (", if (why == "a date" && length(columns) > 1L) "dates" else why, ")")
	}, ""), collapse = ", ")
}

.rule_response_strongest <- function(ctx) {
	t <- .associations_to_check(ctx)
	if (.is_not_checked(t)) return(t)
	th <- .agent_thresholds
	compared <- nrow(t)
	t <- t[t$value >= th$response_strongest & .beyond_chance(t$p_adjusted)]
	t <- t[seq_len(min(nrow(t), th$response_top))]
	.per_row(t, function(i) {
		f <- t$feature[i]
		call <- .response_call(ctx, f)
		.finding(
			"response", "response_strongest", .score("response_strongest", t$value[i]),
			paste0(f, " goes with ", ctx$response, " (", .association_words(ctx, t[i], !is.na(call)), ")."),
			.association_evidence(t, i, compared), c(f, ctx$response), call = call
		)
	})
}

#' Columns that follow a date response
#'
#' @param ctx the report's context.
#' @return a list with \code{trends}, a data.frame of the numeric columns whose Spearman correlation with a date response is
#' large enough and beyond chance (\code{feature}, \code{rho}, \code{n}, \code{p}, \code{p_adjusted}), the strongest first,
#' \code{all}, the same of every numeric column, \code{shifts}, the \code{.level_shift} of those that jump instead of trending, by
#' name, the largest jump first, and \code{tested}: could any be tested? \code{NULL} when the response is not a date.
#' @noRd
.response_over_time <- function(ctx) {
	ctx$memo("response_over_time", function() {
		if (!.when_date_response(ctx)) return(NULL)
		y <- ctx$response
		meta <- ctx$meta
		features <- meta$name[meta$kind == "continuous" & meta$n_unique > 2L & meta$name != y]
		## A correlation: from the sample
		when <- as.numeric(ctx$sample[[y]])
		rows <- lapply(features, function(f) {
			c(list(feature = f), .rank_correlation(as.numeric(ctx$sample[[f]]), when))
		})
		t <- data.frame(feature = vapply(rows, `[[`, "", "feature"), rho = vapply(rows, `[[`, 0, "rho"),
		                n = vapply(rows, `[[`, 0L, "n"), p = vapply(rows, `[[`, 0, "p"))
		tested <- any(!is.na(t$p))
		t$p_adjusted <- .adjust_p(t$p)
		all <- t
		t <- t[.beyond_chance(t$p_adjusted) & abs(t$rho) >= .agent_thresholds$response_time_trend, , drop = FALSE]
		t <- t[order(-abs(t$rho)), , drop = FALSE]
		## A jump that counts as one trends by ranks too, so the other columns need no look
		shifts <- lapply(stats::setNames(nm = t$feature), function(f) {
			x <- as.numeric(ctx$sample[[f]])
			ok <- is.finite(x) & is.finite(when)
			.level_shift(ctx$sample[[y]][ok], x[ok])
		})
		shifts <- shifts[vapply(shifts, .is_level_shift, TRUE)]
		shifts <- shifts[order(-abs(vapply(shifts, `[[`, 0, "jump_sd")))]
		list(trends = t[!(t$feature %in% names(shifts)), , drop = FALSE], all = all, shifts = shifts, tested = tested)
	})
}

#' Why no column was followed over a date response
#' @noRd
.no_response_time <- function(ctx) {
	if (isTRUE(.response_over_time(ctx)$tested)) return(NULL)
	"No numeric column has enough values that vary to follow over the response's dates."
}

.rule_response_level_shift <- function(ctx) {
	none <- .no_response_time(ctx)
	if (!is.null(none)) return(.not_checked(none))
	shifts <- .response_over_time(ctx)$shifts
	if (!length(shifts)) return(.no_findings())
	rbindlist(Map(function(s, f) .shift_finding(ctx, s, "response_level_shift", f, ctx$response), shifts, names(shifts)))
}

.rule_response_time_trend <- function(ctx) {
	none <- .no_response_time(ctx)
	if (!is.null(none)) return(.not_checked(none))
	t <- .response_over_time(ctx)$trends
	y <- ctx$response
	.per_row(t, function(i) {
		f <- t$feature[i]
		.finding(
			"response", "response_time_trend", .score("response_time_trend"),
			paste0(f, " trends with ", y, " (Spearman rho ", .num(t$rho[i]), ")."),
			list(rho = t$rho[i], n = t$n[i]), c(f, y),
			call = .finding_call("plot_scatterplot", ctx, c(f, y), list(by = y))
		)
	})
}

## Section numbers

.numbers_correlation <- function(ctx) {
	p <- .correlation_pairs(ctx)
	if (is.null(p)) data.frame() else p
}

.numbers_pca <- function(ctx) {
	v <- .pca_table(ctx, "variance")
	rot <- .pca_table(ctx, "rotation")
	if (is.null(v) || is.null(rot)) return(data.frame())
	feat <- .pca_features(ctx)
	coded <- !is.na(ctx$stats("prcomp")$features$level)
	feature <- feat$label
	feature[coded] <- .shown_text(feature[coded], .agent_thresholds$pca_chars)
	rows <- lapply(seq_len(.pca_kept(v)), function(j) {
		data.frame(component = v$pc[j], feature = feature, loading = rot[[j + 1L]], variance_share = v$pct[j],
		           cumulative_share = v$cum_pct[j])
	})
	do.call(rbind, rows)
}

.numbers_response <- function(ctx) {
	t <- .response_table(ctx)
	missing <- .missing_by_response(ctx)
	if (is.null(t)) {
		if (!NROW(missing)) return(data.frame())
		## Dates alone are not compared by their values, but may be missing by the response
		t <- data.frame(feature = character(), measure = character(), value = numeric(), n = integer(), sign = numeric(), p_adjusted = numeric())
	}
	out <- as.data.frame(t)[setdiff(names(t), c("uncorrected", "separation", "p_separated", "classes"))]
	if (NROW(missing)) {
		features <- union(out$feature, missing$feature)
		out <- out[match(features, out$feature), ]
		out$feature <- features
		rownames(out) <- NULL
		k <- match(features, missing$feature)
		out$missing_difference <- missing$difference[k]
		out$missing_p_adjusted <- missing$p_adjusted[k]
	}
	over_time <- .response_over_time(ctx)
	if (is.null(over_time)) return(out)
	i <- match(out$feature, over_time$all$feature)
	out$trend_rho <- over_time$all$rho[i]
	out$trend_p_adjusted <- over_time$all$p_adjusted[i]
	cbind(out, .shift_numbers(ctx, lapply(out$feature, function(f) over_time$shifts[[f]])))
}
