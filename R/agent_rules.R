#' Thresholds of the agent report's rules
#'
#' Every threshold a rule uses, documented in \code{?agent_report} under "Rules".
#' \itemize{
#'   \item{fdr: largest adjusted p-value of a finding that claims a relationship (see \code{.beyond_chance}).}
#'   \item{per_rule: most findings one rule gives; the rest are summed up in one more finding.}
#'   \item{call_columns: most columns a finding's call draws; a finding about more says how many it draws.}
#'   \item{evidence_values: most values of an evidence vector printed; the rest are counted.}
#'   \item{label_columns, label_chars: most columns whose label the report prints, and characters of a label kept.}
#'   \item{data_expr_chars: most characters of a data expression written out in every call.}
#'   \item{name_chars, level_chars: characters of a column's name and of a level kept.}
#'   \item{label_print_chars: characters of a label kept under the printed structure table.}
#'   \item{duplicate_share: share of duplicated rows at which \code{duplicate_rows} scores highest.}
#'   \item{text_share: least share of a text column's values that are numbers (\code{text_number}) or dates
#'   (\code{text_date}).}
#'   \item{date_chars: most bytes, without outer spaces, of a text that may be a date, with its time and zone
#'   (\code{text_date}).}
#'   \item{id_min_rows: least rows for \code{id_like}.}
#'   \item{missing_heavy: least share of a column missing.}
#'   \item{missing_together: least Jaccard index of the missing rows of each pair of columns in a group, and least
#'   share missing of each column.}
#'   \item{missing_full: share of the rows with codes or text for missing from which they score highest.}
#'   \item{coded_missing, coded_scale: numbers that may be codes for missing, and those that count only beside values
#'   they do not continue.}
#'   \item{coded_rows, coded_iqr: least rows with the code, and how many IQRs of the other values it is away from them,
#'   when that is more than their range; the negative numbers of \code{coded_missing} need no gap when no other
#'   value is negative.}
#'   \item{coded_gap, coded_single_gap: how far a code is at least from the other values, over the code's size; the second
#'   when there is only one other value.}
#'   \item{coded_run: most whole numbers in a row, from a negative number of \code{coded_missing} up, that are codes too
#'   when no other value is negative.}
#'   \item{coded_price_share: share of the other values ending in 9 at which a positive code is taken for a price.}
#'   \item{missing_text: texts that may mean missing, in lower case; "none" counts only beside another, "-" not
#'   beside "+".}
#'   \item{skewed, skewed_unique: least absolute skewness, and least distinct values.}
#'   \item{heavy_tails: least excess kurtosis.}
#'   \item{outliers: least share of values beyond 3 IQR from the quartiles.}
#'   \item{many_zeros: least share of zeros.}
#'   \item{dominant_level: least share of the most common level.}
#'   \item{rare_share, rare_levels: least share of rows in rare levels (under 1\% each), and least number of rare levels.}
#'   \item{bar_maxcat: most levels \code{plot_bar} draws (its default \code{maxcat}); calls are left out beyond it.}
#'   \item{strong_correlation, near_duplicate: least absolute correlation of a pair of numeric columns for each rule.}
#'   \item{pca_columns: most columns, one per category, that principal components are computed for.}
#'   \item{pca_components, pca_features: components \code{pca_drivers} describes, and features it names for each.}
#'   \item{response_strongest, response_top: least association with the response, and most features listed.}
#'   \item{response_time_trend: least absolute Spearman correlation with a date response.}
#'   \item{likely_target, likely_targets_top: least candidate score of a likely target, and most listed.}
#'   \item{target_balance, target_skew: largest share of the smallest class of a discrete response, and least absolute
#'   skewness of a numeric one.}
#'   \item{leakage, leakage_level_rows: least association with the response of a feature suspected of leaking it, and
#'   least rows per level of the feature for Cramer's V to count without its correction.}
#'   \item{top_predictors, predictors_top: least association of a predictor (also for \code{no_predictors} and
#'   \code{uncertain_predictors}), and most listed.}
#'   \item{reversal_levels, reversal_group_rows, reversal_share: most levels of a category whose groups
#'   \code{reversal} compares, least pairs of values of a group that counts, and least share of the pairs those hold.}
#'   \item{reversal_within, reversal_each, reversal_top: least absolute correlation within groups, pooled and in each
#'   group, and most predictors listed.}
#'   \item{missing_by_target: least difference of the response where a feature is missing.}
#'   \item{scale_spread: least ratio of the largest to the smallest standard deviation of numeric columns.}
#'   \item{correlated_groups, correlated_group_size: least absolute correlation linking two columns of a group, and
#'   least columns in a group.}
#'   \item{trend: least absolute Spearman correlation of a numeric response with the time column.}
#'   \item{level_shift_jump, level_shift_each: least jump of a change of level, in standard deviations within the levels,
#'   and least jump of each of several series.}
#'   \item{level_shift_points, level_shift_share: least times, and least share of the values, on each side of the jump.}
#'   \item{level_shift_second, level_shift_second_size: least times on each side of a second jump, which rules out a change
#'   of level, and its least size as a share of the first.}
#'   \item{level_shift_trained: least training times after a jump to say that the forecast baseline's trend comes from it.}
#'   \item{level_shift_line, level_shift_autocorrelation: most variance left around the two levels, as a share of that left
#'   around a straight line, and the autocorrelation of neighbouring values around them from which it is no jump.}
#'   \item{level_shift_series: least share of the values in series with enough points on both sides of the jump.}
#'   \item{seasonality, seasonality_months, seasonality_weeks: least share of the response's variance between months
#'   (or weekdays), and least months (or weeks) of data.}
#'   \item{seasonality_days, seasonality_hour: least days of sub-daily data, and least share of the response's variance
#'   within a day between hours of the day.}
#'   \item{series_key_levels, series_key_unique: most levels of a column tried as the key of repeated times, and least
#'   share of rows it makes distinct.}
#'   \item{baseline_min_rows, baseline_max_rows, baseline_levels: least rows with a response for the baseline, most
#'   rows it fits (the rest are sampled) and most levels it keeps in a categorical column (the rest are lumped).}
#'   \item{baseline_near_constant, baseline_rare_share, baseline_duplicate_r: least share of the training rows held by
#'   the most common value of a numeric column for the baseline to drop it, least share of the training rows a
#'   level of a categorical column needs to be kept (and, under 2 levels left, the column goes), and least absolute
#'   correlation of two numeric columns for the baseline to drop one.}
#'   \item{baseline_columns: most columns of the baseline's model matrix.}
#'   \item{baseline_shuffles, baseline_shuffle_rows: times the baseline shuffles each column for its importance, and
#'   most held-out rows it does so with; above that it shuffles once.}
#'   \item{baseline_share, baseline_dominant: least share of the baseline's importance for \code{baseline_importance},
#'   and for \code{baseline_dominant}.}
#'   \item{baseline_weak_r2, baseline_weak_auc, baseline_weak_accuracy: largest R-squared and AUC of a weak
#'   baseline, and how far above always guessing the majority class a multiclass accuracy may be.}
#'   \item{forecast_holdout, forecast_min_holdout, forecast_max_series: share of each series' time points held out by
#'   the forecast baseline, least held-out points for a series to be scored, and most series scored (those with the
#'   most rows).}
#'   \item{forecast_train_seasons, forecast_min_train: least full seasons of training data a series needs when a
#'   season is found, and least training points when none is.}
#'   \item{forecast_driver_share, forecast_weak_skill: least share of the forecast model's gain for
#'   \code{forecast_drivers}, and the skill against the last value under which \code{forecast_weak} fires.}
#'   \item{cluster_min_rows, cluster_rows, cluster_k: least complete rows for \code{cluster_tendency}, most rows
#'   clustered (the rest are sampled) and the numbers of clusters tried.}
#'   \item{cluster_strong, cluster_weak: least mean silhouette of strong and of weak cluster structure.}
#'   \item{cluster_references: data sets without clusters whose silhouettes the data's must beat.}
#'   \item{cluster_repeated, cluster_few_values, cluster_log_skewed: least share of the rows with one value, most
#'   distinct values, and least absolute skewness left after \code{log1p}, for a column to form groups by itself
#'   (\code{skewed} for a column not transformed).}
#' }
#' @noRd
.agent_thresholds <- list(
	fdr = 0.05,
	per_rule = 5L,
	call_columns = 10L,
	evidence_values = 10L,
	label_columns = 15L,
	label_chars = 60L,
	label_print_chars = 500L,
	data_expr_chars = 60L,
	name_chars = 60L,
	level_chars = 100L,
	duplicate_share = 0.05,
	text_share = 0.95,
	date_chars = 80L,
	id_min_rows = 20L,
	missing_heavy = 0.2,
	missing_together = 0.9,
	missing_together_share = 0.05,
	missing_full = 0.05,
	coded_missing = c(-9, -99, -999, -9999, -99999, 99, 999, 9999, 99999),
	coded_scale = c(-1, 9),
	coded_rows = 3L,
	coded_iqr = 3,
	coded_price_share = 0.5,
	coded_gap = 0.25,
	coded_single_gap = 0.5,
	coded_run = 3L,
	missing_text = c("", "na", "n/a", "#n/a", "nan", "null", "nil", "missing", "unknown", "?", "-", "--", ".", "none"),
	skewed = 1,
	skewed_unique = 10L,
	heavy_tails = 7,
	outliers = 0.01,
	many_zeros = 0.5,
	dominant_level = 0.9,
	rare_share = 0.05,
	rare_levels = 10L,
	bar_maxcat = 50L,
	strong_correlation = 0.7,
	near_duplicate = 0.98,
	pca_columns = 1000L,
	pca_components = 2L,
	pca_features = 3L,
	response_strongest = 0.3,
	response_top = 5L,
	response_time_trend = 0.3,
	likely_target = 0.4,
	likely_targets_top = 3L,
	target_balance = 0.1,
	target_skew = 1,
	leakage = 0.9,
	leakage_level_rows = 3,
	top_predictors = 0.2,
	predictors_top = 5L,
	reversal_levels = 20L,
	reversal_group_rows = 30L,
	reversal_share = 0.8,
	reversal_within = 0.2,
	reversal_each = 0.1,
	reversal_top = 3L,
	missing_by_target = 0.2,
	scale_spread = 100,
	correlated_groups = 0.8,
	correlated_group_size = 3L,
	trend = 0.3,
	level_shift_jump = 3,
	level_shift_each = 1.5,
	level_shift_points = 10L,
	level_shift_share = 0.1,
	level_shift_second = 3L,
	level_shift_second_size = 0.25,
	level_shift_trained = 3L,
	level_shift_line = 0.7,
	level_shift_autocorrelation = 0.45,
	level_shift_series = 0.8,
	seasonality = 0.1,
	seasonality_months = 24L,
	seasonality_weeks = 4L,
	seasonality_days = 14L,
	seasonality_hour = 0.2,
	series_key_levels = 50L,
	series_key_unique = 0.99,
	baseline_min_rows = 50L,
	baseline_max_rows = 1e5,
	baseline_levels = 10L,
	baseline_near_constant = 0.99,
	baseline_rare_share = 0.01,
	baseline_duplicate_r = 0.95,
	baseline_columns = 500L,
	baseline_shuffles = 10L,
	baseline_shuffle_rows = 1000L,
	baseline_share = 0.05,
	baseline_dominant = 0.8,
	baseline_weak_r2 = 0.05,
	baseline_weak_auc = 0.6,
	baseline_weak_accuracy = 0.02,
	forecast_holdout = 0.2,
	forecast_min_holdout = 10L,
	forecast_max_series = 10L,
	forecast_driver_share = 0.1,
	forecast_weak_skill = 0.1,
	forecast_train_seasons = 2L,
	forecast_min_train = 20L,
	cluster_min_rows = 30L,
	cluster_rows = 2000L,
	cluster_k = 2:6,
	cluster_strong = 0.5,
	cluster_weak = 0.25,
	cluster_references = 19L,
	cluster_repeated = 0.2,
	cluster_few_values = 15L,
	cluster_log_skewed = 0.7
)

#' Date formats \code{text_date} reads
#' @noRd
.agent_date_formats <- c("%Y-%m-%d", "%Y/%m/%d")

#' Count kinds of columns
#' @param meta output of \code{.col_meta}.
#' @return a named integer vector: continuous, discrete, date (dates and date-times) and all_missing.
#' @noRd
.agent_kinds <- function(meta) {
	c(
		continuous = sum(meta$kind == "continuous"),
		discrete = sum(meta$kind == "discrete"),
		date = sum(meta$kind %in% c("date", "datetime")),
		all_missing = sum(meta$kind == "all_missing")
	)
}

#' Describe kinds of columns
#' @param kinds output of \code{.agent_kinds}.
#' @return e.g. "6 continuous, 0 discrete, 0 date, 0 all-missing".
#' @noRd
.format_kinds <- function(kinds) {
	paste0(.count(kinds[["continuous"]]), " continuous, ", .count(kinds[["discrete"]]), " discrete, ",
	       .count(kinds[["date"]]), " date, ", .count(kinds[["all_missing"]]), " all-missing")
}

#' Count duplicated rows
#' @param ctx the report's context.
#' @return the number of rows that repeat an earlier row.
#' @noRd
.agent_duplicates <- function(ctx) {
	ctx$memo("duplicates", function() {
		if (nrow(ctx$dt) == 0L || ncol(ctx$dt) == 0L) return(0L)
		sum(duplicated(ctx$dt))
	})
}

#' Share of a text column's values that a parser reads
#' @param x a character vector.
#' @param reads a function of distinct values, telling which it reads.
#' @return the share of non-missing values read, or \code{NA} when there are none.
#' @noRd
.parsed_share <- function(x, reads) {
	x <- x[!is.na(x)]
	if (!length(x)) return(NA_real_)
	u <- unique(x)
	mean(reads(u)[match(x, u)])
}

#' Check each column's structure
#'
#' The per-column checks behind the overview and structure rules, computed once.
#' @param ctx the report's context.
#' @return a data.table with one row per column: name, kind, n_missing, n_unique, and the flags all_missing,
#' constant, text_number, text_date and id_like, with number_share and date_share for text columns.
#' @noRd
#' @import data.table
.agent_structure <- function(ctx) {
	ctx$memo("structure", function() {
		dt <- ctx$dt
		meta <- ctx$meta
		th <- .agent_thresholds
		is_text <- vapply(dt, is.character, TRUE)
		share <- function(reads) {
			vapply(seq_along(dt), function(j) if (is_text[j]) .parsed_share(dt[[j]], reads) else NA_real_, 0)
		}
		number_share <- share(function(u) !is.na(suppressWarnings(as.numeric(u))))
		## Each format is tried on every value, so a first value that is not a date does not hide the others
		date_share <- share(function(u) {
			## strptime stops for a text of over 1,000 characters (#309). It skips leading spaces, and none count here.
			u <- gsub("^ +| +$", "", u)
			## as.IDate takes "1-1-1" for a date in the year 1
			short <- nchar(u, "bytes") <= th$date_chars & grepl("^[0-9]{4}[-/]", u, useBytes = TRUE)
			short[short] <- Reduce(`|`, lapply(.agent_date_formats, function(f) !is.na(as.IDate(u[short], format = f))))
			short
		})
		above <- function(x) !is.na(x) & x >= th$text_share
		data.table(
			name = meta$name,
			kind = meta$kind,
			n_missing = meta$n_missing,
			n_unique = meta$n_unique,
			all_missing = meta$kind == "all_missing",
			constant = meta$constant %in% TRUE,
			text_number = above(number_share),
			number_share = number_share,
			text_date = above(date_share),
			date_share = date_share,
			## Dates stored as integers (IDate) are time, not identifiers
			id_like = .id_like(dt, meta)
		)
	})
}

## Overview rules

.rule_shape <- function(ctx) {
	intro <- ctx$stats("intro")$tables$intro
	kinds <- .agent_kinds(ctx$meta)
	.finding(
		"overview", "shape", 0.3,
		paste0(.n_of(intro$rows, "row"), " and ", .n_of(intro$columns, "column"), ": ", .format_kinds(kinds), "."),
		list(rows = intro$rows, columns = intro$columns, complete_rows = intro$complete_rows,
		     missing_values = intro$total_missing_values),
		call = .finding_call("plot_intro", ctx)
	)
}

.rule_all_missing <- function(ctx) {
	cols <- .cols(ctx$meta, "all_missing")
	if (!length(cols)) return(.no_findings())
	.finding(
		"overview", "all_missing", 0.9,
		paste0(.n_of(length(cols), "column"), if (length(cols) == 1L) " has" else " have", " no values: ", .name_list(cols), "."),
		list(columns = length(cols), share = length(cols) / ncol(ctx$dt)), cols,
		call = .finding_call("plot_missing", ctx, cols)
	)
}

.rule_constant <- function(ctx) {
	cols <- ctx$meta$name[ctx$meta$constant %in% TRUE]
	if (!length(cols)) return(.no_findings())
	.finding(
		"overview", "constant", 0.7,
		paste0(.n_of(length(cols), "column"), if (length(cols) == 1L) " has" else " have", " a single value: ", .name_list(cols), "."),
		list(columns = length(cols)), cols
	)
}

.rule_duplicate_rows <- function(ctx) {
	k <- .agent_duplicates(ctx)
	if (k < 1L) return(.no_findings())
	share <- k / nrow(ctx$dt)
	.finding(
		"overview", "duplicate_rows", 0.4 + 0.5 * min(1, share / .agent_thresholds$duplicate_share),
		paste0(.n_of(k, "row"), " (", .pct(share), ")", if (k == 1L) " duplicates" else " duplicate", " another row."),
		list(duplicate_rows = k, share = share)
	)
}

## Structure rules: one finding per column

#' Why the structure rules had nothing to check
#' @noRd
.no_structure <- function(ctx) {
	.not_checked(paste0(
		"No text columns to read as numbers or dates, and too few rows to look for identifiers (", .count(nrow(ctx$dt)),
		"; it needs ", .agent_thresholds$id_min_rows, ")."
	))
}

.rule_text_number <- function(ctx) {
	s <- .agent_structure(ctx)
	if (all(is.na(s$number_share))) return(.no_structure(ctx))
	s <- s[s$text_number]
	if (!nrow(s)) return(.no_findings())
	rbindlist(lapply(seq_len(nrow(s)), function(i) {
		.finding(
			"structure", "text_number", 0.6,
			paste0(s$name[i], " is text but ", .pct(s$number_share[i]), " of its values are numbers."),
			list(share = s$number_share[i], values = nrow(ctx$dt) - s$n_missing[i]), s$name[i]
		)
	}))
}

.rule_text_date <- function(ctx) {
	s <- .agent_structure(ctx)
	if (all(is.na(s$date_share))) return(.no_structure(ctx))
	s <- s[s$text_date]
	if (!nrow(s)) return(.no_findings())
	rbindlist(lapply(seq_len(nrow(s)), function(i) {
		.finding(
			"structure", "text_date", 0.6,
			paste0(s$name[i], " is text but holds dates."),
			list(share = s$date_share[i], values = nrow(ctx$dt) - s$n_missing[i]), s$name[i]
		)
	}))
}

.rule_id_like <- function(ctx) {
	s <- .agent_structure(ctx)
	if (nrow(ctx$dt) < .agent_thresholds$id_min_rows) return(.no_structure(ctx))
	s <- s[s$id_like]
	if (!nrow(s)) return(.no_findings())
	rbindlist(lapply(seq_len(nrow(s)), function(i) {
		.finding(
			"structure", "id_like", 0.5,
			paste0(s$name[i], " is unique per row, likely an identifier."),
			list(unique_values = s$n_unique[i], rows = nrow(ctx$dt)), s$name[i]
		)
	}))
}

#' Rules of the agent report
#'
#' Each rule is a list with \code{id}, \code{section} (one of \code{.agent_sections}), \code{fun} (the name of a
#' function of the report's context giving a data.table of findings, see \code{.finding}, with no rows when nothing
#' is found), \code{summary} (a short phrase describing the findings beyond \code{.agent_thresholds$per_rule}, for
#' rules giving one finding per column) and, optionally, \code{summary_one} (the phrase for a single column, where it
#' differs), \code{pairs} (\code{TRUE} for a rule giving one finding per pair of columns), \code{in_order} (\code{TRUE}
#' for a rule whose findings keep their order when their scores are equal, instead of their columns' order), \code{aside}
#' (\code{TRUE} for a rule that says too little about its section for it to count as checked) and \code{many_levels}
#' (\code{TRUE} for a rule that also runs when its section is skipped for too many levels, see
#' \code{.skip_many_levels}) and \code{when} (the name of a function of the context: the
#' rule runs only when it gives \code{TRUE}, such as the goal rules for their goal). A rule that has nothing to compute in
#' the data gives \code{.not_checked} with the reason. Rules run in this order, only for sections the plan keeps. A rule that
#' says what another one says belongs in \code{.agent_repeats}.
#' @noRd
## To add a rule, append an entry here naming its function as a string; the function may live in any R/ file.
## Names are looked up when the report runs (.run_rules), not when this file is sourced, so files that sort after
## this one (such as agent_rules_sections.R) can define them. A test checks every name resolves.
.agent_rules <- list(
	list(id = "shape", section = "overview", fun = ".rule_shape", summary = NA_character_),
	list(id = "all_missing", section = "overview", fun = ".rule_all_missing", summary = NA_character_),
	list(id = "constant", section = "overview", fun = ".rule_constant", summary = NA_character_),
	list(id = "duplicate_rows", section = "overview", fun = ".rule_duplicate_rows", summary = NA_character_),
	list(id = "text_number", section = "structure", fun = ".rule_text_number", summary = "text holding numbers"),
	list(id = "text_date", section = "structure", fun = ".rule_text_date", summary = "text holding dates"),
	list(id = "id_like", section = "structure", fun = ".rule_id_like", summary = "unique per row, likely identifiers",
	     summary_one = "unique per row, likely an identifier"),
	list(id = "missing_heavy", section = "missing", fun = ".rule_missing_heavy", summary = "20% or more missing"),
	list(id = "missing_together", section = "missing", fun = ".rule_missing_together", summary = "in groups missing together"),
	list(id = "coded_missing", section = "missing", fun = ".rule_coded_missing", summary = "with likely codes for missing"),
	list(id = "text_encoding", section = "missing", fun = ".rule_text_encoding", summary = "with text that is not valid UTF-8"),
	list(id = "text_missing", section = "missing", fun = ".rule_text_missing", summary = "with text that may mean missing"),
	list(id = "skewed", section = "distribution", fun = ".rule_skewed", summary = "skewed", in_order = TRUE),
	list(id = "heavy_tails", section = "distribution", fun = ".rule_heavy_tails", summary = "with heavy tails"),
	list(id = "outliers", section = "distribution", fun = ".rule_outliers", summary = "with outliers"),
	list(id = "many_zeros", section = "distribution", fun = ".rule_many_zeros", summary = "mostly zeros"),
	list(id = "infinite_values", section = "distribution", fun = ".rule_infinite_values", summary = "with infinite values", aside = TRUE),
	list(id = "date_range", section = "distribution", fun = ".rule_date_range", summary = "date ranges",
	     summary_one = "a date range"),
	list(id = "date_gaps", section = "distribution", fun = ".rule_date_gaps", summary = "with gaps in time"),
	list(id = "dominant_level", section = "categories", fun = ".rule_dominant_level", summary = "dominated by one level"),
	list(id = "high_cardinality", section = "categories", fun = ".rule_high_cardinality", summary = "with very many levels",
	     many_levels = TRUE),
	list(id = "rare_levels", section = "categories", fun = ".rule_rare_levels", summary = "with many rare levels"),
	list(id = "spelling_variants", section = "categories", fun = ".rule_spelling_variants",
	     summary = "with levels spelled several ways", many_levels = TRUE),
	list(id = "strong_correlation", section = "correlation", fun = ".rule_strong_correlation", summary = "strongly correlated",
	     pairs = TRUE),
	list(id = "near_duplicate", section = "correlation", fun = ".rule_near_duplicate", summary = "near duplicates",
	     pairs = TRUE),
	list(id = "pca_compact", section = "pca", fun = ".rule_pca_compact", summary = NA_character_, when = ".when_components"),
	list(id = "pca_drivers", section = "pca", fun = ".rule_pca_drivers", summary = NA_character_, in_order = TRUE,
	     when = ".when_components"),
	## Under the predict goal, top_predictors and leakage take its place
	list(id = "response_strongest", section = "response", fun = ".rule_response_strongest", summary = "associated with the response",
	     when = ".when_not_predict"),
	## Gives level_shift findings, for a date response
	list(id = "response_level_shift", section = "response", fun = ".rule_response_level_shift",
	     summary = "that jump at one date", summary_one = "that jumps at one date", when = ".when_date_response"),
	list(id = "response_time_trend", section = "response", fun = ".rule_response_time_trend", summary = "trending with the response",
	     when = ".when_date_response"),
	## Goal rules (agent_rules_goals.R), each for its goal
	list(id = "likely_targets", section = "targets", fun = ".rule_likely_targets", summary = NA_character_, when = ".when_targets"),
	list(id = "target_balance", section = "predict", fun = ".rule_target_balance", summary = NA_character_, when = ".when_predict",
	     aside = TRUE),
	list(id = "leakage", section = "predict", fun = ".rule_leakage", summary = "that may leak the response", when = ".when_predict"),
	list(id = "reversal", section = "predict", fun = ".rule_reversal", summary = NA_character_, when = ".when_predict"),
	list(id = "top_predictors", section = "predict", fun = ".rule_top_predictors", summary = NA_character_, when = ".when_predict"),
	list(id = "no_predictors", section = "predict", fun = ".rule_no_predictors", summary = NA_character_, when = ".when_predict"),
	list(id = "uncertain_predictors", section = "predict", fun = ".rule_uncertain_predictors", summary = NA_character_,
	     when = ".when_predict"),
	list(id = "missing_by_target", section = "predict", fun = ".rule_missing_by_target",
	     summary = "missing where the response differs", when = ".when_predict"),
	## The baseline fits a model once; a failure skips the section (.report_baseline)
	list(id = "baseline_fit", section = "baseline", fun = ".rule_baseline_fit", summary = NA_character_, when = ".when_baseline"),
	list(id = "baseline_importance", section = "baseline", fun = ".rule_baseline_importance", summary = NA_character_,
	     when = ".when_baseline"),
	list(id = "baseline_dominant", section = "baseline", fun = ".rule_baseline_dominant", summary = NA_character_,
	     when = ".when_baseline"),
	list(id = "baseline_weak", section = "baseline", fun = ".rule_baseline_weak", summary = NA_character_, when = ".when_baseline"),
	## Under the forecast goal, the same section holds the forecast baseline (agent_baseline_forecast.R)
	list(id = "forecast_baseline", section = "baseline", fun = ".rule_forecast_baseline", summary = NA_character_,
	     when = ".when_forecast_baseline"),
	list(id = "forecast_drivers", section = "baseline", fun = ".rule_forecast_drivers", summary = NA_character_,
	     when = ".when_forecast_baseline"),
	list(id = "forecast_weak", section = "baseline", fun = ".rule_forecast_weak", summary = NA_character_,
	     when = ".when_forecast_baseline"),
	list(id = "scale_spread", section = "cluster", fun = ".rule_scale_spread", summary = NA_character_, when = ".when_cluster"),
	list(id = "correlated_groups", section = "cluster", fun = ".rule_correlated_groups", summary = "in groups of correlated columns",
	     when = ".when_cluster"),
	list(id = "ids_to_drop", section = "cluster", fun = ".rule_ids_to_drop", summary = NA_character_, when = ".when_cluster",
	     aside = TRUE),
	list(id = "pca_structure", section = "cluster", fun = ".rule_pca_structure", summary = NA_character_, when = ".when_cluster"),
	list(id = "cluster_tendency", section = "cluster", fun = ".rule_cluster_tendency", summary = NA_character_,
	     when = ".when_cluster"),
	list(id = "time_column", section = "forecast", fun = ".rule_time_column", summary = "date columns",
	     summary_one = "a date column", when = ".when_forecast"),
	list(id = "irregular_time", section = "forecast", fun = ".rule_irregular_time", summary = NA_character_, when = ".when_forecast"),
	list(id = "series_key", section = "forecast", fun = ".rule_series_key", summary = NA_character_, when = ".when_forecast"),
	list(id = "level_shift", section = "forecast", fun = ".rule_level_shift", summary = NA_character_, when = ".when_forecast_numeric"),
	list(id = "trend", section = "forecast", fun = ".rule_trend", summary = NA_character_, when = ".when_forecast_numeric"),
	list(id = "seasonality", section = "forecast", fun = ".rule_seasonality", summary = NA_character_, when = ".when_forecast_numeric")
)

#' Full numbers of each section
#'
#' A function of the report's context for each section with numbers, giving a data.frame; \code{agent_section}
#' returns it.
#' @noRd
.agent_numbers <- list(
	overview = function(ctx) {
		intro <- as.data.frame(ctx$stats("intro")$tables$intro)
		intro$duplicate_rows <- .agent_duplicates(ctx)
		intro
	},
	structure = function(ctx) as.data.frame(.agent_structure(ctx)),
	missing = function(ctx) .numbers_missing(ctx),
	distribution = function(ctx) .numbers_distribution(ctx),
	categories = function(ctx) .numbers_categories(ctx),
	correlation = function(ctx) .numbers_correlation(ctx),
	pca = function(ctx) .numbers_pca(ctx),
	response = function(ctx) .numbers_response(ctx),
	targets = function(ctx) .numbers_targets(ctx),
	predict = function(ctx) .numbers_predict(ctx),
	baseline = function(ctx) .numbers_baseline(ctx),
	cluster = function(ctx) .numbers_cluster(ctx),
	forecast = function(ctx) .numbers_forecast(ctx)
)
