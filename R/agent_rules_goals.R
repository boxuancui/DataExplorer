## Rules of the goal sections: likely targets (no goal or response given), predict, cluster and forecast. Each runs
## only for its goal: the registry's `when` names one of the .when_* functions below.

## When goal rules run

.when_targets <- function(ctx) isTRUE(ctx$goal_assumed) && is.null(ctx$response)
.when_predict <- function(ctx) identical(ctx$goal, "predict")
.when_not_predict <- function(ctx) !identical(ctx$goal, "predict")
.when_cluster <- function(ctx) identical(ctx$goal, "cluster")
.when_forecast <- function(ctx) identical(ctx$goal, "forecast")
.when_date_response <- function(ctx) {
	!is.null(ctx$response) && ctx$meta$kind[match(ctx$response, ctx$meta$name)] %in% c("date", "datetime")
}
.when_forecast_numeric <- function(ctx) .when_forecast(ctx) && !is.null(.forecast_response(ctx))

#' Why a response cannot be predicted
#' @param meta output of \code{.col_meta}.
#' @param response name of the response, or \code{NULL}.
#' @return "Response <y> has no values." or "Response <y> has no variation.", or \code{NULL} when it has both.
#' @noRd
.response_unusable <- function(meta, response) {
	if (is.null(response)) return(NULL)
	i <- match(response, meta$name)
	if (meta$kind[i] == "all_missing") return(paste0("Response ", response, " has no values."))
	if (meta$constant[i] %in% TRUE) return(paste0("Response ", response, " has no variation."))
	NULL
}

#' Words naming the association measures
#' @noRd
.agent_measure_words <- c(pearson = "correlation", eta = "correlation ratio", cramers_v = "Cramer's V")

#' A time span
#' @param x a number of days.
#' @return e.g. "1 day" or "2.5 days", and for less than a day the largest unit it holds one of: "1 hour", "15 minutes".
#' @noRd
.days <- function(x) {
	unit <- "day"
	if (isTRUE(x > 0 && signif(x, 3) < 1)) {
		size <- c(hour = 24, minute = 1440, second = 86400)
		fits <- signif(x * size, 3) >= 1
		unit <- if (any(fits)) names(size)[fits][1L] else "second"
		x <- x * size[[unit]]
	}
	paste0(.num(x), " ", unit, if (!isTRUE(signif(x, 3) == 1)) "s")
}

## Likely targets

#' Words that name outcomes
#' @noRd
.agent_outcome_words <- c(
	"y", "target", "label", "class", "outcome", "response", "result", "churn", "default", "survived", "status",
	"price", "sales", "revenue", "score", "delay", "fraud"
)

#' Does a column name look like an outcome?
#'
#' A word of the name (see \code{.name_words}) is an outcome word, or starts with one of 4 or more letters
#' ("churned", "prices"), or the name ends in _target, _label or _flag. Short outcome words (y) match whole words
#' only.
#' @param name a column name.
#' @return \code{TRUE} or \code{FALSE}.
#' @noRd
.outcome_name <- function(name) {
	words <- .name_words(name)
	long <- .agent_outcome_words[nchar(.agent_outcome_words) >= 4L]
	any(words %in% .agent_outcome_words) || any(outer(words, long, startsWith)) ||
		grepl("_(target|label|flag)$", tolower(name))
}

#' Words of a column name
#'
#' The name split at underscores, dots, spaces, hyphens, parentheses and lower-to-upper case changes, in lower case.
#' @param name a column name.
#' @return e.g. \code{c("sale", "price")} for "SalePrice".
#' @noRd
.name_words <- function(name) {
	words <- strsplit(gsub("([a-z])([A-Z])", "\\1 \\2", name), "[-_.()[:space:]]+")[[1L]]
	tolower(words[nzchar(words)])
}

#' Score each column as a likely target
#'
#' The sum of the terms that apply, capped at 1: +0.5 when the name looks like an outcome (see
#' \code{.outcome_name}), +0.2 for the last column, +0.2 for a binary column, a discrete one with 3 to 10
#' levels or a numeric one with more than 10 distinct values, and -1 for an identifier, a date, a constant or a
#' column without values.
#' @param ctx the report's context.
#' @return a data.frame with \code{column}, \code{score} and \code{reason} (the terms that applied), one row per
#' column, by score and then column position.
#' @noRd
.target_candidates <- function(ctx) {
	ctx$memo("target_candidates", function() {
		meta <- ctx$meta
		if (!nrow(meta)) return(data.frame(column = character(), score = numeric(), reason = character()))
		s <- .agent_structure(ctx)
		p <- nrow(meta)
		rows <- lapply(seq_len(p), function(j) {
			name <- meta$name[j]
			kind <- meta$kind[j]
			k <- meta$n_unique[j]
			terms <- c()
			if (.outcome_name(name)) {
				terms <- c(terms, "name looks like an outcome" = 0.5)
			}
			if (j == p) terms <- c(terms, "last column" = 0.2)
			if (kind != "all_missing" && k %in% 2L) {
				terms <- c(terms, "binary" = 0.2)
			} else if (kind == "discrete" && k >= 3L && k <= 10L) {
				terms <- c(terms, stats::setNames(0.2, paste0("discrete with ", k, " levels")))
			} else if (kind == "continuous" && k > 10L) {
				terms <- c(terms, "numeric with many values" = 0.2)
			}
			against <- c(
				"likely an identifier" = s$id_like[j], "a date" = kind %in% c("date", "datetime"),
				"a single value" = meta$constant[j] %in% TRUE, "no values" = kind == "all_missing"
			)
			if (any(against)) terms <- c(terms, stats::setNames(-1, paste(names(against)[against], collapse = ", ")))
			list(column = name, score = round(min(1, sum(terms)), 10), reason = paste(names(terms), collapse = "; "))
		})
		t <- data.frame(
			column = vapply(rows, `[[`, "", "column"), score = vapply(rows, `[[`, 0, "score"),
			reason = vapply(rows, `[[`, "", "reason"), stringsAsFactors = FALSE
		)
		t <- t[order(-t$score, seq_len(p)), , drop = FALSE]
		rownames(t) <- NULL
		t
	})
}

.rule_likely_targets <- function(ctx) {
	th <- .agent_thresholds
	t <- .target_candidates(ctx)
	t <- t[t$score >= th$likely_target, , drop = FALSE]
	t <- t[seq_len(min(nrow(t), th$likely_targets_top)), , drop = FALSE]
	.per_row(t, function(i) {
		.finding(
			"targets", "likely_targets", t$score[i],
			paste0(t$column[i], " looks like an outcome (", t$reason[i], ")."),
			list(score = t$score[i]), t$column[i]
		)
	})
}

## Predict

.rule_target_balance <- function(ctx) {
	y <- ctx$response
	meta <- ctx$meta
	i <- match(y, meta$name)
	th <- .agent_thresholds
	if (.assoc_discrete(meta, y)) {
		a <- .assoc_column(ctx$dt[[y]], meta$kind[i], meta$n_unique[i])
		counts <- tabulate(a$value[!a$na], a$levels)
		if (length(counts) < 2L) return(.not_checked(paste0(y, " has a single class.")))
		share <- counts / sum(counts)
		j <- which.min(share)
		if (share[j] >= th$target_balance) return(.no_findings())
		evidence <- list(smallest_share = share[j], classes = length(counts))
		statement <- if (isTRUE(ctx$values)) {
			x <- ctx$dt[[y]]
			level <- unique(x[!a$na])[j]
			level <- if (is.list(level)) paste(format(level[[1L]]), collapse = ",") else as.character(level)
			level <- .short_level(level)
			evidence$smallest_class <- level
			paste0(y, " is imbalanced: its smallest class, '", level, "', holds ", .pct(share[j]), " of rows.")
		} else {
			paste0(y, " is imbalanced: its smallest class holds ", .pct(share[j]), " of rows.")
		}
		return(.finding("predict", "target_balance", 0.8, statement, evidence, y, call = .bar_call(ctx, y)))
	}
	t <- .agent_table(ctx, "shape", "numeric")
	if (is.null(t) || !(y %in% t$feature)) return(.no_findings())
	skew <- t$skewness[match(y, t$feature)]
	if (!is.finite(skew) || abs(skew) < th$target_skew) return(.no_findings())
	.finding(
		"predict", "target_balance", 0.8,
		paste0(y, " is skewed to the ", if (skew > 0) "right" else "left", " (skewness ", .num(skew), ")."),
		list(skewness = skew), y,
		call = .finding_call("plot_histogram", ctx, y)
	)
}

#' Findings naming features by their association with the response
#' @param ctx the report's context.
#' @param t rows of the association table.
#' @param rule the rule's id.
#' @param score a function of the association giving the score.
#' @param describe a function of the feature and the measure's words with its value, giving the statement.
#' @param compared see \code{.association_evidence}.
#' @noRd
.association_findings <- function(ctx, t, rule, score, describe, compared = NULL) {
	words <- .association_words(t)
	.per_row(t, function(i) {
		f <- t$feature[i]
		.finding(
			"predict", rule, score(t$value[i]), describe(f, words[i]), .association_evidence(t, i, compared),
			c(f, ctx$response),
			call = .response_call(ctx, f)
		)
	})
}

#' Which features may leak the response?
#'
#' The correction of Cramer's V keeps a column with more levels than the response has classes under 1 even when it
#' determines the response, so V counts without it too when the column has enough rows per level (see
#' \code{.cramers_v_test}).
#' @param t the association table.
#' @return a logical vector: an association of at least \code{.agent_thresholds$leakage}, beyond chance.
#' @noRd
.leaks <- function(t) {
	pmax(t$value, t$uncorrected, na.rm = TRUE) >= .agent_thresholds$leakage & .beyond_chance(t$p_adjusted)
}

.rule_leakage <- function(ctx) {
	none <- .no_associations(ctx)
	if (!is.null(none)) return(.not_checked(none))
	t <- .response_table(ctx)
	t <- t[.leaks(t)]
	.association_findings(ctx, t, "leakage", function(v) 0.95, function(f, measure) {
		paste0(f, " almost determines ", ctx$response, " (", measure, "): it may only be known after the outcome, so ",
		       "check it before using it as a predictor.")
	})
}

.rule_top_predictors <- function(ctx) {
	none <- .no_associations(ctx)
	if (!is.null(none)) return(.not_checked(none))
	t <- .response_table(ctx)
	th <- .agent_thresholds
	compared <- nrow(t)
	t <- t[t$value >= th$top_predictors & !.leaks(t) & .beyond_chance(t$p_adjusted)]
	t <- t[seq_len(min(nrow(t), th$predictors_top))]
	.association_findings(ctx, t, "top_predictors", function(v) v * 0.8, function(f, measure) {
		paste0(f, " helps predict ", ctx$response, " (", measure, ").")
	}, compared)
}

#' Predictors against the response within the groups of each category
#'
#' Every numeric predictor beyond chance and of at least \code{.agent_thresholds$top_predictors}, with every category of 2
#' to \code{reversal_levels} levels in which at least 2 levels have \code{reversal_group_rows} pairs of values and
#' together hold \code{reversal_share} of them. No identifier has so few levels with so many rows.
#' @param ctx the report's context.
#' @return a data.frame with a row per predictor and category compared, the predictors in the order of the association
#' table and the categories by their pooled correlation, strongest first: \code{feature}, \code{category}, \code{overall}
#' (the correlation), \code{within} (the pooled one within groups), \code{within_min} and \code{within_max} (over the
#' groups), \code{groups} (how many), \code{all_groups} (were none left out?), \code{reversed} (is it a reversal, confirmed
#' on ranks?) and \code{p_adjusted} (of \code{within}, over all the rows; on ranks where they do not confirm it).
#' Reversals that cannot become a finding, beyond the first \code{reversal_top} predictors or the best category of each,
#' are not confirmed and not marked. \code{NULL} without a numeric response of more than 2 values, or nothing to compare.
#' @noRd
.within_groups <- function(ctx) {
	th <- .agent_thresholds
	meta <- ctx$sample_meta
	y <- match(ctx$response, meta$name)
	if (meta$kind[y] != "continuous" || meta$n_unique[y] <= 2L) return(NULL)
	t <- .response_table(ctx)
	if (is.null(t)) return(NULL)
	t <- t[t$measure == "pearson" & t$value >= th$top_predictors & .beyond_chance(t$p_adjusted)]
	categories <- setdiff(which(.assoc_discrete(meta, meta$name) & meta$n_unique %in% 2:th$reversal_levels), y)
	if (!nrow(t) || !length(categories)) return(NULL)
	column <- function(i) .assoc_column(ctx$sample[[meta$name[i]]], meta$kind[i], meta$n_unique[i])
	numbers <- function(i) {
		x <- column(i)
		ifelse(x$na, NA_real_, x$value)
	}
	unit <- function(x) {
		x <- .near_one(x)
		(x - mean(x, na.rm = TRUE)) / stats::sd(x, na.rm = TRUE)
	}
	codes <- lapply(categories, function(i) {
		g <- column(i)
		ifelse(g$na, NA_integer_, g$value)
	})
	response <- numbers(y)
	## A few columns at a time, as each takes 6 columns of the same length
	size <- max(1, 2e6 %/% length(response))
	rows <- lapply(split(seq_len(nrow(t)), (seq_len(nrow(t)) - 1) %/% size), function(at) {
		x <- vapply(match(t$feature[at], meta$name), function(i) unit(numbers(i)), numeric(length(response)))
		found <- .within_correlations(matrix(x, ncol = length(at)), unit(response), codes, th$reversal_group_rows)
		rbindlist(lapply(seq_along(categories), function(j) {
			w <- found[[j]]
			data.frame(
				row = at, category = categories[j], within = w$within, within_min = w$min, within_max = w$max,
				across = w$across, groups = as.integer(w$groups), pairs = w$pairs, n = t$n[at],
				overall = (t$sign * t$value)[at]
			)
		}))
	})
	w <- as.data.frame(rbindlist(rows))
	w <- w[w$groups >= 2L & w$pairs >= th$reversal_share * w$n, , drop = FALSE]
	if (!nrow(w)) return(NULL)
	w <- w[order(w$row, -abs(w$within)), , drop = FALSE]
	w$p_adjusted <- .adjust_p(.p_correlation(w$within, w$pairs - w$groups + 1))
	## Which way the groups go, and the correlation of the one that goes that way least
	way <- -sign(w$overall)
	least <- pmin(way * w$within_min, way * w$within_max)
	## Rows outside the groups must not be what turns the overall correlation around
	looks <- which(least >= th$reversal_each & way * w$across < 0 & abs(w$within) >= th$reversal_within &
		.beyond_chance(w$p_adjusted))
	## Whole-number ranks give the same ranks within groups, faster; they are kept for the predictors being tested
	whole_ranks <- function(x) frank(x, na.last = "keep", ties.method = "dense")
	y_ranks <- if (length(looks)) whole_ranks(response)
	ranked <- list()
	on_ranks <- function(k) {
		f <- as.character(w$row[k])
		if (is.null(ranked[[f]])) {
			x <- whole_ranks(numbers(match(t$feature[w$row[k]], meta$name)))
			pairs <- !is.na(x) & !is.na(y_ranks)
			overall <- stats::cor(frank(x[pairs]), frank(y_ranks[pairs]))
			ranked <<- utils::tail(ranked, th$reversal_top - 1L)
			ranked[[f]] <<- list(x = x, pairs = pairs, overall = overall)
		}
		x <- ranked[[f]]
		## Ranks going another way, overall or in a group, confirm nothing, however sure they are
		if (way[k] * x$overall >= 0) return(1)
		g <- codes[[match(w$category[k], categories)]]
		g[!x$pairs] <- NA
		keep <- g %in% which(tabulate(g) >= th$reversal_group_rows)
		ranks <- .spearman_within(x$x[keep], y_ranks[keep], g[keep])
		if (min(way[k] * ranks$groups) >= th$reversal_each) ranks$p else 1
	}
	w <- .confirm_first(w, looks, on_ranks, th$reversal_top)
	data.frame(
		feature = t$feature[w$row], category = meta$name[w$category],
		w[c("overall", "within", "within_min", "within_max", "groups")],
		all_groups = w$groups == meta$n_unique[w$category], w[c("reversed", "p_adjusted")], stringsAsFactors = FALSE
	)
}

#' Confirm the reversals that can become findings
#'
#' Ranking large data many times is slow, so a predictor's categories are tested from its best on until one is
#' confirmed, and the predictors from the first on until \code{top} are.
#' @param w a data.frame with \code{row}, the predictor, in order, and \code{p_adjusted}.
#' @param looks the rows of \code{w} that look like a reversal, each predictor's best first.
#' @param test a function of a row's number giving its p-value on ranks.
#' @param top most predictors.
#' @return \code{w} with \code{p_adjusted} on ranks where they do not confirm it, and \code{reversed}, the rows
#' confirmed.
#' @noRd
.confirm_first <- function(w, looks, test, top) {
	adjusted <- w$p_adjusted
	tested <- integer()
	p <- numeric()
	repeat {
		w$p_adjusted <- .confirm_p(adjusted, tested, p)
		sure <- tested[.beyond_chance(w$p_adjusted[tested])]
		left <- looks[!(looks %in% tested) & !(w$row[looks] %in% w$row[sure])]
		left <- left[!duplicated(w$row[left])]
		more <- left[seq_len(min(length(left), max(0L, top - length(unique(w$row[sure])))))]
		if (!length(more)) break
		tested <- c(tested, more)
		p <- c(p, vapply(more, test, 0))
	}
	w$reversed <- seq_len(nrow(w)) %in% sure
	w
}

#' Call drawing a feature against the response, coloured by group
#' @param ctx the report's context.
#' @param f the feature.
#' @param g the groups' column.
#' @return a \code{plot_scatterplot} call; without the colours when the data's columns cannot be selected by name (see
#' \code{.finding_call} and \code{.renamed}).
#' @noRd
.grouped_call <- function(ctx, f, g) {
	call <- .response_call(ctx, f)
	if (isFALSE(ctx$select) || .renamed(ctx, g)) return(call)
	name <- .name_expr(.exact_names(ctx$dt, g))
	if (is.na(name)) return(call)
	## Columns of the plot's own data come before the caller's
	if (g %in% c("variable", "value", "PANEL")) name <- paste0(".env$", name)
	name <- if (g %in% names(attr(ctx$dt, "labelled", exact = TRUE))) paste0("unclass(", name, ")") else name
	## As text, so that a 0/1 flag gets two colours rather than a scale, and a list column works
	paste0(sub("\\)$", "", call), ", geom_point_args = with(as.data.frame(", ctx$data_expr, "), ",
	       "list(ggplot2::aes(colour = as.character(", name, ")))))")
}

.rule_reversal <- function(ctx) {
	w <- .within_groups(ctx)
	if (is.null(w)) return(.not_checked("No numeric predictor and category to compare it within."))
	th <- .agent_thresholds
	y <- ctx$response
	w <- w[w$reversed, , drop = FALSE]
	## Each predictor's best category comes first
	w <- w[!duplicated(w$feature), , drop = FALSE]
	w <- w[seq_len(min(nrow(w), th$reversal_top)), , drop = FALSE]
	.per_row(w, function(i) {
		f <- w$feature[i]
		g <- w$category[i]
		words <- if (w$overall[i] < 0) c("lower", "higher") else c("higher", "lower")
		.finding(
			"predict", "reversal", 0.85,
			paste0(f, " goes with ", words[1L], " ", y, " overall (correlation ", .num(w$overall[i]), ") but with ", words[2L],
			       " ", y, " within every group of ", g,
			       if (!w$all_groups[i]) paste0(" with ", th$reversal_group_rows, " or more rows where both are present"),
			       " (", .num(w$within_min[i]), " to ", .num(w$within_max[i]), "): compare within ", g,
			       " before using it, unless ", g, " was computed from both."),
			list(overall = w$overall[i], within = w$within[i], within_min = w$within_min[i], within_max = w$within_max[i],
			     groups = w$groups[i], group_column = g),
			c(f, y, g),
			call = .grouped_call(ctx, f, g)
		)
	})
}

.rule_no_predictors <- function(ctx) {
	none <- .no_associations(ctx)
	if (!is.null(none)) return(.not_checked(none))
	t <- .response_table(ctx)
	y <- ctx$response
	compared <- nrow(t)
	## Sorted by value, so the first is the strongest
	t <- t[.beyond_chance(t$p_adjusted)]
	related <- nrow(t)
	if (related && (t$value[1L] >= .agent_thresholds$top_predictors || any(.leaks(t)))) return(.no_findings())
	with_y <- paste0("compared with ", y)
	statement <- if (!related) {
		if (compared == 1L) {
			paste0("The 1 column ", with_y, " is not related to it beyond what chance would give.")
		} else {
			paste0("None of the ", .count(compared), " columns ", with_y, " is related to it beyond what chance would give; ",
			       "each was tested on its own.")
		}
	} else {
		closest <- .association_words(t[1L])
		if (compared == 1L) {
			paste0("The 1 column ", with_y, " is related to it beyond chance, but weakly (", closest, ").")
		} else if (related == 1L) {
			paste0("Of the ", .count(compared), " columns ", with_y, ", 1 is related to it beyond chance, but weakly (",
			       t$feature[1L], ", ", closest, ").")
		} else {
			paste0("Of the ", .count(compared), " columns ", with_y, ", ", .count(related), " are related to it beyond chance, ",
			       "but all weakly (the strongest is ", t$feature[1L], ", ", closest, ").")
		}
	}
	## With several columns compared, the statement names the strongest
	named <- if (related && compared > 1L) t$feature[1L]
	.finding("predict", "no_predictors", 0.7, statement, list(compared = compared, related = related), c(y, named))
}

.rule_uncertain_predictors <- function(ctx) {
	none <- .no_associations(ctx)
	if (!is.null(none)) return(.not_checked(none))
	t <- .response_table(ctx)
	y <- ctx$response
	compared <- nrow(t)
	t <- t[t$value >= .agent_thresholds$top_predictors & !.beyond_chance(t$p_adjusted)]
	if (!nrow(t)) return(.no_findings())
	chance <- paste0(" related to ", y, " but could be chance with this many rows and columns")
	statement <- if (nrow(t) == 1L) {
		paste0(t$feature, " looks", chance, " (", .association_words(t), ").")
	} else {
		paste0(.count(nrow(t)), " columns look", chance, ": ", .name_list(t$feature), ".")
	}
	.finding("predict", "uncertain_predictors", 0.3, statement, list(columns = nrow(t), compared = compared), c(t$feature, y))
}

#' Missingness against the response
#' @param ctx the report's context.
#' @return the \code{by_target} table of \code{.stats_missing_pattern} with \code{p_adjusted} (see \code{.missing_p}),
#' or \code{NULL}.
#' @noRd
.missing_by_response <- function(ctx) {
	if (is.null(ctx$response)) return(NULL)
	ctx$memo("missing_by_response", function() {
		t <- .agent_table(ctx, "missing_pattern", "by_target")
		if (is.null(t)) return(NULL)
		t <- copy(t)
		least <- .agent_thresholds$missing_by_target
		set(t, j = "p_adjusted", value = .missing_p(ctx$sample, ctx$sample_meta, ctx$response, t, least))
		t
	})
}

.rule_missing_by_target <- function(ctx) {
	t <- .missing_by_response(ctx)
	if (!any(!is.na(t$difference))) return(.not_checked("No column has missing values to compare the response by."))
	t <- t[!is.na(t$difference) & t$difference >= .agent_thresholds$missing_by_target & .beyond_chance(t$p_adjusted)]
	y <- ctx$response
	discrete <- .assoc_discrete(ctx$meta, y)
	.per_row(t, function(i) {
		f <- t$feature[i]
		statement <- if (discrete) {
			paste0(y, " differs where ", f, " is missing: its classes are mixed differently there (total variation ",
			       "distance ", .num(t$difference[i]), ").")
		} else {
			paste0(y, " differs where ", f, " is missing: its mean is ", .num(t$target_when_missing[i]), " there and ",
			       .num(t$target_when_present[i]), " elsewhere (", .num(t$difference[i]), " standard deviations apart).")
		}
		.finding(
			"predict", "missing_by_target", 0.6, statement,
			list(pct_missing = t$pct_missing[i], when_missing = t$target_when_missing[i],
			     when_present = t$target_when_present[i], difference = t$difference[i]),
			c(f, y)
		)
	})
}

## Cluster

#' Numeric columns with spread, for clustering
#' @param ctx the report's context.
#' @return the shape table's rows for numeric columns other than the response with a standard deviation above 0,
#' or \code{NULL}.
#' @noRd
.cluster_spread <- function(ctx) {
	t <- .agent_table(ctx, "shape", "numeric")
	if (is.null(t)) return(NULL)
	t[!(t$feature %in% ctx$response) & is.finite(t$sd) & t$sd > 0]
}

.rule_scale_spread <- function(ctx) {
	t <- .cluster_spread(ctx)
	if (NROW(t) < 2L) return(.not_checked("Fewer than two numeric columns with values that vary."))
	hi <- which.max(t$sd)
	lo <- which.min(t$sd)
	ratio <- t$sd[hi] / t$sd[lo]
	if (ratio < .agent_thresholds$scale_spread) return(.no_findings())
	cols <- c(t$feature[hi], t$feature[lo])
	.finding(
		"cluster", "scale_spread", 0.7,
		paste0(cols[1L], " has ", .num(ratio), " times the standard deviation of ", cols[2L], "; scale the columns ",
		       "before clustering, or the widest will dominate the distances."),
		list(ratio = ratio, sd_largest = t$sd[hi], sd_smallest = t$sd[lo]), cols
	)
}

#' Groups of correlated columns
#'
#' Connected components of the graph linking numeric columns (the response aside) whose absolute correlation is at least
#' \code{.agent_thresholds$correlated_groups} and beyond chance, with at least \code{correlated_group_size} columns.
#' @param ctx the report's context.
#' @return a list of groups, each a list with \code{columns} (in column order), \code{links} (the number of pairs
#' linked) and \code{weakest} (the smallest absolute correlation of those pairs), by first column.
#' @noRd
.correlated_groups <- function(ctx) {
	ctx$memo("correlated_groups", function() {
		p <- .correlation_pairs(ctx)
		if (is.null(p)) return(list())
		th <- .agent_thresholds
		p <- p[abs(p$r) >= th$correlated_groups & .beyond_chance(p$p_adjusted), , drop = FALSE]
		p <- p[!(p$feature_1 %in% ctx$response) & !(p$feature_2 %in% ctx$response), , drop = FALSE]
		if (!nrow(p)) return(list())
		cols <- unique(c(p$feature_1, p$feature_2))
		cols <- cols[order(match(cols, names(ctx$dt)))]
		group <- stats::setNames(seq_along(cols), cols)
		for (i in seq_len(nrow(p))) {
			a <- group[[p$feature_1[i]]]
			b <- group[[p$feature_2[i]]]
			if (a != b) group[group == max(a, b)] <- min(a, b)
		}
		groups <- lapply(unique(group), function(g) {
			members <- cols[group == g]
			links <- p$feature_1 %in% members
			list(columns = members, links = sum(links), weakest = min(abs(p$r[links])))
		})
		groups[vapply(groups, function(g) length(g$columns) >= th$correlated_group_size, TRUE)]
	})
}

.rule_correlated_groups <- function(ctx) {
	if (!any(!is.na(.correlation_pairs(ctx)$p_adjusted))) return(.not_checked(.no_pairs(ctx)))
	groups <- .correlated_groups(ctx)
	if (!length(groups)) return(.no_findings())
	rbindlist(lapply(groups, function(g) {
		.finding(
			"cluster", "correlated_groups", 0.6,
			paste0(.name_list(g$columns), " form a group of correlated columns (each linked to another by |r| of ",
			       .agent_thresholds$correlated_groups, " or more); they count several times in the distances, so keep one ",
			       "or combine them."),
			list(columns = length(g$columns), links = g$links, weakest_r = g$weakest), g$columns,
			call = .finding_call("plot_correlation", ctx, g$columns,
			                     list(type = "continuous", cor_args = list(use = "pairwise.complete.obs")))
		)
	}))
}

.rule_ids_to_drop <- function(ctx) {
	s <- .agent_structure(ctx)
	ids <- s$name[s$id_like & !(s$name %in% ctx$response)]
	if (!length(ids)) return(.no_findings())
	statement <- if (length(ids) == 1L) {
		paste0(ids, " looks like an identifier (unique per row); leave it out of the clustering.")
	} else {
		paste0(.name_list(ids), " look like identifiers (unique per row); leave them out of the clustering.")
	}
	.finding("cluster", "ids_to_drop", 0.7, statement, list(columns = length(ids)), ids)
}

.rule_pca_structure <- function(ctx) {
	## The principal components of the pca section, read without marking it skipped (the plan decides that)
	s <- ctx$stats("prcomp")
	if (is.character(s)) return(.not_checked("The data has no principal components."))
	v <- s$tables$variance
	k <- .pca_kept(v)
	tail <- if (k < nrow(v)) {
		paste0("; clustering on ", if (k == 1L) "it" else "them", " uses ", .n_of(k, "dimension"), " instead of ", nrow(v),
		       " and leaves out the other ", .pct(1 - v$cum_pct[k]), " of the variance.")
	} else {
		"; the components do not reduce the dimensions to cluster in."
	}
	.finding(
		"cluster", "pca_structure", 0.5,
		paste0(k, " of ", nrow(v), " components explain ", .pct(v$cum_pct[k]),
		       " of the variance", tail),
		list(components = k, total = nrow(v), variance_share = v$cum_pct[k]),
		call = .prcomp_call(ctx)
	)
}

## Forecast

#' The numeric response, for trend and seasonality
#' @param ctx the report's context.
#' @return the response's name when it is numeric, else \code{NULL}.
#' @noRd
.forecast_response <- function(ctx) {
	y <- ctx$response
	if (is.null(y) || ctx$meta$kind[match(y, ctx$meta$name)] != "continuous") NULL else y
}

#' Date columns to forecast with
#' @param ctx the report's context.
#' @return the \code{.stats_time} table without the response, or \code{NULL} when there is no other date column.
#' The first row is the time column.
#' @noRd
.time_columns <- function(ctx) {
	t <- .agent_table(ctx, "time", "dates")
	if (is.null(t)) return(NULL)
	t <- t[!(t$feature %in% ctx$response) & !is.na(t$span_days)]
	if (nrow(t)) t else NULL
}

#' Steps of a date column
#'
#' Calendar months (28 to 31 days), quarters (89 to 92) and years (365 or 366) count as constant steps. Steps are
#' measured in absolute time, so a date-time on a wall clock that changes for daylight saving time moves by an hour:
#' steps of a day or more may differ from the usual step by an hour, and the calendar windows are an hour wider.
#' @param ctx the report's context.
#' @param col a date or date-time column.
#' @return a list with \code{min} and \code{max} step in days, and \code{constant}.
#' @noRd
.time_steps <- function(ctx, col) {
	ctx$memo(paste0("time_steps:", col), function() {
		x <- ctx$dt[[col]]
		days <- sort(unique(as.numeric(x[is.finite(as.numeric(x))]))) / (if (inherits(x, "POSIXt")) 86400 else 1)
		steps <- diff(days)
		if (!length(steps)) return(list(min = NA_real_, max = NA_real_, constant = TRUE))
		step <- stats::median(steps)
		hour <- 1 / 24 + 1e-8
		tolerance <- if (step >= 1) hour else 1e-8 * max(1, step)
		within <- function(lo, hi) all(steps >= lo - hour & steps <= hi + hour)
		constant <- all(abs(steps - step) <= tolerance) || within(28, 31) || within(89, 92) || within(365, 366)
		list(min = min(steps), max = max(steps), constant = constant)
	})
}

.rule_time_column <- function(ctx) {
	t <- .time_columns(ctx)
	if (is.null(t)) {
		ctx$skip("forecast", "No date or date-time column to forecast with.")
		return(.no_findings())
	}
	.per_row(t, function(i) {
		col <- t$feature[i]
		evidence <- list(span_days = t$span_days[i], step_days = t$step_days[i], unique_values = t$n_unique[i])
		span <- if (isTRUE(ctx$values)) {
			evidence$min <- t$min[i]
			evidence$max <- t$max[i]
			paste0("it runs from ", t$min[i], " to ", t$max[i], " (", .days(t$span_days[i]), ")")
		} else {
			paste0("it spans ", .days(t$span_days[i]))
		}
		step <- if (is.na(t$step_days[i])) "" else paste0(", with a usual step of ", .days(t$step_days[i]))
		.finding(
			"forecast", "time_column", 0.8,
			paste0(col, if (i == 1L) " is the time column: " else " is another date column: ", span, step, "."),
			evidence, col,
			call = .finding_call("plot_histogram", ctx, col)
		)
	})
}

.rule_irregular_time <- function(ctx) {
	t <- .time_columns(ctx)
	if (is.null(t)) return(.no_findings())
	t <- t[1L]
	col <- t$feature
	steps <- .time_steps(ctx, col)
	if (t$n_gaps == 0L && steps$constant) return(.no_findings())
	what <- if (t$n_gaps > 0L) {
		paste0(.count(t$n_gaps), if (t$n_gaps == 1L) " gap" else " gaps", " longer than twice its usual step of ",
		       .days(t$step_days), ", the longest ", .days(t$longest_gap_days))
	} else {
		paste0("its steps vary from ", .days(steps$min), " to ", .days(steps$max))
	}
	.finding(
		"forecast", "irregular_time", 0.7,
		paste0(col, " is not evenly spaced: ", what, "; models expecting regular steps need it filled or aggregated."),
		list(gaps = t$n_gaps, longest_gap_days = t$longest_gap_days, step_days = t$step_days, min_step_days = steps$min,
		     max_step_days = steps$max),
		col,
		call = .finding_call("plot_histogram", ctx, col)
	)
}

#' Trend and seasons of the response over the time column
#'
#' Both answer one question, whether the response follows time, so their p-values are adjusted as one family.
#' When the response jumps (see \code{.forecast_shift}), the seasons are those around its two levels, adjusted alone: a jump
#' hides a season, and the finding about it names the seasons it leaves out.
#' @param ctx the report's context.
#' @return a list with \code{trend} (see \code{.time_trend}) and \code{seasons} (see \code{.time_seasons}), each with
#' \code{p_adjusted} too; each \code{NULL} without a numeric response or a time column.
#' @noRd
.time_patterns <- function(ctx) {
	ctx$memo("time_patterns", function() {
		trend <- .time_trend(ctx)
		seasons <- .time_seasons(ctx)
		if (is.null(trend)) return(list())
		p <- .adjust_p(c(trend$p, seasons$p))
		trend$p_adjusted <- p[1L]
		seasons$p_adjusted <- p[-1L]
		shift <- .forecast_shift(ctx)
		if (!is.null(shift)) seasons <- shift$seasons
		list(trend = trend, seasons = seasons)
	})
}
.forecast_trend <- function(ctx) .time_patterns(ctx)$trend
.forecast_seasons <- function(ctx) .time_patterns(ctx)$seasons

#' Trend of the response over the time column
#' @param ctx the report's context.
#' @return a list with \code{rho} (Spearman), \code{n} and \code{p}, its p-value, or \code{NULL} without a numeric
#' response or a time column.
#' @noRd
.time_trend <- function(ctx) {
	y <- .forecast_response(ctx)
	t <- .time_columns(ctx)
	if (is.null(y) || is.null(t)) return(NULL)
	## A correlation: from the sample
	yv <- as.numeric(ctx$sample[[y]])
	tv <- as.numeric(ctx$sample[[t$feature[1L]]])
	ok <- is.finite(yv) & is.finite(tv)
	rho <- if (sum(ok) >= 3L) suppressWarnings(stats::cor(yv[ok], tv[ok], method = "spearman")) else NA_real_
	list(rho = rho, n = sum(ok), p = .p_spearman(yv[ok], tv[ok]))
}

#' The response's change of level
#'
#' The series are those of the series key. Rows without a key are left out.
#' @param ctx the report's context.
#' @return the \code{.level_shift} of the response over the time column when it is one (see \code{.is_level_shift}), else
#' \code{NULL}.
#' @noRd
.forecast_shift <- function(ctx) {
	ctx$memo("level_shift", function() {
		y <- .forecast_response(ctx)
		t <- .time_columns(ctx)
		if (is.null(y) || is.null(t)) return(NULL)
		## From the sample, as the trend
		x <- ctx$sample[[t$feature[1L]]]
		yv <- as.numeric(ctx$sample[[y]])
		ok <- is.finite(as.numeric(x)) & is.finite(yv)
		key <- .series_key(ctx)$key
		series <- if (length(key)) {
			ok <- ok & stats::complete.cases(ctx$sample[, key, with = FALSE])
			frankv(ctx$sample[ok, key, with = FALSE], ties.method = "dense")
		} else {
			rep(1L, sum(ok))
		}
		s <- .level_shift(x[ok], yv[ok], series, .months_of_data(ctx), t$span_days[1L], t$step_days[1L])
		if (.is_level_shift(s)) s else NULL
	})
}

#' The date and the levels of a jump
#' @param s output of \code{.level_shift}.
#' @return a list with \code{date} (text), \code{before} and \code{after}. Levels far from 0 for the size of the jump,
#' which 3 digits would not tell apart, get the \code{digits} they need as an attribute.
#' @noRd
.shift_values <- function(s) {
	digits <- min(15, 2 + ceiling(log10(max(abs(c(s$before, s$after))) / abs(s$after - s$before))))
	level <- function(x) if (digits > 3) structure(x, digits = digits) else x
	list(date = .format_time(s$time), before = level(s$before), after = level(s$after))
}

#' The jumps' columns of a section's table
#' @param ctx the report's context.
#' @param shifts a list with an element for each row: output of \code{.level_shift}, or \code{NULL} without a jump.
#' @return a data.frame, without the date and the levels when the report shows no values.
#' @noRd
.shift_numbers <- function(ctx, shifts) {
	column <- function(part, none) {
		vapply(shifts, function(s) if (is.null(s)) none else if (part == "time") .format_time(s$time) else s[[part]], none)
	}
	out <- data.frame(jump_sd = column("jump_sd", NA_real_), jump_share_before = column("share_before", NA_real_))
	if (!isTRUE(ctx$values)) return(out)
	cbind(out, data.frame(
		jump_date = column("time", NA_character_), jump_before = column("before", NA_real_),
		jump_after = column("after", NA_real_), stringsAsFactors = FALSE
	))
}

#' Join words
#' @return e.g. "a", "a and b" or "a, b and c".
#' @noRd
.join_words <- function(x, last = " and ") {
	n <- length(x)
	if (n < 2L) x else paste0(paste(x[-n], collapse = ", "), last, x[n])
}

#' A change of level as a finding
#'
#' @param ctx the report's context.
#' @param s output of \code{.level_shift}.
#' @param section the finding's section.
#' @param y,col the column that jumps and the time column.
#' @noRd
.shift_finding <- function(ctx, s, section, y, col) {
	several <- s$series_total > 1L
	others <- s$series_total - s$series
	where <- if (others > 0L) {
		paste0(" in ", s$series, " of ", s$series_total, " series (the other", if (others == 1L) " has" else "s have",
		       " too few points on one side)")
	} else if (several) {
		paste0(" in ", if (s$series == 2L) "both" else paste("all", s$series), " series")
	}
	evidence <- list(jump_sd = s$jump_sd, share_before = s$share_before)
	if (several) evidence$series <- s$series
	average <- s$series > 1L
	what <- if (isTRUE(ctx$values)) {
		v <- .shift_values(s)
		evidence <- c(evidence, v)
		level <- function(x) paste("about", .num(x, attr(x, "digits")))
		levels <- paste0(" from ", level(v$before), " to ", level(v$after))
		if (several) {
			paste0(where, " around ", v$date, ",", if (average) " on average", levels)
		} else {
			paste0(levels, " around ", v$date)
		}
	} else if (is.finite(s$jump_sd)) {
		paste0(" once", where, ", by ", .num(abs(s$jump_sd)), " standard deviations", if (average) " on average")
	} else {
		paste0(" once", where, ", from one constant value to another")
	}
	seasons <- paste("a", c(month = "yearly", weekday = "weekly", hour = "daily")[s$periods])
	apart <- if (length(s$periods)) paste0(" apart from ", .join_words(seasons), " season")
	.finding(
		section, "level_shift", 0.75,
		paste0(y, " jumps", what, ", and is flat on both sides", apart, ": treat it as a change of level, not a trend."),
		evidence, c(y, col), call = .finding_call("plot_scatterplot", ctx, c(y, col), list(by = col))
	)
}

.rule_level_shift <- function(ctx) {
	s <- .forecast_shift(ctx)
	if (is.null(s)) return(.no_findings())
	.shift_finding(ctx, s, "forecast", ctx$response, .time_columns(ctx)$feature[1L])
}

.rule_trend <- function(ctx) {
	tr <- .forecast_trend(ctx)
	if (is.null(tr) || !.beyond_chance(tr$p_adjusted) || abs(tr$rho) < .agent_thresholds$trend) return(.no_findings())
	## A jump trends too, but it is not a trend
	if (!is.null(.forecast_shift(ctx))) return(.no_findings())
	y <- ctx$response
	col <- .time_columns(ctx)$feature[1L]
	.finding(
		"forecast", "trend", 0.6,
		paste0(y, " trends ", if (tr$rho > 0) "upward" else "downward", " over ", col, " (Spearman rho ", .num(tr$rho), ")",
		       .trend_caveat(.report_forecast_baseline(ctx), tr$rho), "."),
		list(rho = tr$rho, n = tr$n), c(y, col),
		call = .finding_call("plot_scatterplot", ctx, c(y, col), list(by = col))
	)
}

#' Seasonality of the response
#'
#' The share of the response's variance between months of the year (with at least 24 months of data), between
#' days of the week (with at least 4 weeks of data, and steps under a week) and, for a date-time time column with
#' steps under a day and at least 14 days of data, the share of its variance within a day (around each calendar
#' day's mean, in the column's time zone) between hours of the day.
#' @param ctx the report's context.
#' @return a data.frame with \code{period} ("month", "weekday" or "hour"), \code{share} (corrected for the number of
#' months, weekdays or hours, see \code{.eta}), \code{units} (months, weeks or days spanned) and \code{p} (the p-value
#' of the one-way F test, on the means of the calendar months or days for months and weekdays), one row per period with
#' enough data; \code{NULL} without a numeric response or a time column.
#' @noRd
.time_seasons <- function(ctx) {
	y <- .forecast_response(ctx)
	t <- .time_columns(ctx)
	if (is.null(y) || is.null(t)) return(NULL)
	x <- ctx$sample[[t$feature[1L]]]
	yv <- as.numeric(ctx$sample[[y]])
	ok <- is.finite(as.numeric(x)) & is.finite(yv)
	.detect_seasons(x[ok], yv[ok], .months_of_data(ctx), t$span_days[1L], t$step_days[1L])
}

#' Months of data with a response
#'
#' Counted in all of the data, where the shares of variance read the sample.
#' @param ctx the report's context, with a numeric response and a time column.
#' @return the number, or \code{NA} when the report reads all the rows and \code{.detect_seasons} can count them.
#' @noRd
.months_of_data <- function(ctx) {
	if (nrow(ctx$sample) == nrow(ctx$dt)) return(NA_integer_)
	x <- ctx$dt[[.time_columns(ctx)$feature[1L]]]
	x <- x[is.finite(as.numeric(x)) & is.finite(as.numeric(ctx$dt[[ctx$response]]))]
	length(unique(.month_of(as.POSIXlt(unique(x)))))
}

#' The month of a date-time, counted from year 0
#' @noRd
.month_of <- function(lt) lt$year * 12L + lt$mon

#' Seasons in a response
#'
#' The computation behind \code{.time_seasons}, for any rows (the forecast baseline reads training rows).
#' @param x the times, without missing values.
#' @param yv the response at those times.
#' @param months months of data, or \code{NA} to count them in \code{x}.
#' @param span_days,step_days the span and usual step of the times, in days.
#' @param absorbed degrees of freedom already taken out of \code{yv}, such as the series' means.
#' @return as \code{.time_seasons}.
#' @noRd
.detect_seasons <- function(x, yv, months, span_days, step_days, absorbed = 0) {
	th <- .agent_thresholds
	lt <- as.POSIXlt(x)
	day <- lt$year * 1000L + lt$yday
	if (is.na(months)) months <- length(unique(.month_of(lt)))
	weeks <- span_days / 7
	season <- function(period, share, units, p) {
		data.frame(period = period, share = share, units = units, p = p, stringsAsFactors = FALSE)
	}
	## Months are tested on the means of the calendar months, and weekdays on those of the days: the values within one
	## move together, so counting each of them would make a season of any slow drift
	between <- function(period, units, g, unit) {
		first <- !duplicated(unit)
		season(period, .eta(yv, g, absorbed)^2, units, .eta_test(stats::ave(yv, unit)[first], g[first])$p)
	}
	out <- season(character(), numeric(), numeric(), numeric())
	if (length(yv) < 2L) return(out)
	if (months >= th$seasonality_months) out <- rbind(out, between("month", months, lt$mon + 1L, .month_of(lt)))
	if (weeks >= th$seasonality_weeks && isTRUE(step_days < 7)) {
		out <- rbind(out, between("weekday", weeks, lt$wday + 1L, day))
	}
	if (inherits(x, "POSIXt") && isTRUE(step_days < 1) && span_days >= th$seasonality_days) {
		## Within each calendar day, so the days' own levels (weather, trend) do not count as a daily cycle
		test <- .eta_test(yv - stats::ave(yv, day), lt$hour, length(unique(day)) - 1)
		out <- rbind(out, season("hour", test$value^2, span_days, test$p))
	}
	out
}

#' Seasons strong enough to report
#'
#' Shared by the seasonality finding and the forecast baseline.
#' @param s the seasons of \code{.detect_seasons}, with \code{p_adjusted}.
#' @return those with a share of at least \code{.agent_thresholds$seasonality} (\code{seasonality_hour} for hours) and
#' beyond chance.
#' @noRd
.clear_seasons <- function(s) {
	th <- .agent_thresholds
	least <- ifelse(s$period == "hour", th$seasonality_hour, th$seasonality)
	s[!is.na(s$share) & s$share >= least & .beyond_chance(s$p_adjusted), , drop = FALSE]
}

.rule_seasonality <- function(ctx) {
	s <- .forecast_seasons(ctx)
	if (is.null(s)) return(.no_findings())
	s <- .clear_seasons(s)
	y <- ctx$response
	col <- .time_columns(ctx)$feature[1L]
	around <- if (is.null(.forecast_shift(ctx))) "" else " around the levels before and after the jump"
	.per_row(s, function(i) {
		period <- s$period[i]
		statement <- switch(period,
			hour = paste0(y, " follows the hour of the day: the hour explains ", .pct(s$share[i]),
			              " of its variance within a day."),
			paste0(y, " varies with the ", if (period == "month") "month of the year" else "day of the week", ": ",
			       .pct(s$share[i]), " of its variance", around, " lies between ",
			       if (period == "month") "months" else "weekdays", ".")
		)
		unit <- switch(period, month = "months", weekday = "weeks", hour = "days")
		.finding(
			"forecast", "seasonality", 0.5, statement,
			c(list(period = period, share = s$share[i]), stats::setNames(list(s$units[i]), unit)),
			c(y, col),
			call = if (period == "hour") .hour_call(ctx, y, col) else NA_character_
		)
	})
}

#' A call drawing the response by hour of the day
#'
#' No DataExplorer function draws a column by its hour, so the call adds an hour column, named "hour of day", to
#' the response and the time column, and draws a boxplot of the response by it.
#' @param ctx the report's context.
#' @param y the response.
#' @param col the time column.
#' @return the call, or \code{NA} when calls cannot select columns (see \code{.finding_call}).
#' @noRd
.hour_call <- function(ctx, y, col) {
	if (isFALSE(ctx$select)) return(NA_character_)
	hour <- "hour of day"
	renamed <- .renamed(ctx, c(y, col))
	paste0(
		"DataExplorer::plot_boxplot(local({x <- ", .select_expr(ctx, c(y, col)), "; ",
		"x[[", deparse1(hour), "]] <- factor(as.POSIXlt(x[[", if (renamed) "2" else .code_text(.exact_names(ctx$dt, col)), "]])$hour); ",
		"x[", if (renamed) "c(1, 3)" else .code_text(c(.exact_names(ctx$dt, y), hour)), "]}), ",
		"by = ", deparse1(hour), ")"
	)
}

#' Repeated times and the column that tells them apart
#'
#' When the time column repeats, columns with 2 to \code{.agent_thresholds$series_key_levels} distinct values (not
#' the response) are tried as a key: discrete columns, then numeric columns holding only whole numbers (such as a
#' station number). One column first, then pairs of the first 10. A key qualifies when at least
#' \code{.agent_thresholds$series_key_unique} of the rows with a time are distinct in time and key; the one making
#' the fewest series wins (the first such: discrete columns first, then in column order). Series are counted on the
#' rows with a key. Counts read all the data.
#' @param ctx the report's context.
#' @return \code{NULL} when the times do not repeat (or there is no time column), else a list with \code{column},
#' \code{rows}, \code{distinct} (distinct times), \code{tried} (columns tried), \code{key} (\code{character()}
#' when none qualifies), \code{series}, \code{rows_without_key} and \code{unique_share}.
#' @noRd
#' @import data.table
.series_key <- function(ctx) {
	ctx$memo("series_key", function() {
		t <- .time_columns(ctx)
		if (is.null(t)) return(NULL)
		th <- .agent_thresholds
		col <- t$feature[1L]
		dt <- ctx$dt
		ok <- is.finite(as.numeric(dt[[col]]))
		rows <- sum(ok)
		distinct <- uniqueN(dt[[col]][ok])
		if (distinct >= rows) return(NULL)
		meta <- ctx$meta
		levels_ok <- meta$n_unique >= 2L & meta$n_unique <= th$series_key_levels & !(meta$name %in% c(col, ctx$response))
		discrete <- meta$name[levels_ok & meta$kind == "discrete"]
		discrete <- discrete[!vapply(discrete, function(k) is.list(dt[[k]]), TRUE)]
		whole <- meta$name[levels_ok & meta$kind == "continuous"]
		whole <- whole[vapply(whole, function(k) {
			x <- as.numeric(dt[[k]])
			x <- x[!is.na(x)]
			length(x) > 0L && all(x == round(x))
		}, TRUE)]
		candidates <- c(discrete, whole)
		sub <- dt[ok]
		try_keys <- function(keys) {
			share <- uniqueN(sub, by = c(col, keys)) / rows
			keyed <- stats::complete.cases(sub[, keys, with = FALSE])
			list(key = keys, share = share, series = uniqueN(sub[keyed], by = keys), rows_without_key = sum(!keyed))
		}
		pick <- function(tried) {
			tried <- Filter(function(k) k$share >= th$series_key_unique, tried)
			if (!length(tried)) return(NULL)
			tried[[which.min(vapply(tried, function(k) k$series, 0L))]]
		}
		best <- pick(lapply(candidates, try_keys))
		if (is.null(best) && length(candidates) >= 2L) {
			pairs <- utils::combn(utils::head(candidates, 10L), 2L, simplify = FALSE)
			best <- pick(lapply(pairs, try_keys))
		}
		if (is.null(best)) {
			best <- list(key = character(), share = distinct / rows, series = NA_integer_, rows_without_key = NA_integer_)
		}
		list(column = col, rows = rows, distinct = distinct, tried = length(candidates), key = best$key,
		     series = best$series, rows_without_key = best$rows_without_key, unique_share = best$share,
		     whole = intersect(best$key, whole))
	})
}

.rule_series_key <- function(ctx) {
	k <- .series_key(ctx)
	if (is.null(k)) return(.no_findings())
	th <- .agent_thresholds
	repeats <- paste0(k$column, " repeats: ", .count(k$rows), " rows over ", .n_of(k$distinct, "distinct time"))
	check <- "check whether these are separate series or repeated measurements before forecasting."
	if (!length(k$key)) {
		none <- if (k$tried == 0L) {
			paste0(", and no text, factor or whole-number column has 2 to ", th$series_key_levels, " levels to tell them apart; ")
		} else {
			paste0(", and ", if (k$tried == 1L) "the only column tried (a" else paste0("none of the ", .count(k$tried), " columns tried ("),
			       if (k$tried == 1L) " text, factor or whole-number column" else "text, factor or whole-number columns", " with 2 to ",
			       th$series_key_levels, " levels", if (k$tried > 1L) ", and pairs of the first 10", ") ",
			       if (k$tried == 1L) "does not tell" else "tells", " them apart; ")
		}
		return(.finding(
			"forecast", "series_key", 0.75, paste0(repeats, none, check),
			list(rows = k$rows, distinct_times = k$distinct, columns_tried = k$tried), k$column
		))
	}
	key <- if (length(k$key) == 1L) {
		paste0(k$key, " (", .count(k$series), " levels) tells")
	} else {
		paste0(paste(k$key, collapse = " and "), " (", .count(k$series), " combinations) tell")
	}
	no_key <- if (k$rows_without_key > 0L) {
		paste0(" ", .n_of(k$rows_without_key, "row"), if (k$rows_without_key == 1L) " has" else " have", " no ",
		       paste(k$key, collapse = " or "), ".")
	} else {
		""
	}
	evidence <- list(rows = k$rows, distinct_times = k$distinct, series = k$series, unique_share = k$unique_share)
	if (k$rows_without_key > 0L) evidence$rows_without_key <- k$rows_without_key
	## plot_bar draws discrete columns; a whole-number key is drawn by plot_histogram
	call <- if (!length(k$whole)) {
		.bar_call(ctx, k$key)
	} else if (length(k$whole) == length(k$key)) {
		.finding_call("plot_histogram", ctx, k$key)
	} else {
		.bar_call(ctx, setdiff(k$key, k$whole))
	}
	.finding(
		"forecast", "series_key", 0.75,
		paste0(repeats, ". ", key, " them apart: this looks like ", .count(k$series),
		       " series in one table; forecast each separately.", no_key),
		evidence, c(k$column, k$key), call = call
	)
}

## Section numbers

.numbers_targets <- function(ctx) .target_candidates(ctx)

.numbers_predict <- function(ctx) {
	t <- .response_table(ctx)
	if (is.null(t)) return(data.frame())
	m <- .missing_by_response(ctx)
	missing <- function(column) if (is.null(m)) rep(NA_real_, nrow(t)) else m[[column]][match(t$feature, m$feature)]
	data.frame(
		feature = t$feature, measure = t$measure, value = t$value, p_adjusted = t$p_adjusted,
		leakage = .leaks(t),
		missing_difference = missing("difference"), missing_p_adjusted = missing("p_adjusted"),
		stringsAsFactors = FALSE
	)
}

.numbers_cluster <- function(ctx) {
	meta <- ctx$meta[!(ctx$meta$name %in% ctx$response)]
	if (!nrow(meta)) return(data.frame())
	shape <- .agent_table(ctx, "shape", "numeric")
	sd <- if (is.null(shape)) rep(NA_real_, nrow(meta)) else shape$sd[match(meta$name, shape$feature)]
	spread <- .cluster_spread(ctx)
	smallest <- if (is.null(spread) || !nrow(spread)) NA_real_ else min(spread$sd)
	group <- rep(NA_integer_, nrow(meta))
	groups <- .correlated_groups(ctx)
	for (g in seq_along(groups)) group[match(groups[[g]]$columns, meta$name)] <- g
	s <- .agent_structure(ctx)
	data.frame(
		feature = meta$name, kind = meta$kind, sd = sd,
		sd_ratio = ifelse(is.finite(sd) & sd > 0, sd / smallest, NA_real_),
		correlated_group = group, id_like = s$id_like[match(meta$name, s$name)],
		stringsAsFactors = FALSE
	)
}

.numbers_forecast <- function(ctx) {
	t <- .time_columns(ctx)
	if (is.null(t)) return(data.frame())
	steps <- lapply(t$feature, function(col) .time_steps(ctx, col))
	out <- data.frame(
		feature = t$feature, time_column = seq_len(nrow(t)) == 1L, span_days = t$span_days, step_days = t$step_days,
		min_step_days = vapply(steps, `[[`, 0, "min"), max_step_days = vapply(steps, `[[`, 0, "max"),
		n_gaps = t$n_gaps, longest_gap_days = t$longest_gap_days,
		regular = t$n_gaps == 0L & vapply(steps, `[[`, TRUE, "constant"),
		trend_rho = NA_real_, trend_p_adjusted = NA_real_, month_share = NA_real_, month_p_adjusted = NA_real_,
		weekday_share = NA_real_, weekday_p_adjusted = NA_real_, hour_share = NA_real_, hour_p_adjusted = NA_real_,
		stringsAsFactors = FALSE
	)
	shifts <- c(list(.forecast_shift(ctx)), vector("list", nrow(t) - 1L))
	out <- cbind(out, .shift_numbers(ctx, shifts), series_key = NA_character_)
	k <- .series_key(ctx)
	if (!is.null(k)) out$series_key[1L] <- paste(k$key, collapse = ", ")
	tr <- .forecast_trend(ctx)
	if (!is.null(tr)) out[1L, c("trend_rho", "trend_p_adjusted")] <- c(tr$rho, tr$p_adjusted)
	s <- .forecast_seasons(ctx)
	for (i in seq_len(NROW(s))) out[1L, paste0(s$period[i], c("_share", "_p_adjusted"))] <- c(s$share[i], s$p_adjusted[i])
	out
}
