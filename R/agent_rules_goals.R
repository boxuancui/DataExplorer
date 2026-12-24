## Rules of the sections of a goal: likely targets (no goal or response given), predict and cluster. Those of the forecast
## and baseline sections are in agent_rules_forecast.R and agent_rules_baseline.R. Each runs only for its goal: the registry's
## `when` names one of the .when_* functions below, or .when_baseline.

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

## Likely targets

#' Words that name outcomes
#' @noRd
.agent_outcome_words <- c(
	"y", "target", "label", "class", "outcome", "response", "result", "churn", "default", "survived", "status",
	"price", "sales", "revenue", "score", "delay", "fraud"
)

#' Outcome words that name something else inside a longer name
#'
#' MS SubClass is a type of dwelling, and class_size a number of pupils (#340).
#' @noRd
.agent_outcome_alone <- c("class", "label")

#' Does a column name look like an outcome?
#'
#' A word of the name (see \code{.name_words}) is an outcome word, or starts with one of
#' \code{.agent_thresholds$outcome_chars} or more letters ("churned", "prices"), or the name ends in _target, _label or
#' _flag. Short outcome words (y) match whole words only. Those of \code{.agent_outcome_alone} count only when every word of the
#' name is one, as in "class" or "Labels"; "target_class" has another outcome word.
#' @param name a column name.
#' @return \code{TRUE} or \code{FALSE}.
#' @noRd
.outcome_name <- function(name) {
	words <- .name_words(name)
	says <- function(outcomes) {
		long <- outcomes[nchar(outcomes) >= .agent_thresholds$outcome_chars]
		vapply(words, function(w) w %in% outcomes || any(startsWith(w, long)), TRUE)
	}
	any(says(setdiff(.agent_outcome_words, .agent_outcome_alone))) || (length(words) > 0L && all(says(.agent_outcome_alone))) ||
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
#' The sum of the terms that apply (the scores of likely_targets in \code{.agent_rules}), capped at 1: \code{name} when
#' the name looks like an outcome (see \code{.outcome_name}), \code{last} for the last column, \code{kind} for a binary
#' column, a discrete one with 3 to \code{.agent_thresholds$classes} levels or a numeric one with more distinct values,
#' and \code{against} for an identifier, a date, a constant or a column without values.
#' @param ctx the report's context.
#' @return a data.frame with \code{feature}, \code{score} and \code{reason} (the terms that applied), one row per
#' column, by score and then column position.
#' @noRd
.target_candidates <- function(ctx) {
	ctx$memo("target_candidates", function() {
		meta <- ctx$meta
		if (!nrow(meta)) return(data.frame(feature = character(), score = numeric(), reason = character()))
		s <- .agent_structure(ctx)
		points <- .agent_rules$likely_targets$score
		most <- .agent_thresholds$classes
		p <- nrow(meta)
		rows <- lapply(seq_len(p), function(j) {
			name <- meta$name[j]
			kind <- meta$kind[j]
			k <- meta$n_unique[j]
			terms <- c()
			if (.outcome_name(name)) {
				terms <- c(terms, "name looks like an outcome" = points[["name"]])
			}
			if (j == p) terms <- c(terms, "last column" = points[["last"]])
			if (kind != "all_missing" && k %in% 2L) {
				terms <- c(terms, "binary" = points[["kind"]])
			} else if (kind == "discrete" && k >= 3L && k <= most) {
				terms <- c(terms, stats::setNames(points[["kind"]], paste0("discrete with ", k, " levels")))
			} else if (kind == "continuous" && k > most) {
				terms <- c(terms, "numeric with many values" = points[["kind"]])
			}
			against <- c(
				"likely an identifier" = s$id_like[j], "a date" = kind %in% c("date", "datetime"),
				"a single value" = meta$constant[j] %in% TRUE, "no values" = kind == "all_missing"
			)
			if (any(against)) terms <- c(terms, stats::setNames(points[["against"]], paste(names(against)[against], collapse = ", ")))
			list(feature = name, score = round(min(1, sum(terms)), 10), reason = paste(names(terms), collapse = "; "))
		})
		t <- data.frame(
			feature = vapply(rows, `[[`, "", "feature"), score = vapply(rows, `[[`, 0, "score"),
			reason = vapply(rows, `[[`, "", "reason"), stringsAsFactors = FALSE
		)
		t <- t[order(-t$score, seq_len(p)), , drop = FALSE]
		rownames(t) <- NULL
		t
	})
}

#' The call that draws a column by itself
#' @param ctx the report's context.
#' @param col a column with values.
#' @return a call of \code{plot_histogram} for numbers of more than two values and dates, otherwise of \code{plot_bar} (see
#' \code{.bar_call}).
#' @noRd
.column_call <- function(ctx, col) {
	i <- match(col, ctx$meta$name)
	if (ctx$meta$kind[i] == "all_missing") return(NA_character_)
	if (.assoc_discrete(ctx$meta, col)) .bar_call(ctx, col) else .finding_call("plot_histogram", ctx, col)
}

.rule_likely_targets <- function(ctx) {
	th <- .agent_thresholds
	t <- .target_candidates(ctx)
	t <- t[t$score >= th$likely_target, , drop = FALSE]
	t <- t[seq_len(min(nrow(t), th$likely_targets_top)), , drop = FALSE]
	.per_row(t, function(i) {
		## The last column is suggested without a hint in its name too: a guess, which comes after the findings about the data
		named <- .outcome_name(t$feature[i])
		looks <- if (named) " looks like an outcome (" else " could be an outcome, judging only by its position and type ("
		.finding(
			"targets", "likely_targets", if (named) t$score[i] else .score("likely_targets", case = "guess"),
			paste0(t$feature[i], looks, t$reason[i], ")."),
			list(score = t$score[i]), t$feature[i], call = .column_call(ctx, t$feature[i])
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
		return(.finding("predict", "target_balance", .score("target_balance"), statement, evidence, y, call = .bar_call(ctx, y)))
	}
	t <- .agent_table(ctx, "shape", "numeric")
	if (is.null(t) || !(y %in% t$feature)) return(.no_findings())
	t <- t[t$feature == y]
	if (!.shape_flags$target_balance(t)) return(.no_findings())
	skew <- t$skewness
	.finding(
		"predict", "target_balance", .score("target_balance"),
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
	t <- t[order(-pmax(t$value, t$uncorrected, na.rm = TRUE))]
	.association_findings(ctx, t, "leakage", function(v) .score("leakage"), function(f, measure) {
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
	.association_findings(ctx, t, "top_predictors", function(v) .score("top_predictors", v), function(f, measure) {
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
	size <- max(1, th$reversal_numbers %/% length(response))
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
			"predict", "reversal", .score("reversal"),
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
	.finding("predict", "no_predictors", .score("no_predictors"), statement, list(compared = compared, related = related), c(y, named))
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
	.finding("predict", "uncertain_predictors", .score("uncertain_predictors"), statement,
	         list(columns = nrow(t), compared = compared), c(t$feature, y))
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

#' The call that draws the response where a feature is missing and elsewhere
#'
#' No plot function does it by itself, so the call adds a column that says whether the feature is missing.
#' @param ctx the report's context.
#' @param f the feature.
#' @return a call of \code{plot_boxplot}, or of \code{plot_bar} for a discrete response; \code{NA} when there is none: for a date, or data
#' whose columns cannot be selected.
#' @noRd
.missing_call <- function(ctx, f) {
	y <- ctx$response
	if (isFALSE(ctx$select) || ctx$meta$kind[match(y, ctx$meta$name)] %in% c("date", "datetime")) return(NA_character_)
	cols <- c(f, y)
	renamed <- .renamed(ctx, cols)
	exact <- if (renamed) cols else .exact_names(ctx$dt, cols)
	gone <- paste(exact[1L], "is missing")
	while (gone %in% c(exact[2L], names(ctx$dt))) gone <- paste0(gone, "?")
	discrete <- .assoc_discrete(ctx$meta, y)
	paste0(
		"DataExplorer::", if (discrete) "plot_bar" else "plot_boxplot", "(local({x <- ", .select_expr(ctx, cols), "; x[[", .code_text(gone),
		"]] <- as.character(is.na(x[[1]])); x[-1]}), by = ", if (!discrete) .code_text(gone) else if (renamed) "1" else .code_text(exact[2L]), ")"
	)
}

.rule_missing_by_target <- function(ctx) {
	t <- .missing_by_response(ctx)
	if (!any(!is.na(t$difference))) return(.not_checked("No column has missing values to compare the response by."))
	t <- t[!is.na(t$difference) & t$difference >= .agent_thresholds$missing_by_target & .beyond_chance(t$p_adjusted)]
	t <- t[order(-t$difference)]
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
			"predict", "missing_by_target", .score("missing_by_target"), statement,
			list(pct_missing = t$pct_missing[i], when_missing = t$target_when_missing[i],
			     when_present = t$target_when_present[i], difference = t$difference[i]),
			c(f, y), call = .missing_call(ctx, f)
		)
	})
}

## Cluster

#' Does a column count up by one from row to row?
#'
#' Such as a sample number that starts again at 1 for each species: it is no identifier, as its values repeat, but mostly
#' says where a row stands (#323). A day of the year can count up too, so the finding leaves the last word to the reader.
#' @param x a numeric vector.
#' @return \code{TRUE} for whole numbers when at least \code{.agent_thresholds$counter_steps} of the steps from one row to
#' the next are exactly 1, in runs of at least \code{counter_run} rows on average: no hour of the day or day of the month.
#' @noRd
.counts_rows <- function(x) {
	th <- .agent_thresholds
	if (length(x) < th$counter_run) return(FALSE)
	## As doubles: the difference of two integers can exceed the largest one
	x <- as.numeric(x)
	one <- (diff(x) == 1) %in% TRUE
	if (mean(one) < th$counter_steps) return(FALSE)
	runs <- sum(one & !c(FALSE, one[-length(one)]))
	x <- x[is.finite(x)]
	(sum(one) + runs) / runs >= th$counter_run && all(x == round(x))
}

#' Columns that count up row by row
#' @param ctx the report's context.
#' @return the names of the numeric columns other than the response for which \code{.counts_rows} holds, in all the data: a
#' sample breaks the runs.
#' @noRd
.counters <- function(ctx) {
	ctx$memo("counters", function() {
		cols <- setdiff(.cols(ctx$meta, "continuous"), ctx$response)
		cols[vapply(cols, function(col) .counts_rows(ctx$dt[[col]]), TRUE)]
	})
}

#' The steps of a column that counts up which are not one up
#'
#' The count starts again where it goes back to its smallest value, as a sample number does at the next species, and goes on from
#' there. A row that comes late or in another place is no new start (#340): the numbers soon jump back to where they were, or,
#' for one at the end, its number was not there before.
#' @param x a numeric vector for which \code{.counts_rows} holds.
#' @return an integer vector: \code{starts}, the times it starts again, and \code{other}, the other steps that are not 1, those over
#' rows with a missing value aside when the numbers go on after them.
#' @noRd
.counter_steps <- function(x) {
	x <- as.numeric(x)
	at <- which(is.finite(x))
	x <- x[at]
	n <- length(x)
	low <- which(x == min(x))
	## The most before each row
	most <- cummax(x)
	new <- vapply(seq_along(low), function(k) {
		i <- low[k]
		if (i == 1L) return(FALSE)
		part <- i:(if (k < length(low)) low[k + 1L] - 1L else n)
		## The first row that is beyond all those before the start
		beyond <- which(x[part] > most[i - 1L])[1L]
		if (min(beyond - 1L, length(part), na.rm = TRUE) >= .agent_thresholds$counter_run) return(TRUE)
		if (is.na(beyond)) k > 1L else x[part[beyond - 1L]] == most[i - 1L]
	}, TRUE)
	step <- diff(x)
	even <- step == 1 | step == diff(at)
	even[low[new] - 1L] <- TRUE
	c(starts = sum(new), other = sum(!even))
}

#' Columns that count up, in words
#'
#' A sentence for the columns that count alike: from row to row, starting again, or in nearly all rows, as they are no row
#' numbers when they start again or skip some (#340).
#' @param steps a matrix with a named column for each of \code{.counters}, the output of \code{.counter_steps}.
#' @return the sentences.
#' @noRd
.counters_words <- function(steps) {
	describe <- function(starts, all_rows) {
		if (!length(starts)) return(NULL)
		one <- length(starts) == 1L
		many <- length(starts) > .agent_thresholds$names_shown
		same <- length(unique(starts)) == 1L
		again <- if (all(starts == 0L)) {
			if (all_rows) " from row to row"
		} else if (one) {
			paste0(" and starts again ", .n_of(starts, "time"))
		} else {
			paste0(" and start again", if (same) {
				paste0(" (", .n_of(starts[[1L]], "time"), " each)")
			} else if (!many) {
				paste0(" (", .join_words(vapply(starts, .count, "")), " times)")
			})
		}
		paste0(
			.some_names(names(starts)), if (one) " counts" else " count", " up by one", if (!all_rows) " in nearly all rows", again,
			"; leave ", if (one) "it" else "them", " out of the clustering unless ",
			if (one) "it is a real measure." else "they are real measures."
		)
	}
	starts <- stats::setNames(steps["starts", ], colnames(steps))
	again <- starts > 0L
	all_rows <- steps["other", ] == 0L
	c(
		describe(starts[!again & all_rows], TRUE), describe(starts[!again & !all_rows], FALSE),
		describe(starts[again & all_rows], TRUE), describe(starts[again & !all_rows], FALSE)
	)
}

#' Columns to leave out of the clustering
#' @param ctx the report's context.
#' @return the names \code{ids_to_drop} gives: the identifiers, then the columns that count up row by row.
#' @noRd
.cluster_left_out <- function(ctx) {
	s <- .agent_structure(ctx)
	union(setdiff(s$name[s$id_like %in% TRUE], ctx$response), .counters(ctx))
}

#' Numeric columns with spread, for clustering
#' @param ctx the report's context.
#' @return the shape table's rows for numeric columns with a standard deviation above 0, other than the response and those
#' of \code{.cluster_left_out}, or \code{NULL}.
#' @noRd
.cluster_spread <- function(ctx) {
	t <- .agent_table(ctx, "shape", "numeric")
	if (is.null(t)) return(NULL)
	t[!(t$feature %in% c(ctx$response, .cluster_left_out(ctx))) & is.finite(t$sd) & t$sd > 0]
}

.rule_scale_spread <- function(ctx) {
	t <- .cluster_spread(ctx)
	if (NROW(t) < 2L) {
		others <- if (length(.cluster_left_out(ctx))) ", besides those to leave out"
		return(.not_checked(paste0("Fewer than two numeric columns with values that vary", others, ".")))
	}
	hi <- which.max(t$sd)
	lo <- which.min(t$sd)
	ratio <- t$sd[hi] / t$sd[lo]
	if (ratio < .agent_thresholds$scale_spread) return(.no_findings())
	cols <- c(t$feature[hi], t$feature[lo])
	.finding(
		"cluster", "scale_spread", .score("scale_spread"),
		paste0(cols[1L], " has ", .num(ratio), " times the standard deviation of ", cols[2L], "; scale the columns ",
		       "before clustering, or the widest will dominate the distances."),
		list(ratio = ratio, sd_largest = t$sd[hi], sd_smallest = t$sd[lo]), cols
	)
}

#' Groups of correlated columns
#'
#' Connected components of the graph linking numeric columns (the response and those of \code{.cluster_left_out} aside)
#' whose absolute correlation is at least \code{.agent_thresholds$correlated_groups} and beyond chance, with at least
#' \code{correlated_group_size} columns.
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
		p <- p[!.pairs_with(p, c(ctx$response, .cluster_left_out(ctx))), , drop = FALSE]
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
	rbindlist(lapply(groups[order(-vapply(groups, function(g) length(g$columns), 0L))], function(g) {
		.finding(
			"cluster", "correlated_groups", .score("correlated_groups"),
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
	cols <- .cluster_left_out(ctx)
	if (!length(cols)) return(.no_findings())
	## An identifier that counts up is one of the counters: whole numbers are identifiers as integers only, and the advice
	## must not depend on that
	counters <- cols[cols %in% .counters(ctx)]
	ids <- setdiff(cols, counters)
	steps <- vapply(stats::setNames(nm = counters), function(col) .counter_steps(ctx$dt[[col]]), c(starts = 0L, other = 0L))
	starts <- unname(steps["starts", ])
	statement <- c(
		if (length(ids) == 1L) paste(ids, "looks like an identifier (unique per row); leave it out of the clustering."),
		if (length(ids) > 1L) paste(.name_list(ids), "look like identifiers (unique per row); leave them out of the clustering."),
		.counters_words(steps)
	)
	evidence <- list(columns = length(cols))
	if (any(starts > 0L)) evidence$starts_again <- starts[starts > 0L]
	.finding("cluster", "ids_to_drop", .score("ids_to_drop"), paste(statement, collapse = " "), evidence, cols)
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
	explained <- .pca_explained(ctx, v)
	.finding(
		"cluster", "pca_structure", .score("pca_structure"),
		paste0(explained$words, tail), explained$evidence,
		call = .prcomp_call(ctx)
	)
}

.rule_cluster_tendency <- function(ctx) {
	r <- .cluster_tendency(ctx)
	th <- .agent_thresholds
	if (is.null(r)) {
		return(.not_checked(paste0(
			"k-means needs two numeric columns with values that vary, and ", th$cluster_min_rows, " rows with a value in all of them."
		)))
	}
	s <- r$silhouette
	may_only <- function(columns, max = th$names_shown) {
		causes <- vapply(unique(names(columns)), function(cause) {
			paste0(cause, " in ", .name_list(columns[names(columns) == cause], max))
		}, "")
		paste0("may only separate ", paste(causes, collapse = ", or "))
	}
	shape <- length(r$shape) > 0L
	verdict <- if (shape) {
		paste0(", but it ", may_only(r$shape), ": plot it before calling the groups clusters.")
	} else if (!r$structured) {
		paste0(": no clear cluster structure", if (s >= th$cluster_weak) ", as data without clusters reaches that too", ".")
	} else {
		paste0(": ", if (s >= th$cluster_strong) "strong" else "weak", " cluster structure.",
		       if (length(r$left_out)) paste0(" Left out, as k-means ", may_only(r$left_out, th$cluster_left_out), "."))
	}
	of <- if (length(r$left_out)) paste0("of ", .name_list(r$columns), " ")
	on <- if (length(r$logged)) paste0("on log1p of ", .name_list(r$logged), " ")
	if (!is.null(of) && !is.null(on)) {
		of <- sub(" $", ", ", of)
		on <- sub(" $", ", ", on)
	}
	cols <- r$columns
	drawn <- NULL
	if (length(cols) > th$call_columns) {
		drawn <- c(th$call_columns, length(cols))
		cols <- cols[seq_len(th$call_columns)]
	}
	data <- if (isFALSE(ctx$select)) {
		paste0("Filter(is.numeric, as.data.frame(", ctx$data_expr, "))")
	} else {
		.select_expr(ctx, cols)
	}
	if (!isFALSE(ctx$select)) data <- .double_expr(ctx, .plain_expr(ctx, data, cols), cols)
	logged <- vapply(.exact_names(ctx$dt, intersect(cols, r$logged)), .name_expr, "")
	if (length(logged)) data <- paste0("transform(", data, ", ", paste0(logged, " = log1p(", logged, ")", collapse = ", "), ")")
	call <- paste0("stats::kmeans(scale(na.omit(", data, ")), centers = ", r$k, ", nstart = ", th$cluster_starts, ")")
	## Without column names in the calls, none can name the numeric columns to transform or to leave out
	unnamed <- c(logged, r$left_out, intersect(.cluster_left_out(ctx), .cols(ctx$meta, "continuous")))
	if (length(unnamed) && isFALSE(ctx$select)) call <- NA_character_
	if (anyNA(logged) || (length(logged) && .renamed(ctx, intersect(cols, r$logged)))) call <- NA_character_
	if (!is.null(drawn) && !is.na(call)) attr(call, "columns_drawn") <- as.integer(drawn)
	.finding(
		"cluster", "cluster_tendency", .score("cluster_tendency", case = if (shape) "shape" else "clusters"),
		paste0("The best k-means split ", of, on, "is k = ", r$k, " with mean silhouette ", .num(s), verdict),
		c(list(k = r$k, silhouette = s, silhouette_by_k = r$by_k, chance_silhouette = r$chance),
		  if (length(r$logged)) list(log1p = r$logged),
		  if (length(r$left_out)) list(left_out = unname(r$left_out)),
		  if (shape) list(shape_only = unname(r$shape))),
		r$columns, call = call
	)
}

## Section numbers

.numbers_targets <- function(ctx) .target_candidates(ctx)

.numbers_predict <- function(ctx) {
	t <- .response_table(ctx)
	m <- .missing_by_response(ctx)
	if (is.null(t) && is.null(m)) return(data.frame())
	## Dates, columns of one value and those of many levels are not compared with the response, but may be missing by it
	features <- union(t$feature, m$feature)
	if (!length(features)) return(data.frame())
	i <- match(features, t$feature)
	k <- match(features, m$feature)
	of <- function(column, rows, none) if (is.null(column)) rep(none, length(rows)) else column[rows]
	data.frame(
		feature = features, measure = of(t$measure, i, NA_character_), value = of(t$value, i, NA_real_),
		p_adjusted = of(t$p_adjusted, i, NA_real_), leakage = if (is.null(t)) FALSE else .leaks(t)[i] %in% TRUE,
		missing_difference = of(m$difference, k, NA_real_), missing_p_adjusted = of(m$p_adjusted, k, NA_real_),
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
		sd_ratio = ifelse(is.finite(sd) & sd > 0 & !(meta$name %in% .cluster_left_out(ctx)), sd / smallest, NA_real_),
		correlated_group = group, id_like = s$id_like[match(meta$name, s$name)],
		counts_rows = meta$name %in% .counters(ctx),
		stringsAsFactors = FALSE
	)
}
