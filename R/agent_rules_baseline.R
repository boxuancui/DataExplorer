## Rules of the baseline section: the baseline model under the predict goal (agent_baseline.R), and the forecast baseline under
## the forecast goal (agent_baseline_forecast.R)

## Predict

#' A baseline, fitted once
#' @param ctx the report's context.
#' @param fit a function fitting it.
#' @return what \code{fit} gives, or \code{NULL} when it fails: the baseline section is then skipped, with the error's message.
#' @noRd
.fit_once <- function(ctx, fit) {
	b <- ctx$memo("baseline", function() tryCatch(fit(), error = conditionMessage))
	if (!is.character(b)) return(b)
	ctx$skip("baseline", b)
	NULL
}

#' The report's baseline
#'
#' Fitted once (see \code{agent_baseline}) on all the data, whatever \code{max_rows} the report was given, so that
#' its call reproduces it. A failure marks the baseline section skipped, with the error's message.
#' @param ctx the report's context.
#' @return a \code{de_agent_baseline}, or \code{NULL} when the fit failed.
#' @noRd
.report_baseline <- function(ctx) {
	rows <- nrow(ctx$dt) - ctx$meta$n_missing[match(ctx$response, ctx$meta$name)]
	least <- .agent_thresholds$baseline_min_rows
	if (rows < least) {
		ctx$skip("baseline", paste0("Too few rows with ", ctx$response, " for a baseline model (", .count(rows), "; it needs ", least, ")."))
		return(NULL)
	}
	.fit_once(ctx, function() .baseline_run(ctx$dt, ctx$response, 1L, .agent_thresholds$baseline_max_rows))
}

#' The response's values in the rows that the report's baseline used
#' @param ctx the report's context, with a baseline of the goal and a numeric response.
#' @return a numeric vector.
#' @noRd
.baseline_values <- function(ctx) {
	y <- as.numeric(ctx$dt[[ctx$response]])
	if (.when_forecast(ctx)) return(y[ctx$memo("forecast_rows", function() integer())])
	## The rows that .baseline_run draws
	.sample_rows(data.table(y = y[is.finite(y)]), .agent_thresholds$baseline_max_rows)$dt$y
}

#' The baseline findings' call
#' @noRd
.baseline_call <- function(ctx) {
	paste0("DataExplorer::agent_baseline(", ctx$data_expr, ", ", .code_text(.exact_names(ctx$dt, ctx$response)),
	       if (.when_forecast(ctx)) ", goal = \"forecast\"", if (!isTRUE(ctx$values)) ", values = FALSE", ")")
}

.rule_baseline_fit <- function(ctx) {
	b <- .report_baseline(ctx)
	if (is.null(b)) return(.no_findings())
	y <- ctx$response
	m <- b$metrics
	k <- length(b$features)
	values <- isTRUE(ctx$values)
	classes <- if (values) .short_level(c(b$majority, b$positive))
	guess <- if (values) classes[1L] else "the majority class"
	positive <- if (values && !is.null(b$positive)) classes[2L]
	on <- paste0(" on ", .n_of(k, "cleaned feature"))
	used <- m$n_train + m$n_test
	usable <- nrow(ctx$dt) - b$rows_dropped
	evidence <- c(
		list(type = b$type), as.list(m[setdiff(names(m), c("n_train", "n_test"))]),
		list(features = k, n_train = m$n_train, n_test = m$n_test)
	)
	if (!is.null(b$note)) evidence$note <- b$note
	statement <- switch(
		b$type,
		regression = paste0(
			"A linear regression", on,
			if (isTRUE(m$r2 < 0)) {
				paste0(" predicts ", y, " worse than its average does on held-out rows: R\u00b2 = ", .num(m$r2))
			} else {
				paste0(" explains R\u00b2 = ", .num(m$r2), " of ", y, " on held-out rows")
			},
			" (RMSE ", .num(m$rmse), " vs ", .num(m$rmse_mean), " predicting the mean)."
		),
		binary = {
			evidence$positive <- positive
			paste0(
				"A logistic regression", on, " reaches AUC ", .num(m$auc), " for ",
				if (values) paste0(y, " = ", positive) else paste0("the less frequent class of ", y),
				" on held-out rows (accuracy ", .num(m$accuracy), " vs ", .num(m$accuracy_majority), " always guessing ",
				guess, ")."
			)
		},
		multiclass = paste0(
			"One-vs-rest logistic regressions", on, " reach accuracy ", .num(m$accuracy), " for ", y,
			" (balanced ", .num(m$balanced_accuracy), "; ", .num(m$accuracy_majority), " always guessing ", guess, ")."
		)
	)
	if (used < usable) {
		statement <- paste0(statement, " It read a sample of ", .count(used), " of the ", .count(usable), " rows with ", y, ".")
	}
	statement <- paste0(statement, .left_out_columns_note(b, y), .few_held_out(b, y, values, .all_codes(ctx, y)))
	## Of the response's own codes coded_missing says it
	coded <- .coded_features(ctx, b)
	if (length(coded)) {
		statement <- paste0(statement, " It reads the likely codes for missing in ", .some_names(coded), " as values: set them to NA and run the report again.")
	}
	if (b$has_date) {
		statement <- paste0(statement, " The split is random; if rows are ordered in time, a time-based split is more honest.")
	}
	.finding("baseline", "baseline_fit", .score("baseline_fit"), statement, evidence, y, call = .baseline_call(ctx))
}

.rule_baseline_importance <- function(ctx) {
	b <- .report_baseline(ctx)
	## Importances of a model that predicts nothing are noise, and a model's only feature has all of it, whatever the data
	if (is.null(b) || length(b$features) < 2L || .baseline_weak(b) || !.beyond_chance(b$p_value)) return(.no_findings())
	t <- b$importance
	t <- t[t$importance >= .agent_thresholds$baseline_share & .beyond_chance(t$p_adjusted), , drop = FALSE]
	t <- utils::head(t, .agent_thresholds$predictors_top)
	.per_row(t, function(i) {
		.finding(
			"baseline", "baseline_importance", .score("baseline_importance", t$importance[i]),
			paste0(t$feature[i], " carries ", .pct(t$importance[i]), " of the baseline's importance", .arbitrary_split(b, t$feature[i]), "."),
			list(importance = t$importance[i]), c(t$feature[i], ctx$response), call = .baseline_call(ctx)
		)
	})
}

#' The model columns a baseline leaves out for their number
#' @param b a \code{de_agent_baseline}.
#' @param y the response's name.
#' @return a sentence, or \code{NULL} when all stay.
#' @noRd
.left_out_columns_note <- function(b, y) {
	n <- b$left_out
	if (is.null(n)) return(NULL)
	paste0(
		" It left out ", .count(n[["columns"]]), " of ", .count(n[["of"]]), " model columns, ",
		if (n[["columns"]] == 1) "the one" else "those", " least correlated with ", y, ", as it uses at most ",
		if (n[["most"]] < .agent_thresholds$baseline_columns) {
			paste0("half as many columns as there are training rows (", .count(b$metrics$n_train), ").")
		} else {
			paste0(.count(n[["most"]]), " columns.")
		}
	)
}

#' The features of a baseline that have likely codes for missing
#'
#' The baseline reads the codes as values, while the relationships that the report gives leave them out. Those it dropped after
#' cleaning count too: codes in the same rows make two columns near-duplicates.
#' @param ctx the report's context.
#' @param b a \code{de_agent_baseline}.
#' @return their names.
#' @noRd
.coded_features <- function(ctx, b) intersect(b$importance$feature, names(.coded_values(ctx)))

#' How little a baseline's score rests on
#' @param b a \code{de_agent_baseline}.
#' @param y the response's name.
#' @param values may a class be named?
#' @param codes likely codes for missing of the response: no classes.
#' @return a sentence when few rows, or few rows of a class, were held out, else \code{NULL}.
#' @noRd
.few_held_out <- function(b, y, values, codes) {
	m <- b$metrics
	## A class of one row is not held out at all
	class <- b$class_rows[b$class_rows > 0L & !names(b$class_rows) %in% as.character(codes)]
	class <- class[which.min(class)]
	then <- "another split can give a clearly different score"
	few <- if (m$n_test < .agent_thresholds$baseline_few_rows) {
		paste0(.n_of(m$n_test, "row"), if (m$n_test == 1L) " was" else " were", " held out")
	} else if (length(class) && class < .agent_thresholds$baseline_few_of_class) {
		## The AUC of 2 classes rests on these rows, the accuracy of more hardly does
		if (b$type == "multiclass") then <- "how well the model finds that class is uncertain"
		paste0(class, " of the ", .count(m$n_test), " held-out rows ", if (values) {
			paste(if (class == 1L) "has" else "have", y, "=", .short_level(names(class)))
		} else {
			paste(if (class == 1L) "is" else "are", if (b$type == "binary") "of the less frequent class" else "of the smallest class")
		})
	}
	if (!is.null(few)) paste0(" Only ", few, ": ", then, ".")
}

#' What a share of the importance is worth for a column that adds up with others
#' @param b a \code{de_agent_baseline}.
#' @param feature a feature.
#' @return the end of a sentence, "" when it does not (see \code{.adds_up_with}).
#' @noRd
.arbitrary_split <- function(b, feature) {
	with <- .adds_up_with(b, feature)
	if (is.null(with)) "" else paste0(", but ", with, ": the split between them is arbitrary")
}

.rule_baseline_dominant <- function(ctx) {
	b <- .report_baseline(ctx)
	if (is.null(b) || length(b$features) < 2L || b$importance$importance[1L] < .agent_thresholds$baseline_dominant ||
	    !.beyond_chance(b$importance$p_adjusted[1L]) || .baseline_weak(b) || !.beyond_chance(b$p_value)) {
		return(.no_findings())
	}
	f <- b$importance$feature[1L]
	## The codes of another feature that goes with the response may be what keeps it from having a share
	t <- .predictor_table(ctx)
	related <- t$feature[t$value >= .agent_thresholds$top_predictors & .beyond_chance(t$p_adjusted)]
	if (length(setdiff(intersect(.coded_features(ctx, b), related), f))) return(.no_findings())
	share <- b$importance$importance[1L]
	split <- .arbitrary_split(b, f)
	.finding(
		"baseline", "baseline_dominant", .score("baseline_dominant"),
		paste0(f, " alone carries ", .pct(share), " of the baseline's importance", split, if (nzchar(split)) ". Check" else ": check", " that it is known at prediction time."),
		list(importance = share), c(f, ctx$response), call = .baseline_call(ctx)
	)
}

#' Does the baseline barely beat a trivial guess?
#' @param b a \code{de_agent_baseline}.
#' @return \code{TRUE} for a regression with R-squared under \code{baseline_weak_r2}, a binary baseline with an AUC
#' under \code{baseline_weak_auc}, or a multiclass one with an accuracy and a balanced accuracy at most
#' \code{baseline_weak_accuracy} above always guessing the majority class: beside a class of 98\% of the rows the accuracy of a
#' perfect model is no higher.
#' @noRd
.baseline_weak <- function(b) {
	m <- b$metrics
	th <- .agent_thresholds
	switch(
		b$type,
		regression = isTRUE(m$r2 < th$baseline_weak_r2),
		binary = isTRUE(m$auc < th$baseline_weak_auc),
		multiclass = isTRUE(m$accuracy <= m$accuracy_majority + th$baseline_weak_accuracy) &&
			isTRUE(m$balanced_accuracy <= 1 / sum(b$class_rows > 0L) + th$baseline_weak_accuracy)
	)
}

#' Why a baseline is weak, as far as it can tell
#' @param b a weak \code{de_agent_baseline}.
#' @param y the response's values.
#' @param name its name.
#' @param coded the columns of the baseline with likely codes for missing.
#' @return the end of a sentence.
#' @noRd
.weak_reason <- function(b, y, name, coded) {
	if (length(coded)) return(.codes_hide(coded))
	model <- if (b$type == "multiclass") b$model[[1L]] else b$model
	columns <- length(stats::coef(model)) - 1L
	if (columns > .agent_thresholds$baseline_columns_many * b$metrics$n_train) {
		return(paste0("its ", .count(columns), " model columns are many for ", .count(b$metrics$n_train),
		              " training rows, which can hide a signal; try fewer features or more data."))
	}
	unordered <- .order_unused(b, y, name)
	if (!is.null(unordered)) return(paste0("it ", unordered))
	paste0("the features as given carry little linear signal for ", name, "; try interactions, a non-linear model, or more data.")
}

#' What codes for missing may do to a baseline
#' @inheritParams .weak_reason
#' @return the end of a sentence.
#' @noRd
.codes_hide <- function(coded) paste0("the likely codes for missing in ", .some_names(coded), ", read as values, can hide a signal.")

#' What a baseline of classes makes of a rating or a count
#' @inheritParams .weak_reason
#' @return the end of a sentence, or \code{NULL} when the response is no number or ordered factor taken as 3 or more classes.
#' @noRd
.order_unused <- function(b, y, name) {
	if (b$type != "multiclass" || !(is.numeric(y) || is.ordered(y))) return(NULL)
	paste0("takes the values of ", name, " as classes without an order. If their order has a meaning, try a model that uses it.")
}

.rule_baseline_weak <- function(ctx) {
	b <- .report_baseline(ctx)
	if (is.null(b)) return(.no_findings())
	m <- b$metrics
	classes <- b$type == "multiclass"
	coded <- c(intersect(ctx$response, names(.coded_values(ctx))), .coded_features(ctx, b))
	statement <- if (.baseline_weak(b)) {
		beats <- switch(
			b$type, regression = m$r2 > 0, binary = m$auc > 0.5,
			multiclass = m$accuracy > m$accuracy_majority || m$balanced_accuracy > 1 / sum(b$class_rows > 0L)
		)
		paste0("The baseline ", if (beats) "barely beats" else "does not beat", " a trivial guess: ",
		       .weak_reason(b, ctx$dt[[ctx$response]], ctx$response, coded))
	} else if (!.beyond_chance(b$p_value)) {
		## More data does not mend what the model cannot see
		unordered <- .order_unused(b, ctx$dt[[ctx$response]], ctx$response)
		paste0("The baseline's ", if (classes) "accuracy" else "score", " could be chance: ",
		       if (is.na(b$p_value)) {
		       	"it cannot be tested on "
		       } else if (classes) {
		       	"always guessing the most frequent class is as accurate on "
		       } else {
		       	"a model that predicts nothing scores as well on "
		       },
		       .n_of(m$n_test, "held-out row"),
		       if (!is.na(b$p_value)) paste0(" ", .pct(b$p_value), " of the time"),
		       if (length(coded)) {
		       	paste0("; ", .codes_hide(coded))
		       } else if (is.null(unordered)) {
		       	"; get more data, or repeat it with other seeds, before relying on it."
		       } else {
		       	paste0(". It ", unordered)
		       })
	}
	if (is.null(statement)) return(.no_findings())
	.finding(
		"baseline", "baseline_weak", .score("baseline_weak"), statement,
		as.list(m[setdiff(names(m), c("n_train", "n_test"))]), ctx$response, call = .baseline_call(ctx)
	)
}

## Forecast

#' The report's forecast baseline
#'
#' Fitted once; without a numeric response, a time column or a series with enough data, or when the fit fails, the baseline
#' section is marked skipped, with the reason.
#' @param ctx the report's context.
#' @return a \code{de_agent_baseline}, or \code{NULL}.
#' @noRd
.report_forecast_baseline <- function(ctx) {
	y <- ctx$response
	reason <- if (is.null(y)) {
		"A forecast baseline needs a response."
	} else if (!is.null(.response_unusable(ctx$meta, y))) {
		.response_unusable(ctx$meta, y)
	} else if (is.null(.forecast_response(ctx))) {
		paste0("A forecast baseline needs a numeric response: ", y, " is not one.")
	} else if (is.null(.time_columns(ctx))) {
		"No date or date-time column to forecast with."
	}
	if (!is.null(reason)) {
		ctx$skip("baseline", reason)
		return(NULL)
	}
	.fit_once(ctx, function() .forecast_baseline_run(ctx))
}

#' The forecast model's form, for a statement
#' @param features the model's terms ("trend", "hour of day", "weekday", "month").
#' @return e.g. "an hour-of-day", "a trend + weekday" or "a level-only", with its article.
#' @noRd
.model_form <- function(features) {
	words <- c(trend = "trend", `hour of day` = "hour-of-day", weekday = "weekday", month = "month-of-year")
	name <- if (length(features)) paste(words[features], collapse = " + ") else "level-only"
	paste(if (grepl("^[aeiou]|^hour", name)) "an" else "a", name)
}

#' The rows a forecast baseline leaves out, for a statement
#'
#' They move the scored window when they are the last ones, as future rows without a response yet are.
#' @param b a forecast baseline.
#' @return a sentence naming the columns without a usable value, or \code{NULL} when no row was left out.
#' @noRd
.dropped_note <- function(b) {
	k <- b$rows_dropped
	if (k == 0L) return(NULL)
	paste0(" ", .count(k), if (k == 1L) " row" else " rows", " without a usable ", .join_words(b$dropped_for, " or "),
	       if (k == 1L) " was" else " were", " left out, so the span ends with the last usable row.")
}

#' The seasons that a forecast baseline found but had too little data for, in words
#' @param b a forecast baseline.
#' @return "the yearly season", or \code{NULL} when no season was left out of all the series.
#' @noRd
.left_out_seasons <- function(b) {
	k <- length(b$left_out)
	if (k == 0L) return(NULL)
	words <- .forecast_season_info$adjective[match(b$left_out, .forecast_season_info$period)]
	paste("the", .join_words(words), if (k == 1L) "season" else "seasons")
}

#' Why a forecast baseline leaves out a season that the report may name
#' @inheritParams .left_out_seasons
#' @return a sentence, or \code{NULL}.
#' @noRd
.left_out_seasons_note <- function(b) {
	seasons <- .left_out_seasons(b)
	if (is.null(seasons)) return(NULL)
	paste0(" ", sub("^the", "The", seasons), if (length(b$left_out) == 1L) " is" else " are", " left out, as the training data",
	       if (b$metrics$n_series > 1L) " of each series", " has fewer than ", .agent_thresholds$forecast_train_seasons, " full seasons.")
}

#' What a jump makes of the forecast baseline's trend
#'
#' The series is flat on both sides of a jump, so a trend fitted on data that holds the jump is made by it,
#' unless the data ends within \code{.agent_thresholds$level_shift_trained} times of the jump: too few to make a trend.
#' @param b a forecast baseline.
#' @param shift the response's change of level, or \code{NULL}.
#' @param y the response's name.
#' @return a sentence, or \code{NULL} without a jump or a trend in the model.
#' @noRd
.jump_note <- function(b, shift, y) {
	if (is.null(shift) || !("trend" %in% b$features)) return(NULL)
	at <- .time_days(shift$time)
	after <- max(vapply(Filter(function(s) s$use_trend, b$series), function(s) sum(s$train_time >= at), 0L))
	if (after >= .agent_thresholds$level_shift_trained) return("The model's trend comes from the jump, so do not extend it.")
	paste0(y, " jumps ", if (after > 0L) "near the end of" else "after", " the training data, so do not extend the model's trend.")
}

#' How a forecast baseline's model compares with the last value and with the training average
#' @param m its metrics.
#' @param seasonal do all the series have an error of repeating the last season?
#' @return the end of the sentence, such as ": 36% better than the last value, and about the same as the average". A yardstick
#' without an error has no comparison. Repeating the last season is named only when it does better than the model.
#' @noRd
.forecast_compared <- function(m, seasonal = TRUE) {
	pct <- function(s) paste0(.pct(abs(s)), if (s < 0) " worse" else " better", " than the ")
	last_same <- isTRUE(m$skill_model == 0)
	last <- if (last_same) "about the same as the last value" else if (!is.na(m$skill_model)) paste0(pct(m$skill_model), "last value")
	gain <- if (isTRUE(m$mae_mean > 0) && is.finite(m$mae_model)) 1 - m$mae_model / m$mae_mean
	same <- !is.null(gain) && abs(gain) < .agent_thresholds$forecast_same_error
	average <- if (same) paste0(if (!last_same) "about the same ", "as the average") else if (!is.null(gain)) paste0(pct(gain), "average")
	if (is.null(last) && is.null(average)) return("")
	behind <- if (seasonal && isTRUE(m$mae_seasonal > 0)) m$mae_model / m$mae_seasonal - 1 else 0
	paste0(
		": ", paste(c(last, average), collapse = if (same && !last_same) ", and " else " and "),
		if (behind >= .agent_thresholds$forecast_same_error) paste0(", and ", .pct(behind), " worse than repeating the last ", .season_word(m$season))
	)
}

#' The time after which a season repeats
#' @param season the label of the strongest season, or \code{NA}.
#' @return "day", "week" or "year", or \code{NA}.
#' @noRd
.season_word <- function(season) .forecast_season_info$word[match(season, .forecast_season_info$label)]

.rule_forecast_baseline <- function(ctx) {
	b <- .report_forecast_baseline(ctx)
	if (is.null(b)) return(.no_findings())
	m <- b$metrics
	y <- ctx$response
	form <- .model_form(b$features)
	## Each series chooses for itself whether to have a trend, and a short one has no yearly season
	some_of <- function(n) if (n < m$n_series) paste("in", n, "of", m$n_series, "series")
	partly <- unlist(lapply(b$features, function(f) {
		some <- some_of(sum(vapply(b$series, function(s) f %in% s$terms, TRUE)))
		if (!is.null(some)) paste("the", f, some)
	}))
	last_season <- some_of(sum(vapply(b$series, function(s) !is.na(s$mae_seasonal), TRUE)))
	jump <- .jump_note(b, .forecast_shift(ctx), y)
	period <- .season_word(m$season)
	## The error is that of averages when several rows have one time and nothing tells them apart
	total <- function(part) sum(vapply(b$series, function(s) s[[part]], 0L))
	rows <- total("rows")
	times <- total("n_train") + total("n_test")
	of <- if (!length(b$key) && rows > times) {
		paste0("the mean of ", y, " at each time (", .count(rows), " rows over ", .count(times), " times)")
	} else {
		y
	}
	statement <- paste0(
		"Over the last ", .pct(.agent_thresholds$forecast_holdout), " of the time points (", .days(m$horizon),
		if (b$series_total > 1L) {
			paste0(", per series across ", m$n_series, if (b$series_total > m$n_series) paste(" of", .count(b$series_total)), " series")
		},
		"), ", form, " model", if (length(partly)) paste0(" (", .join_words(partly), ")"), " forecasts ", of, " with mean absolute error ", .num(m$mae_model), ", vs ", .num(m$mae_last),
		" repeating the last value",
		if (!is.na(period)) paste0(", ", .num(m$mae_seasonal), " repeating the last ", period, if (!is.null(last_season)) paste0(" (", last_season, ")")),
		", and ", .num(m$mae_mean), " predicting the training average",
		## Beating the last value is easy when it is far from the average, so the statement compares with both (#326)
		.forecast_compared(m, is.null(last_season)), ".",
		.dropped_note(b), if (!is.null(jump)) paste0(" ", jump), .left_out_seasons_note(b)
	)
	evidence <- as.list(m)
	## Counts stay whole; the rest is rounded
	evidence <- lapply(evidence, function(v) if (is.numeric(v) && !is.integer(v)) signif(v, 3) else v)
	if (b$rows_dropped > 0L) evidence$rows_dropped <- b$rows_dropped
	## The rows left out may be those without a series key
	.finding("baseline", "forecast_baseline", .score("forecast_baseline"), statement, evidence, c(y, b$time, b$key),
	         call = .baseline_call(ctx))
}

.rule_forecast_drivers <- function(ctx) {
	b <- .report_forecast_baseline(ctx)
	## With no gain over the last value there is nothing to attribute, and shares of a weak gain are noise
	if (is.null(b) || !isTRUE(b$metrics$skill_model > 0) || .forecast_weak(b$metrics)) return(.no_findings())
	t <- b$importance
	## All of the gain is that of a model's only part, whatever the data (#340)
	if (nrow(t) < 2L) return(.no_findings())
	## Beside a jump, what the trend adds is the jump's
	if (!is.null(.forecast_shift(ctx))) t <- t[t$feature != "trend", , drop = FALSE]
	t <- utils::head(t, .agent_thresholds$forecast_drivers_top)
	t <- t[t$importance >= .agent_thresholds$forecast_driver_share, , drop = FALSE]
	.per_row(t, function(i) {
		.finding(
			"baseline", "forecast_drivers", .score("forecast_drivers", t$importance[i]),
			paste0(t$feature[i], " carries ", .pct(t$importance[i]), " of what the forecast model gains over its parts."),
			list(importance = signif(t$importance[i], 3)), c(ctx$response, b$time), call = .baseline_call(ctx)
		)
	})
}

#' Does the forecast baseline barely beat the last value?
#' @param m the metrics of a forecast baseline.
#' @return \code{TRUE} when the skills of the model and of the season are both under
#' \code{.agent_thresholds$forecast_weak_skill}.
#' @noRd
.forecast_weak <- function(m) {
	weak <- .agent_thresholds$forecast_weak_skill
	isTRUE(m$skill_model < weak) && (is.na(m$skill_seasonal) || m$skill_seasonal < weak)
}

#' What the forecast baseline says against extending a trend
#'
#' Only what it tested: its model has the trend and does no better than the last value on the held-out points, or its
#' validation, on the last part of the training data, compared a model with and one without the trend and the latter won.
#' With several series that holds in each one. The trend it fitted must go the same way as the one found in all the data.
#' Where neither can be said, a sentence of its own: why the baseline has no trend, or that it does no better than the last
#' value.
#' @param b the report's forecast baseline, or \code{NULL}.
#' @param rho the trend's Spearman correlation.
#' @return the end of the trend's statement, or \code{NULL}.
#' @noRd
.trend_caveat <- function(b, rho) {
	if (is.null(b)) return(NULL)
	no_better <- isTRUE(b$metrics$skill_model <= 0)
	exact <- if (no_better && .forecast_weak(b$metrics)) .tested_trend(b, rho)
	if (!is.null(exact)) return(exact)
	why <- .trend_left_out(b$series)
	if (!is.null(why)) return(why)
	if (no_better) ". The baseline forecast does no better than repeating the last value"
}

#' Why the forecast baseline has no trend
#'
#' The reasons are those of its recipe (see \code{.forecast_baseline_run}). The trend of the training part may go another way
#' than that of all the data, so it is not called the same.
#' @param series the \code{series} of a forecast baseline.
#' @return a sentence, or \code{NULL} when a series has a trend or the series have different reasons.
#' @noRd
.trend_left_out <- function(series) {
	reason <- unique(vapply(series, function(s) {
		if (s$use_trend) "used" else if (!s$found_trend) "none" else "no gain"
	}, ""))
	if (length(reason) != 1L) return(NULL)
	switch(
		reason,
		none = ". The baseline forecast found no trend to use",
		"no gain" = ". The baseline forecast left out the trend of its training part, as validation was no better with it"
	)
}

#' What the forecast baseline's test of the trend says against extending it
#' @inheritParams .trend_caveat
#' @return the end of the trend's statement, or \code{NULL} when the trend was not tested, or not with this result in each
#' series.
#' @noRd
.tested_trend <- function(b, rho) {
	every <- function(test) all(vapply(b$series, function(s) isTRUE(sign(s$trend_slope) == sign(rho)) && isTRUE(test(s)), TRUE))
	if (every(function(s) s$use_trend)) {
		"; but a model with this trend forecasts no better than repeating the last value, so do not extend it"
	} else if (every(function(s) !s$use_trend && s$val_level < s$val_trend)) {
		paste0("; but the baseline forecasts the last part of its training data better without this trend than with it, ",
		       "so do not extend it")
	}
}

.rule_forecast_weak <- function(ctx) {
	b <- .report_forecast_baseline(ctx)
	if (is.null(b)) return(.no_findings())
	m <- b$metrics
	if (!.forecast_weak(m)) return(.no_findings())
	y <- ctx$response
	shift <- .forecast_shift(ctx)
	th <- .agent_thresholds
	r <- b$neighbours$value
	found_trend <- any(vapply(b$series, function(s) s$found_trend, TRUE))
	## Only what the model has can fail to beat the last value
	trend <- "trend" %in% b$features
	season <- !is.na(m$season)
	left_out <- .left_out_seasons(b)
	neither <- if (season && trend) {
		"Neither the season nor the trend beats"
	} else if (season) {
		"The season does not beat"
	} else if (trend) {
		"The trend does not beat"
	} else if (!is.null(left_out)) {
		paste0("The model has no trend and leaves out ", left_out, ", and its mean does not beat")
	} else {
		"The model found neither a season nor a trend to use, and its mean does not beat"
	}
	enough <- paste("by", .pct(th$forecast_weak_skill), "or more")
	neither <- paste(neither, "repeating the last value", enough)
	## The jump can hide a season from the baseline, which then has not tried it
	if (length(shift$periods) && is.na(m$season) && is.null(left_out)) {
		neither <- paste("The baseline, which found no season in its training data, does not beat repeating the last value", enough)
	}
	.finding(
		"baseline", "forecast_weak", .score("forecast_weak"),
		## Not beating the last value makes no random walk: values that vary around one level do so whenever their last is near it
		paste0(neither, if (!is.null(shift)) {
			paste0(": forecast ", y, " from its values since the jump, or from other columns")
		} else if (y %in% names(.coded_values(ctx))) {
			## Codes for missing make any series look like one of these; coded_missing asks for another run
			NULL
		} else if (!length(b$features) && !found_trend && is.null(left_out) && isTRUE(abs(r) <= min(th$forecast_unrelated, b$neighbours$edge))) {
			paste0(": ", y, " varies around a constant average", if (m$n_series > 1L) " in each series",
			       ", and its values show no relation to the ones before; forecast it from that average or from other columns")
		} else if (isTRUE(r >= th$forecast_walk) && isTRUE(m$mae_last < th$forecast_walk_error * m$mae_mean) &&
			## Growth has such neighbours too, but its changes are related, or go back and forth
			isTRUE(abs(b$neighbours$change) <= max(th$forecast_unrelated, b$neighbours$edge))) {
			paste0(": ", y, " behaves close to a random walk at this horizon; forecast it from its recent values or from other columns")
		}, "."),
		list(skill_model = signif(m$skill_model, 3), skill_seasonal = signif(m$skill_seasonal, 3), autocorrelation = signif(r, 3)),
		c(y, b$time), call = .baseline_call(ctx)
	)
}

## Section numbers

.numbers_baseline <- function(ctx) {
	if (identical(ctx$goal, "forecast")) {
		b <- .report_forecast_baseline(ctx)
		return(if (is.null(b)) data.frame() else .numbers_forecast_baseline(b))
	}
	b <- .report_baseline(ctx)
	if (is.null(b)) return(data.frame())
	m <- b$metrics
	if (!isTRUE(ctx$values)) b$recipe$action <- .without_levels(b$recipe$action)
	tested <- ifelse(is.na(b$importance$p_adjusted), "not tested", paste("p_adjusted =", signif(b$importance$p_adjusted, 3)))
	with <- vapply(b$importance$feature, function(f) paste0(c("", .adds_up_with(b, f)), collapse = "; "), "")
	.baseline_table(
		.baseline_part("metric", names(m), unlist(m, use.names = FALSE), rep(NA_character_, length(m))),
		.baseline_part("metric", "p_value", b$p_value, NA_character_),
		.baseline_part("importance", b$importance$feature, b$importance$importance, paste0(tested, with)),
		.baseline_part("recipe", b$recipe$column, rep(NA_real_, nrow(b$recipe)), b$recipe$action)
	)
}

#' The forecast baseline's numbers
#' @noRd
.numbers_forecast_baseline <- function(b) {
	m <- b$metrics
	numeric <- setdiff(names(m), "season")
	.baseline_table(
		.baseline_part("metric", names(m), c(unlist(m[numeric], use.names = FALSE), NA_real_)[match(names(m), c(numeric, "season"))],
		               ifelse(names(m) == "season", m$season, NA_character_)),
		.baseline_part("importance", b$importance$feature, b$importance$importance, rep(NA_character_, nrow(b$importance))),
		.baseline_part("recipe", b$recipe$column, rep(NA_real_, nrow(b$recipe)), b$recipe$action)
	)
}

#' Rows of the baseline's table
#' @noRd
.baseline_part <- function(part, name, value, detail) {
	data.frame(part = rep(part, length(name)), name = name, value = value, detail = detail)
}

#' The baseline's table
#' @param \dots its parts, from \code{.baseline_part}.
#' @return a data.frame that prints each value by itself: \code{print.data.frame} gives a column one format, in which a p-value
#' of 1e-200 turns a count into 2.3e+03.
#' @noRd
.baseline_table <- function(...) {
	out <- rbind(...)
	class(out) <- c("de_agent_numbers", "data.frame")
	out
}

#' Print the baseline's table
#' @param x a \code{de_agent_numbers}.
#' @param \dots arguments to \code{print.data.frame}.
#' @return \code{x}, invisibly.
#' @noRd
#' @export
print.de_agent_numbers <- function(x, ...) {
	table <- as.data.frame(x)
	.with_point({
		if (is.numeric(table[["value"]])) table$value <- vapply(table$value, .value_text, "")
		print(table, ...)
	})
	invisible(x)
}
