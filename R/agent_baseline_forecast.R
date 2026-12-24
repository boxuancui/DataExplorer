## The baseline of the forecast goal: three yardsticks over a time-based holdout (see agent_baseline)

#' The seasons the forecast baseline knows
#' @noRd
.forecast_season_info <- data.frame(
	period = c("hour", "weekday", "month"),
	label = c("hour of day", "weekday", "month"),
	column = c("hour", "weekday", "month"),
	## The length of the season in days: a year is 12 months, a little under 365 days so that month n - 12 falls out
	days = c(1, 7, 360),
	word = c("day", "week", "year"),
	stringsAsFactors = FALSE
)

#' Season index of each time
#' @param x times.
#' @param period "hour", "weekday" or "month".
#' @return an integer vector.
#' @noRd
.season_index <- function(x, period) {
	lt <- as.POSIXlt(x)
	switch(period, hour = lt$hour, weekday = lt$wday, month = lt$mon)
}

#' Time in days
#' @noRd
.time_days <- function(x) as.numeric(x) / (if (inherits(x, "POSIXt")) 86400 else 1)

#' A series cut into training and holdout
#' @param x times, with the series' rows (any order).
#' @param y the response.
#' @return a list with \code{x} (distinct times, sorted), \code{t} (the same in days), \code{y} (the mean response at
#' each), \code{n} and \code{n_test}.
#' @noRd
.forecast_series <- function(x, y) {
	ord <- order(x)
	x <- x[ord]
	y <- y[ord]
	group <- cumsum(c(TRUE, diff(as.numeric(x)) != 0))
	first <- !duplicated(group)
	y <- as.vector(tapply(y, group, mean))
	x <- x[first]
	n <- length(x)
	list(x = x, t = .time_days(x), y = y, n = n, n_test = as.integer(round(.agent_thresholds$forecast_holdout * n)))
}

#' Fit the trend + season model on one series and score all the yardsticks
#' @param s a series from \code{.forecast_series}.
#' @param seasons the periods to use as terms ("hour", "weekday", "month").
#' @param season the strongest period, or \code{NA}.
#' @param trend may the model have a trend, being beyond chance in the training part?
#' @return a list with the mean absolute errors, the model, the term increases and the holdout's span.
#' @noRd
.forecast_score_series <- function(s, seasons, season, trend = TRUE) {
	n <- s$n
	test <- (n - s$n_test + 1L):n
	train <- seq_len(n - s$n_test)
	t0 <- s$t[1L]
	feats <- data.frame(t = s$t - t0)
	for (p in seasons) feats[[p]] <- factor(.season_index(s$x, p))
	fit_mae <- function(used, tr, te) {
		## A season term needs 2 levels in the rows it is fitted on
		keep <- setdiff(used, "trend")
		keep <- keep[vapply(keep, function(p) nlevels(droplevels(feats[[p]][tr])) >= 2L, TRUE)]
		rhs <- c(if ("trend" %in% used) "t", keep)
		if (!length(rhs)) rhs <- "1"
		d <- feats[tr, , drop = FALSE]
		for (p in keep) d[[p]] <- droplevels(d[[p]])
		d$y <- s$y[tr]
		model <- stats::lm(stats::as.formula(paste("y ~", paste(rhs, collapse = " + "))), data = d)
		new <- feats[te, , drop = FALSE]
		for (p in keep) {
			lv <- levels(d[[p]])
			f <- factor(as.character(new[[p]]), levels = lv)
			f[is.na(f)] <- names(sort(-table(d[[p]]), method = "radix"))[1L]
			new[[p]] <- f
		}
		pred <- suppressWarnings(stats::predict(model, newdata = new))
		list(model = model, mae = mean(abs(s$y[te] - pred)), terms = c(if ("trend" %in% used) "trend", keep))
	}
	## The form is chosen on the training part alone: its last 20% validates a model with and one without the trend,
	## both fitted on the rest; too short a rest and the trend is left out
	th <- .agent_thresholds
	n_val <- as.integer(round(th$forecast_holdout * length(train)))
	inner <- train[seq_len(length(train) - n_val)]
	validation <- setdiff(train, inner)
	long_enough <- if (is.na(season)) {
		length(inner) >= th$forecast_min_train
	} else {
		diff(range(s$t[inner])) >= th$forecast_train_seasons * .forecast_season_info$days[match(season, .forecast_season_info$period)]
	}
	val_trend <- val_level <- trend_slope <- NA_real_
	use_trend <- FALSE
	if (trend && n_val >= 1L && long_enough) {
		checked <- fit_mae(c("trend", seasons), inner, validation)
		val_trend <- checked$mae
		trend_slope <- stats::coef(checked$model)[["t"]]
		val_level <- fit_mae(seasons, inner, validation)$mae
		use_trend <- isTRUE(val_trend < val_level)
	}
	full <- fit_mae(c(if (use_trend) "trend", seasons), train, test)
	if (use_trend) trend_slope <- stats::coef(full$model)[["t"]]
	terms <- full$terms
	y_test <- s$y[test]
	mae <- function(p) mean(abs(y_test - p))
	seasonal <- NA_real_
	if (!is.na(season)) {
		info <- .forecast_season_info[match(season, .forecast_season_info$period), ]
		last_t <- s$t[max(train)]
		window <- train[s$t[train] > last_t - info$days]
		by_index <- tapply(s$y[window], .season_index(s$x[window], season), mean)
		pred <- unname(by_index[as.character(.season_index(s$x[test], season))])
		pred[is.na(pred)] <- mean(s$y[window])
		seasonal <- mae(pred)
	}
	increase <- vapply(terms, function(term) fit_mae(setdiff(terms, term), train, test)$mae - full$mae, 0)
	list(
		mae_last = mae(rep(s$y[max(train)], length(test))), mae_seasonal = seasonal, mae_model = full$mae,
		mae_mean = mae(rep(mean(s$y[train]), length(test))), increase = increase, model = full$model,
		use_trend = use_trend, val_trend = val_trend, val_level = val_level, trend_slope = trend_slope,
		n_train = length(train), n_test = length(test), horizon = s$t[n] - s$t[test[1L]],
		train_time = s$t[train], test_time = s$t[test]
	)
}

#' Test a series' trend on its training part
#' @param s a series from \code{.forecast_series}.
#' @param seasons the periods tested, whose means are taken out first so that a season does not hide the trend.
#' @return the p-value of the Spearman correlation with time.
#' @noRd
.p_trend <- function(s, seasons) {
	train <- seq_len(s$n - s$n_test)
	y <- s$y[train]
	for (p in seasons) y <- y - stats::ave(y, .season_index(s$x[train], p))
	.p_spearman(y, s$t[train])
}

#' The forecast baseline
#'
#' See \code{agent_baseline}, \code{goal = "forecast"}.
#' @param ctx the report's context (see \code{.agent_context}) with a numeric response.
#' @param time the time column, or \code{NULL} for the first one \code{.time_columns} finds.
#' @param seed kept in the result; nothing is drawn at random.
#' @return a \code{de_agent_baseline} of type "forecast". Stops, with a condition of class \code{baseline_none},
#' when no series qualifies.
#' @noRd
.forecast_baseline_run <- function(ctx, time = NULL, seed = 1L) {
	th <- .agent_thresholds
	y <- ctx$response
	if (is.null(.forecast_response(ctx))) {
		stop("agent_baseline(goal = \"forecast\") needs a numeric response: ", y, call. = FALSE)
	}
	tc <- .time_columns(ctx)
	if (is.null(tc)) stop("agent_baseline(goal = \"forecast\") needs a date or date-time column.", call. = FALSE)
	if (is.null(time)) time <- tc$feature[1L]
	dt <- ctx$dt
	x <- dt[[time]]
	yv <- as.numeric(dt[[y]])
	k <- .series_key(ctx)
	key <- if (is.null(k)) character() else k$key
	usable <- list(is.finite(yv), is.finite(as.numeric(x)))
	ok <- usable[[1L]] & usable[[2L]]
	sid <- rep(1L, length(x))
	if (length(key)) {
		parts <- lapply(key, function(col) as.character(dt[[col]]))
		keyed <- lapply(parts, function(p) !is.na(p))
		usable <- c(usable, keyed)
		ok <- ok & Reduce(`&`, keyed)
		label <- do.call(paste, c(lapply(parts, function(p) p[ok]), sep = "\r"))
		sid <- rep(NA_integer_, length(x))
		sid[ok] <- match(label, unique(label))
	}
	rows_dropped <- sum(!ok)
	dropped_for <- c(y, time, key)[!vapply(usable, all, TRUE)]
	counts <- table(sid[ok])
	counts <- counts[order(-as.integer(counts), as.integer(names(counts)))]
	ids <- as.integer(names(counts))
	skipped <- character()
	if (length(ids) > th$forecast_max_series) {
		skipped <- c(skipped, rep(paste0("not among the ", th$forecast_max_series, " series with the most rows"),
		                          length(ids) - th$forecast_max_series))
		ids <- ids[seq_len(th$forecast_max_series)]
	}
	series <- lapply(ids, function(i) {
		rows <- which(ok & sid == i)
		.forecast_series(x[rows], yv[rows])
	})
	enough <- vapply(series, function(s) s$n_test >= th$forecast_min_holdout, TRUE)
	skipped <- c(skipped, rep(paste0("fewer than ", th$forecast_min_holdout, " holdout points"), sum(!enough)))
	series <- series[enough]
	none <- function(why) {
		stop(structure(class = c("baseline_none", "error", "condition"), list(
			message = paste0("agent_baseline(goal = \"forecast\") has no series with enough data: ", why, "."), call = NULL
		)))
	}
	if (!length(series)) {
		none(if (any(is.finite(yv))) paste(unique(skipped), collapse = "; ") else "the response has no finite values")
	}

	## The season: the strongest the existing detector finds in the training rows (each series around its own mean)
	train_of <- function(s) seq_len(s$n - s$n_test)
	px <- do.call(c, lapply(series, function(s) s$x[train_of(s)]))
	py <- unlist(lapply(series, function(s) s$y[train_of(s)] - mean(s$y[train_of(s)])))
	steps <- vapply(series, function(s) stats::median(diff(s$t[train_of(s)])), 0)
	span <- diff(range(.time_days(px)))
	found <- .detect_seasons(px, py, NA, span, stats::median(steps), length(series) - 1)
	## The seasons and each series' trend are one family of tests, as in the report's trend and seasonality rules
	p <- .adjust_p(c(found$p, vapply(series, .p_trend, 0, seasons = found$period)))
	found$p_adjusted <- p[seq_len(nrow(found))]
	trends <- .beyond_chance(p[nrow(found) + seq_along(series)])
	found <- .clear_seasons(found)
	seasons <- found$period
	season <- if (nrow(found)) found$period[which.max(found$share)] else NA_character_
	period_days <- if (is.na(season)) NA_real_ else .forecast_season_info$days[match(season, .forecast_season_info$period)]
	need <- function(s) {
		span_train <- diff(range(s$t[train_of(s)]))
		if (is.na(season)) length(train_of(s)) >= th$forecast_min_train else span_train >= th$forecast_train_seasons * period_days
	}
	long <- vapply(series, need, TRUE)
	skipped <- c(skipped, rep(
		if (is.na(season)) paste0("fewer than ", th$forecast_min_train, " training points")
		else paste0("fewer than ", th$forecast_train_seasons, " full seasons of training data"),
		sum(!long)
	))
	series <- series[long]
	trends <- trends[long]
	if (!length(series)) none(paste(unique(skipped), collapse = "; "))

	scored <- Map(function(s, trend) .forecast_score_series(s, seasons, season, trend), series, trends)
	w <- vapply(scored, function(r) r$n_test, 0)
	wmean <- function(f) stats::weighted.mean(vapply(scored, function(r) r[[f]], 0), w)
	mae_last <- wmean("mae_last")
	mae_seasonal <- if (is.na(season)) NA_real_ else wmean("mae_seasonal")
	mae_model <- wmean("mae_model")
	skill <- function(m) if (is.na(m) || !is.finite(mae_last) || mae_last == 0) NA_real_ else 1 - m / mae_last
	metrics <- data.frame(
		mae_last = mae_last, mae_seasonal = mae_seasonal, mae_model = mae_model, mae_mean = wmean("mae_mean"),
		skill_seasonal = skill(mae_seasonal), skill_model = skill(mae_model), n_train = sum(vapply(scored, function(r) r$n_train, 0L)),
		n_test = sum(vapply(scored, function(r) r$n_test, 0L)), n_series = length(scored),
		season = if (is.na(season)) NA_character_ else .forecast_season_info$label[match(season, .forecast_season_info$period)],
		horizon = wmean("horizon"), stringsAsFactors = FALSE
	)
	metrics$n_train <- as.integer(metrics$n_train)
	metrics$n_test <- as.integer(metrics$n_test)
	metrics$n_series <- as.integer(metrics$n_series)

	## Importance: the rise in holdout error when a term is dropped, summed over the series (weighted), as shares
	label_of <- function(term) if (term == "trend") "trend" else .forecast_season_info$label[match(term, .forecast_season_info$period)]
	all_terms <- unique(unlist(lapply(scored, function(r) names(r$increase))))
	all_terms <- c(if ("trend" %in% all_terms) "trend", intersect(.forecast_season_info$period, all_terms))
	rise <- vapply(all_terms, function(term) {
		sum(vapply(scored, function(r) if (term %in% names(r$increase)) max(r$increase[[term]], 0) else 0, 0) * w) / sum(w)
	}, 0)
	## A model of a single term gives that term all the gain
	share <- if (length(rise) == 1L) 1 else if (sum(rise) > 0) rise / sum(rise) else rise
	importance <- data.frame(feature = vapply(all_terms, label_of, ""), importance = unname(share), stringsAsFactors = FALSE)
	importance <- importance[order(-importance$importance, seq_len(nrow(importance))), , drop = FALSE]
	rownames(importance) <- NULL

	recipe <- data.frame(column = time, action = "time column: rows with the same time are averaged within a series", stringsAsFactors = FALSE)
	if (length(key)) {
		recipe <- rbind(recipe, data.frame(
			column = paste(key, collapse = ", "), stringsAsFactors = FALSE,
			action = paste0("series key: ", length(scored), " series scored separately (at most the ", th$forecast_max_series,
			                " with the most rows)")
		))
	}
	recipe <- rbind(recipe, data.frame(
		column = y, stringsAsFactors = FALSE,
		action = paste0("holdout: the last ", .pct(th$forecast_holdout), " of the time points of each series; the rest trains")
	))
	## The chosen form, from the validation on the training part
	used_trend <- vapply(scored, function(r) r$use_trend, TRUE)
	checked <- vapply(scored, function(r) !is.na(r$val_trend), TRUE)
	season_terms <- intersect(.forecast_season_info$period, all_terms)
	without <- if (length(season_terms)) "season only" else "level only"
	val <- if (any(checked)) {
		paste0("validation MAE ", .num(stats::weighted.mean(vapply(scored[checked], function(r) r$val_trend, 0), w[checked])),
		       " with it vs ", .num(stats::weighted.mean(vapply(scored[checked], function(r) r$val_level, 0), w[checked])),
		       " without")
	} else if (!any(trends)) {
		"no trend beyond chance in the training part"
	} else {
		"the training part is too short to validate it"
	}
	choice <- if (all(used_trend)) {
		paste0("model: ", paste(c("trend", vapply(season_terms, label_of, "")), collapse = " + "), " (trend kept: ", val, ")")
	} else if (!any(used_trend)) {
		paste0("model: ", without, " (trend left out: ", val, ")")
	} else {
		paste0("model: trend kept in ", sum(used_trend), " of ", length(scored), " series (", val, ")")
	}
	recipe <- rbind(recipe, data.frame(column = "model", action = choice, stringsAsFactors = FALSE))
	if (any(used_trend)) recipe <- rbind(recipe, data.frame(column = "trend", action = "numeric time in days", stringsAsFactors = FALSE))
	for (p in season_terms) {
		recipe <- rbind(recipe, data.frame(
			column = label_of(p), action = "season term: a factor with a level for each one in training", stringsAsFactors = FALSE
		))
	}
	if (length(skipped)) {
		tab <- table(skipped)
		recipe <- rbind(recipe, data.frame(
			column = if (length(key)) paste(key, collapse = ", ") else time, stringsAsFactors = FALSE,
			action = paste0(as.integer(tab), " series skipped: ", names(tab))
		))
	}
	rownames(recipe) <- NULL

	structure(list(
		type = "forecast", model = lapply(scored, `[[`, "model"), metrics = metrics, importance = importance, recipe = recipe,
		rows_dropped = as.integer(rows_dropped), dropped_for = dropped_for,
		seed = seed, split = "time-based: the last 20% of each series",
		response = y, features = vapply(all_terms, label_of, ""), time = time, key = key,
		series = lapply(scored, function(r) r[c("n_train", "n_test", "mae_last", "mae_seasonal", "mae_model", "mae_mean",
		                                         "train_time", "test_time", "use_trend", "val_trend", "val_level",
		                                         "trend_slope")]),
		positive = NULL, majority = NULL, note = NULL, has_date = TRUE
	), class = "de_agent_baseline")
}

#' The forecast baseline of \code{agent_baseline(goal = "forecast")}
#'
#' Builds the context the report would have (the series key and the time column are found as it does) and fits.
#' @param dt a plottable data.table.
#' @param response the response's name.
#' @param time the time column, or \code{NULL}.
#' @param seed see \code{.forecast_baseline_run}.
#' @noRd
.forecast_baseline_standalone <- function(dt, response, time, seed) {
	if (!is.null(time)) {
		time <- .check_shown_column(dt, time, "time")
		if (!.is_date(dt[[time]])) stop("agent_baseline(goal = \"forecast\") needs `time` to be a date or date-time column.", call. = FALSE)
		## Other date columns are not candidates for the time column
		others <- setdiff(names(dt)[vapply(dt, .is_date, TRUE)], c(time, response))
		if (length(others)) dt <- dt[, setdiff(names(dt), others), with = FALSE]
	}
	ctx <- .agent_context(dt, .col_meta(dt), response, "forecast", TRUE, "data", list())
	.forecast_baseline_run(ctx, time, seed)
}

#' Print a forecast baseline
#' @noRd
.print_forecast_baseline <- function(x) {
	m <- x$metrics
	cat("Baseline forecast of ", .one_line(x$response), " by ", .one_line(x$time), " (", x$split, ")\n\n", sep = "")
	cat("Metrics on ", .n_of(m$n_test, "held-out point"), " (", m$n_train, " to train), ", m$n_series, " series\n", sep = "")
	season <- m$season
	m <- m[setdiff(names(m), c("n_train", "n_test", "season"))]
	print(data.frame(lapply(m, function(v) signif(v, 3))), row.names = FALSE)
	cat("Season: ", if (is.na(season)) "none" else season, "\n", sep = "")
	cat("\nShare of what the model gains over its parts\n")
	top <- x$importance
	top$importance <- signif(top$importance, 3)
	print(top, row.names = FALSE)
	cat("\nRecipe\n")
	print(x$recipe, row.names = FALSE)
	invisible(x)
}

## Rules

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
	b <- ctx$memo("forecast_baseline", function() {
		tryCatch(
			.forecast_baseline_run(ctx, .time_columns(ctx)$feature[1L]),
			error = function(e) structure(list(message = conditionMessage(e)), class = "baseline_error")
		)
	})
	if (inherits(b, "baseline_error")) {
		ctx$skip("baseline", b$message)
		return(NULL)
	}
	b
}

#' Do the forecast baseline rules run?
#' @noRd
.when_forecast_baseline <- function(ctx) .when_forecast(ctx)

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

.rule_forecast_baseline <- function(ctx) {
	b <- .report_forecast_baseline(ctx)
	if (is.null(b)) return(.no_findings())
	m <- b$metrics
	y <- ctx$response
	form <- .model_form(b$features)
	## Each series chooses for itself whether to have a trend
	trends <- vapply(b$series, function(s) isTRUE(s$use_trend), TRUE)
	partly <- if (any(trends) && !all(trends)) paste(sum(trends), "of", length(trends))
	jump <- .jump_note(b, .forecast_shift(ctx), y)
	pct <- function(s) paste0(.pct(abs(s)), if (s < 0) " worse" else " better")
	period <- if (is.na(m$season)) NA_character_ else .forecast_season_info$word[match(m$season, .forecast_season_info$label)]
	statement <- paste0(
		"Over the last 20% of the time points (", .days(m$horizon), if (m$n_series > 1L) paste0(", per series across ", m$n_series, " series"),
		"), ", form, " model", if (length(partly)) paste0(" (the trend in ", partly, " series)"), " forecasts ", y, " with mean absolute error ", .num(m$mae_model), ", vs ", .num(m$mae_last),
		" repeating the last value",
		if (!is.na(period)) paste0(", and ", .num(m$mae_seasonal), " repeating the last ", period),
		if (is.na(m$skill_model)) "." else paste0(": ", pct(m$skill_model), " than the last value."),
		.dropped_note(b), if (!is.null(jump)) paste0(" ", jump)
	)
	evidence <- as.list(m)
	## Counts stay whole; the rest is rounded
	evidence <- lapply(evidence, function(v) if (is.numeric(v) && !is.integer(v)) signif(v, 3) else v)
	if (b$rows_dropped > 0L) evidence$rows_dropped <- b$rows_dropped
	## The rows left out may be those without a series key
	.finding("baseline", "forecast_baseline", 0.9, statement, evidence, c(y, b$time, b$key), call = .forecast_baseline_call(ctx))
}

.rule_forecast_drivers <- function(ctx) {
	b <- .report_forecast_baseline(ctx)
	## With no gain over the last value there is nothing to attribute, and shares of a weak gain are noise
	if (is.null(b) || !isTRUE(b$metrics$skill_model > 0) || .forecast_weak(b$metrics)) return(.no_findings())
	t <- b$importance
	## Beside a jump, what the trend adds is the jump's
	if (!is.null(.forecast_shift(ctx))) t <- t[t$feature != "trend", , drop = FALSE]
	t <- utils::head(t, 3L)
	t <- t[t$importance >= .agent_thresholds$forecast_driver_share, , drop = FALSE]
	.per_row(t, function(i) {
		.finding(
			"baseline", "forecast_drivers", 0.5 + 0.4 * t$importance[i],
			paste0(t$feature[i], " carries ", .pct(t$importance[i]), " of what the forecast model gains over its parts."),
			list(importance = signif(t$importance[i], 3)), c(ctx$response, b$time), call = .forecast_baseline_call(ctx)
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
#' @param b the report's forecast baseline, or \code{NULL}.
#' @param rho the trend's Spearman correlation.
#' @return the end of the trend's statement, or \code{NULL}.
#' @noRd
.trend_caveat <- function(b, rho) {
	if (is.null(b) || !.forecast_weak(b$metrics) || b$metrics$skill_model > 0) return(NULL)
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
	## Only what the model has can fail to beat the last value
	trend <- "trend" %in% b$features
	season <- !is.na(m$season)
	neither <- if (season && trend) {
		"Neither the season nor the trend beats"
	} else if (season) {
		"The season does not beat"
	} else if (trend) {
		"The trend does not beat"
	} else {
		"The model found neither a season nor a trend to use, and its mean does not beat"
	}
	neither <- paste(neither, "repeating the last value by 10% or more: ")
	## The jump can hide a season from the baseline, which then has not tried it
	if (length(shift$periods) && is.na(m$season)) {
		neither <- paste("The baseline, which found no season in its training data, does not beat repeating the last value by",
		                 "10% or more: ")
	}
	.finding(
		"baseline", "forecast_weak", 0.7,
		if (is.null(shift)) {
			paste0(neither, y, " behaves close to a random walk at this horizon; forecast it from its recent values or from ",
			       "other columns.")
		} else {
			paste0(neither, "forecast ", y, " from its values since the jump, or from other columns.")
		},
		list(skill_model = signif(m$skill_model, 3), skill_seasonal = signif(m$skill_seasonal, 3)),
		c(y, b$time), call = .forecast_baseline_call(ctx)
	)
}

#' The forecast baseline findings' call
#' @noRd
.forecast_baseline_call <- function(ctx) {
	paste0("DataExplorer::agent_baseline(", ctx$data_expr, ", ", .code_text(.exact_names(ctx$dt, ctx$response)), ", goal = \"forecast\")")
}

#' The forecast baseline's numbers
#' @noRd
.numbers_forecast_baseline <- function(b) {
	m <- b$metrics
	part <- .baseline_part
	numeric <- setdiff(names(m), "season")
	.baseline_table(
		part("metric", names(m), c(unlist(m[numeric], use.names = FALSE), NA_real_)[match(names(m), c(numeric, "season"))],
		     ifelse(names(m) == "season", m$season, NA_character_)),
		part("importance", b$importance$feature, b$importance$importance, rep(NA_character_, nrow(b$importance))),
		part("recipe", b$recipe$column, rep(NA_real_, nrow(b$recipe)), b$recipe$action)
	)
}
