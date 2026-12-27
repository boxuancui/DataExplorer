## The baseline of the forecast goal: three yardsticks over a time-based holdout (see agent_baseline). Its rules are in
## agent_rules_baseline.R.

#' The seasons the forecast baseline knows
#' @noRd
.forecast_season_info <- data.frame(
	period = c("hour", "weekday", "month"),
	label = c("hour of day", "weekday", "month"),
	## The length of the season in days: a year is 12 months, a little under 365 days so that month n - 12 falls out
	days = c(1, 7, 360),
	word = c("day", "week", "year"),
	adjective = c("daily", "weekly", "yearly")
)

#' A series cut into training and holdout
#' @param x times, with the series' rows (any order).
#' @param y the response.
#' @return a list with \code{x} (distinct times, sorted), \code{t} (the same in days), \code{y} (the mean response at
#' each), \code{n}, \code{n_test} and \code{rows}, how many were averaged.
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
	list(x = x, t = .time_days(x), y = y, n = n, n_test = as.integer(round(.agent_thresholds$forecast_holdout * n)), rows = length(ord))
}

#' How far does each value follow the one before?
#' @param values a list with the training values of each series, in time order.
#' @return a list with the autocorrelation of neighbouring values (\code{value}) and that of the changes between them
#' (\code{change}), over all the series and corrected for their length (\code{NA} when none varies), and \code{edge}, how
#' far from 0 they can be by chance.
#' @noRd
.neighbour_relation <- function(values) {
	correlation <- function(values) {
		## Each series around its own mean, and none counting for more for its scale
		values <- lapply(values, function(v) {
			v <- .near_one(v - mean(v))
			v / max(sqrt(sum(v^2)), 1e-300)
		})
		left <- sum(unlist(values)^2)
		if (left <= 0) return(NA_real_)
		r <- sum(vapply(values, function(v) sum(v[-1L] * v[-length(v)]), 0)) / left
		min(1, .unbiased_autocorrelation(r, mean(lengths(values))))
	}
	list(value = correlation(values), change = correlation(lapply(values, diff)), edge = 2 / sqrt(sum(lengths(values))))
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
		list(model = .without_frame(model), mae = mean(abs(s$y[te] - pred)), terms = c(if ("trend" %in% used) "trend", keep))
	}
	## The form is chosen on the training part alone: its last part (forecast_holdout) validates a model with and one without the trend,
	## both fitted on the rest. That is over 1.5 of the longest season, enough to tell a trend from the season: leaving the trend out
	## of a growing series costs far more than a rough estimate of it
	n_val <- as.integer(round(.agent_thresholds$forecast_holdout * length(train)))
	inner <- train[seq_len(length(train) - n_val)]
	validation <- setdiff(train, inner)
	val_trend <- val_level <- trend_slope <- NA_real_
	use_trend <- FALSE
	if (trend) {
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
		found_trend = trend, use_trend = use_trend, val_trend = val_trend, val_level = val_level, trend_slope = trend_slope,
		n_train = length(train), n_test = length(test), rows = s$rows, horizon = s$t[n] - s$t[test[1L]],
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
#' @param seed kept in the result; nothing is drawn at random.
#' @return a \code{de_agent_baseline} of type "forecast". Stops when no series qualifies.
#' @noRd
.forecast_baseline_run <- function(ctx, seed = 1L) {
	th <- .agent_thresholds
	y <- ctx$response
	if (is.null(.forecast_response(ctx))) {
		stop("agent_baseline(goal = \"forecast\") needs a numeric response: ", y, call. = FALSE)
	}
	tc <- .time_columns(ctx)
	if (is.null(tc)) stop("agent_baseline(goal = \"forecast\") needs a date or date-time column.", call. = FALSE)
	time <- tc$feature[1L]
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
		## In the order of the keys, so that the order of the rows does not choose which series are scored
		sid[ok] <- match(label, sort(unique(label), method = "radix"))
	}
	rows_dropped <- sum(!ok)
	dropped_for <- c(y, time, key)[!vapply(usable, all, TRUE)]
	counts <- table(sid[ok])
	counts <- counts[order(-as.integer(counts), as.integer(names(counts)))]
	ids <- as.integer(names(counts))
	series_total <- length(ids)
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
	ids <- ids[enough]
	none <- function(why) {
		stop("agent_baseline(goal = \"forecast\") has no series with enough data: ", why, ".", call. = FALSE)
	}
	if (!length(series)) {
		none(if (!any(is.finite(yv))) {
			"the response has no finite values"
		} else if (!any(ok)) {
			paste0(.join_words(c("the response", if (any(usable[[1L]] & usable[[2L]])) c(time, key) else time)),
			       " are never present in the same row")
		} else {
			paste(unique(skipped), collapse = "; ")
		})
	}

	## The season: the strongest the existing detector finds in the training rows
	train_of <- function(s) seq_len(s$n - s$n_test)
	px <- do.call(c, lapply(series, function(s) s$x[train_of(s)]))
	py <- unlist(lapply(series, function(s) s$y[train_of(s)]))
	of <- rep(seq_along(series), vapply(series, function(s) length(train_of(s)), 0L))
	steps <- vapply(series, function(s) stats::median(diff(s$t[train_of(s)])), 0)
	span <- diff(range(.time_days(px)))
	found <- .detect_seasons(px, py, NA, span, stats::median(steps), series = of)
	## The seasons and each series' trend are one family of tests, as in the report's trend and seasonality rules
	## A series too short for a season is tested and scored without it: a season seen once takes the trend with it
	days <- .forecast_season_info$days[match(found$period, .forecast_season_info$period)]
	seasons <- lapply(series, function(s) found$period[diff(range(s$t[train_of(s)])) >= th$forecast_train_seasons * days])
	p <- .adjust_p(c(found$p, unlist(Map(.p_trend, series, seasons))))
	found$p_adjusted <- p[seq_len(nrow(found))]
	trends <- .beyond_chance(p[nrow(found) + seq_along(series)])
	found <- .clear_seasons(found)
	seasons <- lapply(seasons, intersect, found$period)
	too_short <- vapply(found$period, function(p) sum(!vapply(seasons, function(own) p %in% own, TRUE)), 0L)
	left_out <- found$period[too_short == length(series)]
	found <- found[too_short < length(series), , drop = FALSE]
	season <- if (nrow(found)) found$period[which.max(found$share)] else NA_character_
	## For lone_values: were they among the rows scored?
	ctx$memo("forecast_rows", function() which(ok & sid %in% ids))

	scored <- Map(function(s, own, trend) {
		.forecast_score_series(s, own, if (season %in% own) season else NA_character_, trend)
	}, series, seasons, trends)
	w <- vapply(scored, function(r) r$n_test, 0)
	seasonal <- vapply(scored, function(r) !is.na(r$mae_seasonal), TRUE)
	wmean <- function(f, of = TRUE) stats::weighted.mean(vapply(scored[of], function(r) r[[f]], 0), w[of])
	mae_seasonal <- if (any(seasonal)) wmean("mae_seasonal", seasonal) else NA_real_
	mae_model <- wmean("mae_model")
	skill <- function(m, mae_last) {
		if (is.na(m) || !is.finite(mae_last) || mae_last == 0) return(NA_real_)
		s <- 1 - m / mae_last
		## The same but for rounding errors
		if (abs(s) < 1e-10) 0 else s
	}
	metrics <- data.frame(
		mae_last = wmean("mae_last"), mae_seasonal = mae_seasonal, mae_model = mae_model, mae_mean = wmean("mae_mean"),
		skill_seasonal = if (any(seasonal)) skill(mae_seasonal, wmean("mae_last", seasonal)) else NA_real_,
		skill_model = skill(mae_model, wmean("mae_last")), n_train = sum(vapply(scored, function(r) r$n_train, 0L)),
		n_test = sum(vapply(scored, function(r) r$n_test, 0L)), n_series = length(scored),
		season = if (is.na(season)) NA_character_ else .forecast_season_info$label[match(season, .forecast_season_info$period)],
		horizon = wmean("horizon")
	)

	## Importance: the rise in holdout error when a term is dropped, summed over the series (weighted), as shares
	label_of <- function(term) if (term == "trend") "trend" else .forecast_season_info$label[match(term, .forecast_season_info$period)]
	all_terms <- unique(unlist(lapply(scored, function(r) names(r$increase))))
	all_terms <- c(if ("trend" %in% all_terms) "trend", intersect(.forecast_season_info$period, all_terms))
	rise <- vapply(all_terms, function(term) {
		sum(vapply(scored, function(r) if (term %in% names(r$increase)) max(r$increase[[term]], 0) else 0, 0) * w) / sum(w)
	}, 0)
	## A model of a single term gives that term all the gain
	share <- if (length(rise) == 1L) 1 else if (sum(rise) > 0) rise / sum(rise) else rise
	importance <- data.frame(feature = vapply(all_terms, label_of, ""), importance = unname(share))
	importance <- importance[order(-importance$importance, seq_len(nrow(importance))), , drop = FALSE]
	rownames(importance) <- NULL

	recipe <- data.frame(column = time, action = "time column: rows with the same time are averaged within a series")
	if (length(key)) {
		recipe <- rbind(recipe, data.frame(
			column = paste(key, collapse = ", "),
			action = paste0("series key: ", length(scored), " series scored separately (at most the ", th$forecast_max_series,
			                " with the most rows)")
		))
	}
	recipe <- rbind(recipe, data.frame(
		column = y,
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
	} else {
		"no trend beyond chance in the training part"
	}
	choice <- if (all(used_trend)) {
		paste0("model: ", paste(c("trend", vapply(season_terms, label_of, "")), collapse = " + "), " (trend kept: ", val, ")")
	} else if (!any(used_trend)) {
		paste0("model: ", without, " (trend left out: ", val, ")")
	} else {
		paste0("model: trend kept in ", sum(used_trend), " of ", length(scored), " series (", val, ")")
	}
	recipe <- rbind(recipe, data.frame(column = "model", action = choice))
	if (any(used_trend)) recipe <- rbind(recipe, data.frame(column = "trend", action = "numeric time in days"))
	for (p in season_terms) {
		recipe <- rbind(recipe, data.frame(
			column = label_of(p), action = "season term: a factor with a level for each one in training"
		))
	}
	for (p in names(too_short)[too_short > 0L]) {
		recipe <- rbind(recipe, data.frame(column = label_of(p), action = paste0(
			"season left out", if (length(scored) > 1L) paste(" of", too_short[[p]], "of", length(scored), "series"), ": fewer than ",
			th$forecast_train_seasons, " full seasons of training data"
		)))
	}
	if (length(skipped)) {
		tab <- table(skipped)
		recipe <- rbind(recipe, data.frame(
			column = if (length(key)) paste(key, collapse = ", ") else time,
			action = paste0(as.integer(tab), " series skipped: ", names(tab))
		))
	}
	rownames(recipe) <- NULL

	structure(list(
		type = "forecast", model = lapply(scored, `[[`, "model"), metrics = metrics, importance = importance, recipe = recipe,
		rows_dropped = rows_dropped, dropped_for = dropped_for,
		seed = seed, split = paste("time-based: the last", .pct(th$forecast_holdout), "of each series"),
		response = y, features = vapply(all_terms, label_of, ""), time = time, key = key,
		series_total = series_total, left_out = left_out, neighbours = .neighbour_relation(lapply(series, function(s) s$y[train_of(s)])),
		series = lapply(scored, function(r) c(list(terms = vapply(names(r$increase), label_of, "")), r[c("n_train", "n_test", "rows", "mae_last", "mae_seasonal", "mae_model", "mae_mean",
		                                         "train_time", "test_time", "found_trend", "use_trend", "val_trend", "val_level",
		                                         "trend_slope")])),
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
		if (!.isDate(dt[[time]])) stop("agent_baseline(goal = \"forecast\") needs `time` to be a date or date-time column.", call. = FALSE)
		## Other date columns are not candidates for the time column
		others <- setdiff(names(dt)[vapply(dt, .isDate, TRUE)], c(time, response))
		if (length(others)) dt <- dt[, setdiff(names(dt), others), with = FALSE]
	}
	ctx <- .agent_context(dt, .col_meta(dt), response, "forecast", TRUE, "data")
	.forecast_baseline_run(ctx, seed)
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
	## Beside the skill of the model, which is that of all the series
	own <- sum(vapply(x$series, function(s) !is.na(s$mae_seasonal), TRUE))
	cat("Season: ", if (is.na(season)) "none" else season, if (own > 0L && own < m$n_series) {
		paste0(" (mae_seasonal and skill_seasonal are those of the ", own, " of ", m$n_series, " series that have it)")
	}, "\n", sep = "")
	top <- x$importance
	if (!nrow(top)) {
		cat("\nThe model has no parts: it predicts the training average\n")
	} else if (nrow(top) == 1L) {
		cat("\nThe model has one part: ", top$feature, "\n", sep = "")
	} else {
		cat("\nShare of what the model gains over its parts\n")
		top$importance <- signif(top$importance, 3)
		print(top, row.names = FALSE)
	}
	cat("\nRecipe\n")
	print(x$recipe, row.names = FALSE)
}
