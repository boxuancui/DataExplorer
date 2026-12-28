## Rules of the forecast section, and the findings about a jump, which the response section gives too for a date response

#' The numeric response, for trend and seasonality
#' @param ctx the report's context.
#' @return the response's name when it is numeric, else \code{NULL}.
#' @noRd
.forecast_response <- function(ctx) {
	y <- ctx$response
	if (is.null(y) || ctx$meta$kind[match(y, ctx$meta$name)] != "continuous") NULL else y
}

#' The dates table, with the steps within each series
#'
#' When the time column repeats and a column tells its rows apart (see \code{.series_key}), a row of one series would hide the
#' gap of another, so its steps are those within each series. The other date columns keep the steps between their
#' distinct values. Every finding and table about steps and gaps reads this one.
#' @param ctx the report's context.
#' @return the \code{.stats_time} table, or \code{NULL} without a date column.
#' @noRd
.dates_table <- function(ctx) {
	ctx$memo("dates_table", function() {
		t <- .agent_table(ctx, "time", "dates")
		s <- .series_steps(ctx)
		if (is.null(s)) return(t)
		t <- copy(t)
		set(t, match(s$column, t$feature), .step_columns, s$steps[.step_columns])
		t
	})
}

#' The steps of the time column within each series
#' @param ctx the report's context.
#' @return \code{NULL} without a series key, or when the steps within the series have no usual length, as in logs of events:
#' the distinct times then say more. Else a list with \code{column}, the time column, \code{key}, \code{series} (how
#' many), \code{steps} (see \code{.time_steps}) and \code{labels}, a text for each series. Rows without a key are left out.
#' @noRd
.series_steps <- function(ctx) {
	ctx$memo("series_steps", function() {
		k <- .series_key(ctx)
		if (!length(k$key)) return(NULL)
		x <- ctx$dt[[k$column]]
		keys <- ctx$dt[, k$key, with = FALSE]
		ok <- which(is.finite(as.numeric(x)) & stats::complete.cases(keys))
		keys <- keys[ok]
		series <- frankv(keys, ties.method = "dense")
		steps <- .time_steps(x[ok], series)
		if (is.na(steps$n_gaps)) return(NULL)
		first <- keys[match(seq_len(max(series)), series)]
		labels <- lapply(k$key, function(col) {
			text <- as.character(first[[col]])
			blank <- !nzchar(trimws(text))
			text <- .short_level(text)
			text[blank] <- .quote_text(text[blank])
			## A number alone says little
			if (col %in% k$whole) paste(col, text) else text
		})
		list(column = k$column, key = k$key, series = nrow(first), steps = steps,
		     labels = do.call(paste, c(labels, sep = ", ")))
	})
}

#' The gaps of a date column in words
#' @param ctx the report's context.
#' @param t a row of \code{.dates_table} with at least one gap.
#' @return a list with \code{within} (" within the 3 series of origin (most in EWR: 17)", or "" for one series),
#' \code{weekends} (" (51 of them weekends)", or ""), \code{longest}, \code{usual} (the usual step) and \code{evidence}.
#' @noRd
.gap_words <- function(ctx, t) {
	n <- t$n_gaps
	s <- .series_steps(ctx)
	if (!identical(s$column, t$feature)) s <- NULL
	evidence <- list(gaps = n)
	within <- ""
	usual <- paste("step of", .days(t$step_days))
	if (!is.null(s)) {
		gaps <- s$steps$gaps
		most <- max(gaps)
		top <- which(gaps == most)
		out <- s$steps$irregular
		evidence <- c(evidence, list(series = s$series), if (out > 0L) list(series_not_counted = out), list(most_gaps = most))
		where <- if (!isTRUE(ctx$values)) {
			if (n > 1L) paste0("at most ", .count(most), " in one series")
		} else {
			evidence$most_gaps_in <- s$labels[top[1L]]
			if (most == n) {
				paste0(if (n > 1L) "all ", "in ", s$labels[top])
			} else {
				paste0("most in ", s$labels[top[1L]], if (length(top) > 1L) paste0(" and ", .count(length(top) - 1L), " other", if (length(top) > 2L) "s"),
				       ": ", .count(most), if (length(top) > 1L) " each")
			}
		}
		left_out <- if (out > 0L) if (out == 1L) "the other has no usual step" else "the others have no usual step"
		note <- paste(c(where, left_out), collapse = "; ")
		within <- paste0(" within ", if (out > 0L) paste(.count(s$series - out), "of "), "the ", .count(s$series), " series of ", .join_words(s$key),
		                 if (nzchar(note)) paste0(" (", note, ")"))
		## Series of different steps, not months of 30 and 31 days
		range <- s$steps$usual
		if (range[2L] >= .agent_thresholds$gap_steps * range[1L]) {
			usual <- paste0("step of its series (", .days(range[1L]), " to ", .days(range[2L]), ")")
		}
	}
	weekends <- ""
	if (t$n_weekend_gaps > 0L) {
		evidence$weekend_gaps <- t$n_weekend_gaps
		weekends <- if (t$n_weekend_gaps < n) {
			paste0(" (", .count(t$n_weekend_gaps), " of them ", if (t$n_weekend_gaps == 1L) "a weekend)" else "weekends)")
		} else {
			if (n == 1L) " (a weekend)" else " (all of them weekends)"
		}
	}
	list(
		within = within, weekends = weekends, usual = usual,
		longest = paste0(if (n > 1L) "the longest ", .days(t$longest_gap_days), " from one row to the next"),
		evidence = c(evidence, list(longest_gap_days = t$longest_gap_days, step_days = t$step_days))
	)
}

#' Date columns to forecast with
#' @param ctx the report's context.
#' @return the \code{.dates_table} without the response, or \code{NULL} when there is no other date column.
#' The first row is the time column.
#' @noRd
.time_columns <- function(ctx) .without_response(ctx, .dates_table(ctx))

.without_response <- function(ctx, t) {
	if (is.null(t)) return(NULL)
	t <- t[!(t$feature %in% ctx$response) & !is.na(t$span_days)]
	if (nrow(t)) t else NULL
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
		step <- if (is.na(t$step_days[i])) "" else paste0(
			if (is.na(t$n_gaps[i])) ", with a median step of " else ", with a usual step of ", .days(t$step_days[i])
		)
		.finding(
			"forecast", "time_column", .score("time_column"),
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
	if (t$regular) return(.no_findings())
	evidence <- list(step_days = t$step_days)
	what <- if (isTRUE(t$n_gaps > 0L)) {
		w <- .gap_words(ctx, t)
		evidence <- w$evidence
		paste0(.n_of(t$n_gaps, "gap"), w$within, " where at least one usual ", w$usual, " is missing", w$weekends, ", ", w$longest)
	} else {
		s <- .series_steps(ctx)
		out <- if (is.null(s)) 0L else s$steps$irregular
		paste0("its steps", if (!is.null(s)) paste0(" within the ", .count(s$series), " series of ", .join_words(s$key)), " vary from ",
		       .days(t$min_step_days), " to ", .days(t$max_step_days), if (out > 0L) paste0(" (", .count(out), " series ", if (out == 1L) "has" else "have", " no usual step)"))
	}
	.finding(
		"forecast", "irregular_time", .score("irregular_time"),
		paste0(col, " is not evenly spaced: ", what, "; models expecting regular steps need it filled or aggregated."),
		c(evidence, list(min_step_days = t$min_step_days, max_step_days = t$max_step_days)),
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

#' The response over the time column, from the sample
#' @param ctx the report's context.
#' @return a list with \code{x} (times), \code{y} and \code{series} (integer codes from 1, those of the series key), for the rows with
#' all of them, or \code{NULL} without a numeric response or a time column.
#' @noRd
.forecast_values <- function(ctx) {
	ctx$memo("forecast_values", function() {
		y <- .forecast_response(ctx)
		t <- .time_columns(ctx)
		if (is.null(y) || is.null(t)) return(NULL)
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
		list(x = x[ok], y = yv[ok], series = series)
	})
}

#' The series of the response in words
#' @param ctx the report's context.
#' @return a list with \code{n}, how many series the trend and the seasons are those of, and \code{of}, such as
#' "3 series of store".
#' @noRd
.forecast_series_words <- function(ctx) {
	n <- max(.forecast_values(ctx)$series, 1L)
	list(n = n, of = paste(.count(n), "series of", .join_words(.series_key(ctx)$key)))
}

#' Spearman correlation over the rows where both values are finite
#' @param x,y numeric vectors.
#' @return a list with \code{rho} (\code{NA} with fewer than 3 such rows), \code{n}, these rows, and \code{p}, its p-value.
#' @noRd
.rank_correlation <- function(x, y) {
	ok <- is.finite(x) & is.finite(y)
	x <- x[ok]
	y <- y[ok]
	rho <- if (length(x) >= 3L) suppressWarnings(stats::cor(x, y, method = "spearman")) else NA_real_
	list(rho = rho, n = length(x), p = .p_spearman(x, y))
}

#' Trend of the response over the time column
#' @param ctx the report's context.
#' @return a list with \code{rho} (Spearman; with several series the average of those within each, see
#' \code{.spearman_within}), \code{n} and \code{p}, its p-value, or \code{NULL} without a numeric response or a time column.
#' @noRd
.time_trend <- function(ctx) {
	v <- .forecast_values(ctx)
	if (is.null(v)) return(NULL)
	t <- as.numeric(v$x)
	if (max(v$series, 1L) == 1L) return(.rank_correlation(v$y, t))
	s <- .spearman_within(t, v$y, v$series)
	list(rho = s$value, n = length(t), p = s$p)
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
		v <- .forecast_values(ctx)
		if (is.null(v)) return(NULL)
		t <- .time_columns(ctx)
		s <- .level_shift(v$x, v$y, v$series, .months_of_data(ctx), t$span_days[1L], t$step_days[1L])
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
		jump_after = column("after", NA_real_)
	))
}

#' A change of level as a finding
#'
#' @param ctx the report's context.
#' @param s output of \code{.level_shift}.
#' @param id the rule finding it: \code{level_shift}, or \code{response_level_shift} for a date response.
#' @param y,col the column that jumps and the time column.
#' @noRd
.shift_finding <- function(ctx, s, id, y, col) {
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
		.agent_rules[[id]]$section, "level_shift", .score(id),
		paste0(y, " jumps", what, ", and is flat on both sides", apart, ": treat it as a change of level, not a trend."),
		evidence, c(y, col), call = .finding_call("plot_scatterplot", ctx, c(y, col), list(by = col))
	)
}

.rule_level_shift <- function(ctx) {
	s <- .forecast_shift(ctx)
	if (is.null(s)) return(.no_findings())
	.shift_finding(ctx, s, "level_shift", ctx$response, .time_columns(ctx)$feature[1L])
}

.rule_trend <- function(ctx) {
	tr <- .forecast_trend(ctx)
	if (is.null(tr) || !.beyond_chance(tr$p_adjusted) || abs(tr$rho) < .agent_thresholds$trend) return(.no_findings())
	## A jump trends too, but it is not a trend
	if (!is.null(.forecast_shift(ctx))) return(.no_findings())
	y <- ctx$response
	col <- .time_columns(ctx)$feature[1L]
	s <- .forecast_series_words(ctx)
	several <- s$n > 1L
	.finding(
		"forecast", "trend", .score("trend"),
		paste0(y, " trends ", if (tr$rho > 0) "upward" else "downward", " over ", col, if (several) paste0(", on average within the ", s$of),
		       " (Spearman rho ", .num(tr$rho), ")", .trend_caveat(.report_forecast_baseline(ctx), tr$rho), "."),
		c(list(rho = tr$rho, n = tr$n), if (several) list(series = s$n)), c(y, col),
		call = .finding_call("plot_scatterplot", ctx, c(y, col), list(by = col))
	)
}

#' Seasonality of the response
#'
#' The share of the response's variance around a straight line for each series between months of the year (with at least \code{seasonality_months} of data, see
#' \code{.agent_thresholds}), between days of the week (with at least \code{seasonality_weeks} of data, and steps under a
#' week) and, for a date-time time column with steps under a day and at least \code{seasonality_days} of data, the share
#' of its variance within a day (around each calendar day's mean, in the column's time zone) between hours of the day.
#' @param ctx the report's context.
#' @return a data.frame with \code{period} ("month", "weekday" or "hour"), \code{share} (corrected for the number of
#' months, weekdays or hours, see \code{.eta}), \code{units} (months, weeks or days spanned) and \code{p} (the p-value
#' of the one-way F test, on the means of the calendar months or days for months and weekdays), one row per period with
#' enough data; \code{NULL} without a numeric response or a time column.
#' @noRd
.time_seasons <- function(ctx) {
	v <- .forecast_values(ctx)
	if (is.null(v)) return(NULL)
	t <- .time_columns(ctx)
	.detect_seasons(v$x, v$y, .months_of_data(ctx), t$span_days[1L], t$step_days[1L], series = v$series)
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

.rule_seasonality <- function(ctx) {
	s <- .forecast_seasons(ctx)
	if (is.null(s)) return(.no_findings())
	s <- .clear_seasons(s)
	y <- ctx$response
	col <- .time_columns(ctx)$feature[1L]
	series <- .forecast_series_words(ctx)
	around <- if (!is.null(.forecast_shift(ctx))) {
		" around the levels before and after the jump"
	} else {
		if (series$n > 1L) paste0(" around the straight-line trends of the ", series$of, ", taken together,") else " around a straight-line trend"
	}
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
			"forecast", "seasonality", .score("seasonality"), statement,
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
#' station number). One column first, then pairs of the first \code{series_key_columns}. A key qualifies when at least
#' \code{.agent_thresholds$series_key_unique} of the rows with a time are distinct in time and key, and its series have at
#' least \code{series_key_rows} rows on average: a name for each row makes no series. The one making the fewest series wins
#' (the first such: discrete columns first, then in column order). Series are counted on the rows with a key. Counts read
#' all the data.
#'
#' When few times repeat, almost any column passes that, and one repeated row would make a shift or a weekday the key. So
#' the series must also share their times: of those when they can meet, at least \code{series_key_together} (see
#' \code{.series_meetings}).
#' @param ctx the report's context.
#' @return \code{NULL} when the times do not repeat (or there is no time column), else a list with \code{column},
#' \code{rows}, \code{distinct} (distinct times), \code{tried} (columns tried), \code{levels} (the most
#' levels tried), \code{apart} (does a column tell the rows apart, but not make such series?), \code{key}
#' (\code{character()} when none qualifies), \code{series}, \code{rows_without_key} and \code{unique_share}.
#' @noRd
.series_key <- function(ctx) {
	ctx$memo("series_key", function() {
		## Not .time_columns, whose steps are those within the series found here
		t <- .without_response(ctx, .agent_table(ctx, "time", "dates"))
		if (is.null(t)) return(NULL)
		th <- .agent_thresholds
		col <- t$feature[1L]
		dt <- ctx$dt
		ok <- is.finite(as.numeric(dt[[col]]))
		rows <- sum(ok)
		if (rows < 2L) return(NULL)
		## The distinct times in order, and the place of each row's time among them
		time <- as.numeric(dt[[col]])[ok]
		in_order <- order(time)
		times <- time[in_order]
		new <- c(TRUE, times[-1L] != times[-rows])
		distinct <- sum(new)
		if (distinct >= rows) return(NULL)
		at <- integer(rows)
		at[in_order] <- cumsum(new)
		times <- times[new]
		most_levels <- min(th$series_key_levels, rows %/% th$series_key_rows)
		meta <- ctx$meta
		levels_ok <- meta$n_unique >= 2L & meta$n_unique <= most_levels & !(meta$name %in% c(col, ctx$response))
		discrete <- meta$name[levels_ok & meta$kind == "discrete"]
		discrete <- discrete[!vapply(discrete, function(k) is.list(dt[[k]]), TRUE)]
		whole <- meta$name[levels_ok & meta$kind == "continuous"]
		whole <- whole[vapply(whole, function(k) {
			if (is.integer(dt[[k]])) return(TRUE)
			x <- as.numeric(dt[[k]])
			x <- x[!is.na(x)]
			length(x) > 0L && all(x == round(x))
		}, TRUE)]
		candidates <- c(discrete, whole)
		sub <- dt[ok, c(col, candidates), with = FALSE]
		shared <- sub[tabulate(at)[at] > 1L]
		## Most columns are no key, and few rows are enough to see it: with as many repeated rows among the earliest times
		## as a key may leave in all, or too few levels to tell the rows apart
		early <- if (nrow(shared) > th$series_key_early * rows) sub[at <= at[in_order[ceiling(th$series_key_early * rows)]]]
		no_key <- function(keys) {
			distinct * prod(meta$n_unique[match(keys, meta$name)] + 1) < th$series_key_unique * rows ||
				!is.null(early) && nrow(early) - uniqueN(early, by = c(col, keys)) > (1 - th$series_key_unique) * rows + 1
		}
		## The rows of some levels of a column, two or more with series_key_some times as many rows as share their time; none when
		## that is most of them
		some <- list()
		some_rows <- function(k) {
			if (is.null(some[[k]])) {
				few <- sub[[k]][round(seq(1, rows, length.out = min(rows, th$series_key_values)))]
				level <- unique(few[!is.na(few)])
				share <- cumsum(tabulate(match(few, level), length(level))) / length(few)
				enough <- which(share * rows >= th$series_key_some * nrow(shared) & share < th$series_key_most & seq_along(share) > 1L)
				some[[k]] <<- if (length(enough)) which(sub[[k]] %in% level[seq_len(enough[1L])]) else integer()
			}
			some[[k]]
		}
		## The series of each row, or of the rows i, as whole numbers from 1 on, NA without a key
		number <- function(x) match(x, unique(x[!is.na(x)]))
		levels_of <- list()
		series_of <- function(keys, i = NULL) {
			if (is.null(i)) for (k in setdiff(keys, names(levels_of))) levels_of[[k]] <<- number(sub[[k]])
			series <- 1L
			for (k in keys) {
				series <- series + max(series, 0L, na.rm = TRUE) * ((if (is.null(i)) levels_of[[k]] else number(sub[[k]][i])) - 1L)
			}
			series
		}
		## When the series could meet more often than this, the times that repeat are too few
		most <- nrow(shared) / th$series_key_together
		not_distinct <- function(keys) nrow(shared) - uniqueN(shared, by = c(col, keys))
		apart <- FALSE
		may_be_key <- function(keys) {
			if (no_key(keys) || not_distinct(keys) > (1 - th$series_key_unique) * rows) return(FALSE)
			apart <<- TRUE
			## Some of the series are often enough to see that they could meet too often
			i <- some_rows(keys[1L])
			if (!length(i)) return(TRUE)
			series <- series_of(keys, i)
			i <- i[!is.na(series)]
			!length(i) || .series_meetings(at[i], times, series[!is.na(series)], least = 3L, most = most)$due <= most
		}
		together <- function(series) {
			keyed <- !is.na(series)
			m <- if (all(keyed)) .series_meetings(at, times, series, most = most) else .series_meetings(at[keyed], times, series[keyed], most = most)
			m$due > 0 && m$due <= most && m$met >= th$series_key_together * m$due
		}
		## The first key that holds, from the fewest series on
		pick <- function(tried) {
			## With few repeated times this is quick, and leaves few keys whose series are to be counted
			few <- is.null(early)
			if (few) tried <- Filter(may_be_key, tried)
			n <- vapply(tried, function(keys) sum(tabulate(series_of(keys)) > 0L), 0L)
			for (i in order(n)) {
				keys <- tried[[i]]
				if (!few && !may_be_key(keys)) next
				series <- series_of(keys)
				keyed <- sum(!is.na(series))
				if (keyed < th$series_key_rows * n[i] || !together(series)) next
				return(list(key = keys, share = (rows - not_distinct(keys)) / rows, series = n[i], rows_without_key = rows - keyed))
			}
			NULL
		}
		best <- pick(as.list(candidates))
		if (is.null(best) && length(candidates) >= 2L) {
			pairs <- utils::combn(utils::head(candidates, th$series_key_columns), 2L, simplify = FALSE)
			best <- pick(pairs)
		}
		if (is.null(best)) {
			best <- list(key = character(), share = distinct / rows, series = NA_integer_, rows_without_key = NA_integer_)
		}
		list(column = col, rows = rows, distinct = distinct, tried = length(candidates), levels = most_levels,
		     apart = apart, key = best$key, series = best$series, rows_without_key = best$rows_without_key,
		     unique_share = best$share, whole = intersect(best$key, whole))
	})
}

.rule_series_key <- function(ctx) {
	k <- .series_key(ctx)
	if (is.null(k)) return(.no_findings())
	th <- .agent_thresholds
	repeats <- paste0(k$column, " repeats: ", .count(k$rows), " rows over ", .n_of(k$distinct, "distinct time"))
	check <- "check whether these are separate series or repeated measurements before forecasting."
	if (!length(k$key)) {
		levels <- paste(if (k$levels > 2L) paste("2 to", k$levels) else "2", "levels")
		none <- if (k$levels < 2L) {
			", too few to look for several series; "
		} else if (k$tried == 0L) {
			paste0(", and no text, factor or whole-number column has ", levels, " to tell them apart; ")
		} else {
			fails <- if (k$apart) {
				paste(if (k$tried == 1L) "does not split" else "splits", "them into series that share their times; ")
			} else {
				paste(if (k$tried == 1L) "does not tell" else "tells", "them apart; ")
			}
			paste0(", and ", if (k$tried == 1L) "the only column tried (a" else paste0("none of the ", .count(k$tried), " columns tried ("),
			       if (k$tried == 1L) " text, factor or whole-number column" else "text, factor or whole-number columns", " with ", levels,
			       if (k$tried > 1L) paste(", and pairs of the first", th$series_key_columns), ") ", fails)
		}
		return(.finding(
			"forecast", "series_key", .score("series_key"), paste0(repeats, none, check),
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
	## Then the numbers about steps and gaps are those of the distinct times
	uneven <- if (is.null(.series_steps(ctx))) " (not all of them have even steps)" else ""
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
		"forecast", "series_key", .score("series_key"),
		paste0(repeats, ". ", key, " them apart: this looks like ", .count(k$series),
		       " series in one table; forecast each separately", uneven, ".", no_key),
		evidence, c(k$column, k$key), call = call
	)
}

## Section numbers

.numbers_forecast <- function(ctx) {
	t <- .time_columns(ctx)
	if (is.null(t)) return(data.frame())
	out <- data.frame(
		feature = t$feature, time_column = seq_len(nrow(t)) == 1L, span_days = t$span_days, step_days = t$step_days,
		min_step_days = t$min_step_days, max_step_days = t$max_step_days, n_gaps = t$n_gaps,
		n_weekend_gaps = t$n_weekend_gaps, longest_gap_days = t$longest_gap_days, regular = t$regular,
		trend_rho = NA_real_, trend_p_adjusted = NA_real_, month_share = NA_real_, month_p_adjusted = NA_real_,
		weekday_share = NA_real_, weekday_p_adjusted = NA_real_, hour_share = NA_real_, hour_p_adjusted = NA_real_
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
