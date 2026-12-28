## Seasons by hour, weekday and month: for the forecast rules, the forecast baseline and .level_shift

#' Season index of each time
#' @param x times.
#' @param period "hour", "weekday" or "month".
#' @return an integer vector.
#' @noRd
.season_index <- function(x, period) {
	lt <- as.POSIXlt(x)
	switch(period, hour = lt$hour, weekday = lt$wday, month = lt$mon)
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
#' @param series integer codes of the series, to look for the seasons beside a straight line for each: the trend of a growing
#' series would count as noise and hide them. \code{NULL} when \code{yv} is what is left around levels.
#' @return as \code{.time_seasons}.
#' @noRd
.detect_seasons <- function(x, yv, months, span_days, step_days, absorbed = 0, series = NULL) {
	th <- .agent_thresholds
	lt <- as.POSIXlt(x)
	day <- lt$year * 1000 + lt$yday
	if (is.na(months)) months <- length(unique(.month_of(lt)))
	weeks <- span_days / 7
	season <- function(period, share, units, p) {
		data.frame(period = period, share = share, units = units, p = p)
	}
	out <- season(character(), numeric(), numeric(), numeric())
	if (length(yv) < 2L) return(out)
	lines <- !is.null(series)
	if (lines) {
		t <- .time_days(x)
		yv <- .around_lines(yv, t, series)
	}
	## Months are tested on the means of the calendar months, and weekdays on those of the days: the values within one
	## move together, so counting each of them would make a season of any slow drift
	between <- function(period, units, g, unit) {
		first <- !duplicated(unit)
		of_unit <- function(v) stats::ave(v, unit)[first]
		if (!lines) return(season(period, .eta(yv, g, absorbed)^2, units, .eta_test(of_unit(yv), g[first])$p))
		p <- .season_beside_lines(of_unit(yv), of_unit(t), rep(1L, sum(first)), g[first])$p
		season(period, .season_beside_lines(yv, t, series, g)$share, units, min(1, th$seasonality_drift * p))
	}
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

#' What is left around a straight line for each series
#' @param y,t the values and their times in days.
#' @param series integer codes of the series.
#' @return the residuals; 0 where only rounding errors are left.
#' @noRd
.around_lines <- function(y, t, series) {
	series <- match(series, unique(series))
	y <- y - stats::ave(y, series)
	t <- t - stats::ave(t, series)
	slope <- rowsum(y * t, series)[, 1L] / rowsum(t^2, series)[, 1L]
	## A series at a single time has no slope
	slope[!is.finite(slope)] <- 0
	r <- y - unname(slope[series]) * t
	r[abs(r) <= 1e-10 * max(abs(y))] <- 0
	r
}

#' How much of the variance around the series' lines does a season explain?
#'
#' Line and season are fitted together: over few years, a line fitted alone takes a part of the season with it.
#' @param r,t what \code{.around_lines} leaves, and the times in days.
#' @param series,g integer codes of the series and of the season.
#' @return a list with the \code{share}, corrected for the number of groups as \code{.eta} is, and \code{p}, the p-value of the F
#' test of the season's terms; \code{NA} when there is nothing to explain.
#' @noRd
.season_beside_lines <- function(r, t, series, g) {
	none <- list(share = NA_real_, p = NA_real_)
	r <- .near_one(r)
	total <- sum(r^2)
	if (total <= 0) return(none)
	series <- match(series, unique(series))
	g <- match(g, unique(g))
	t <- t - stats::ave(t, series)
	size <- tabulate(series)
	spread <- rowsum(t^2, series)[, 1L]
	sloped <- spread > 0
	## The normal equations of the season's groups, once the lines are taken out of them
	cell <- series + (g - 1L) * length(size)
	count <- times <- matrix(0, length(size), max(g))
	count[sort(unique(cell))] <- rowsum(rep(1, length(r)), cell)
	times[sort(unique(cell))] <- rowsum(t, cell)
	times <- times[sloped, , drop = FALSE]
	e <- eigen(diag(colSums(count), max(g)) - crossprod(count / sqrt(size)) - crossprod(times / sqrt(spread[sloped])), symmetric = TRUE)
	free <- which(e$values > 1e-8 * max(size))
	df <- length(r) - length(free) - length(size) - sum(sloped)
	if (!length(free) || df <= 0) return(none)
	explained <- min(1, sum(crossprod(e$vectors[, free, drop = FALSE], rowsum(r, g)[, 1L])^2 / e$values[free]) / total)
	list(
		share = max(0, 1 - (1 - explained) * (df + length(free)) / df),
		p = stats::pf(explained / length(free) / ((1 - explained) / df), length(free), df, lower.tail = FALSE)
	)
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
