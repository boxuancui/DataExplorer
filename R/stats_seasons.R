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
