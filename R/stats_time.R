#' Time statistics
#'
#' Summarise the range, step and gaps of each date and date-time column in one row.
#' @param dt input data.table.
#' @param meta output of \code{.col_meta(dt)}.
#' @return a \code{de_stats} object with table \code{dates}: one row per date or date-time column with
#' \code{feature}, \code{n} (finite values: an infinite date counts for nothing, as a missing one), \code{n_missing}, \code{min} and \code{max} (ISO formatted
#' character), \code{span_days}, \code{n_unique}, and the steps between the distinct values as \code{.time_steps} measures
#' them, \code{.step_columns} of its result. Date-times are measured in days too. Skips when there are no date columns.
#' @noRd
#' @import data.table
.stats_time <- function(dt, meta) {
	features <- .cols(meta, c("date", "datetime"))
	if (!length(features)) .stats_skip("No date features!", section = "time")
	rows <- lapply(features, function(f) {
		x <- dt[[f]]
		x <- x[is.finite(as.numeric(x))]
		steps <- .time_steps(x)
		row <- list(
			feature = f, n = length(x), n_missing = meta$n_missing[match(f, meta$name)], min = NA_character_,
			max = NA_character_, span_days = NA_real_, n_unique = steps$n_unique
		)
		if (length(x)) {
			row$min <- .format_time(min(x))
			row$max <- .format_time(max(x))
			row$span_days <- .time_days(max(x)) - .time_days(min(x))
		}
		c(row, steps[.step_columns])
	})
	tbl <- rbindlist(rows)
	set(tbl, j = "n", value = as.integer(tbl$n))
	new_de_stats("time", tables = list(dates = tbl))
}

#' The columns of a dates table that hold the steps
#' @noRd
.step_columns <- c(
	"step_days", "min_step_days", "max_step_days", "n_gaps", "n_weekend_gaps", "longest_gap_days", "regular"
)

#' The steps between times, and the gaps
#'
#' Steps are compared in the column's own unit, seconds or days, so that rounding decides no count: as decimals of a day some
#' steps of 2 hours are longer than twice an hour. The usual step of a series is the median of its steps, the lower of the
#' two middle ones, so that it is one that occurs. A gap is a step of at least \code{.agent_thresholds$gap_steps} times
#' the usual one: at least one is missing.
#'
#' Calendar months (28 to 31 days), quarters (89 to 92) and years (365 or 366) count as constant steps. Steps are
#' measured in absolute time, so a date-time on a wall clock that changes for daylight saving time moves by an hour:
#' steps of a day or more may differ from the usual step by an hour, and the calendar windows are an hour wider. A shorter
#' step that only a change of the clocks makes longer or shorter counts as the usual one (see \code{.clock_changes}).
#' @param x dates or date-times, all finite.
#' @param series the series of each, as whole numbers from 1 on, or \code{NULL} for one series. Steps are those within a series.
#' @return a list with, in days, \code{step_days} (the usual step, over the series of \code{usual}; \code{NA} without steps),
#' \code{min_step_days}, \code{max_step_days} and \code{longest_gap_days} (the longest step that is a gap; without gaps the
#' longest step); \code{n_unique}, the distinct times; \code{n_gaps}; \code{n_weekend_gaps}, those of daily steps from a
#' Friday to the Monday after it; \code{regular}: no gaps, and constant steps; \code{usual}, the shortest and the longest
#' usual step of the series that have one (those of 2 rows count only when none has more); \code{gaps}, the
#' number in each series; and \code{irregular}, how many series have steps but no usual one: less than
#' \code{.agent_thresholds$usual_steps} of them are about as long as it, as in a log of events. Nothing is missing there, so their gaps are not counted, and they are never regular. When that share is too small over the steps
#' of all series, or in each of them, \code{n_gaps} is \code{NA}.
#' @noRd
#' @import data.table
.time_steps <- function(x, series = NULL) {
	th <- .agent_thresholds
	day <- if (inherits(x, "POSIXt")) 86400 else 1
	hour <- day / 24
	rows <- unique(data.table(series = if (is.null(series)) rep(1L, length(x)) else series, time = as.numeric(x)))
	setorderv(rows, c("series", "time"))
	n <- nrow(rows)
	n_unique <- if (is.null(series)) n else uniqueN(rows$time)
	after <- which(rows$series[-1L] == rows$series[-n]) + 1L
	if (!length(after)) {
		return(list(
			step_days = NA_real_, min_step_days = NA_real_, max_step_days = NA_real_, n_gaps = if (n) 0L else NA_integer_,
			n_weekend_gaps = if (n) 0L else NA_integer_, longest_gap_days = NA_real_, regular = if (n) TRUE else NA,
			n_unique = n_unique, usual = c(NA_real_, NA_real_), gaps = integer(), irregular = 0L
		))
	}
	from <- rows$time[after - 1L]
	s <- data.table(series = rows$series[after], step = rows$time[after] - from)
	middle <- function(v) {
		k <- (length(v) + 1L) %/% 2L
		sort(v, partial = k)[k]
	}
	s[, "usual" := middle(step), by = "series"]
	step <- s$step
	usual <- s$usual
	## The least difference that numbers of this size can hold
	eps <- 4 * .Machine$double.eps * max(abs(rows$time))
	tolerance <- ifelse(usual >= day - hour, hour, pmin(1e-8 * day, usual / 100)) + eps
	is_gap <- function() step >= th$gap_steps * usual - eps
	## Which series have a usual step? By chance some short ones of random times do, so the steps of all must have one too
	about <- step > usual / 2 & !is_gap()
	last <- max(s$series)
	counted <- (tabulate(s$series[about], last) / tabulate(s$series, last))[s$series] >= th$usual_steps
	about_usual <- any(counted) && mean(about) >= th$usual_steps
	irregular <- uniqueN(s$series[!counted])
	if (day > 1 && about_usual) {
		odd <- which(counted & abs(step - usual) > tolerance & abs(step - usual) <= day + eps)
		odd <- odd[.clock_changes(x, from[odd], step[odd], usual[odd], tolerance[odd])]
		step[odd] <- usual[odd]
	}
	gap <- is_gap() & counted
	judged <- if (about_usual) counted else rep(TRUE, length(step))
	longest <- max(step[if (about_usual && any(gap)) gap else judged])
	## The only step of a series of 2 rows is no usual one, when others have more
	several <- judged & tabulate(s$series, last)[s$series] > 1L
	if (!any(several)) several <- judged
	within <- function(lo, hi) all(step >= lo * day - hour - eps & step <= hi * day + hour + eps)
	constant <- all(abs(step - usual) <= tolerance) || within(28, 31) || within(89, 92) || within(365, 366)
	weekend <- which(gap & abs(usual - day) <= hour + eps & abs(step - 3 * day) <= hour + eps)
	weekend <- weekend[as.POSIXlt(.at_time(x, from[weekend]))$wday == 5L]
	list(
		step_days = middle(step[several]) / day, min_step_days = min(step) / day, max_step_days = max(step) / day,
		n_gaps = if (about_usual) sum(gap) else NA_integer_, n_weekend_gaps = if (about_usual) length(weekend) else NA_integer_,
		longest_gap_days = longest / day, regular = !irregular && !any(gap) && constant, n_unique = n_unique,
		usual = range(usual[several]) / day, irregular = irregular,
		gaps = tabulate(s$series[gap], max(rows$series))
	)
}

#' Do series share their times?
#'
#' Separate series on one clock meet: while two of them run, from the first time of each to its last, they share the times
#' when both are due. The parts of one series, such as its shifts, its suppliers or random labels, take turns and almost
#' never do. Nor do series that each write at times of their own, which this cannot tell from such parts. A
#' series is due once in each of its usual steps (see \code{.time_steps}), and the others together as often as all of those
#' that run. So while a series runs, it can meet the others as often as the rarer of the two is due: once a month for an hourly
#' series and a monthly one.
#' @param at the row's time as its place in \code{times}.
#' @param times the distinct times as numbers, in order.
#' @param series the series of each row, as whole numbers from 1 on.
#' @param least the least rows of a series that takes part. One of 1 or 2 rows is too short for a usual step, but when none is
#' longer, as when each person was seen twice, those of 2 rows have to do.
#' @param most the most \code{due} for which \code{met} is counted.
#' @return a list with \code{due}, how often the series can meet the others, summed over the series, and \code{met}, how
#' often they do (\code{NA} above \code{most}); both 0 when none runs beside another.
#' @noRd
.series_meetings <- function(at, times, series, least = min(3L, max(2L, tabulate(series))), most = Inf) {
	force(least)
	if (!length(at)) return(list(due = 0, met = 0))
	o <- order(series, at)
	at <- at[o]
	series <- series[o]
	n <- length(at)
	time <- times[at]
	step <- time[-1L] - time[-n]
	same <- series[-1L] == series[-n]
	## A row entered twice makes no step
	is_step <- same & step > 0
	step <- step[is_step]
	of <- series[-1L][is_step]
	first <- c(1L, which(!same) + 1L)
	last <- c(first[-1L] - 1L, n)
	steps <- tabulate(of, series[n])[series[first]]
	## How often each is due: one over the lower of the two middle steps
	long <- which(steps + 1L >= least)
	if (!length(long)) return(list(due = 0, met = 0))
	rate <- 1 / step[order(of, step)][(cumsum(steps) - steps + (steps + 1L) %/% 2L)[long]]
	## The series that run between one start or end and the next
	from <- time[first[long]]
	to <- time[last[long]]
	ends <- sort(unique(c(from, to)))
	from <- match(from, ends)
	to <- match(to, ends)
	change <- numeric(length(ends))
	for (i in seq_along(rate)) {
		change[from[i]] <- change[from[i]] + rate[i]
		change[to[i]] <- change[to[i]] - rate[i]
	}
	all_due <- cumsum(change)
	lasts <- diff(ends)
	due <- vapply(seq_along(rate), function(i) {
		k <- from[i]:(to[i] - 1L)
		sum(lasts[k] * pmin(rate[i], pmax(all_due[k] - rate[i], 0)))
	}, 0)
	## Not when only the end of one is the start of the next. Between the first and the last of n times there are n - 1 steps
	some <- due > 1e-6
	due <- sum(due[some] + 1)
	if (due > most) return(list(due = due, met = NA_integer_))
	id <- series[first[long]]
	row <- c(TRUE, !same | time[-1L] > time[-n]) & series %in% id
	shared <- tabulate(at[row], length(times)) > 1L
	list(due = due, met = sum(shared[at[row & series %in% id[some]]]))
}

#' Numbers as the dates or date-times of a column
#' @param x the column.
#' @param time its values as numbers.
#' @noRd
.at_time <- function(x, time) {
	if (inherits(x, "POSIXt")) .POSIXct(time, attr(x, "tzone")) else structure(time, class = "Date")
}

#' Which steps does a change of the clocks explain?
#'
#' Rows written by a clock on the wall have one row for the hour that comes twice, so 2 hours pass between it and the next.
#' And of steps of 2 hours, the one at the hour that the clocks skip has no row: 3 hours pass between its neighbours.
#' @param x the column, for its time zone.
#' @param from,step,usual,tolerance the start of each step, its length, the usual one and how far they may differ, in seconds.
#' @return a logical vector.
#' @noRd
.clock_changes <- function(x, from, step, usual, tolerance) {
	if (!length(from) || isTRUE(attr(x, "tzone")[1L] %in% c("UTC", "GMT"))) return(logical(length(from)))
	wall <- function(time) {
		p <- as.POSIXlt(.at_time(x, time))
		86400 * as.numeric(as.Date(p)) + 3600 * p$hour + 60 * p$min + p$sec
	}
	change <- round(wall(from + step) - wall(from) - step)
	change != 0 & (
		abs(step + change - usual) <= tolerance |
			(change > 0 & usual > change + tolerance & abs(step - usual) <= change + tolerance)
	)
}

#' Format a date or a date-time
#' @noRd
.format_time <- function(v) if (inherits(v, "POSIXt")) format(v, "%Y-%m-%d %H:%M:%S") else format(v)

#' Time in days
#' @noRd
.time_days <- function(x) as.numeric(x) / (if (inherits(x, "POSIXt")) 86400 else 1)
