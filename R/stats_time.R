#' Time statistics
#'
#' Summarise the range, step and gaps of each date and date-time column in one row.
#' @param dt input data.table.
#' @param meta output of \code{.col_meta(dt)}.
#' @return a \code{de_stats} object with table \code{dates}: one row per date or date-time column with
#' \code{feature}, \code{n} (finite values: an infinite date counts for nothing, as a missing one), \code{n_missing}, \code{min} and \code{max} (ISO formatted
#' character), \code{span_days}, \code{n_unique}, \code{step_days} (median difference between sorted unique values,
#' \code{NA} with fewer than two), \code{n_gaps} (differences greater than \code{.agent_thresholds$gap_steps}
#' times the step), \code{longest_gap_days}
#' and \code{regular} (no gaps). Date-times are measured in days too. Skips when there are no date columns.
#' @noRd
#' @import data.table
.stats_time <- function(dt, meta) {
	features <- .cols(meta, c("date", "datetime"))
	if (!length(features)) .stats_skip("No date features!", section = "time")
	rows <- lapply(features, function(f) {
		x <- dt[[f]]
		x <- x[is.finite(as.numeric(x))]
		if (!length(x)) {
			return(list(
				feature = f, n = 0L, n_missing = meta$n_missing[match(f, meta$name)], min = NA_character_,
				max = NA_character_, span_days = NA_real_, n_unique = 0L, step_days = NA_real_, n_gaps = NA_integer_,
				longest_gap_days = NA_real_, regular = NA
			))
		}
		days <- .time_days(sort(unique(x)))
		steps <- diff(days)
		step <- if (length(steps)) stats::median(steps) else NA_real_
		n_gaps <- if (length(steps)) sum(steps > .agent_thresholds$gap_steps * step) else 0L
		list(
			feature = f, n = length(x), n_missing = meta$n_missing[match(f, meta$name)],
			min = .format_time(min(x)), max = .format_time(max(x)), span_days = max(days) - min(days),
			n_unique = length(days), step_days = step, n_gaps = as.integer(n_gaps),
			longest_gap_days = if (length(steps)) max(steps) else NA_real_, regular = n_gaps == 0L
		)
	})
	tbl <- rbindlist(rows)
	set(tbl, j = "n", value = as.integer(tbl$n))
	set(tbl, j = "n_unique", value = as.integer(tbl$n_unique))
	new_de_stats("time", tables = list(dates = tbl))
}

#' Format a date or a date-time
#' @noRd
.format_time <- function(v) if (inherits(v, "POSIXt")) format(v, "%Y-%m-%d %H:%M:%S") else format(v)

#' Time in days
#' @noRd
.time_days <- function(x) as.numeric(x) / (if (inherits(x, "POSIXt")) 86400 else 1)
