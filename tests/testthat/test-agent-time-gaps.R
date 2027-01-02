## The gaps of a date column: counted in its own unit, and within each series (#339)

gap_report <- function(d, ...) agent_report(d, goal = "forecast", data_expr = "d", max_findings = 100L, ...)
gap_numbers <- function(x) {
	dt <- data.table::data.table(x = x)
	.stats_time(dt, .col_meta(dt))$tables$dates
}
utc <- as.POSIXct("2021-01-01", tz = "UTC")

test_that("the gaps of nycflights13::weather are counted by station, and together without a key", {
	skip_if_not_installed("nycflights13")
	w <- as.data.frame(nycflights13::weather)
	r <- gap_report(w, response = "temp")
	f <- rule_of(r, "irregular_time")
	expect_identical(f$statement, paste0(
		"time_hour is not evenly spaced: 45 gaps within the 3 series of origin (most in EWR: 17) where at least one usual ",
		"step of 1 hour is missing, the longest 6 hours from one row to the next; models expecting regular steps need it ",
		"filled or aggregated."
	))
	e <- f$evidence[[1L]]
	expect_identical(e[c("gaps", "series", "most_gaps", "most_gaps_in")],
	                 list(gaps = 45L, series = 3L, most_gaps = 17L, most_gaps_in = "EWR"))
	expect_equal(e$longest_gap_days, 0.25)
	## The tables say the same, and so does the other goal's finding
	fc <- agent_section(r, "forecast")
	expect_identical(fc$n_gaps[1L], 45L)
	expect_false(fc$regular[1L])
	x <- agent_report(w, response = "temp", goal = "explore", max_findings = 100L)
	expect_identical(rule_of(x, "date_gaps")$statement, paste0(
		"time_hour has 45 gaps in time within the 3 series of origin (most in EWR: 17), the longest 6 hours from one row to the next."
	))
	for (report in list(r, x)) {
		dist <- agent_section(report, "distribution")
		dist <- dist[dist$feature == "time_hour", ]
		expect_identical(dist$n_gaps, 45L)
		expect_equal(c(dist$step_days, dist$longest_gap_days), c(1 / 24, 0.25))
		expect_false(dist$regular)
	}
	## No value of the key
	for (goal in c("forecast", "explore")) {
		out <- format(agent_report(w, response = "temp", goal = goal, values = FALSE, max_findings = 100L))
		expect_true(any(grepl("45 gaps.* within the 3 series of origin \\(at most 17 in one series\\)", out)))
		expect_false(any(grepl("EWR|JFK|LGA", out)))
	}
	## Without the key: the distinct times
	all <- gap_numbers(w$time_hour)
	expect_identical(c(all$n_unique, all$n_gaps), c(8714L, 7L))
	expect_equal(all$longest_gap_days, 0.25)
	for (s in list(c("EWR", 17), c("JFK", 14), c("LGA", 14))) {
		one <- gap_numbers(w$time_hour[w$origin == s[1L]])
		expect_identical(one$n_gaps, as.integer(s[2L]))
		expect_equal(one$longest_gap_days, 0.25)
	}
})

test_that("one missing row is one gap, whatever the step, and none without it", {
	for (step in c(1, 30, 60, 900, 3600, 7200)) for (tz in c("UTC", "America/New_York")) {
		## 40,000 steps, far from 1970 on both sides
		for (start in c(utc, utc - 90 * 365 * 86400)) {
			x <- as.POSIXct(start, origin = "1970-01-01", tz = tz) + step * (0:40000)
			t <- gap_numbers(x)
			expect_identical(t$n_gaps, 0L)
			expect_true(t$regular)
			t <- gap_numbers(x[-c(777, 20001)])
			expect_identical(t$n_gaps, 2L)
			expect_equal(t$longest_gap_days, 2 * step / 86400)
			expect_false(t$regular)
		}
	}
	for (from in list(as.Date("2020-01-01"), data.table::as.IDate("2020-01-01"))) {
		expect_identical(gap_numbers(from + 0:3000)$n_gaps, 0L)
		expect_identical(gap_numbers(from + (0:3000)[-1500])$n_gaps, 1L)
	}
	## Fractions of a second, which a number of seconds since 1970 cannot hold exactly
	expect_identical(gap_numbers(utc + 0.1 * (0:5000))$n_gaps, 0L)
	expect_identical(gap_numbers(utc + (0.1 * (0:5000))[-90])$n_gaps, 1L)
	f <- rule_of(gap_report(data.frame(when = utc + 3600 * (0:99)[-50])), "irregular_time")
	expect_identical(f$statement, paste0(
		"when is not evenly spaced: 1 gap where at least one usual step of 1 hour is missing, 2 hours from one row to the next; ",
		"models expecting regular steps need it filled or aggregated."
	))
	## A short series: the usual step is one that occurs
	expect_identical(gap_numbers(as.Date("2020-01-01") + c(0, 1, 3))[, c("step_days", "n_gaps")],
	                 data.table::data.table(step_days = 1, n_gaps = 1L))
})

test_that("calendar steps have no gap, and a missing month is one", {
	starts <- seq(as.Date("2015-01-01"), by = "month", length.out = 72)
	for (month in list(starts, starts - 1, as.POSIXct(paste(starts, "00:00"), tz = "Europe/London"))) {
		t <- gap_numbers(month)
		expect_identical(t$n_gaps, 0L)
		expect_true(t$regular)
		for (i in c(14, 30)) {
			t <- gap_numbers(month[-i])
			expect_identical(t$n_gaps, 1L)
			expect_false(t$regular)
		}
	}
	quarters <- seq(as.Date("2000-01-01"), by = "quarter", length.out = 60)
	years <- seq(as.Date("1950-01-01"), by = "year", length.out = 60)
	for (x in list(quarters, years)) {
		expect_true(gap_numbers(x)$regular)
		expect_identical(gap_numbers(x[-20])$n_gaps, 1L)
	}
})

test_that("weekends without rows are counted, and named as such", {
	day <- as.Date("2021-01-04") + 0:363
	day <- day[!(as.POSIXlt(day)$wday %in% c(0, 6))]
	## A Wednesday is missing too
	r <- gap_report(data.frame(day = day[day != as.Date("2021-03-10")]))
	f <- rule_of(r, "irregular_time")
	expect_match(f$statement, ": 52 gaps where at least one usual step of 1 day is missing (51 of them weekends), the longest 3 days", fixed = TRUE)
	expect_identical(f$evidence[[1L]][c("gaps", "weekend_gaps")], list(gaps = 52L, weekend_gaps = 51L))
	for (s in c("forecast", "distribution")) expect_identical(agent_section(r, s)[1L, c("n_gaps", "n_weekend_gaps")], data.frame(n_gaps = 52L, n_weekend_gaps = 51L))
	x <- agent_report(data.frame(day = day), max_findings = 100L)
	expect_identical(rule_of(x, "date_gaps")$statement, "day has 51 gaps in time (all of them weekends), the longest 3 days from one row to the next.")
	## Three days without rows elsewhere are no weekend
	expect_identical(gap_numbers(as.Date("2021-01-04") + c(0:9, 12:20))$n_weekend_gaps, 0L)
	## Across clock changes
	local <- as.POSIXct(paste(day, "09:00"), tz = "America/New_York")
	expect_identical(unlist(gap_numbers(local)[, c("n_gaps", "n_weekend_gaps")], use.names = FALSE), c(51L, 51L))
})

test_that("a change of the clocks is no gap", {
	tz <- "America/New_York"
	wall <- function(from, to, by) {
		x <- format(seq(as.POSIXct(from, tz = "UTC"), as.POSIXct(to, tz = "UTC"), by = by), "%Y-%m-%d %H:%M")
		## The hour that the clocks skip does not exist
		x <- x[!(substr(x, 1L, 13L) == "2021-03-14 02")]
		unique(as.POSIXct(x, format = "%Y-%m-%d %H:%M", tz = tz))
	}
	## One row for each hour on the clock: the hour that comes twice in November has one
	for (by in c("15 min", "30 min", "1 hour", "2 hours", "3 hours", "6 hours", "1 day")) {
		x <- wall("2021-03-01", "2021-12-01", by)
		t <- gap_numbers(x)
		expect_identical(t$n_gaps, 0L, info = by)
		expect_true(t$regular, info = by)
		## A row missing elsewhere is a gap
		expect_identical(gap_numbers(x[-100])$n_gaps, 1L, info = by)
	}
	## One row for each hour that passes
	x <- seq(as.POSIXct("2021-03-01", tz = tz), by = "1 hour", length.out = 7000)
	expect_true(gap_numbers(x)$regular)
	## The first hour after the clocks go forward is missing: 1:00, 4:00
	gone <- which(format(x, "%Y-%m-%d %H") == "2021-03-14 03")
	expect_identical(gap_numbers(x[-gone])$n_gaps, 1L)
	## Three hours missing around the change in November
	gone <- which(format(x, "%Y-%m-%d %H") %in% c("2021-11-07 01", "2021-11-07 02"))
	t <- gap_numbers(x[-gone])
	expect_identical(t$n_gaps, 1L)
	expect_equal(t$longest_gap_days, 4 / 24)
})

test_that("an event log without a usual step has no count of gaps", {
	set.seed(1)
	d <- data.frame(when = utc + cumsum(stats::rexp(500, 1 / 3600)), y = stats::rnorm(500))
	steps <- diff(as.numeric(d$when)) / 86400
	r <- gap_report(d, response = "y")
	f <- rule_of(r, "irregular_time")
	expect_identical(f$statement, paste0(
		"when is not evenly spaced: its steps vary from ", .days(min(steps)), " to ", .days(max(steps)),
		"; models expecting regular steps need it filled or aggregated."
	))
	expect_null(f$evidence[[1L]]$gaps)
	expect_match(rule_of(r, "time_column")$statement, "with a median step of", fixed = TRUE)
	for (s in c("forecast", "distribution")) {
		t <- agent_section(r, s)
		t <- t[t$feature == "when", ]
		expect_identical(t$n_gaps, NA_integer_)
		expect_false(t$regular)
		expect_equal(t$longest_gap_days, max(steps))
	}
	expect_identical(nrow(rule_of(agent_report(d, max_findings = 100L), "date_gaps")), 0L)
	## Uneven steps around a usual one: a missing row is still a gap
	x <- utc + 600 * (0:300) + stats::runif(301, -60, 60)
	expect_identical(gap_numbers(x)$n_gaps, 0L)
	expect_false(gap_numbers(x)$regular)
	expect_identical(gap_numbers(x[-7])$n_gaps, 1L)
})

test_that("series that start and end at different times, or have other steps, are counted by themselves", {
	hours <- function(i) utc + 3600 * i
	d <- rbind(
		data.frame(when = hours(0:299), s = "a"), data.frame(when = hours(100:500), s = "b"),
		data.frame(when = hours(450:700), s = "c")
	)
	d$y <- seq_len(nrow(d)) %% 7
	r <- gap_report(d, response = "y")
	expect_identical(agent_section(r, "forecast")$series_key, "s")
	expect_identical(nrow(rule_of(r, "irregular_time")), 0L)
	expect_true(agent_section(r, "forecast")$regular)
	## A row of one station hides the gap of another
	gone <- d[!(d$s == "b" & d$when == hours(200)), ]
	r <- gap_report(gone, response = "y")
	expect_match(rule_of(r, "irregular_time")$statement, "1 gap within the 3 series of s (in b) where", fixed = TRUE)
	expect_match(rule_of(gap_report(gone, response = "y", values = FALSE), "irregular_time")$statement,
	             "1 gap within the 3 series of s where", fixed = TRUE)
	expect_identical(gap_numbers(gone$when)$n_gaps, 0L)
	dist <- agent_section(r, "distribution")
	expect_identical(dist$n_gaps[dist$feature == "when"], 1L)
	expect_false(dist$regular[dist$feature == "when"])
	## Ties
	gone <- gone[!(gone$s == "c" & gone$when == hours(600)), ]
	expect_match(rule_of(gap_report(gone, response = "y"), "irregular_time")$statement,
	             "2 gaps within the 3 series of s (most in b and 1 other: 1 each) where", fixed = TRUE)
	## A daily series beside hourly ones has no gap of its own, one with other minutes makes no half-hour steps
	mixed <- rbind(d[c("when", "s")], data.frame(when = hours(24 * 0:29), s = "daily"), data.frame(when = hours(0:300) + 1800, s = "half"))
	mixed$y <- seq_len(nrow(mixed)) %% 7
	r <- gap_report(mixed, response = "y")
	expect_identical(nrow(rule_of(r, "irregular_time")), 0L)
	expect_equal(agent_section(r, "forecast")$step_days, 1 / 24)
	r <- gap_report(mixed[!(mixed$s == "daily" & mixed$when == hours(240)), ], response = "y")
	expect_match(rule_of(r, "irregular_time")$statement,
	             "1 gap within the 5 series of s (in daily) where at least one usual step of its series (1 hour to 1 day) is missing, 2 days from", fixed = TRUE)
	## Numbers and pairs as the key, and rows without one
	d$n <- match(d$s, c("a", "b", "c"))
	d$s <- NULL
	d$n[5] <- NA
	r <- gap_report(d[!(d$n %in% 3 & d$when == hours(500)), ], response = "y")
	expect_match(rule_of(r, "irregular_time")$statement, "2 gaps within the 3 series of n (most in n 1 and 1 other: 1 each)", fixed = TRUE)
	d <- expand.grid(when = hours(0:99), a = c("u", "v"), b = c("p", "q"), stringsAsFactors = FALSE)
	d$y <- seq_len(nrow(d)) %% 7
	r <- gap_report(d[-c(20, 40, 150), ], response = "y")
	expect_match(rule_of(r, "irregular_time")$statement, "3 gaps within the 4 series of a and b (most in u, p: 2)", fixed = TRUE)
	## Events of several series, on days that together have no gap
	set.seed(3)
	d <- data.frame(when = as.Date("2021-01-01") + rep(0:299, 2), s = sample(letters[1:6], 600, TRUE), y = stats::rnorm(600))
	d <- d[!duplicated(d[c("when", "s")]), ]
	r <- gap_report(d[d$when != as.Date("2021-05-01"), ], response = "y")
	expect_identical(agent_section(r, "forecast")$series_key, "s")
	expect_match(rule_of(r, "irregular_time")$statement, "when is not evenly spaced: 1 gap where at least one usual step of 1 day is missing, 2 days from", fixed = TRUE)
	## Random orders, two or three a day, whose region and product are no series either
	hole <- as.Date("2020-01-01") + c(0:299, 340:699)
	for (orders in 2:3) for (seed in 1:3) {
		set.seed(seed)
		d <- data.frame(day = rep(hole, orders), region = paste0("r", sample(10, 660 * orders, TRUE)), product = paste0("p", sample(10, 660 * orders, TRUE)))
		x <- agent_report(d, max_findings = 100L)
		expect_identical(rule_of(x, "date_gaps")$statement, "day has 1 gap in time, of 41 days from one row to the next.")
	}
})

test_that("the parts of one series that take turns are no series", {
	one_series <- function(d, step, gaps, longest) {
		for (goal in c("explore", "forecast")) {
			r <- agent_report(d, goal = goal, max_findings = 100L)
			t <- agent_section(r, "distribution")
			t <- t[t$feature == "when", ]
			expect_equal(c(t$step_days, t$n_gaps, t$longest_gap_days), c(step, gaps, longest))
			expect_identical(t$regular, gaps == 0L)
		}
		expect_identical(agent_section(r, "forecast")$series_key, "")
		rule_of(r, "series_key")$statement
	}
	## The clock of New York read as UTC, with its zone: an hour comes twice in autumn, and one is skipped in spring
	local <- seq(as.POSIXct("2022-01-01", tz = "America/New_York"), as.POSIXct("2022-12-31 23:00", tz = "America/New_York"), by = "hour")
	d <- data.frame(when = as.POSIXct(format(local, "%Y-%m-%d %H:%M"), tz = "UTC"), zone = format(local, "%Z"))
	statement <- one_series(d, 1 / 24, 1L, 2 / 24)
	expect_match(statement, "the only column tried (a text, factor or whole-number column with 2 to 50 levels) does not split them into series that share their times; check", fixed = TRUE)
	d$zone <- as.integer(d$zone == "EDT")
	one_series(d, 1 / 24, 1L, 2 / 24)
	one_series(d[d$when >= as.POSIXct("2022-06-01", tz = "UTC"), ], 1 / 24, 0L, 1 / 24)
	## Shifts of 8 hours, one or every hour of a handover written by both
	when <- utc + 3600 * (0:4999)
	hour <- as.POSIXlt(when)$hour
	shift <- c("night", "early", "late")
	d <- data.frame(when = when, shift = shift[hour %/% 8 + 1])
	before <- data.frame(when = when, shift = shift[(hour %/% 8 + 2) %% 3 + 1])
	handover <- which(hour %% 8 == 0 & seq_along(hour) > 1)
	one_series(rbind(d, before[handover[1], ]), 1 / 24, 0L, 1 / 24)
	one_series(rbind(d, before[handover, ]), 1 / 24, 0L, 1 / 24)
	## Suppliers in blocks
	d <- data.frame(when = as.Date("2021-01-01") + c(0:729, 200), supplier = c(rep(c("A", "B", "A", "B"), c(200, 150, 250, 130)), "A"))
	one_series(d, 1, 0L, 1)
})

test_that("series are measured by the times when they can meet", {
	meet <- function(time, series, ...) {
		times <- sort(unique(time))
		m <- .series_meetings(match(time, times), times, match(series, unique(series)), ...)
		c(met = m$met, due = m$due)
	}
	## Hourly for 10 days, and daily: 10 days are due in each, and shared
	expect_equal(meet(c(0:239, 24 * 0:9), rep(1:2, c(240, 10))), c(met = 20, due = 20))
	## In any order of the rows, with a row entered twice, and beside a series of one row, first or last
	o <- c(250:1, 7)
	expect_equal(meet(c(0:239, 24 * 0:9)[o], rep(1:2, c(240, 10))[o]), c(met = 20, due = 20))
	expect_equal(meet(c(5, 0:239, 24 * 0:9, 7), rep(1:4, c(1, 240, 10, 1))), c(met = 20, due = 20))
	## Halves that take turns share no time; one that starts when the other ends does not run beside it
	expect_equal(meet(0:99, rep(1:2, 50)), c(met = 0, due = 2 * (97 / 2 + 1)))
	expect_equal(meet(c(0:50, 50:99), rep(1:2, c(51, 50))), c(met = 0, due = 0))
	## Two times for each person will do when nobody has more
	expect_equal(meet(rep(c(0, 30), each = 5), rep(1:5, 2)), c(met = 10, due = 10))
	expect_equal(meet(1, 1), c(met = 0, due = 0))
})

test_that("gaps are counted in the series that have a usual step", {
	key_step <- function(d, goal, ...) {
		r <- agent_report(d, goal = goal, max_findings = 100L, ...)
		t <- agent_section(r, "distribution")
		list(report = r, table = t[t$feature == "day", ])
	}
	## A few rows that a column marks as corrected are no gaps
	set.seed(8)
	d <- data.frame(day = as.Date("2020-01-01") + c(0:699, sample(0:699, 30)), version = rep(c("first", "corrected"), c(700, 30)))
	for (goal in c("explore", "forecast")) {
		r <- key_step(d, goal)
		expect_identical(nrow(rule_of(r$report, "date_gaps")), 0L)
		expect_equal(r$table[c("step_days", "n_gaps", "n_weekend_gaps", "longest_gap_days")], data.frame(1, 0, 0, 1), ignore_attr = TRUE)
		expect_false(r$table$regular)
	}
	expect_match(rule_of(r$report, "irregular_time")$statement,
	             "its steps within the 2 series of version vary from 1 day to [0-9]+ days \\(1 series has no usual step\\); models")
	## A gap beside them is found, and the sentence says which series it speaks of
	d <- d[!(d$version == "first" & d$day %in% as.Date("2020-05-06")), ]
	r <- key_step(d, "forecast")
	f <- rule_of(r$report, "irregular_time")
	expect_match(f$statement, "1 gap within 1 of the 2 series of version (in first; the other has no usual step) where at least one usual step of 1 day is missing, 2 days from", fixed = TRUE)
	expect_identical(f$evidence[[1L]][c("gaps", "series", "series_not_counted", "most_gaps")], list(gaps = 1L, series = 2L, series_not_counted = 1L, most_gaps = 1L))
	expect_identical(rule_of(key_step(d, "explore")$report, "date_gaps")$statement,
	                 "day has 1 gap in time within 1 of the 2 series of version (in first; the other has no usual step), of 2 days from one row to the next.")
	expect_match(rule_of(key_step(d, "explore", values = FALSE)$report, "date_gaps")$statement,
	             "within 1 of the 2 series of version (the other has no usual step), of 2 days", fixed = TRUE)
	set.seed(9)
	d <- rbind(d, data.frame(day = as.Date("2020-01-01") + sample(0:699, 40), version = "again"))
	expect_match(rule_of(key_step(d, "explore")$report, "date_gaps")$statement,
	             "within 1 of the 3 series of version (in first; the others have no usual step), of 2 days", fixed = TRUE)
	## The usual step is one of the series that have one: weekly, beside many irregular rows
	x <- as.Date("2020-01-01") + c(7 * (0:39)[-9], cumsum(c(0, rep(c(1, 3, 10, 3, 1, 3, 10, 1, 3, 10, 3, 1, 3, 10, 1), 10))))
	steps <- .time_steps(x, rep(1:2, c(39, 151)))
	expect_equal(steps[c("step_days", "n_gaps", "longest_gap_days", "irregular", "usual")],
	             list(step_days = 7, n_gaps = 1L, longest_gap_days = 14, irregular = 1L, usual = c(7, 7)))
	## A series of one row has no step to judge
	d <- data.frame(day = as.Date("2020-01-01") + c(0:99, 0:99, 5), s = rep(c("a", "b", "c"), c(100, 100, 1)))
	expect_true(key_step(d, "explore")$table$regular)
	expect_match(rule_of(key_step(d[-50, ], "explore")$report, "date_gaps")$statement, "within the 3 series of s (in a), of 2 days", fixed = TRUE)
})

test_that("a short series neither makes nor breaks a key", {
	a <- as.Date("2019-01-01") + 0:1399
	b <- as.Date("2022-06-01") + c(0:49, 70:599)
	for (short in list(0, c(0, 1), c(0, 2, 3), c(0, 1, 3, 4), c(0, 1, 2, 4, 5), c(0, 1, 3, 4, 5, 6), 0:9, c(0, 1200), c(3, 400, 420, 900, 1100))) {
		set.seed(9)
		d <- data.frame(day = c(a, b, as.Date("2019-02-01") + short), store = rep(c("A", "B", "C"), c(1400, 580, length(short))))
		d$y <- stats::rnorm(nrow(d)) + 100 * (d$store == "B") + 0.05 * as.numeric(d$day - a[1])
		r <- gap_report(d, response = "y")
		info <- paste("rows of C:", length(short))
		expect_identical(agent_section(r, "forecast")$series_key, "store", info = info)
		## The 5 rows far apart have no usual step
		expect_match(rule_of(r, "irregular_time")$statement, if (400 %in% short) "within 2 of the 3 series of store" else "within the 3 series of store",
		             fixed = TRUE, info = info)
		x <- rule_of(agent_report(d, max_findings = 100L), "date_gaps")
		if (max(short) != 1200) expect_match(x$statement, "21 days from one row to the next", fixed = TRUE, info = info)
		## The only step of a series of 2 rows is no usual one beside longer series
		expect_match(rule_of(r, "irregular_time")$statement, "at least one usual step of 1 day is missing", fixed = TRUE, info = info)
		## The stores are not pooled
		expect_identical(agent_baseline(d, response = "y", goal = "forecast")$metrics$n_series, 2L, info = info)
	}
})

test_that("the usual step of series of 2 rows counts when no series is longer", {
	x <- c(0:9, 0, 50, 0, 90)
	expect_equal(.time_steps(as.Date("2020-01-01") + x, rep(1:3, c(10, 2, 2)))$usual, c(1, 1))
	expect_equal(.time_steps(as.Date("2020-01-01") + x[11:14], rep(1:2, each = 2))$usual, c(50, 90))
	## Every sentence names the same usual step: 20 people seen twice, beside two seen daily, one with a hole
	d <- data.frame(day = as.Date("2021-01-01") + c(0:9, 0:5, 8:9, rep(c(0, 100), 20)), id = rep(paste0("p", 1:22), c(10, 8, rep(2, 20))))
	r <- gap_report(d)
	expect_match(rule_of(r, "irregular_time")$statement,
	             "1 gap within the 22 series of id (in p2) where at least one usual step of 1 day is missing, 3 days from one row to the next;", fixed = TRUE)
	expect_match(rule_of(r, "time_column")$statement, "with a usual step of 1 day.", fixed = TRUE)
	f <- rule_of(agent_report(d, max_findings = 100L), "date_gaps")
	expect_identical(f$statement, "day has 1 gap in time within the 22 series of id (in p2), of 3 days from one row to the next.")
	expect_identical(f$evidence[[1L]]$step_days, 1)
	for (s in c("forecast", "distribution")) {
		t <- agent_section(r, s)
		expect_identical(t$step_days[t$feature == "day"], 1)
	}
})

test_that("a key whose series have uneven steps is told so", {
	set.seed(3)
	d <- data.frame(day = as.Date("2021-01-01") + rep(0:299, 2), s = sample(letters[1:6], 600, TRUE), y = stats::rnorm(600))
	d <- d[!duplicated(d[1:2]), ]
	r <- gap_report(d, response = "y")
	expect_match(rule_of(r, "series_key")$statement, "this looks like 6 series in one table; forecast each separately (not all of them have even steps).", fixed = TRUE)
	## The numbers are those of the distinct times
	expect_true(agent_section(r, "forecast")$regular)
	expect_identical(agent_section(r, "forecast")$n_gaps, 0L)
	## Two daily stores beside two logs of events
	set.seed(4)
	events <- lapply(1:2, function(i) which(stats::runif(4000) < 0.3))
	d <- data.frame(day = as.Date("2021-01-01") + c((0:399)[-(100:109)], 0:399, unlist(events)),
	                s = rep(c("A", "B", "log1", "log2"), c(390, 400, lengths(events))))
	expect_match(rule_of(gap_report(d), "series_key")$statement, "this looks like 4 series in one table; forecast each separately (not all of them have even steps).", fixed = TRUE)
	## Not when a gap or two is all, nor for even steps
	d <- data.frame(day = as.Date("2021-01-01") + rep(0:299, 2), s = rep(c("a", "b"), each = 300))
	for (rows in list(1:600, -c(20, 400))) {
		expect_match(rule_of(gap_report(d[rows, ]), "series_key")$statement, "forecast each separately.", fixed = TRUE)
	}
})

test_that("series on their own clocks have no key, and the finding says that they share no times", {
	set.seed(1)
	d <- expand.grid(n = 0:499, device = paste0("d", 1:5), stringsAsFactors = FALSE)
	d$when <- utc + 300 * d$n + 40 * match(d$device, unique(d$device)) + round(stats::runif(2500, -30, 30))
	r <- gap_report(d[c("when", "device")])
	expect_identical(agent_section(r, "forecast")$series_key, "")
	expect_match(rule_of(r, "series_key")$statement, "does not split them into series that share their times; check", fixed = TRUE)
})

test_that("the key makes the fewest series, and is the first column of those", {
	key <- function(d) agent_section(gap_report(d), "forecast")$series_key
	d <- expand.grid(when = utc + 3600 * (0:199), part = c("x", "y"), unit = c("a", "b", "c"), stringsAsFactors = FALSE)
	d <- d[(as.numeric(d$when) / 3600) %% 2 == (d$part == "x"), ]
	d$both <- paste(d$unit, d$part)
	d$copy <- toupper(d$unit)
	d$number <- match(d$unit, letters)
	expect_identical(key(d[c("when", "both", "unit", "copy", "number")]), "unit")
	expect_identical(key(d[c("when", "number", "both", "copy", "unit")]), "copy")
	expect_identical(key(d[c("when", "number", "both")]), "number")
	## Of pairs too
	d <- expand.grid(when = utc + 3600 * (0:99), a = letters[1:4], b = letters[1:3], stringsAsFactors = FALSE)
	d$c <- paste0(d$b, ifelse(as.numeric(d$when) %% 7200 == 0, 1, 2))
	expect_identical(key(d[c("when", "a", "c", "b")]), "a, b")
})

test_that("series on working days keep their key when days are missing", {
	working <- function(from, n) {
		x <- as.Date(from) + 0:(n - 1)
		x[!(as.POSIXlt(x)$wday %in% c(0, 6))]
	}
	days <- c(working("2019-01-01", 1500), working("2022-06-01", 500))
	store <- rep(c("A", "B"), c(length(working("2019-01-01", 1500)), length(working("2022-06-01", 500))))
	for (missing in c(0.05, 0.1, 0.15)) for (seed in 1:5) {
		set.seed(seed)
		d <- data.frame(day = days, store = store)[stats::runif(length(days)) >= missing, ]
		expect_identical(agent_section(gap_report(d), "forecast")$series_key, "store", info = paste(missing, seed))
	}
})

test_that("without a key, the finding says what was tried", {
	## More stations than levels are tried
	d <- data.frame(when = utc + 3600 * (rep(1:80, each = 50) * 40 + 0:49), station = rep(1:80, each = 50))
	expect_match(rule_of(gap_report(d), "series_key")$statement,
	             ", and no text, factor or whole-number column has 2 to 50 levels to tell them apart; check", fixed = TRUE)
	## Few rows
	key_text <- function(days, a) {
		rule_of(gap_report(data.frame(day = as.Date("2020-01-01") + days, a = a)), "series_key")$statement
	}
	expect_match(key_text(c(0, 0), c("x", "y")), "^day repeats: 2 rows over 1 distinct time, too few to look for several series; check")
	expect_match(key_text(c(0, 0, 1), c("x", "y", "x")), "^day repeats: 3 rows over 2 distinct times, too few to look for several series; check")
	## Two columns that are never in the same row are no pair
	d <- data.frame(day = as.Date("2020-01-01") + c(0:59, 0:59), a = rep(c("x", "y", NA, NA), 30), b = rep(c(NA, NA, "u", "v"), 30))
	expect_identical(agent_section(gap_report(d), "forecast")$series_key, "")
	expect_match(key_text(c(0, 0, 1, 2), c("x", "x", "y", "x")), "column with 2 levels) does not tell them apart", fixed = TRUE)
	## A column with levels only in the rows without a time
	d <- data.frame(day = as.Date("2020-01-01") + c(0:59, 0:59, rep(NA, 20)), a = c(rep(NA, 120), rep(c("x", "y"), 10)), b = rep(c("u", "v", "v", "u"), 35))
	expect_no_warning(r <- gap_report(d))
	expect_identical(agent_section(r, "forecast")$series_key, "")
})

test_that("a few repeated rows make no column the key of series", {
	time_numbers <- function(r, feature) {
		t <- agent_section(r, "distribution")
		t[t$feature == feature, c("step_days", "n_gaps", "longest_gap_days", "regular")]
	}
	same_as_one_series <- function(d, time, gaps, longest, response = "y") {
		x <- agent_report(d, max_findings = 100L)
		r <- gap_report(d, response = response)
		for (report in list(x, r)) {
			expect_equal(time_numbers(report, time), data.frame(step_days = longest[1L], n_gaps = gaps, longest_gap_days = longest[2L], regular = gaps == 0L),
			             ignore_attr = TRUE)
		}
		expect_identical(nrow(rule_of(x, "date_gaps")), as.integer(gaps > 0L))
		expect_identical(agent_section(r, "forecast")$series_key[1L], "")
		r
	}
	## One row twice, beside a column of two levels
	d <- data.frame(when = utc + 3600 * (0:4999))
	d$holiday <- ifelse(as.POSIXlt(d$when)$yday %% 17 == 0, "yes", "no")
	d$y <- sin(seq_len(5000) / 5)
	d <- rbind(d, d[100, ])
	d$y[5001] <- 9
	same_as_one_series(d, "when", 0L, c(1, 1) / 24)
	d <- data.frame(day = as.Date("2021-01-01") + 0:729)
	d$promo <- as.integer(seq_len(730) %% 9 == 0)
	d$y <- (seq_len(730) * 7) %% 31 + 0.5
	same_as_one_series(d[c(1:730, 50), ], "day", 0L, c(1, 1))
	## Beside the name of the weekday, whose season stays
	set.seed(5)
	d <- data.frame(day = as.Date("2020-01-01") + 0:699)
	d$dow <- weekdays(d$day)
	d$y <- 5 * (as.POSIXlt(d$day)$wday %in% c(0, 6)) + stats::rnorm(700)
	r <- same_as_one_series(d[c(1:700, 5), ], "day", 0L, c(1, 1))
	expect_match(rule_of(r, "seasonality")$statement, "y varies with the day of the week", fixed = TRUE)
	## A real gap stays, with up to 10% of the rows repeated at random
	set.seed(7)
	hole <- as.Date("2020-01-01") + c(0:299, 340:699)
	for (repeated in c(1, 15, 70)) for (regions in c(2, 4, 20)) {
		d <- data.frame(day = hole[c(1:660, sample(660, repeated))])
		d$region <- paste0("r", sample(regions, nrow(d), TRUE))
		d$y <- stats::rnorm(nrow(d))
		same_as_one_series(d, "day", 1L, c(1, 41))
	}
	## One series on a wall clock read as UTC: one hour comes twice, and the parts of the date are no key
	skip_if_not_installed("nycflights13")
	w <- as.data.frame(nycflights13::weather)
	w <- w[w$origin == "EWR", ]
	w$when <- ISOdatetime(w$year, w$month, w$day, w$hour, 0, 0, tz = "UTC")
	r <- agent_report(w[c("when", "month", "day", "hour", "temp", "humid")], max_findings = 100L)
	expect_match(rule_of(r, "date_gaps")$statement, "^when has 18 gaps in time, the longest")
})

test_that("a column with a level for almost each row is no key", {
	set.seed(4)
	d <- data.frame(name = paste0("p", 1:40), hired = as.Date("2015-01-01") + c(sort(sample(3000, 39)), 1), pay = stats::rnorm(40))
	d$hired[40] <- d$hired[3]
	alone <- gap_numbers(d$hired)
	## All hired on 10 days: most dates repeat
	for (many in c(FALSE, TRUE)) {
		if (many) {
			d$hired <- rep(d$hired[c(1, 2, 5, 9, 14, 20, 21, 28, 33, 39)], 4)
			alone <- gap_numbers(d$hired)
		}
		expect_false(alone$regular)
		r <- gap_report(d, response = "pay")
		for (s in c("forecast", "distribution")) {
			t <- agent_section(r, s)
			t <- t[t$feature == "hired", ]
			expect_false(t$regular)
			expect_equal(t[c("step_days", "n_gaps", "longest_gap_days")], as.data.frame(alone)[c("step_days", "n_gaps", "longest_gap_days")], ignore_attr = TRUE)
		}
		expect_identical(agent_section(r, "forecast")$series_key, "")
	}
	expect_match(rule_of(r, "series_key")$statement, "no text, factor or whole-number column has 2 to 20 levels to tell them apart", fixed = TRUE)
	## Nor is a pair of columns with one row for each combination
	d <- data.frame(day = as.Date("2021-01-01") + rep(c(0, 1, 5, 6, 30), each = 20), a = rep(1:10, 10), b = rep(1:10, each = 10))
	expect_identical(agent_section(gap_report(d), "forecast")$series_key, "")
	## Two rows for each person are enough
	d <- data.frame(name = rep(paste0("p", 1:40), 2), wave = as.Date("2020-01-01") + rep(c(0, 30), each = 40), y = stats::rnorm(80))
	r <- gap_report(d, response = "y")
	expect_identical(agent_section(r, "forecast")$series_key, "name")
	expect_true(agent_section(r, "forecast")$regular)
})

test_that("tables of several series keep their key", {
	set.seed(6)
	d <- expand.grid(when = utc + 3600 * (0:499), s = c("a", "b"), stringsAsFactors = FALSE)
	d$y <- stats::rnorm(1000)
	r <- gap_report(d[-sample(1000, 200), ], response = "y")
	expect_identical(agent_section(r, "forecast")$series_key, "s")
	## Few times repeat, but the series share theirs: a long one and short ones, and a monthly one
	for (d in list(
		data.frame(when = as.Date("2020-01-01") + c(0:399, rep(0:11, 5)), s = rep(letters[1:6], c(400, rep(12, 5)))),
		data.frame(when = c(utc + 3600 * (0:4999)[-c(100, 900, 901)], seq(utc, by = "month", length.out = 7)), s = rep(c("sensor", "meter"), c(4997, 7)))
	)) {
		expect_identical(agent_section(gap_report(d), "forecast")$series_key, "s")
	}
	skip_if_not_installed("ggplot2")
	h <- as.data.frame(ggplot2::txhousing)
	h$when <- as.Date(paste(h$year, h$month, 1, sep = "-"))
	r <- gap_report(h, response = "sales")
	expect_identical(agent_section(r, "forecast")$series_key, "city")
	expect_true(agent_section(r, "forecast")$regular)
})

test_that("the longest gap is a gap, not the usual step of another series", {
	d <- rbind(data.frame(when = utc + 3600 * (0:999)[-500], s = "hourly"), data.frame(when = utc + 86400 * (0:41), s = "daily"))
	d$y <- seq_len(nrow(d)) %% 7 + 0.5
	r <- gap_report(d, response = "y")
	f <- rule_of(r, "irregular_time")
	expect_match(f$statement, "1 gap within the 2 series of s (in hourly) where at least one usual step of its series (1 hour to 1 day) is missing, 2 hours from one row to the next", fixed = TRUE)
	expect_equal(f$evidence[[1L]]$longest_gap_days, 2 / 24)
	expect_equal(f$evidence[[1L]]$max_step_days, 1)
	for (s in c("forecast", "distribution")) {
		t <- agent_section(r, s)
		expect_equal(t$longest_gap_days[t$feature == "when"], 2 / 24)
	}
	x <- agent_report(d, max_findings = 100L)
	expect_match(rule_of(x, "date_gaps")$statement, "1 gap in time within the 2 series of s (in hourly), of 2 hours from one row to the next", fixed = TRUE)
	## One row entered twice changes nothing
	r <- gap_report(d[c(seq_len(nrow(d)), 1), ], response = "y")
	expect_match(rule_of(r, "irregular_time")$statement, "1 gap within the 2 series of s (in hourly)", fixed = TRUE)
	## Without gaps
	r <- gap_report(rbind(d, data.frame(when = utc + 3600 * 499, s = "hourly", y = 1)), response = "y")
	expect_true(agent_section(r, "forecast")$regular)
})

test_that("a blank level of the key is named", {
	for (blank in c("", "  ")) {
		d <- expand.grid(day = as.Date("2021-01-01") + 0:199, s = c(blank, "b"), stringsAsFactors = FALSE)
		d <- d[-c(20, 30, 220), ]
		f <- rule_of(agent_report(d, max_findings = 100L), "date_gaps")
		expect_match(f$statement, paste0("(most in \"", blank, "\": 2)"), fixed = TRUE)
	}
})

test_that("whole days are given in full, in the statement and in the evidence (#380)", {
	d <- data.frame(day = as.Date("2015-01-01") + c(0:30, 2261:2290), y = stats::rnorm(61))
	r <- agent_report(d, response = "y", goal = "forecast", max_findings = 100L)
	shown <- paste(format(r), collapse = "\n")
	expect_match(shown, ", 2231 days from one row to the next", fixed = TRUE)
	expect_match(shown, "longest_gap_days=2231;", fixed = TRUE)
	expect_match(shown, "(2290 days)", fixed = TRUE)
	expect_match(shown, "span_days=2290;", fixed = TRUE)
	expect_match(shown, "max_step_days=2231", fixed = TRUE)
	expect_identical(.days(2231.4), "2231 days")
	expect_identical(.days(12345.6), "12346 days")
	expect_identical(.days(30.4375), "30.4 days")
})
