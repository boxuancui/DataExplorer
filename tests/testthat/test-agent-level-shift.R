## The level_shift rule, the trend finding's caveat and the count of rows left out of the forecast baseline (#300)

shift_day <- function(n) as.Date("2020-01-01") + seq_len(n) - 1L
## A series of n days with noise of standard deviation 1 that moves by `jump` after `at` of them
shift_data <- function(n = 100L, jump = 4, at = 0.5, noise = stats::rnorm(n)) {
	data.frame(when = shift_day(n), y = 10 + jump * (seq_len(n) > at * n) + noise)
}
## Several such series in one table
shift_series <- function(jumps, n = 60L, levels = 10 * seq_along(jumps), scales = 1) {
	do.call(rbind, Map(function(site, jump, level, scale) {
		data.frame(site = site, when = shift_day(n), y = level + scale * (jump * (seq_len(n) > n / 2) + stats::rnorm(n)))
	}, letters[seq_along(jumps)], jumps, levels, scales))
}
shift_report <- function(d, ..., response = "y", goal = "forecast") {
	agent_report(d, response = response, goal = goal, max_findings = 200L, data_expr = "d", ...)
}
shift_findings <- function(d, ids, ...) {
	f <- shift_report(d, ...)$findings
	f[which(f$rule %in% ids)]
}

test_that("a sudden jump is a change of level, not a trend", {
	set.seed(1)
	d <- shift_data()
	r <- shift_report(d)
	f <- r$findings[r$findings$rule == "level_shift"]
	expect_identical(nrow(f), 1L)
	expect_false("trend" %in% r$findings$rule)
	expect_identical(f$section, "forecast")
	expect_equal(f$score, 0.75 * 1.5)
	expect_identical(f$columns[[1]], c("y", "when"))
	before <- mean(d$y[1:50])
	after <- mean(d$y[51:100])
	expect_identical(f$statement, paste0(
		"y jumps from about ", .num(before), " to about ", .num(after), " around 2020-02-20, and is flat on both sides: ",
		"treat it as a change of level, not a trend."
	))
	e <- f$evidence[[1]]
	expect_named(e, c("jump_sd", "share_before", "date", "before", "after"))
	residual <- d$y - rep(c(before, after), each = 50)
	expect_equal(e$jump_sd, (after - before) / sqrt(sum(residual^2) / 98))
	expect_equal(e$share_before, 0.5)
	expect_identical(e$date, "2020-02-20")
	expect_equal(c(e$before, e$after), c(before, after))
	## The trend rule's call, and it runs
	expect_identical(f$call, 'DataExplorer::plot_scatterplot(as.data.frame(d)[c("y", "when")], by = "when")')
	local_device()
	expect_no_error(eval(parse(text = f$call)))
	## A jump down has a negative jump_sd
	d$y <- -d$y
	expect_lt(shift_findings(d, "level_shift")$evidence[[1]]$jump_sd, -3)
	## Without a jump, the trend finding stays
	d$y <- 0.05 * seq_len(100) + d$y - ave(d$y, seq_len(100) > 50)
	expect_identical(shift_findings(d, c("level_shift", "trend"))$rule, "trend")
})

test_that("values = FALSE gives the jump in standard deviations, without its date or levels", {
	set.seed(1)
	r <- shift_report(shift_data(), values = FALSE)
	f <- r$findings[r$findings$rule == "level_shift"]
	e <- f$evidence[[1]]
	expect_named(e, c("jump_sd", "share_before"))
	expect_identical(f$statement, paste0(
		"y jumps once, by ", .num(e$jump_sd), " standard deviations, and is flat on both sides: ",
		"treat it as a change of level, not a trend."
	))
	expect_false(any(grepl("2020|from about", format(r))))
	n <- agent_section(r, "forecast")
	expect_true(all(c("jump_sd", "jump_share_before") %in% names(n)))
	expect_false(any(c("jump_date", "jump_before", "jump_after") %in% names(n)))
})

test_that("the forecast numbers hold the jump, and nothing without one", {
	set.seed(1)
	d <- shift_data()
	d$other <- d$when + 1L
	n <- agent_section(d, "forecast", response = "y", goal = "forecast")
	e <- shift_findings(d, "level_shift")$evidence[[1]]
	expect_equal(as.list(n[1L, c("jump_sd", "jump_share_before", "jump_date", "jump_before", "jump_after")]),
	             stats::setNames(e, c("jump_sd", "jump_share_before", "jump_date", "jump_before", "jump_after")))
	expect_true(is.na(n$jump_sd[2L]))
	d$y <- rnorm(100)
	n <- agent_section(d, "forecast", response = "y", goal = "forecast")
	expect_true(all(is.na(n[c("jump_sd", "jump_share_before", "jump_date", "jump_before", "jump_after")])))
})

test_that("the jump does not depend on the order of the rows, missing, infinite or repeated times", {
	set.seed(3)
	d <- shift_data()
	f <- shift_findings(d, "level_shift")
	expect_identical(shift_findings(d[sample(100), ], "level_shift")$statement, f$statement)
	bad <- rbind(d, data.frame(when = as.Date("2020-02-01") + c(NA, Inf, 0, 1), y = c(900, 900, NA, Inf)))
	expect_identical(shift_findings(bad, "level_shift")$statement, f$statement)
	## Repeated measurements: the break is between two times
	d <- d[rep(seq_len(100), each = 3), ]
	d$y <- d$y + rnorm(300, sd = 0.1)
	expect_identical(shift_findings(d, "level_shift")$evidence[[1]]$date, "2020-02-20")
	## Date-times give the time
	d <- shift_data()
	d$when <- as.POSIXct("2024-03-01", tz = "UTC") + 3600 * (0:99)
	expect_match(shift_findings(d, "level_shift")$statement, "around 2024-03-03 02:00:00, and", fixed = TRUE)
})

test_that("a jump needs 10 points and 10% of them on each side, 3 standard deviations and flat sides", {
	noise <- rep(c(-1, 1), 100)
	step <- function(n, before, jump = 6) shift_data(n, jump, before / n, noise[seq_len(n)])
	fires <- function(d) nrow(shift_findings(d, "level_shift")) == 1L
	expect_true(fires(step(40, 10)))
	expect_false(fires(step(40, 8)))
	expect_true(fires(step(200, 20)))
	expect_false(fires(step(200, 16)))
	expect_false(fires(step(100, 50, 2.5)))
	expect_true(fires(step(100, 50, 3.5)))
	## Both sides rise, or one does
	d <- step(100, 50, 12)
	d$y <- d$y + 0.1 * c(1:50, 1:50)
	expect_false(fires(d))
	d <- step(100, 50, 12)
	d$y[51:100] <- d$y[51:100] + 0.1 * (1:50)
	expect_false(fires(d))
	## It goes back, or goes up again
	set.seed(5)
	d <- shift_data()
	d$y[71:100] <- d$y[71:100] - 4
	expect_false(fires(d))
	d$y[71:100] <- d$y[71:100] + 8
	expect_false(fires(d))
	## It goes back for the last 4 days; 2 are too few to tell
	back <- function(rows) {
		d <- shift_data(100, 5, 0.6, noise[1:100])
		d$y[rows] <- d$y[rows] - 5
		d
	}
	expect_true(fires(back(integer())))
	expect_false(fires(back(97:100)))
	expect_true(fires(back(99:100)))
	## In one of several series
	set.seed(9)
	d <- shift_series(rep(5, 4))
	expect_true(fires(d))
	late <- d$site == "b" & d$when > as.Date("2020-02-24")
	d$y[late] <- d$y[late] - 6
	expect_false(fires(d))
	expect_identical(.agent_thresholds$level_shift_jump, 3)
})

test_that("a jump between two constant values is one, and a constant response or too few rows are not", {
	d <- shift_data(noise = 0)
	expect_match(shift_findings(d, "level_shift")$statement, "^y jumps from about 10 to about 14 around 2020-02-20, and")
	expect_identical(shift_findings(d, "level_shift", values = FALSE)$statement, paste0(
		"y jumps once, from one constant value to another, and is flat on both sides: ",
		"treat it as a change of level, not a trend."
	))
	d$y <- 0.1
	expect_identical(nrow(shift_findings(d, "level_shift")), 0L)
	for (n in c(1:3, 19)) expect_no_error(shift_report(shift_data(n)))
	## Levels far from 0 keep the digits that tell them apart
	d <- shift_data(jump = 40, noise = rep(c(-5, 5), 50))
	d$y <- d$y + 99990
	r <- shift_report(d)
	expect_match(r$findings$statement[r$findings$rule == "level_shift"], "^y jumps from about 100000 to about 100040 around")
	expect_true(any(grepl("before=100000; after=100040", format(r), fixed = TRUE)))
})

test_that("a season on top neither hides a jump nor makes one", {
	set.seed(6)
	week <- 3 * sin(2 * pi * (1:140) / 7)
	f <- shift_findings(shift_data(140, noise = week + rnorm(140)), "level_shift")
	expect_identical(f$evidence[[1]]$date, "2020-03-11")
	expect_equal(f$evidence[[1]]$jump_sd, 4, tolerance = 0.15)
	expect_identical(nrow(shift_findings(shift_data(140, 0, noise = week + rnorm(140)), "level_shift")), 0L)
	## The months of a jump part of the way through a year are not the season's
	noise <- rnorm(72)
	d <- shift_data(72, 5, 0.33, 2 * sin(2 * pi * (1:72) / 12) + noise)
	d$when <- seq(as.Date("2010-01-01"), by = "month", length.out = 72)
	f <- shift_findings(d, "level_shift")
	expect_equal(f$evidence[[1]]$jump_sd, 5 / sd(noise), tolerance = 0.2)
	expect_equal(c(f$evidence[[1]]$before, f$evidence[[1]]$after), c(10, 15), tolerance = 0.05)
})

test_that("a straight line over two calendar years is a trend, not a jump (#356)", {
	set.seed(1)
	day <- as.Date("2022-01-01") + 0:729
	year <- 2 * pi * as.POSIXlt(day)$yday / 365
	d <- data.frame(when = day, y = 100 + 20 * (1:730) / 730 + rnorm(730))
	expect_identical(shift_findings(d, c("level_shift", "trend", "seasonality"))$rule, "trend")
	## Also with a season on top, which a line fitted alone would take a part of
	month <- seq(as.Date("2022-01-01"), by = "month", length.out = 24)
	d <- data.frame(when = month, y = 10 * (1:24) / 12 + 5 * sin(2 * pi * (1:24) / 12) + rnorm(24, sd = 0.5))
	expect_setequal(shift_findings(d, c("level_shift", "trend", "seasonality"))$rule, c("trend", "seasonality"))
	## Also without noise
	for (noise in c(0, 0.01, 0.1)) {
		d <- data.frame(when = month, y = 1:24 + rnorm(24, sd = noise))
		expect_identical(shift_findings(d, c("level_shift", "trend"))$rule, "trend")
	}
	d <- data.frame(when = month, y = rep(c(3, 8), each = 12))
	expect_identical(shift_findings(d, c("level_shift", "trend"))$rule, "level_shift")
	## A jump stays one, in the middle and beside a season
	d <- data.frame(when = day, y = 8 * (1:730 > 365) + rnorm(730))
	expect_identical(shift_findings(d, c("level_shift", "trend", "seasonality"))$rule, "level_shift")
	d <- data.frame(when = day, y = 8 * (1:730 > 300) + 3 * sin(year) + rnorm(730))
	expect_setequal(shift_findings(d, c("level_shift", "trend", "seasonality"))$rule, c("level_shift", "seasonality"))
})

test_that("several series give a jump only when they all do", {
	set.seed(7)
	d <- shift_series(rep(5, 4), scales = c(1, 1, 10, 0.1))
	f <- shift_findings(d, "level_shift")
	expect_identical(nrow(f), 1L)
	at <- d$when >= as.Date("2020-01-31")
	level <- function(rows) .num(mean(tapply(d$y[rows], d$site[rows], mean)))
	expect_identical(f$statement, paste0(
		"y jumps in all 4 series around 2020-01-31, on average from about ", level(!at), " to about ", level(at),
		", and is flat on both sides: treat it as a change of level, not a trend."
	))
	expect_identical(f$evidence[[1]]$series, 4L)
	expect_match(shift_findings(d, "level_shift", values = FALSE)$statement,
	             "^y jumps once in all 4 series, by [0-9.]+ standard deviations on average, and is flat on both sides: treat it")
	## One of them, most of them, or opposite ways
	for (jumps in list(c(20, 0, 0, 0), c(6, 6, 6, 0), c(6, -6, 6, -6))) {
		expect_identical(nrow(shift_findings(shift_series(jumps), "level_shift")), 0L)
	}
	expect_match(shift_findings(shift_series(c(5, 5)), "level_shift")$statement, "^y jumps in both series around 2020-01-31, on average")
	## A series that starts after the jump says nothing about it, and the statement does not count it
	d <- shift_series(rep(5, 6))
	f <- shift_findings(d[!(d$site == "f" & d$when < as.Date("2020-02-10")), ], "level_shift")
	expect_match(f$statement, "^y jumps in 5 of 6 series \\(the other has too few points on one side\\) around 2020-01-31, on average from")
})

test_that("with a date response, each column that jumps is a change of level", {
	set.seed(8)
	n <- 100
	d <- data.frame(when = shift_day(n), jump = 4 * (1:n > 50) + rnorm(n), fall = -5 * (1:n > 30) + rnorm(n),
	                line = 1:n / 10 + rnorm(n), none = rnorm(n))
	f <- shift_findings(d, c("level_shift", "response_time_trend"), response = "when", goal = "explore")
	expect_identical(f$rule, c("level_shift", "level_shift", "response_time_trend"))
	expect_identical(vapply(f$columns, `[`, "", 1L), c("fall", "jump", "line"))
	expect_identical(f$section, rep("response", 3L))
	expect_identical(f$score[1:2], c(0.75, 0.75))
	expect_match(f$statement[2], "^jump jumps from about [-0-9.]+ to about [0-9.]+ around 2020-02-20, and is flat on both sides: treat")
	expect_match(f$statement[1], "around 2020-01-31")
	expect_identical(f$call[2], 'DataExplorer::plot_scatterplot(as.data.frame(d)[c("jump", "when")], by = "when")')
	## Many of them are summed up under the same rule
	many <- data.frame(when = shift_day(n), replicate(8, 4 * (1:n > 50) + rnorm(n)))
	f <- shift_findings(many, c("level_shift", "response_time_trend"), response = "when", goal = "explore")
	expect_identical(f$rule, rep("level_shift", 6L))
	expect_identical(f$statement[6], '3 more columns: that jump at one date; DataExplorer::agent_section(d, "response", goal = "explore", response = "when") lists them.')
	expect_setequal(unlist(f$columns), c("when", paste0("X", 1:8)))
	## The table it points to has the jumps, with their values only when asked for
	jumps <- c("jump_sd", "jump_share_before", "jump_date", "jump_before", "jump_after")
	many$line <- 1:n / 10 + rnorm(n)
	t <- agent_section(many, "response", response = "when", goal = "explore")
	expect_true(all(jumps %in% names(t)))
	expect_setequal(t$feature[!is.na(t$jump_sd)], paste0("X", 1:8))
	expect_identical(t$jump_date[t$feature == "X8"], "2020-02-20")
	expect_equal(t$jump_after[t$feature == "X8"], mean(many$X8[51:100]))
	t <- agent_section(many, "response", response = "when", goal = "explore", values = FALSE)
	expect_identical(intersect(jumps, names(t)), jumps[1:2])
	## One column more
	f <- shift_findings(many[1:7], "level_shift", response = "when", goal = "explore")
	expect_identical(f$statement[6], '1 more column: that jumps at one date; DataExplorer::agent_section(d, "response", goal = "explore", response = "when") lists it.')
	expect_false(any(grepl("jump", names(agent_section(many, "response", response = "X1", goal = "explore")))))
})

with_trend <- "; but a model with this trend forecasts no better than repeating the last value, so do not extend it"
without_trend <- paste0("; but the baseline forecasts the last part of its training data better without this trend than with it, ",
                        "so do not extend it")
no_trend <- ". The baseline forecast found no trend to use"
no_gain <- ". The baseline forecast left out the trend of its training part, as validation was no better with it"
no_better <- ". The baseline forecast does no better than repeating the last value"

test_that("a trend that does not help the forecast says not to extend it", {
	yearly <- function(x) data.frame(when = as.Date(paste0(floor(time(x)), "-07-01")), y = as.numeric(x))
	## The model has the trend and does worse than the last value
	f <- shift_findings(yearly(datasets::nhtemp), c("trend", "forecast_weak"))
	expect_setequal(f$rule, c("trend", "forecast_weak"))
	expect_identical(f$statement[f$rule == "trend"], paste0("y trends upward over when (Spearman rho 0.51)", with_trend, "."))
	## The validation left the trend out
	d <- yearly(datasets::Nile)
	nile <- paste0("y trends downward over when (Spearman rho -0.437)", without_trend, ".")
	expect_identical(shift_findings(d, "trend")$statement, nile)
	expect_identical(shift_findings(d, "trend", values = FALSE)$statement, nile)
	## A trend the model gains from has none
	set.seed(1)
	d <- data.frame(when = shift_day(400), y = 1:400 / 5 + rnorm(400))
	f <- shift_findings(d, c("trend", "forecast_weak"))
	expect_identical(f$rule, "trend")
	expect_match(f$statement, "\\(Spearman rho [0-9.]+\\)\\.$")
	## Too short for a baseline
	expect_match(shift_findings(d[1:30, ], "trend")$statement, "\\(Spearman rho [0-9.]+\\)\\.$")
})

test_that("the trend's caveat says only what the baseline tested", {
	series <- function(use, slope = 1, val_trend = 2, val_level = if (use) 3 else 1) {
		list(found_trend = TRUE, use_trend = use, trend_slope = slope, val_trend = val_trend, val_level = val_level)
	}
	none <- list(found_trend = FALSE, use_trend = FALSE, trend_slope = NA_real_, val_trend = NA_real_, val_level = NA_real_)
	caveat <- function(..., skill = -0.1, seasonal = NA_real_, rho = 0.5) {
		.trend_caveat(list(metrics = data.frame(skill_model = skill, skill_seasonal = seasonal), series = list(...)), rho)
	}
	expect_identical(caveat(series(TRUE)), with_trend)
	expect_identical(caveat(series(FALSE)), without_trend)
	expect_identical(caveat(series(TRUE), skill = 0), with_trend)
	expect_identical(caveat(series(TRUE, -1), rho = -0.5), with_trend)
	expect_null(.trend_caveat(NULL, 0.5))
	## A little better than the last value is better
	expect_null(caveat(series(TRUE), skill = 0.05))
	expect_identical(caveat(series(FALSE), skill = 0.05), no_gain)
	expect_identical(caveat(series(TRUE), seasonal = 0.2), no_better)
	## No trend beyond chance in the training part, and one that was no worse
	for (skill in c(-0.1, 0.05)) {
		expect_identical(caveat(none, skill = skill), no_trend)
		expect_identical(caveat(series(FALSE, val_level = 2), skill = skill), no_gain)
	}
	## The training part goes the other way
	expect_identical(caveat(series(TRUE, -1)), no_better)
	expect_identical(caveat(series(FALSE, -1)), no_gain)
	expect_null(caveat(series(TRUE), skill = NA_real_))
	## Several series that disagree
	expect_identical(caveat(series(TRUE), series(TRUE)), with_trend)
	expect_identical(caveat(series(FALSE), series(FALSE)), without_trend)
	expect_identical(caveat(series(TRUE), series(FALSE)), no_better)
	expect_null(caveat(series(TRUE), series(FALSE), skill = 0.2))
	expect_identical(caveat(none, none), no_trend)
	expect_null(caveat(none, series(FALSE), skill = 0.2))
	expect_identical(caveat(none, series(FALSE)), no_better)
})

test_that("the trend's caveat gives the reason that the recipe gives", {
	said <- function(d) {
		r <- agent_report(d, response = "y", goal = "forecast", data_expr = "d", max_findings = 100L)
		b <- agent_section(r, "baseline")
		list(trend = r$findings$statement[r$findings$rule == "trend"], recipe = b$detail[b$part == "recipe" & b$name == "model"])
	}
	## A trend with a dip in the last part of the training data
	set.seed(3)
	d <- data.frame(when = as.POSIXct("2024-01-01", tz = "UTC") + 3600 * 1:480)
	d$y <- 50 + 0.02 * 1:480 - 3 * (1:480 %in% 301:384) + 6 * sin(2 * pi * 1:480 / 24) + rnorm(480)
	s <- said(d)
	expect_match(s$recipe, "trend left out: validation MAE", fixed = TRUE)
	expect_match(s$trend, paste0(no_gain, "."), fixed = TRUE)
	## A trend only in the part held out
	set.seed(2)
	d <- data.frame(when = shift_day(400), y = pmax(0, 1:400 - 320) / 8 + rnorm(400))
	s <- said(d)
	expect_match(s$recipe, "(trend left out: no trend beyond chance in the training part)", fixed = TRUE)
	expect_match(s$trend, paste0(no_trend, "."), fixed = TRUE)
})

test_that("beside a jump, the weak forecast points to the values since the jump", {
	set.seed(1)
	d <- shift_data()
	since <- paste0("The trend does not beat repeating the last value by 10% or more: ",
	                "forecast y from its values since the jump, or from other columns.")
	expect_identical(shift_findings(d, "forecast_weak")$statement, since)
	expect_identical(shift_findings(d, "forecast_weak", values = FALSE)$statement, since)
	set.seed(1)
	d <- data.frame(when = shift_day(400), y = cumsum(rnorm(400)))
	expect_match(shift_findings(d, "forecast_weak")$statement, "y behaves close to a random walk at this horizon; forecast it from its recent values")
})

test_that("rows left out of the forecast baseline are counted beside the span they are out of", {
	set.seed(2)
	d <- data.frame(when = shift_day(400), y = cumsum(rnorm(400)))
	statement <- function(d, ...) shift_findings(d, "forecast_baseline", ...)$statement
	expect_no_match(statement(d), "left out")
	## The last 40 rows are in the last 20%
	d$y[351:390] <- NA
	d$y[391:400] <- Inf
	f <- shift_findings(d, "forecast_baseline")
	expect_match(f$statement, "^Over the last 20% of the time points \\(69 days\\), .* 50 rows without a usable y were left out, so the span ends with the last usable row\\.$")
	expect_identical(f$evidence[[1]]$rows_dropped, 50L)
	expect_match(statement(d, values = FALSE), " 50 rows without a usable y were left out", fixed = TRUE)
	## One row, and rows without a time or a series
	d <- shift_series(rep(0, 3), n = 100L)
	d$when[7] <- NA
	expect_match(statement(d), " 1 row without a usable when was left out, so", fixed = TRUE)
	d$site[150:151] <- NA
	d$y[250] <- NA
	expect_match(statement(d), " 4 rows without a usable y, when or site were left out, so", fixed = TRUE)
})

test_that("the baseline's trend beside a jump is said to come from it, and is no driver", {
	note <- "The model's trend comes from the jump, so do not extend it."
	set.seed(7)
	d <- shift_data(100, 4, 0.6)
	r <- shift_report(d)
	f <- r$findings
	expect_true("level_shift" %in% f$rule)
	b <- f$statement[f$rule == "forecast_baseline"]
	expect_match(b, "a trend model forecasts y with .* than the last value and .* than the average\\. ")
	expect_true(endsWith(b, note))
	expect_false("forecast_drivers" %in% f$rule)
	expect_true(endsWith(shift_findings(d, "forecast_baseline", values = FALSE)$statement, note))
	## The season stays a driver
	d <- shift_data(140, 6, 0.6, 3 * sin(2 * pi * (1:140) / 7) + rnorm(140, sd = 0.5))
	f <- shift_findings(d, c("level_shift", "forecast_drivers", "forecast_baseline"))
	expect_true("level_shift" %in% f$rule)
	expect_match(f$statement[f$rule == "forecast_baseline"], "a trend \\+ weekday model")
	expect_match(f$statement[f$rule == "forecast_drivers"], "^weekday carries")
	## A jump after the training data is not where its trend comes from
	b <- list(features = "trend", series = list(list(train_time = 1:80, use_trend = TRUE)))
	day <- function(n) as.Date("1970-01-01") + n
	expect_identical(.jump_note(b, list(time = day(61)), "y"), note)
	expect_identical(.jump_note(b, list(time = day(91)), "y"),
	                 "y jumps after the training data, so do not extend the model's trend.")
	## Nor is one that only the last training times are after: the jump's own time counts as one of them
	expect_identical(.jump_note(b, list(time = day(78)), "y"), note)
	near <- "y jumps near the end of the training data, so do not extend the model's trend."
	expect_identical(.jump_note(b, list(time = day(79)), "y"), near)
	expect_identical(.jump_note(b, list(time = day(80)), "y"), near)
	expect_identical(.jump_note(b, list(time = day(81)), "y"),
	                 "y jumps after the training data, so do not extend the model's trend.")
	b$features <- "weekday"
	expect_null(.jump_note(b, list(time = day(61)), "y"))
	b$features <- "trend"
	expect_null(.jump_note(b, NULL, "y"))
})

test_that("a season around the levels is named, and reported as measured there", {
	set.seed(5)
	n <- 72
	d <- data.frame(when = seq(as.Date("2010-01-01"), by = "month", length.out = n),
	                y = 50 + 10 * (1:n > 32) + 4 * sin(2 * pi * (1:n) / 12) + rnorm(n))
	flat <- ", and is flat on both sides apart from a yearly season: treat it as a change of level, not a trend."
	f <- shift_findings(d, c("level_shift", "seasonality"))
	expect_true(endsWith(f$statement[f$rule == "level_shift"], flat))
	expect_true(endsWith(shift_findings(d, "level_shift", values = FALSE)$statement, flat))
	around <- d$y - ave(d$y, 1:n > 32)
	share <- .detect_seasons(d$when, around, NA, 2200, 31, 1)$share
	season <- f[f$rule == "seasonality"]
	expect_equal(season$evidence[[1]]$share, share)
	expect_identical(season$statement, paste0("y varies with the month of the year: ", .pct(share),
	                                          " of its variance around the levels before and after the jump lies between months."))
	numbers <- agent_section(d, "forecast", response = "y", goal = "forecast")
	expect_equal(numbers$month_share, share)
	expect_lt(numbers$month_p_adjusted, 0.001)
	## Two seasons
	hours <- 24 * 7 * 6
	x <- 1:hours
	d <- data.frame(when = as.POSIXct("2024-01-01", tz = "UTC") + 3600 * x,
	                y = 9 * (x > hours / 2) + 2 * sin(2 * pi * x / 24) + 2 * sin(2 * pi * x / (24 * 7)) + rnorm(hours))
	expect_match(shift_findings(d, "level_shift")$statement, "flat on both sides apart from a weekly and a daily season: treat")
	expect_identical(sum(shift_report(d)$findings$rule == "seasonality"), 2L)
	## None
	expect_match(shift_findings(shift_data(140), "level_shift")$statement, "flat on both sides: treat")
	## A weak forecast that knows no season does not say it tried one
	b <- shift_findings(data.frame(when = seq(as.Date("2010-01-01"), by = "month", length.out = n),
	                               y = 50 + 20 * (1:n > 40) + 2 * sin(2 * pi * (1:n) / 12) + rnorm(n, sd = 0.5)),
	                    c("forecast_weak", "seasonality", "forecast_baseline"))
	expect_true("seasonality" %in% b$rule)
	expect_no_match(b$statement[b$rule == "forecast_baseline"], "month")
	expect_match(b$statement[b$rule == "forecast_weak"], "^The baseline, which found no season in its training data, does not beat ")
})

test_that("levels are the values' own means, and a level of 0 is 0", {
	step <- function(y) data.frame(when = shift_day(length(y)), y = y)
	for (after in c(1, 25)) {
		d <- step(rep(c(0, after), c(169, 23)))
		f <- shift_findings(d, "level_shift")
		expect_match(f$statement, paste0("^y jumps from about 0 to about ", after, " around "))
		expect_identical(c(f$evidence[[1]]$before, f$evidence[[1]]$after), c(0, after))
		n <- agent_section(d, "forecast", response = "y", goal = "forecast")
		expect_identical(c(n$jump_before, n$jump_after), c(0, after))
	}
	## A level that only rounding keeps from 0
	d <- step(rep(c(0.1 + 0.2 - 0.3, 5), each = 50))
	expect_match(shift_findings(d, "level_shift")$statement, "^y jumps from about 0 to about 5 around ")
	belts <- data.frame(when = seq(as.Date("1969-01-01"), by = "month", length.out = 192),
	                    y = as.numeric(datasets::Seatbelts[, "law"]))
	expect_match(shift_findings(belts, "level_shift")$statement,
	             "^y jumps from about 0 to about 1 around 1983-02-01, and is flat on both sides: treat")
})

test_that("no average is given over one series", {
	set.seed(11)
	d <- do.call(rbind, lapply(1:6, function(i) {
		n <- if (i == 1L) 400L else 12L
		data.frame(site = letters[i], when = shift_day(n), y = 10 * i + 6 * (seq_len(n) > 100) + rnorm(n))
	}))
	expect_match(shift_findings(d, "level_shift")$statement,
	             "^y jumps in 1 of 6 series \\(the others have too few points on one side\\) around 2020-04-10, from about ")
	expect_match(shift_findings(d, "level_shift", values = FALSE)$statement, "by [0-9.]+ standard deviations, and is flat")
})

test_that("a second jump counts from a quarter of the main one", {
	price <- function(y) nrow(shift_findings(data.frame(when = shift_day(length(y)), y = y), "level_shift"))
	y <- rep(c(9.99, 12.99), each = 60)
	expect_identical(price(replace(y, 1, 9.89)), 1L)
	expect_identical(price(replace(y, 30, 9.49)), 1L)
	## A side that goes from 0 to 1 and back in its last 5 times, beside a jump of 3.9 and one of 4.1
	r <- c(rep(0, 60), rep(1, 55), rep(0, 5)) + rep(c(-0.01, 0.01), 60)
	side <- rep(1:2, each = 60)
	r <- r - ave(r, side)
	expect_true(.second_jump(1:120, r, side, 3.9))
	expect_false(.second_jump(1:120, r, side, 4.1))
})
