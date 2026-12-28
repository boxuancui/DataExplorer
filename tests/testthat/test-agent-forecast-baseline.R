## agent_baseline(goal = "forecast") and the forecast baseline findings

hourly_data <- function(days = 60L) {
	set.seed(1)
	when <- as.POSIXct("2024-01-01", tz = "UTC") + 3600 * (0:(24L * days - 1L))
	hour <- as.POSIXlt(when)$hour
	t_hours <- seq_along(when)
	data.frame(when = when, y = 0.01 * t_hours + 5 * sin(2 * pi * hour / 24) + stats::rnorm(length(when)))
}

walk_data <- function() {
	set.seed(1)
	data.frame(day = as.Date("2023-01-01") + 0:399, y = cumsum(stats::rnorm(400)))
}

monthly_data <- function() {
	set.seed(2)
	when <- seq(as.Date("2016-01-01"), by = "month", length.out = 96)
	m <- as.POSIXlt(when)$mon + 1L
	data.frame(when = when, y = 10 + 4 * sin(2 * pi * m / 12) + stats::rnorm(96, sd = 0.5))
}

series_data <- function() {
	set.seed(3)
	d <- hourly_data(40L)
	do.call(rbind, lapply(c("A", "B", "C"), function(s) transform(d, site = s, y = y + match(s, c("A", "B", "C")) * 10)))
}

fc_findings <- function(d, ...) {
	r <- agent_report(d, response = "y", goal = "forecast", max_findings = 100L, data_expr = "d", ...)
	r$findings[r$findings$section == "baseline"]
}

test_that("a seasonal series gets an hour-of-day season and a model that beats the last value", {
	d <- hourly_data()
	b <- agent_baseline(d, "y", goal = "forecast")
	expect_s3_class(b, "de_agent_baseline")
	expect_identical(b$type, "forecast")
	m <- b$metrics
	expect_identical(m$season, "hour of day")
	expect_gt(m$skill_seasonal, 0.3)
	expect_gt(m$skill_model, 0.3)
	expect_equal(m$skill_model, 1 - m$mae_model / m$mae_last)
	expect_identical(m$n_series, 1L)
	expect_equal(m$horizon, 12 - 1 / 24, tolerance = 0.05)
	expect_named(m, c("mae_last", "mae_seasonal", "mae_model", "mae_mean", "skill_seasonal", "skill_model", "n_train",
	                  "n_test", "n_series", "season", "horizon"))
	expect_true("hour of day" %in% b$importance$feature)
	expect_equal(sum(b$importance$importance), 1)
	f <- fc_findings(d)
	expect_true(all(c("forecast_baseline", "forecast_drivers") %in% f$rule))
	expect_match(f$statement[f$rule == "forecast_drivers"][1], "of what the forecast model gains over its parts\\.$")
	expect_true(any(grepl("^hour of day carries", f$statement[f$rule == "forecast_drivers"])))
	expect_false("forecast_weak" %in% f$rule)
	s <- f$statement[f$rule == "forecast_baseline"]
	expect_match(s, "^Over the last 20% of the time points \\(12 days\\), a trend \\+ hour-of-day model forecasts y with mean absolute error ")
	## The average is a yardstick too: beating the last value alone can be easy
	expect_match(s, "repeating the last day, and [0-9.]+ predicting the training average: [0-9.]+% better than the last value and [0-9.]+% (better|worse) than the average\\.$")
	expect_match(s, paste0(" and ", .num(m$mae_mean), " predicting the training average"), fixed = TRUE)
	expect_equal(f$score[f$rule == "forecast_baseline"], 0.9 * 1.4)
	## Counts in the evidence are exact (the baseline run alone gives the same), the errors are rounded
	ev <- f$evidence[[which(f$rule == "forecast_baseline")]]
	expect_identical(ev$n_test, m$n_test)
	expect_identical(ev$n_train, m$n_train)
	expect_identical(ev$mae_model, signif(m$mae_model, 3))
	expect_identical(f$call[f$rule == "forecast_baseline"], 'DataExplorer::agent_baseline(d, "y", goal = "forecast")')
})

level_data <- function(level) {
	set.seed(1)
	when <- as.POSIXct("2024-01-01", tz = "UTC") + 3600 * (0:(24L * 60L - 1L))
	day <- (seq_along(when) - 1) / 24
	hour <- as.POSIXlt(when)$hour
	data.frame(when = when, y = level(day) + 5 * sin(2 * pi * hour / 24) + stats::rnorm(length(when)))
}

test_that("the trend is kept when validation on the training part prefers it", {
	b <- agent_baseline(hourly_data(), "y", goal = "forecast")
	expect_match(b$recipe$action[b$recipe$column == "model"], "^model: trend \\+ hour of day \\(trend kept: validation MAE [0-9.]+ with it vs [0-9.]+ without\\)$")
	expect_true("trend" %in% b$importance$feature)
	expect_match(fc_findings(hourly_data())$statement[1], "a trend + hour-of-day model forecasts", fixed = TRUE)
})

test_that("a level that turns around late in training leaves the trend out", {
	d <- level_data(function(day) ifelse(day < 40, 0.5 * day, 20 - 2 * (day - 40)))
	b <- agent_baseline(d, "y", goal = "forecast")
	expect_match(b$recipe$action[b$recipe$column == "model"], "^model: season only \\(trend left out: validation MAE [0-9.]+ with it vs [0-9.]+ without\\)$")
	expect_identical(b$importance$feature, "hour of day")
	expect_identical(b$importance$importance, 1)
	f <- fc_findings(d)
	expect_match(f$statement[f$rule == "forecast_baseline"], "an hour-of-day model forecasts", fixed = TRUE)
	expect_false(grepl("trend", f$statement[f$rule == "forecast_baseline"]))
})

test_that("without a season and without a validated trend the model is level-only", {
	## Weekly steps: no weekday, no month season
	set.seed(1)
	k <- 0:79
	d <- data.frame(week = as.Date("2023-01-01") + 7 * k, y = ifelse(k < 40, 0.5 * k, 20 - 3 * (k - 40)) + stats::rnorm(80))
	b <- agent_baseline(d, "y", goal = "forecast")
	expect_match(b$recipe$action[b$recipe$column == "model"], "^model: level only")
	expect_match(fc_findings(d)$statement[1], "a level-only model forecasts", fixed = TRUE)
	expect_identical(nrow(b$importance), 0L)
})

test_that("a model of one part has no drivers, as that part has all of the gain by itself (#340)", {
	d <- level_data(function(day) ifelse(day < 40, 0.5 * day, 20 - 2 * (day - 40)))
	b <- agent_baseline(d, "y", goal = "forecast")
	expect_identical(b$features, "hour of day", ignore_attr = TRUE)
	expect_identical(b$importance$importance, 1)
	## The model must beat the last value for the test to say something
	d <- level_data(function(day) ifelse(seq_along(day) > 1150, 12, 0) * (day < 48))
	b <- agent_baseline(d, "y", goal = "forecast")
	expect_length(b$features, 1L)
	expect_gt(b$metrics$skill_model, 0.1)
	expect_false("forecast_drivers" %in% fc_findings(d)$rule)
	out <- utils::capture.output(print(b))
	expect_true("The model has one part: hour of day" %in% out)
	expect_false(any(grepl("gains over its parts", out)))
	## Of two parts, each has a share
	out <- utils::capture.output(print(agent_baseline(hourly_data(), "y", goal = "forecast")))
	expect_true("Share of what the model gains over its parts" %in% out)
})

test_that("forecast_drivers does not fire when the model does not beat the last value", {
	d <- level_data(function(day) ifelse(day < 30, day, 30))
	b <- agent_baseline(d, "y", goal = "forecast")
	expect_lte(b$metrics$skill_model, 0)
	f <- fc_findings(d)
	expect_false("forecast_drivers" %in% f$rule)
	expect_match(f$statement[f$rule == "forecast_baseline"],
	             "% worse than the last value and [0-9.]+% worse than the average, and [0-9.]+% worse than repeating the last day\\.$")
})

test_that("a random walk is weak: no season, the model does not beat the last value", {
	d <- walk_data()
	b <- agent_baseline(d, "y", goal = "forecast")
	expect_true(is.na(b$metrics$season))
	expect_true(is.na(b$metrics$mae_seasonal))
	f <- fc_findings(d)
	expect_true("forecast_weak" %in% f$rule)
	expect_match(f$statement[f$rule == "forecast_weak"], "^The trend does not beat repeating the last value by 10% or more: y behaves close to a random walk")
	expect_equal(f$score[f$rule == "forecast_weak"], 0.7 * 1.4)
	expect_false(any(grepl("repeating the last (day|week|year)", f$statement)))
})

test_that("monthly data gets a month season", {
	b <- agent_baseline(monthly_data(), "y", goal = "forecast")
	expect_identical(b$metrics$season, "month")
	expect_gt(b$metrics$skill_seasonal, 0.3)
	expect_match(fc_findings(monthly_data())$statement[1], "repeating the last year", fixed = TRUE)
})

test_that("daily data with a weekday pattern gets a weekday season", {
	set.seed(4)
	day <- as.Date("2023-01-01") + 0:199
	d <- data.frame(day = day, y = 3 * as.POSIXlt(day)$wday + stats::rnorm(200))
	expect_identical(agent_baseline(d, "y", goal = "forecast")$metrics$season, "weekday")
})

test_that("the split is by time: every holdout point is later than every training point", {
	b <- agent_baseline(series_data(), "y", goal = "forecast")
	expect_gt(length(b$series), 0L)
	for (s in b$series) {
		expect_true(max(s$train_time) < min(s$test_time))
	}
	expect_equal(b$metrics$n_test, sum(vapply(b$series, function(s) length(s$test_time), 0L)))
})

test_that("series are scored separately and the statement says so", {
	d <- series_data()
	b <- agent_baseline(d, "y", goal = "forecast")
	expect_identical(b$metrics$n_series, 3L)
	expect_identical(b$key, "site")
	f <- fc_findings(d)
	expect_match(f$statement[f$rule == "forecast_baseline"], "per series across 3 series", fixed = TRUE)
	## Each series has its own level (10, 20, 30): a single pooled last value would be far off
	expect_lt(b$metrics$mae_last, 5)
})

test_that("only the 10 series with the most rows are scored, and the rest are listed as skipped", {
	set.seed(5)
	d <- do.call(rbind, lapply(1:12, function(k) {
		n <- 100L + k
		data.frame(day = as.Date("2023-01-01") + 0:(n - 1L), s = k, y = cumsum(stats::rnorm(n)))
	}))
	b <- agent_baseline(d, "y", goal = "forecast")
	expect_identical(b$metrics$n_series, 10L)
	expect_true(any(grepl("2 series skipped", b$recipe$action)))
})

test_that("values = FALSE prints no dates", {
	d <- series_data()
	r <- agent_report(d, response = "y", goal = "forecast", values = FALSE, max_findings = 100L, data_expr = "d")
	f <- r$findings[r$findings$section == "baseline"]
	expect_gt(nrow(f), 0L)
	n <- agent_section(r, "baseline")
	text <- c(f$statement, unlist(lapply(f$evidence, function(e) unlist(e))), f$call, n$detail, n$name, as.character(n$value))
	expect_false(any(grepl("20[0-9]{2}-[0-9]{2}", text)))
	expect_false(any(grepl("[0-9]{2}:[0-9]{2}", text)))
	expect_match(f$statement[f$rule == "forecast_baseline"], "last 20% of the time points", fixed = TRUE)
	expect_true(any(grepl("last 20% of the time points", n$detail)))
})

test_that("the forecast baseline is deterministic", {
	d <- series_data()
	expect_identical(agent_baseline(d, "y", goal = "forecast")$metrics, agent_baseline(d, "y", goal = "forecast")$metrics)
	a <- agent_report(d, response = "y", goal = "forecast", data_expr = "d")
	b <- agent_report(d, response = "y", goal = "forecast", data_expr = "d")
	expect_identical(a$findings$statement, b$findings$statement)
})

test_that("errors are clear", {
	expect_error(agent_baseline(mtcars, "mpg", goal = "forecast"), "agent_baseline(goal = \"forecast\") needs a date or date-time column.", fixed = TRUE)
	d <- walk_data()
	d$g <- rep(c("a", "b"), 200)
	expect_error(agent_baseline(d, "g", goal = "forecast"), "agent_baseline(goal = \"forecast\") needs a numeric response: g", fixed = TRUE)
	expect_error(agent_baseline(d, "y", goal = "forecast", time = "g"), "date")
})

test_that("a series too short to hold out 10 points is not fitted, and the section says why", {
	d <- walk_data()[1:30, ]
	expect_error(agent_baseline(d, "y", goal = "forecast"), "no series")
	r <- agent_report(d, response = "y", goal = "forecast", max_findings = 100L)
	expect_false("baseline" %in% r$findings$section)
	expect_match(r$skipped$reason[r$skipped$section == "baseline"], "has no series with enough data: fewer than 10 holdout points.", fixed = TRUE)
	expect_false("baseline" %in% names(r$sections))
})

test_that("rows with a missing response or time are dropped and counted", {
	d <- walk_data()
	d$y[c(5, 50)] <- NA
	d$day[7] <- NA
	b <- agent_baseline(d, "y", goal = "forecast")
	expect_identical(b$rows_dropped, 3L)
	expect_identical(b$dropped_for, c("y", "day"))
	expect_identical(agent_baseline(walk_data(), "y", goal = "forecast")$dropped_for, character())
})

test_that("a failing forecast fit skips the baseline section and the report still prints", {
	d <- walk_data()
	local_mocked_bindings(.forecast_baseline_run = function(...) stop("boom"))
	r <- agent_report(d, response = "y", goal = "forecast")
	expect_identical(r$skipped$reason[r$skipped$section == "baseline"], "boom")
	expect_false("baseline" %in% r$findings$section)
	expect_output(print(r))
})

test_that("goal = \"predict\" keeps its results, and the two goals' baseline rules stay apart", {
	b <- agent_baseline(mtcars, "mpg")
	expect_identical(b$type, "regression")
	expect_identical(agent_baseline(mtcars, "mpg", goal = "predict")$metrics, b$metrics)
	r <- agent_report(walk_data(), response = "y", goal = "predict", max_findings = 100L)
	expect_false(any(grepl("^forecast_", r$findings$rule)))
	r <- agent_report(walk_data(), response = "y", goal = "forecast", max_findings = 100L)
	expect_false(any(r$findings$rule %in% c("baseline_fit", "baseline_importance", "baseline_dominant", "baseline_weak")))
})

test_that("every forecast baseline call runs", {
	skip_on_cran()
	expect_calls_run(series_data(), response = "y", goal = "forecast")
	expect_calls_run(walk_data(), response = "y", goal = "forecast")
})

test_that("the forecast goal weighs the baseline section by 1.4", {
	expect_identical(.goal_weight("forecast", "baseline"), 1.4)
})

test_that("nycflights13::weather: hourly temperature by origin", {
	skip_on_cran()
	skip_if_not_installed("nycflights13")
	w <- as.data.frame(nycflights13::weather)
	r <- agent_report(w, response = "temp", goal = "forecast", max_findings = 100L, data_expr = "w")
	expect_true("baseline" %in% r$findings$section)
	n <- agent_section(r, "baseline")
	expect_equal(n$value[n$part == "metric" & n$name == "n_series"], 3)
	expect_identical(n$detail[n$part == "metric" & n$name == "season"], "hour of day")
	b <- agent_baseline(w, "temp", goal = "forecast")
	expect_identical(b$metrics$n_series, 3L)
	expect_identical(b$metrics$season, "hour of day")
})

test_that("the statement names each model form with the right article", {
	expect_identical(.model_form("hour of day"), "an hour-of-day")
	expect_identical(.model_form(c("trend", "hour of day")), "a trend + hour-of-day")
	expect_identical(.model_form("weekday"), "a weekday")
	expect_identical(.model_form("month"), "a month-of-year")
	expect_identical(.model_form(c("trend", "weekday", "month")), "a trend + weekday + month-of-year")
	expect_identical(.model_form("trend"), "a trend")
	expect_identical(.model_form(character()), "a level-only")
	## Through the findings
	set.seed(4)
	day <- as.Date("2023-01-01") + 0:199
	wd <- data.frame(day = day, y = 3 * as.POSIXlt(day)$wday + stats::rnorm(200))
	expect_match(fc_findings(wd)$statement[1], "), a weekday model forecasts y", fixed = TRUE)
	expect_match(fc_findings(monthly_data())$statement[1], "), a (trend \\+ )?month-of-year model forecasts y")
	b <- agent_baseline(monthly_data(), "y", goal = "forecast")
	expect_identical(b$metrics$season, "month")
	expect_true("month" %in% b$importance$feature)
})

test_that("the Full details line of a forecast report describes the baseline's errors and model", {
	d <- monthly_data()
	out <- format(agent_report(d, response = "y", goal = "forecast"))
	i <- which(startsWith(out, "Full details: "))
	expect_identical(out[i], 'Full details: DataExplorer::agent_section(d, c("forecast", "baseline"), goal = "forecast", response = "y")')
	expect_identical(out[i + 1L], paste0(
		"Run it before you suggest next steps. It prints every row of these sections, including the baseline's ",
		"errors against each yardstick, what each part of the model adds and how it was set up."
	))
})

test_that("the forecast baseline says when it does about the same as the average", {
	skip_if_not_installed("nycflights13")
	r <- agent_report(nycflights13::weather, goal = "forecast", response = "temp")
	s <- r$findings$statement[r$findings$rule == "forecast_baseline"]
	expect_match(s, "15.2 predicting the training average: 35.8% better than the last value, and about the same as the average. ", fixed = TRUE)
	## A model that is the average itself: no percentage of rounding noise
	r <- agent_report(as.data.frame(ggplot2::economics), goal = "forecast", response = "unemploy")
	expect_match(r$findings$statement[r$findings$rule == "forecast_baseline"], "worse than the last value, and about the same as the average\\.")
})

test_that("the forecast baseline compares with each yardstick that has an error", {
	## Beating the last value alone is easy when it is far from the average, so the statement has both (#326)
	compared <- function(model, last, mean) {
		.forecast_compared(list(mae_model = model, mae_mean = mean, skill_model = if (last > 0) 1 - model / last else NA_real_))
	}
	expect_identical(compared(8, 10, 16), ": 20% better than the last value and 50% better than the average")
	expect_identical(compared(12, 10, 8), ": 20% worse than the last value and 50% worse than the average")
	expect_identical(compared(8, 10, 8.01), ": 20% better than the last value, and about the same as the average")
	expect_identical(compared(8, 0, 16), ": 50% better than the average")
	expect_identical(compared(8, 0, 8), ": about the same as the average")
	expect_identical(compared(8, 10, 0), ": 20% better than the last value")
	expect_identical(compared(0, 0, 0), "")
	expect_identical(compared(NA_real_, 0, 16), "")
	expect_identical(compared(10, 10, 20), ": about the same as the last value and 50% better than the average")
	expect_identical(compared(10, 10, 10), ": about the same as the last value and as the average")
	## Repeating the last season, only when the model is worse than it (#356)
	seasonal <- function(model, last_season) {
		.forecast_compared(list(mae_model = model, mae_mean = 16, skill_model = 0.2, mae_seasonal = last_season, season = "month"))
	}
	expect_identical(seasonal(8, 4), ": 20% better than the last value and 50% better than the average, and 100% worse than repeating the last year")
	expect_identical(seasonal(8, 7.99), ": 20% better than the last value and 50% better than the average")
	expect_identical(seasonal(8, 9), ": 20% better than the last value and 50% better than the average")
})

test_that("rounding errors are no skill (#356)", {
	set.seed(1)
	d <- data.frame(day = as.Date("2024-01-01") + 0:99, y = c(rep(0.1 + 0.2, 80), rnorm(20)))
	expect_identical(agent_baseline(d, "y", goal = "forecast")$metrics$skill_model, 0)
	f <- fc_findings(d)
	expect_match(f$statement[f$rule == "forecast_baseline"], "average: about the same as the last value and as the average.", fixed = TRUE)
	expect_identical(f$statement[f$rule == "forecast_weak"], paste(
		"The model found neither a season nor a trend to use, and its mean does not beat repeating the last value by 10% or more."
	))
})

test_that("a weak forecast is called a random walk only when the values are like one (#356)", {
	weak <- function(y) {
		f <- fc_findings(data.frame(day = as.Date("2024-01-01") + seq_along(y) - 1L, y = y))
		f[f$rule == "forecast_weak"]
	}
	neither <- "The model found neither a season nor a trend to use, and its mean does not beat repeating the last value by 10% or more"
	set.seed(1)
	f <- weak(rnorm(400, 50, 5))
	expect_identical(f$statement, paste0(
		neither, ": y varies around a constant average, and its values show no relation to the ones before; forecast it from that ",
		"average or from other columns."
	))
	expect_lt(abs(f$evidence[[1]]$autocorrelation), 0.1)
	set.seed(1)
	f <- weak(cumsum(rnorm(400)))
	expect_match(f$statement, "by 10% or more: y behaves close to a random walk at this horizon; forecast it from its recent values or from other columns.", fixed = TRUE)
	expect_gt(f$evidence[[1]]$autocorrelation, 0.9)
	## Related, but not as in a random walk: neither can be said
	said <- vapply(1:40, function(i) {
		set.seed(i)
		c(weak(as.numeric(stats::arima.sim(list(ar = 0.6), 300)))$statement, NA)[1L]
	}, "")
	said <- said[!is.na(said)]
	expect_gt(length(said), 5L)
	expect_match(said, "repeating the last value by 10% or more.", fixed = TRUE)
	expect_false(any(grepl("random walk|constant average", said)))
	## Each series around its own
	set.seed(5)
	d <- expand.grid(day = as.Date("2024-01-01") + 0:199, site = c("a", "b", "c"))
	d$y <- 10 * as.integer(d$site) + rnorm(600)
	f <- fc_findings(d)
	expect_match(f$statement[f$rule == "forecast_weak"], ": y varies around a constant average in each series, and", fixed = TRUE)
})

test_that("a trend does not hide the season from the baseline (#356)", {
	d <- data.frame(when = seq(as.Date("1949-01-01"), by = "month", length.out = 144), y = as.numeric(AirPassengers))
	m <- agent_baseline(d, "y", goal = "forecast")$metrics
	expect_identical(m$season, "month")
	## lm(y ~ time + month) on the first 115 months, and the values of the last 12 of them
	train <- 1:115
	month <- factor(rep_len(1:12, 144))
	fit <- lm(y ~ day + month, data.frame(y = d$y, day = as.numeric(d$when), month = month), subset = train)
	expect_equal(m$mae_model, mean(abs(d$y[-train] - predict(fit, data.frame(day = as.numeric(d$when), month = month))[-train])))
	expect_equal(m$mae_seasonal, mean(abs(d$y[-train] - d$y[104:115][(116:144 - 104) %% 12 + 1])))
})

## A line, a season of a year, and noise
grown <- function(n, slope = 30, season = 5, noise = 2, by = 1L) {
	k <- seq(1L, by = by, length.out = n)
	data.frame(day = as.Date("2022-01-01") + k - 1L, y = slope * k / 365 + season * sin(2 * pi * k / 365) + stats::rnorm(n, 0, noise))
}

test_that("finding the yearly season does not cost the model its trend (#356)", {
	## 2.5 to 3.1 years, as days and as weeks
	for (d in list(quote(grown(913)), quote(grown(1095)), quote(grown(130, by = 7L)), quote(grown(156, by = 7L)))) {
		set.seed(1)
		b <- agent_baseline(eval(d), "y", goal = "forecast")
		expect_true("trend" %in% b$features)
		expect_gt(b$metrics$skill_model, 0.2)
	}
})

test_that("a yearly season without a trend is found in 2 years of training data (#356)", {
	found <- vapply(1:20, function(i) {
		set.seed(i)
		agent_baseline(grown(131, slope = 0, season = 3, by = 7L), "y", goal = "forecast")$metrics$season
	}, "")
	expect_gte(sum(found %in% "month"), 18L)
})

test_that("a series too short for the yearly season is scored without it (#356)", {
	set.seed(1)
	d <- grown(890)
	b <- agent_baseline(d, "y", goal = "forecast")
	expect_identical(unname(b$features), "trend")
	expect_true(is.na(b$metrics$season))
	expect_true(is.na(b$metrics$mae_seasonal))
	expect_gt(b$metrics$skill_model, 0.3)
	## Beside longer ones, which keep it
	set.seed(1)
	d <- do.call(rbind, lapply(1:8, function(i) cbind(site = letters[i], grown(if (i == 1) 1460 else 400))))
	b <- agent_baseline(d, "y", goal = "forecast")
	expect_identical(b$metrics$n_series, 8L)
	expect_identical(b$metrics$season, "month")
	expect_identical(vapply(b$series, function(s) is.finite(s$mae_seasonal), TRUE), rep(c(TRUE, FALSE), c(1, 7)))
	## Each month comes once in a short series, so taking the months out would take its trend
	expect_true(all(vapply(b$series, function(s) s$use_trend, TRUE)))
	expect_gt(b$metrics$skill_model, 0.3)
	expect_match(b$recipe$action, "season left out of 7 of 8 series: fewer than 2 full seasons of training data", fixed = TRUE, all = FALSE)
	## The last season is compared on the series that have one
	expect_equal(b$metrics$mae_seasonal, b$series[[1]]$mae_seasonal)
	expect_equal(b$metrics$skill_seasonal, 1 - b$series[[1]]$mae_seasonal / b$series[[1]]$mae_last)
	f <- fc_findings(d)$statement[1]
	expect_match(f, " a trend + month-of-year model (the month in 1 of 8 series) forecasts y ", fixed = TRUE)
	expect_match(f, " repeating the last year (in 1 of 8 series), and ", fixed = TRUE)
	expect_false(grepl("left out", f))
	out <- utils::capture.output(print(b))
	expect_true("Season: month (mae_seasonal and skill_seasonal are those of the 1 of 8 series that have it)" %in% out)
	set.seed(1)
	expect_true("Season: month" %in% utils::capture.output(print(agent_baseline(grown(1460), "y", goal = "forecast"))))
})

test_that("a season left out as too short is not called missing (#356)", {
	short <- " The yearly season is left out, as the training data has fewer than 2 full seasons."
	for (values in c(TRUE, FALSE)) {
		set.seed(2)
		r <- agent_report(grown(876, slope = 0, season = 1.5), response = "y", goal = "forecast", max_findings = 100L, values = values)
		f <- r$findings
		expect_match(f$statement[f$rule == "seasonality"], "month of the year", fixed = TRUE)
		expect_true(endsWith(f$statement[f$rule == "forecast_baseline"], short))
		expect_match(f$statement[f$rule == "forecast_weak"], paste(
			"^The model has no trend and leaves out the yearly season, and its mean does not beat repeating the last value by 10% or more"
		))
		expect_false(any(grepl("neither a season|constant average", f$statement)))
	}
	## With a trend, and in each of several series
	set.seed(1)
	d <- grown(876)
	expect_true(endsWith(fc_findings(d)$statement[1], short))
	set.seed(1)
	d <- rbind(cbind(site = "a", grown(876)), cbind(site = "b", grown(860)))
	expect_true(endsWith(
		fc_findings(d)$statement[1],
		" The yearly season is left out, as the training data of each series has fewer than 2 full seasons."
	))
})

test_that("a weak forecast of plain growth is no random walk (#356)", {
	weak <- function(d) {
		f <- fc_findings(d)
		f$statement[f$rule == "forecast_weak"]
	}
	quarter <- seq(as.Date("1960-01-01"), by = "quarter", length.out = 84)
	expect_match(weak(data.frame(day = quarter, y = as.numeric(JohnsonJohnson))), "repeating the last value by 10% or more\\.$")
	set.seed(1)
	d <- data.frame(day = as.Date("2022-01-01") + 0:399, y = 50 * (1:400 / 400)^3 + rnorm(400))
	expect_match(weak(d), "repeating the last value by 10% or more\\.$")
	## No correlation is above 1
	expect_lte(.neighbour_relation(list(1:60 + 0))$value, 1)
})

test_that("the statement says that the error is that of averages when times repeat without a key (#356)", {
	set.seed(1)
	d <- data.frame(day = rep(as.Date("2024-01-01") + 0:199, 60), y = rnorm(12000, 100, 20))
	d$y[1] <- NA
	f <- fc_findings(d)
	expect_match(f$statement[f$rule == "forecast_baseline"],
	             " model forecasts the mean of y at each time (11999 rows over 200 times) with mean absolute error ", fixed = TRUE)
	expect_match(fc_findings(d[2:200, ])$statement[1], " model forecasts y with ", fixed = TRUE)
	expect_match(fc_findings(series_data())$statement[1], " model forecasts y with ", fixed = TRUE)
})

test_that("the order of the rows does not choose the series scored (#356)", {
	set.seed(1)
	d <- expand.grid(day = as.Date("2024-01-01") + 0:99, site = sprintf("s%02d", 1:20), stringsAsFactors = FALSE)
	d$y <- rnorm(2000, sd = rep(1:20, each = 100))
	first <- agent_baseline(d[d$site <= "s10", ], "y", goal = "forecast")$metrics
	expect_equal(agent_baseline(d, "y", goal = "forecast")$metrics, first)
	expect_equal(agent_baseline(d[sample(nrow(d)), ], "y", goal = "forecast")$metrics, first)
	expect_match(fc_findings(d)$statement[1], "per series across 10 of 20 series)", fixed = TRUE)
})

test_that("a model without parts prints no empty table (#356)", {
	d <- data.frame(year = seq(as.Date("1871-01-01"), by = "year", length.out = 100), y = as.numeric(Nile))
	out <- utils::capture.output(print(agent_baseline(d, "y", goal = "forecast")))
	expect_true("The model has no parts: it predicts the training average" %in% out)
	expect_false(any(grepl("0 rows|Share of what", out)))
})

test_that("rows that never have both the response and a time are the reason given", {
	d <- walk_data()
	d$y[1:200] <- NA
	d$day[201:400] <- NA
	reason <- "agent_baseline(goal = \"forecast\") has no series with enough data: the response and day are never present in the same row."
	expect_error(agent_baseline(d, "y", goal = "forecast"), reason, fixed = TRUE)
	r <- agent_report(d, response = "y", goal = "forecast")
	expect_match(r$skipped$reason[r$skipped$section == "baseline"], "the response and day are never present in the same row.", fixed = TRUE)
})

test_that("a series whose key is the text \"NaN\" is forecast like the others (#349)", {
	set.seed(1)
	d <- expand.grid(day = as.Date("2024-01-01") + 0:199, s = c("NaN", "p", "q"), stringsAsFactors = FALSE)
	d$y <- cumsum(rnorm(600))
	other <- transform(d, s = sub("NaN", "Nan", s))
	b <- agent_baseline(d, "y", goal = "forecast")
	expect_identical(b$metrics$n_series, 3L)
	expect_identical(b$metrics, agent_baseline(other, "y", goal = "forecast")$metrics)
	statements <- function(d) {
		f <- agent_report(d, response = "y", goal = "forecast", max_findings = 100L)$findings
		gsub("NaN", "Nan", f$statement)
	}
	expect_identical(statements(d), statements(other))
})

test_that("the errors of several series are averaged over their held-out points (#359)", {
	set.seed(4)
	d <- do.call(rbind, Map(function(site, n, level) {
		data.frame(site = site, day = as.Date("2024-01-01") + seq_len(n) - 1, y = level * rnorm(n))
	}, c("a", "b"), c(300, 60), c(1, 50)))
	m <- agent_baseline(d, "y", goal = "forecast")$metrics
	expect_identical(m$n_series, 2L)
	errors <- lapply(split(d$y, d$site), function(y) {
		train <- seq_len(0.8 * length(y))
		list(last = abs(y[-train] - y[max(train)]), mean = abs(y[-train] - mean(y[train])))
	})
	expect_identical(lengths(lapply(errors, `[[`, "last")), c(a = 60L, b = 12L))
	expect_equal(m$mae_last, mean(unlist(lapply(errors, `[[`, "last"))))
	expect_equal(m$mae_mean, mean(unlist(lapply(errors, `[[`, "mean"))))
})
