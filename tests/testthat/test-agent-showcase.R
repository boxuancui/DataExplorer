## The headline findings of the case studies on the website (vignettes/articles/case-*.Rmd), checked on the real
## data, so the articles' claims stay true as the rules change.

## Is there a finding of `rule` whose columns include `column`?
has_finding <- function(f, rule, column) {
	any(f$rule == rule & vapply(f$columns, function(cols) column %in% cols, TRUE))
}

test_that("Ames: the likely target, missing values, the garage columns, skew and identifiers", {
	skip_if_not_installed("AmesHousing")
	r <- agent_report(AmesHousing::ames_raw)
	f <- r$findings
	expect_identical(f$columns[f$rule == "likely_targets"][[1L]], "SalePrice")
	expect_true(has_finding(f, "missing_heavy", "Pool QC"))
	## The houses without a garage: 157 to 159 rows, one finding for the five columns
	garage <- c("Garage Type", "Garage Yr Blt", "Garage Finish", "Garage Qual", "Garage Cond")
	expect_true(any(f$rule == "missing_together" & vapply(f$columns, identical, TRUE, garage)))
	## SalePrice (skewness 1.74) is in the skewed rule's summary, behind five more skewed columns; once it is the
	## response, as the likely target suggests, its skew comes first
	expect_true(has_finding(f, "skewed", "SalePrice"))
	p <- agent_report(AmesHousing::ames_raw, response = "SalePrice")$findings
	p <- p[p$section == "predict"]
	expect_identical(p$rule[1L], "target_balance")
	expect_match(p$statement[1L], "SalePrice is skewed to the right", fixed = TRUE)
	expect_true(has_finding(f, "id_like", "Order"))
	expect_true(has_finding(f, "id_like", "PID"))
})

test_that("Ames and weather: the garage of 2207 and the wind of 1048 are named, prices and delays are not (#325)", {
	skip_if_not_installed("AmesHousing")
	skip_if_not_installed("nycflights13")
	skip_if_not_installed("ggplot2")
	f <- agent_report(AmesHousing::ames_raw)$findings
	expect_identical(f$columns[f$rule == "lone_values"], list("Garage Yr Blt"))
	expect_identical(f$statement[f$rule == "lone_values"],
	                 "Garage Yr Blt has 1 value far from all the others: 2207, while the rest run from 1895 to 2010; check whether it is an error.")
	f <- agent_report(nycflights13::weather, response = "temp", goal = "forecast")$findings
	expect_identical(f$columns[f$rule == "lone_values"], list("wind_speed"))
	expect_identical(f$statement[f$rule == "lone_values"],
	                 "wind_speed has 1 value far from all the others: 1048, while the rest run from 0 to 42.6; check whether it is an error.")
	## Nothing but this value made it skewed
	expect_false(any(f$rule %in% c("skewed", "heavy_tails", "outliers") & f$columns == "wind_speed"))
	## As the response it is not called skewed for it either; a price is
	## (February, the month of the 1048)
	windy <- nycflights13::weather[nycflights13::weather$month == 2, ]
	f <- agent_report(windy, response = "wind_speed", goal = "predict", max_findings = 100L)$findings
	expect_false("target_balance" %in% f$rule)
	expect_identical(f$statement[1L], paste(
		"wind_speed has 1 value far from all the others: 1048, while the rest run from 0 to 34.5; check whether it is an error:",
		"the baseline and the relationships with wind_speed are computed with it, so if it is wrong, run the report again without it."
	))
	for (most in c(1L, 2L, 8L)) {
		f <- agent_report(windy, response = "wind_speed", goal = "predict", max_findings = most)$findings
		expect_identical(f$rule[1L], "lone_values")
	}
	f <- agent_report(ggplot2::diamonds[seq(1, 53940, by = 20), ], response = "price", goal = "predict", max_findings = 100L)$findings
	expect_match(f$statement[f$rule == "target_balance"], "^price is skewed to the right")
	for (x in list(nycflights13::flights$arr_delay, nycflights13::flights$dep_delay, ggplot2::diamonds$price, AmesHousing::ames_raw$SalePrice)) {
		expect_null(.far_values(x))
	}
})

test_that("Ames with values = FALSE names no neighbourhood", {
	skip_if_not_installed("AmesHousing")
	out <- paste(capture.output(print(agent_report(AmesHousing::ames_raw, values = FALSE))), collapse = "\n")
	levels <- unique(stats::na.omit(AmesHousing::ames_raw$Neighborhood))
	expect_false(any(vapply(levels, grepl, TRUE, out, fixed = TRUE)))
})

test_that("penguins_raw: every call runs on its non-syntactic names, and cluster finds the scales", {
	skip_if(getRversion() < "4.5", "datasets::penguins_raw needs R 4.5")
	d <- get("penguins_raw", envir = asNamespace("datasets"))
	expect_gt(length(expect_calls_run(d)), 0L)
	expect_gt(length(expect_calls_run(d, goal = "cluster")), 0L)
	f <- agent_report(d, goal = "cluster")$findings
	expect_true("scale_spread" %in% f$rule)
	## Sample Number counts the birds of each species
	expect_identical(f$statement[f$rule == "ids_to_drop"], paste(
		"Sample Number counts up by one and starts again; leave it out of the clustering unless it is a real measure."
	))
	tendency <- f[f$rule == "cluster_tendency"]
	expect_identical(tendency$evidence[[1]]$k, 2L)
	expect_false("Sample Number" %in% tendency$columns[[1]])
	expect_no_match(tendency$call, "Sample Number", fixed = TRUE)
})

test_that("weather: forecasting temp finds the uneven hourly steps, the three airports and the daily cycle", {
	skip_if_not_installed("nycflights13")
	f <- agent_report(nycflights13::weather, response = "temp", goal = "forecast")$findings
	expect_true("irregular_time" %in% f$rule)
	expect_identical(f$columns[f$rule == "series_key"], list(c("time_hour", "origin")))
	expect_identical(f$evidence[f$rule == "series_key"][[1L]]$series, 3L)
	hour <- f$evidence[f$rule == "seasonality"]
	expect_identical(vapply(hour, `[[`, "", "period"), "hour")
})

test_that("flights: dep_delay is the first finding when predicting arr_delay", {
	skip_on_cran()
	skip_if_not_installed("nycflights13")
	f <- agent_report(nycflights13::flights, response = "arr_delay", goal = "predict")$findings
	expect_identical(f$rule[1L], "leakage")
	expect_identical(f$columns[[1L]], c("dep_delay", "arr_delay"))
})
