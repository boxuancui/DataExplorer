## Infinite values must not stop a report or a plot (#294)
## Each test checks its behaviour once, and after skip_on_cran() for every kind of infinite column and goal
infinite_data <- function(kind) {
	set.seed(1)
	n <- 60L
	d <- data.frame(
		a = rnorm(n), b = rnorm(n), g = sample(c("x", "y", "z"), n, TRUE), y = sample(c("no", "yes"), n, TRUE),
		t = as.Date("2020-01-01") + seq_len(n), stringsAsFactors = FALSE
	)
	d$m <- d$b + rnorm(n)
	switch(kind,
		posinf = d$a[3L] <- Inf,
		neginf = d$a[3L] <- -Inf,
		both = d$a[c(3L, 7L)] <- c(Inf, -Inf),
		allinf = d$a <- rep(Inf, n),
		allneg = d$a <- rep(-Inf, n),
		allboth = d$a <- rep(c(Inf, -Inf), length.out = n),
		binary = d$a <- rep(c(0, Inf), length.out = n)
	)
	d
}
infinite_kinds <- c("posinf", "neginf", "both", "allinf", "allneg", "allboth", "binary")
## Columns with one value are dropped before the analysis, as before, infinite or not
skips_pca <- c("posinf", "neginf", "both", "allboth", "binary")
infinite_reason <- "Infinite values in a. Replace them with NA to include them."

## Draw every page, so errors raised while drawing show
build <- function(plots) {
	if (inherits(plots, "ggplot")) plots <- list(plots)
	for (p in plots) ggplot2::ggplot_build(p)
}

test_that("plot_prcomp skips infinite values, naming the columns (#294)", {
	for (kind in skips_pca) {
		e <- tryCatch(plot_prcomp(infinite_data(kind)), error = identity)
		expect_s3_class(e, "dataexplorer_skip")
		expect_identical(conditionMessage(e), infinite_reason, info = kind)
	}
	## Whatever prcomp_args say
	expect_error(plot_prcomp(infinite_data("posinf"), prcomp_args = list()), infinite_reason, fixed = TRUE)
})

test_that("plot_prcomp drops a column holding only one infinite value for zero variance, as before (#294)", {
	expect_warning(plot_prcomp(infinite_data("allinf")), "zero variance")
	skip_on_cran()
	expect_warning(plot_prcomp(infinite_data("allneg")), "zero variance")
})

test_that("the reason names up to 5 columns (#294)", {
	d <- as.data.frame(matrix(c(Inf, 1, 2), 3L, 7L))
	expect_error(plot_prcomp(d), "Infinite values in V1, V2, V3, V4, V5 and 2 more. Replace them with NA to include them.",
	             fixed = TRUE)
})

test_that("the planner gives plot_prcomp's reason (#294)", {
	for (kind in skips_pca) {
		d <- infinite_data(kind)
		for (y in list(NULL, "y")) {
			plan <- .plan_sections(d, y, configure_report())
			pca <- Filter(function(s) s$id == "principal_component_analysis", plan)[[1L]]
			expect_identical(pca$reason, paste(infinite_reason, "Skipping principal component analysis."), info = kind)
		}
	}
	## The response is left out of the analysis
	plan <- .plan_sections(infinite_data("posinf"), "a", configure_report())
	expect_null(Filter(function(s) s$id == "principal_component_analysis", plan)[[1L]]$reason)
	## Rows the report leaves out do not count
	d <- infinite_data("posinf")
	d$b[3L] <- NA
	plan <- .plan_sections(d, NULL, configure_report())
	expect_null(Filter(function(s) s$id == "principal_component_analysis", plan)[[1L]]$reason)
})

test_that("every plot function draws data with infinite values (#294)", {
	grDevices::pdf(NULL)
	on.exit(grDevices::dev.off())
	expect_no_error(suppressWarnings(suppressMessages({
		d <- infinite_data("both")
		build(plot_bar(d, with = "a"))
		build(plot_histogram(d))
		build(plot_density(d))
		build(plot_boxplot(d, by = "y"))
		build(plot_scatterplot(d, by = "a"))
	})))
	skip_on_cran()
	for (kind in infinite_kinds) {
		d <- infinite_data(kind)
		expect_no_error(suppressWarnings(suppressMessages({
			plot_str(d, print_network = FALSE)
			build(plot_intro(d))
			build(plot_missing(d))
			build(plot_bar(d))
			build(plot_bar(d, with = "a"))
			build(plot_bar(d, by = "g"))
			build(plot_histogram(d))
			build(plot_density(d))
			build(plot_qq(d))
			build(plot_correlation(d))
			build(plot_boxplot(d, by = "y"))
			build(plot_scatterplot(d, by = "b"))
			build(plot_scatterplot(d, by = "a"))
		})))
	}
})

test_that("a feature with infinite values can break the plots down (#294)", {
	grDevices::pdf(NULL)
	on.exit(grDevices::dev.off())
	broken_down <- function(kind, funs) {
		for (fun in funs) expect_no_error(suppressWarnings(build(fun(infinite_data(kind), by = "a"))))
	}
	broken_down("both", list(plot_histogram, plot_boxplot))
	broken_down("binary", list(plot_bar))
	skip_on_cran()
	for (kind in infinite_kinds) broken_down(kind, list(plot_histogram, plot_density, plot_qq, plot_boxplot))
	## a is a number with too many values to be a bar chart's `by` unless it has at most two
	for (kind in c("allinf", "allneg", "allboth", "binary")) {
		expect_no_error(build(plot_bar(infinite_data(kind), by = "a")))
	}
})

test_that("plot_qq leaves a page without finite values empty (#294)", {
	grDevices::pdf(NULL)
	on.exit(grDevices::dev.off())
	d <- data.frame(a = c(Inf, -Inf, Inf), b = c(Inf, -Inf, -Inf))
	expect_no_error(build(plot_qq(d)))
	d$g <- c("x", "y", "x")
	expect_no_error(build(plot_qq(d, by = "g")))
	## A second page of infinite values only
	d <- cbind(infinite_data("none"), u = Inf, v = -Inf)
	expect_no_error(suppressWarnings(build(plot_qq(d[c("a", "b", "u", "v")], nrow = 1L, ncol = 2L))))
	skip_on_cran()
	skip_if_not(rmarkdown::pandoc_available(), "Pandoc is required to render a report")
	m <- suppressWarnings(render_manifest(data.frame(a = c(Inf, -Inf), b = c(Inf, -Inf))))
	expect_length(grep("^## Error", m$errors), 0)
})

test_that("numbers with fewer than two finite values are grouped by value (#294)", {
	expect_identical(levels(.groupBy(c(Inf, -Inf, Inf, NA))), c("[-Inf,-Inf]", "[Inf,Inf]"))
	expect_identical(as.character(.groupBy(c(0, Inf, NA))), c("[0,0]", "[Inf,Inf]", NA))
	## With two or more, as before: infinite values are in no group
	expect_identical(.groupBy(c(1:10, Inf)), ggplot2::cut_interval(c(1:10, Inf), 5))
	## Dates too
	dates <- structure(c(18000, 18010, Inf), class = "Date")
	expect_identical(is.na(.groupBy(dates)), c(FALSE, FALSE, TRUE))
})

test_that("agent_report finishes for every goal, and lists pca as skipped (#294)", {
	finishes <- function(kind, goals, responses) {
		d <- infinite_data(kind)
		for (goal in goals) {
			for (y in responses) {
				if (goal == "predict" && is.null(y)) next
				info <- paste(kind, goal, y)
				r <- suppressWarnings(agent_report(d, response = y, goal = goal, data_expr = "d"))
				text <- format(r)
				expect_false(any(grepl("NaN", text)), info = info)
				## Without a or with a alone as the response, there is nothing infinite to analyse
				if (kind %in% skips_pca && !identical(y, "a")) {
					expect_identical(r$skipped$reason[r$skipped$section == "pca"],
					                 paste(infinite_reason, "Skipping principal component analysis."), info = info)
				}
				## An all-infinite or 0-and-Inf response leaves nothing to fit
				no_model <- identical(y, "a") && kind %in% c("allinf", "allneg", "allboth", "binary")
				if (goal == "predict" && !no_model) expect_true("baseline" %in% names(r$sections), info = info)
			}
		}
		## The goal assumed
		expect_no_error(suppressWarnings(agent_report(d)))
		expect_no_error(suppressWarnings(agent_report(d, response = "a")))
	}
	goals <- c("explore", "predict", "cluster", "forecast")
	finishes("both", goals, "y")
	finishes("binary", goals, "a")
	skip_on_cran()
	for (kind in infinite_kinds) finishes(kind, goals, list(NULL, "y", "a", "b"))
})

test_that("moments of a column with infinite values are NA (#294)", {
	for (kind in infinite_kinds) {
		r <- suppressWarnings(agent_report(infinite_data(kind)))
		t <- agent_section(r, "distribution")
		row <- t[t$feature %in% "a", ]
		for (moment in c("mean", "sd", "skewness", "kurtosis")) {
			expect_true(all(is.na(row[[moment]]) & !is.nan(row[[moment]])), info = paste(kind, moment))
		}
		expect_false(any(vapply(t, function(x) any(is.nan(x)), TRUE)), info = kind)
		## Other columns keep theirs
		expect_false(anyNA(t$mean[t$feature %in% c("b", "m")]), info = kind)
	}
})

test_that("agent_baseline says why a response cannot be modelled (#294)", {
	expect_error(agent_baseline(infinite_data("binary"), "a"), "agent_baseline() needs a response with at least 2 finite values: a",
	             fixed = TRUE)
	expect_s3_class(agent_baseline(infinite_data("both"), "a"), "de_agent_baseline")
})

test_that("create_report finishes, and says why principal components are skipped (#294)", {
	skip_on_cran()
	skip_if_not(rmarkdown::pandoc_available(), "Pandoc is required to render a report")
	for (kind in infinite_kinds) {
		d <- infinite_data(kind)
		for (y in list(NULL, "y", "a")) {
			m <- suppressWarnings(render_manifest(d, y = y))
			## Plotting infinite values warns, but nothing fails
			expect_length(grep("^## Error", m$errors), 0)
			if (kind %in% skips_pca && !identical(y, "a")) {
				expect_true(any(grepl(paste(infinite_reason, "Skipping principal component analysis."), m$text, fixed = TRUE)),
				            info = paste(kind, y))
			}
		}
	}
})

## A daily series with one cell of its time column set to `value`
dated_data <- function(n, value, row = 5L, class = "Date", series = 1L) {
	set.seed(1)
	when <- if (class == "Date") as.Date("2020-01-01") + seq_len(n) - 1L else {
		as.POSIXct("2020-01-01", tz = "UTC") + 3600 * (seq_len(n) - 1L)
	}
	d <- data.frame(t = rep(when, series), y = stats::rnorm(n * series), x = stats::rnorm(n * series))
	if (series > 1L) d$site <- rep(letters[seq_len(series)], each = n)
	d$t[row] <- if (is.na(value)) NA else .POSIXct(value, tz = "UTC")
	if (class == "Date") d$t <- structure(as.numeric(d$t) / if (inherits(d$t, "POSIXt")) 86400 else 1, class = "Date")
	d
}

test_that("an infinite time does not stop the forecast baseline (#294)", {
	as_missing <- function(class, value, row) {
		info <- paste(class, value, row)
		d <- dated_data(400L, value, row, class)
		b <- agent_baseline(d, "y", goal = "forecast")
		missing <- agent_baseline(dated_data(400L, NA, row, class), "y", goal = "forecast")
		expect_identical(b$metrics, missing$metrics, info = info)
		expect_identical(b$rows_dropped, 1L, info = info)
		r <- agent_report(d, "y", goal = "forecast")
		expect_false("baseline" %in% r$skipped$section, info = info)
	}
	for (class in c("Date", "POSIXct")) as_missing(class, Inf, 400L)
	skip_on_cran()
	for (class in c("Date", "POSIXct")) {
		for (value in c(Inf, -Inf)) {
			for (row in c(1L, 100L, 400L)) as_missing(class, value, row)
		}
	}
})

test_that("an infinite date does not stop the predict baseline (#294)", {
	for (class in c("Date", "POSIXct")) {
		for (value in c(Inf, -Inf)) {
			b <- agent_baseline(dated_data(100L, value, class = class), "y")
			missing <- agent_baseline(dated_data(100L, NA, class = class), "y")
			expect_identical(b$metrics, missing$metrics, info = paste(class, value))
			expect_identical(b$recipe, missing$recipe, info = paste(class, value))
		}
	}
	## Date-times at midnight only: whether they have an hour must not come out as NA
	d <- data.frame(t = as.POSIXct("2020-01-01", tz = "UTC") + 86400 * 0:99, y = stats::rnorm(100))
	d$t[5L] <- .POSIXct(Inf, tz = "UTC")
	expect_no_error(agent_baseline(d, "y"))
})

## Everything a report says about dates and seasons
date_statements <- function(d) {
	r <- agent_report(d, "y", goal = "forecast", max_findings = 100L, data_expr = "d")
	f <- r$findings
	f <- f[f$section %in% c("forecast", "baseline") | f$rule %in% c("date_range", "date_gaps", "response_time_trend")]
	f <- f[order(f$rule, f$statement)]
	dates <- agent_section(r, "distribution")
	dates <- dates[dates$kind == "date", setdiff(names(dates), "n_missing")]
	rownames(dates) <- NULL
	list(
		statements = f$statement, evidence = f$evidence, calls = f$call, dates = dates,
		forecast = agent_section(r, "forecast"), skipped = r$skipped[r$skipped$section %in% c("forecast", "baseline")]
	)
}

test_that("date and season statements read an infinite date as a missing one (#294)", {
	cases <- list(
		list(n = 10L), list(n = 400L), list(n = 24L * 40L, class = "POSIXct"), list(n = 120L, series = 3L)
	)
	for (case in cases) {
		for (value in c(Inf, -Inf)) {
			info <- paste(value, paste(case, collapse = " "))
			with_value <- function(v) date_statements(do.call(dated_data, c(case, list(value = v))))
			got <- with_value(value)
			expect_false(any(grepl("Inf", c(got$statements, unlist(got$evidence)))), info = info)
			expect_equal(got, with_value(NA), info = info)
		}
	}
})

test_that("a date column with no finite value has no span (#294)", {
	d <- data.frame(t = structure(rep(c(Inf, -Inf), 20L), class = "Date"), y = stats::rnorm(40))
	r <- expect_no_warning(agent_report(d, "y", goal = "forecast"))
	expect_false(any(grepl("Inf", r$findings$statement)))
	expect_true("forecast" %in% r$skipped$section)
})

test_that("a 0/1 response with an infinite value stays binary (#294)", {
	d <- infinite_data("none")
	d$z <- rep(c(0, 1), 30L)
	missing <- d
	d$z[3L] <- Inf
	missing$z[3L] <- NA
	b <- agent_baseline(d, "z")
	expect_identical(b$type, "binary")
	expect_identical(b[c("type", "metrics", "rows_dropped")], agent_baseline(missing, "z")[c("type", "metrics", "rows_dropped")])
})

test_that("an all-infinite response has a reason for having no forecast baseline (#294)", {
	d <- dated_data(100L, NA)
	d$y <- rep(c(Inf, -Inf), 50L)
	expect_error(agent_baseline(d, "y", goal = "forecast"),
	             "agent_baseline(goal = \"forecast\") has no series with enough data: the response has no finite values.",
	             fixed = TRUE)
})

test_that("the forecast baseline leaves out an infinite response, in training or held out (#294)", {
	for (row in c(50L, 390L)) {
		for (value in c(Inf, -Inf)) {
			d <- dated_data(400L, NA, row = 1L)
			d$t[1L] <- as.Date("2019-12-31") + 1L
			d$y[row] <- value
			b <- agent_baseline(d, "y", goal = "forecast")
			expect_identical(b$rows_dropped, 1L, info = paste(row, value))
			expect_true(all(is.finite(unlist(b$metrics[c("mae_last", "mae_model", "mae_mean", "skill_model")]))),
			            info = paste(row, value))
		}
	}
})
