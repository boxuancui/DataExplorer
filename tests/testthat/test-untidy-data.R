## Ordinary but untidy data stops no report (#307, #308, #309, #310, #313)

## A column as haven gives it: plain values with value labels, and with `...` SPSS's own missing values
labelled <- function(x, ..., spss = length(list(...)) > 0L) {
	structure(
		x, labels = stats::setNames(x[1L], "secret value label"), label = "Satisfaction with local services", ...,
		class = c(if (spss) "haven_labelled_spss", "haven_labelled", "vctrs_vctr", typeof(x))
	)
}

## Every exported plot of `d`, with no graphics file; `by` breaks down those that can be
draw_all <- function(d, by) {
	grDevices::pdf(NULL)
	on.exit(grDevices::dev.off())
	complete <- stats::na.omit(as.data.frame(d))
	suppressWarnings(suppressMessages(list(
		intro = plot_intro(d), missing = plot_missing(d), str = plot_str(d, print_network = FALSE), bar = plot_bar(d),
		bar_by = plot_bar(d, by = by), histogram = plot_histogram(d), density = plot_density(d), qq = plot_qq(d),
		qq_by = plot_qq(d, by = by), boxplot = plot_boxplot(d, by = by), scatterplot = plot_scatterplot(d, by = by),
		correlation = plot_correlation(complete), prcomp = plot_prcomp(complete)
	)))
}

## The text of a report for every goal, with a date column for the forecast
every_goal <- function(d, response, ...) {
	list(
		explore = format(agent_report(d, data_expr = "d", ...)),
		predict = format(agent_report(d, response = response, data_expr = "d", ...)),
		cluster = format(agent_report(d, goal = "cluster", data_expr = "d", ...)),
		forecast = format(agent_report(d, response = response, goal = "forecast", data_expr = "d", ...))
	)
}

## Columns with value labels (#313)

labelled_data <- function(n = 120L) {
	set.seed(1)
	d <- data.frame(y = rnorm(n), z = rnorm(n), g = sample(c("a", "b"), n, TRUE), day = as.Date("2024-01-01") + seq_len(n))
	d$score <- sample(c(1, 2, 3, 9), n, TRUE)
	d$count <- sample(1:4, n, TRUE)
	d$code <- sample(c("x", "y", "z"), n, TRUE)
	d
}

with_labels <- function(d) {
	d$score <- labelled(d$score, na_values = 9, na_range = c(9, 10))
	d$count <- labelled(d$count)
	d$code <- labelled(d$code)
	d
}

test_that("columns with value labels are read by their plain values (#313)", {
	plain <- labelled_data()
	d <- with_labels(plain)
	before <- serialize(d, NULL)
	expect_identical(introduce(d)[1:8], introduce(plain)[1:8])
	expect_identical(profile_missing(d), profile_missing(plain))
	expect_identical(as.list(.plottable(.as_dt(d)$dt)), as.list(plain))
	drawn <- draw_all(d, "g")
	expected <- draw_all(plain, "g")
	expect_identical(drawn$str$children, expected$str$children)
	for (name in setdiff(names(drawn), c("intro", "str"))) {
		data_of <- function(p) lapply(if (inherits(p, "ggplot")) list(p) else p, ggplot2::layer_data)
		expect_identical(data_of(drawn[[name]]), data_of(expected[[name]]), info = name)
	}
	expect_identical(serialize(d, NULL), before)
})

test_that("agent_report() keeps the column label and prints no value label (#313)", {
	plain <- labelled_data()
	d <- with_labels(plain)
	for (values in c(TRUE, FALSE)) {
		text <- every_goal(d, "y", values = values)
		for (goal in names(text)) {
			expect_false(any(grepl("secret", text[[goal]])), info = goal)
		}
	}
	report <- agent_report(d, data_expr = "d")
	expect_identical(names(report$header$labels), c("score", "count", "code"))
	expect_identical(report$findings$statement, agent_report(plain, data_expr = "d")$findings$statement)
	expect_calls_run(d, response = "score")
	expect_calls_run(d, response = "code")
	expect_s3_class(agent_baseline(d, "score"), "de_agent_baseline")
})

test_that("dates and times keep their class, and functions giving the data back keep every class (#313)", {
	day <- structure(19000 + 1:3, labels = c(a = 19001), class = c("haven_labelled", "vctrs_vctr", "Date"))
	expect_identical(.plain_values(day), as.Date("1970-01-01") + 19000 + 1:3)
	time <- structure(c(1, 2), tzone = "UTC", labels = c(a = 1), class = c("haven_labelled", "vctrs_vctr", "POSIXct", "POSIXt"))
	expect_identical(.plain_values(time), structure(c(1, 2), tzone = "UTC", class = c("POSIXct", "POSIXt")))
	expect_identical(.plain_values(1:3), 1:3)
	d <- with_labels(labelled_data())
	expect_s3_class(split_columns(d)$continuous$score, "haven_labelled_spss")
	expect_s3_class(drop_columns(d, "y")$count, "haven_labelled")
	expect_s3_class(d$count, "haven_labelled")
	expect_identical(as.list(suppressMessages(dummify(d)))[-(1:4)], as.list(suppressMessages(dummify(labelled_data())))[-(1:4)])
	for (feature in c("score", "count", "code")) {
		expect_identical(group_category(d, feature, 0.2), group_category(labelled_data(), feature, 0.2))
		expect_type(group_category(d, feature, 0.2, update = TRUE)[[feature]], "character")
	}
})

test_that("other atomic classes of vctrs are read by their values too, and lists as lists (#313)", {
	plain <- labelled_data()
	d <- plain
	d$share <- structure(runif(120), class = c("my_percent", "vctrs_vctr"))
	d$parts <- structure(rep(list(1L, 2:3), 60), ptype = integer(), class = c("vctrs_list_of", "vctrs_vctr", "list"))
	expect_identical(introduce(d)$continuous_columns, 5L)
	expect_identical(introduce(d)$discrete_columns, 4L)
	expect_no_error(draw_all(d, "g"))
	expect_no_error(every_goal(d, "y"))
})

## Long texts (#309)

test_that("a text longer than a date can be is not a date (#309)", {
	set.seed(1)
	d <- data.frame(note = rep("short", 200), x = rnorm(200), y = rnorm(200), day = rep(c("2024-01-05", "2024/02/06"), 100))
	d$note[1] <- strrep("a long note ", 200)
	d$log <- paste(d$day, strrep("called, and wrote it all down ", 100))
	for (text in every_goal(cbind(d, when = as.Date("2024-01-01") + 1:200), "y")) {
		expect_true(any(grepl("day is text but holds dates.", text, fixed = TRUE)))
		expect_false(any(grepl("(note|log) is text but holds dates", text)))
	}
	## A date with its time and zone is still one
	d$day <- "2024-01-05T12:30:15.123456789+02:00 [America/Argentina/Buenos_Aires]"
	expect_true("text_date" %in% agent_report(d)$findings$rule)
	## Digits without end are a number
	d$note <- strrep("1", 3000)
	expect_true("text_number" %in% agent_report(d)$findings$rule)
	expect_calls_run(d)
})

## Calls of plot_bar() (#308)

test_that("a call of plot_bar() is given only when it draws, a missing value being a category (#308)", {
	set.seed(1)
	top <- c(paste0("l", 1:49), NA, rep("top", 950))
	call_of <- function(d, rule_id, ...) {
		f <- agent_report(d, max_findings = 100L, data_expr = "d", ...)$findings
		expect_true(rule_id %in% f$rule, info = rule_id)
		f$call[f$rule == rule_id][1L]
	}
	## The bar charts alone, as the many levels make those of the principal components slow
	expect_bars_run <- function(d, ...) {
		calls <- agent_report(d, max_findings = 100L, data_expr = "d", ...)$findings$call
		for (call in grep("plot_bar", calls, value = TRUE)) expect_no_error(suppressMessages(eval(parse(text = call), list(d = d))))
	}
	grDevices::pdf(NULL)
	on.exit(grDevices::dev.off())
	for (convert in list(identity, factor)) {
		## The other column keeps the section
		d <- data.frame(k = convert(top), g = c("a", "b"))
		expect_error(suppressMessages(plot_bar(d["k"])), "Nothing to plot")
		for (rule_id in c("dominant_level", "rare_levels")) expect_identical(call_of(d, rule_id), NA_character_)
		expect_bars_run(d)
		## A level less, and it draws
		d <- data.frame(k = convert(top[-1L]), g = c("a", rep(c("a", "b"), 499)))
		for (rule_id in c("dominant_level", "rare_levels")) {
			expect_identical(call_of(d, rule_id), "DataExplorer::plot_bar(as.data.frame(d)[\"k\"])")
		}
		expect_bars_run(d)
	}
	## A missing value that is a level of the factor is a category too
	d <- data.frame(k = addNA(factor(top)), g = c("a", "b"))
	expect_identical(call_of(d, "dominant_level"), NA_character_)
	expect_bars_run(d)

	## A discrete feature against a discrete response, for both goals
	levels <- sprintf("level %02d", 1:50)
	d <- data.frame(k = c(rep(levels, 40), rep(NA, 20)), g = c("a", "a", "b", "b"))
	d$y <- ifelse(as.integer(factor(d$k)) %% 2L == 0L & !is.na(d$k), "yes", "no")
	for (goal in c("predict", "cluster")) {
		rule_id <- if (goal == "predict") "leakage" else "response_strongest"
		expect_identical(call_of(d, rule_id, response = "y", goal = goal), NA_character_)
		expect_bars_run(d, response = "y", goal = goal)
	}

	## The key of several series
	d <- data.frame(day = rep(as.Date("2024-01-01") + 0:19, each = 51), k = rep(c(levels, NA), 20), y = rnorm(1020))
	expect_identical(call_of(d, "series_key", response = "y", goal = "forecast"), NA_character_)
	expect_bars_run(d, response = "y", goal = "forecast")
})

## Text columns with many levels (#310)

many_levels_reason <- function(columns) paste0(
	"Every discrete column has more than 50 categories (", columns, "): bar charts and checks of common and rare levels are ",
	"skipped, and only levels that differ in case or spacing were looked for."
)

test_that("the report says when every text column has too many levels for the categories section (#310)", {
	set.seed(1)
	d <- data.frame(id = rep(paste0("n", 1:60), 4), x = rnorm(240))
	report <- agent_report(d, data_expr = "d")
	expect_identical(report$skipped$reason[report$skipped$section == "categories"], many_levels_reason("id"))
	expect_true(paste0("- categories: ", many_levels_reason("id")) %in% format(report))
	expect_false("categories" %in% report$checked)
	expect_identical(agent_section(d, "categories")$n_levels, 60L)

	## 50 levels and a missing value are 51 categories, as plot_bar() counts them
	d <- data.frame(id = c(rep(paste0("n", 1:50), 4), rep(NA, 40)), name = factor(rep(1:80, 3)), x = rnorm(240))
	report <- agent_report(d, values = FALSE)
	expect_identical(report$skipped$reason[report$skipped$section == "categories"], many_levels_reason("id, name"))

	## One column within the limit is enough, and without discrete columns there is nothing to say
	d$g <- c("a", "b")
	expect_false("categories" %in% agent_report(d)$skipped$section)
	expect_false("categories" %in% agent_report(d["x"])$skipped$section)
})

test_that("levels spelled several ways are found among many levels (#310)", {
	set.seed(1)
	cities <- paste("City", 1:60)
	d <- data.frame(city = c(rep(cities, 4), "city 1", "CITY 1", "City 2 "), x = rnorm(243))
	report <- agent_report(d, data_expr = "d")
	f <- report$findings[report$findings$rule == "spelling_variants"]
	expect_identical(f$columns, list("city"))
	expect_identical(f$evidence[[1L]], list(groups = 2L, levels = 5L, rows = 11L))
	expect_identical(f$call, NA_character_)
	expect_identical(report$skipped$reason[report$skipped$section == "categories"], many_levels_reason("city"))
	expect_identical(agent_section(report, "categories")$variant_groups, 2L)
	## The other rules of the section need the chart's columns
	expect_identical(setdiff(report$findings$rule[report$findings$section == "categories"], "spelling_variants"), character())
	expect_false(any(grepl("City", format(agent_report(d, values = FALSE, data_expr = "d")))))
})
