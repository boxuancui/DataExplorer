## What a caller of the agent functions can rely on: their arguments, the names in their tables, and calls that run (#336)

test_that("agent_section() refuses arguments for a report that is finished", {
	r <- agent_report(airquality, response = "Ozone")
	expect_error(
		agent_section(r, "missing", values = FALSE),
		"`values` cannot change a finished report: give it to agent_report(), or give agent_section() the data.", fixed = TRUE
	)
	expect_error(
		agent_section(r, "missing", goal = "explore", response = "Wind"),
		"`goal` and `response` cannot change a finished report: give them to agent_report(), or give agent_section() the data.", fixed = TRUE
	)
	expect_error(agent_section(r, "missing", 5), "An argument without a name cannot change a finished report: give it to", fixed = TRUE)
	expect_error(agent_section(r, "missing", N = 5), "`N` cannot change", fixed = TRUE)
	expect_identical(agent_section(r, "correlation", n = 2), agent_section(airquality, "correlation", response = "Ozone", n = 2))
	expect_identical(agent_section(r, "missing"), agent_section(airquality, "missing", response = "Ozone"))
})

test_that("the column of a table that names the data's columns is `feature`, and comes first", {
	set.seed(1)
	d <- data.frame(when = as.Date("2020-01-01") + 1:100, x = stats::rnorm(100), z = stats::rexp(100), g = rep(c("a", "b"), 50))
	d$y <- d$x + stats::rnorm(100)
	tables <- c(
		agent_section(d, c("structure", "missing", "distribution", "categories", "response", "predict"), response = "y"),
		list(targets = agent_section(d, "targets")),
		list(cluster = agent_section(d, "cluster", goal = "cluster")),
		list(forecast = agent_section(d, "forecast", response = "y", goal = "forecast"))
	)
	for (section in names(tables)) {
		t <- tables[[section]]
		expect_true("feature" %in% names(t), info = section)
		expect_true(all(t$feature %in% names(d)), info = section)
		expect_false(any(c("name", "column") %in% names(t)), info = section)
	}
	expect_identical(tables$structure$feature, names(d))
	expect_identical(names(tables$structure)[1], "feature")
	expect_identical(names(tables$targets), c("feature", "score", "reason"))
})

test_that("a very long data expression does not take the room of the findings", {
	set.seed(1)
	d <- data.frame(x = round(stats::rexp(700)^2, 3), g = rep(c("a", "b"), 350), when = 1:700)
	long <- paste0("data.frame(x = c(", paste(d$x, collapse = ", "), "), g = rep(c('a', 'b'), 350), when = 1:700)")
	expect_gt(nchar(long), 3000)
	r <- agent_report(d, response = "x", data_expr = long)
	out <- format(r)
	expect_lte(sum(nchar(out)) + length(out), 8000)
	short <- agent_report(d, response = "x", data_expr = "data")
	expect_identical(r$findings, short$findings)
	expect_identical(sum(grepl("^[0-9]+\\. \\[", out)), nrow(r$findings))
	line <- paste0("Data: data  # stands for an expression of ", nchar(long),
	               " characters: assign the data to a name and pass that name as `data_expr`")
	expect_true(line %in% out)
	expect_false(any(grepl(substr(long, 1, 100), out, fixed = TRUE)))
	expect_true(any(startsWith(out, "Full details: DataExplorer::agent_section(data, ")))
	expect_identical(r$header$data_expr, "data")

	## With a date-time that needs a line before the calls
	d$when <- as.POSIXlt(as.POSIXct("2024-01-01", tz = "UTC") + 3600 * d$when)
	out <- format(agent_report(d, data_expr = long))
	expect_true(line %in% out)
	convert <- "; d[] <- lapply(d, function(x) if (inherits(x, \"POSIXlt\")) as.POSIXct(x) else x)"
	expect_true(paste0("Setup: d <- as.data.frame(data)", convert, "  # run this before any Call line") %in% out)
	expect_lte(sum(nchar(out)) + length(out), 8000)

	## Many date-times do not make the line longer
	many <- as.data.frame(matrix(1, 10, 1600))
	many[2 * 1:800] <- rep(list(as.POSIXlt(as.POSIXct("2024-01-01", tz = "UTC") + 1:10)), 800)
	r <- agent_report(many, data_expr = "e")
	expect_identical(r$header$setup, paste0("d <- as.data.frame(e)", convert))
	expect_lte(sum(nchar(format(r)) + 1L), 8000)

	## One as long as a file's path is still repeated once
	path <- paste0("data.table::fread(\"", strrep("folder/", 60), "x.csv\")")
	expect_true(paste0("Setup: d <- ", path, "  # run this before any Call line") %in% format(agent_report(iris, data_expr = path)))
})

## Runs the Setup line, every call and the Full details line of a report on `d`, written against the expression "x"
expect_setup_runs <- function(d, setup, ...) {
	r <- agent_report(d, data_expr = "x", max_findings = 100L, ...)
	expect_identical(r$header$setup, setup)
	text <- format(r)
	expect_true(paste0("Setup: ", setup, "  # run this before any Call line") %in% text)
	env <- new.env()
	env$x <- d
	eval(parse(text = r$header$setup), env)
	local_device()
	calls <- c(stats::na.omit(r$findings$call), sub("^Full details: ", "", grep("^Full details: ", text, value = TRUE)))
	expect_gt(length(calls), 2L)
	for (call in calls) expect_no_error(suppressWarnings(suppressMessages(eval(parse(text = call), env))))
	## The report of the converted data is the same one, but for the units that the conversion drops
	same <- agent_report(env$d, data_expr = "d", max_findings = 100L, ...)
	r_plain <- data.table::copy(r$findings)
	r_plain$evidence <- lapply(r_plain$evidence, function(e) e[names(e) != "unit"])
	expect_identical(same$findings, r_plain)
	## The Full details are those of this report: they read the data as given
	expect_match(calls[length(calls)], "^DataExplorer::agent_section\\(x, ")
	full <- eval(parse(text = calls[length(calls)]), env)
	if (is.data.frame(full)) full <- stats::setNames(list(full), sub(".*, \"([a-z]+)\".*", "\\1", calls[length(calls)]))
	expect_identical(full[names(full)], r$sections[names(full)])
	invisible(r)
}

test_that("calls run for matrix columns and data frames in a column (#357)", {
	set.seed(1)
	split <- "d <- as.data.frame(data.table::as.data.table(x))"
	two <- stats::aggregate(len ~ supp + dose, ToothGrowth[rep(1:60, 3), ], function(v) c(mean = mean(v), sd = stats::sd(v)))
	expect_setup_runs(two, split, response = "len.mean")
	nested <- data.frame(id = 1:80, x = stats::rnorm(80))
	nested$user <- data.frame(age = stats::rexp(80)^2, name = sample(letters[1:3], 80, TRUE))
	r <- expect_setup_runs(nested, split)
	expect_true("DataExplorer::plot_histogram(as.data.frame(d)[\"user.age\"])" %in% r$findings$call)
	nested$user <- nested$user["age"]
	expect_setup_runs(nested, split)
	## A single column, as scale() gives, is one in as.data.frame() too
	nested$user <- NULL
	nested$x <- scale(nested$x)
	expect_null(agent_report(nested, data_expr = "x")$header$setup)
	## With times to convert beside it, and inside
	two$when <- as.POSIXlt(as.POSIXct("2024-01-01", tz = "UTC") + 86400 * seq_len(nrow(two)))
	expect_setup_runs(two, paste0(
		"d <- as.data.frame(x); d[] <- lapply(d, function(x) if (inherits(x, \"POSIXlt\")) as.POSIXct(x) else x); ",
		"d <- as.data.frame(data.table::as.data.table(d))"
	))
})

test_that("time differences are read as numbers, and the report gives their units (#357)", {
	set.seed(1)
	n <- 200L
	d <- data.frame(km = stats::runif(n, 1, 50), stop = sample(c("a", "b"), n, TRUE))
	start <- as.POSIXct("2024-01-01", tz = "UTC") + 3600 * seq_len(n)
	d$took <- start + 60 * (5 + 2 * d$km + stats::rnorm(n)) - start
	units(d$took) <- "mins"
	d$wait <- as.difftime(stats::rexp(n), units = "secs")
	attr(d$took, "label") <- "Time on the road"
	setup <- "d <- as.data.frame(x); d[] <- lapply(d, function(x) if (inherits(x, \"difftime\")) structure(unclass(x), units = NULL) else x)"
	r <- expect_setup_runs(d, setup, response = "took")
	expect_identical(r$header$units, c(took = "mins", wait = "secs"))
	expect_true("Units: took in mins, wait in secs (time differences, read as numbers)" %in% format(r))
	expect_identical(r$header$labels, c(took = "Time on the road"))
	numbers <- d
	numbers$took <- as.numeric(d$took)
	numbers$wait <- as.numeric(d$wait)
	attr(numbers$took, "label") <- "Time on the road"
	plain <- agent_report(numbers, response = "took", data_expr = "d", max_findings = 100L)$findings
	expect_identical(r$findings$statement, plain$statement)
	## Every finding on such a column gives its unit, and no other does
	unit_of <- vapply(r$findings$evidence, function(e) paste(e$unit, collapse = ", "), "")
	on <- function(col) vapply(r$findings$columns, function(cols) col %in% cols, TRUE)
	expect_identical(grepl("took in mins", unit_of), on("took"))
	expect_identical(grepl("wait in secs", unit_of), on("wait"))
	expect_true(any(!on("took") & !on("wait")))
	f <- agent_report(d, goal = "cluster")$findings
	expect_identical(rule_of(list(findings = f), "cluster_tendency")$evidence[[1L]]$unit, c("took in mins", "wait in secs"))
	expect_match(format(r), "^   Evidence: .*; unit=took in mins$", all = FALSE)
	expect_false(any(vapply(plain$evidence, function(e) "unit" %in% names(e), TRUE)))
	expect_match(rule_of(r, "leakage")$statement, "^km almost determines took ")
	t <- agent_section(r, "distribution")
	expect_identical(t$unit, c(NA, "mins", "secs"))
	expect_identical(names(t)[match("feature", names(t)) + 1L], "unit")
	expect_false("unit" %in% names(agent_section(numbers, "distribution")))

	## Several in one unit, and hms, which counts seconds
	d$rest <- structure(round(stats::rexp(n, 1 / 100)), units = "secs", class = c("hms", "difftime"))
	expect_true("Units: took in mins, wait and rest in secs (time differences, read as numbers)" %in% format(agent_report(d)))
	## A vector
	took <- d$took
	r <- agent_report(took)
	expect_identical(r$header$setup, "d <- structure(unclass(took), units = NULL)")
	expect_true("Units: data in mins (time differences, read as numbers)" %in% format(r))
	expect_identical(unname(r$header$kinds["continuous"]), 1L)
})

test_that("a time difference with several columns keeps them all, each with its unit (#357)", {
	set.seed(1)
	m <- structure(cbind(go = stats::rexp(90), back = stats::rexp(90)), units = "mins", class = "difftime")
	d <- data.frame(km = stats::rnorm(90))
	d$trip <- m
	d$wait <- as.difftime(stats::rexp(90), units = "hours")
	r <- expect_no_warning(expect_setup_runs(d, paste0(
		"d <- as.data.frame(x); d[] <- lapply(d, function(x) if (inherits(x, \"difftime\")) structure(unclass(x), units = NULL) else x); ",
		"d <- as.data.frame(data.table::as.data.table(d))"
	)))
	expect_identical(r$header$units, c(trip.go = "mins", trip.back = "mins", wait = "hours"))
	expect_equal(agent_section(r, "distribution")$mean, c(mean(d$km), colMeans(unclass(m)), mean(unclass(d$wait))), ignore_attr = TRUE)
	r <- agent_report(m)
	expect_identical(r$header$units, c(go = "mins", back = "mins"))
	expect_identical(r$header$setup, "d <- structure(unclass(m), units = NULL)")
	## Without rows there is no table to put the unit in
	expect_identical(agent_report(d[0L, "wait", drop = FALSE])$header$units, c(wait = "hours"))
})

test_that("the unit of every time difference is given somewhere (#357)", {
	set.seed(1)
	d <- as.data.frame(matrix(stats::rexp(100 * 12), 100))
	d[] <- lapply(seq_along(d), function(i) as.difftime(d[[i]], units = if (i %% 2L) "mins" else "hours"))
	r <- agent_report(d, goal = "explore")
	out <- format(r)
	expect_true(paste(
		"Units: V1, V3, V5, V7, V9 and 1 more in mins, V2, V4, V6, V8, V10 and 1 more in hours",
		"(time differences, read as numbers; the distribution section has the unit of each)"
	) %in% out)
	full <- grep("^Full details: ", out, value = TRUE)
	expect_match(full, "agent_section(d, \"distribution\"", fixed = TRUE)
	t <- eval(parse(text = sub("^Full details: ", "", full)))
	expect_identical(t$unit, rep(c("mins", "hours"), 6L))
	## Not when the line has them all
	expect_false(any(grepl("the unit of each", format(agent_report(d[1:9])))))
})

test_that("the Full details line of a long data expression that needs converting reads the data as given (#357)", {
	set.seed(1)
	d <- data.frame(x = stats::rexp(90), took = as.difftime(stats::rexp(90), units = "mins"))
	attr(d$took, "label") <- "On the road"
	e <- d
	r <- agent_report(e[e$x > -1 & !is.na(e$x) & e$x < 1e6 & !is.na(e$took) & e$x != 12345, ], response = "took")
	setup <- r$header$setup
	expect_match(setup, "^d <- e\\[.*\\]; d1 <- as.data.frame\\(d\\); d1\\[\\] <- lapply\\(d1, ")
	expect_identical(r$header$call_data, "d1")
	full <- sub("^Full details: ", "", grep("^Full details: ", format(r), value = TRUE))
	expect_match(full, "agent_section(d, ", fixed = TRUE)
	env <- new.env()
	env$e <- e
	eval(parse(text = setup), env)
	numbers <- eval(parse(text = full), env)
	expect_identical(numbers[names(numbers)], r$sections[names(numbers)])
	local_device()
	for (call in stats::na.omit(r$findings$call)) expect_no_error(suppressWarnings(suppressMessages(eval(parse(text = call), env))))
})

test_that("every call runs, and gives the same, with integer64 columns", {
	skip_if_not_installed("bit64")
	set.seed(1)
	k <- rep(1:3, each = 60)
	plain <- data.frame(a = round(1e10 * k + stats::rnorm(180, sd = 1e8)), b = round(1e10 * (k %% 3) + stats::rnorm(180, sd = 1e8)))
	plain$a[5] <- NA
	big <- as.data.frame(lapply(plain, bit64::as.integer64))
	call_of <- function(d) {
		f <- agent_report(d, goal = "cluster", data_expr = "d", max_findings = 100L)$findings
		f$call[f$rule == "cluster_tendency"]
	}
	expect_match(call_of(plain), "stats::kmeans\\(scale\\(na.omit\\(as.data.frame\\(d\\)\\[c\\(\"a\", \"b\"\\)\\]\\)\\)")
	expect_false(grepl("integer64", call_of(plain)))
	expect_true(grepl("integer64", call_of(big)))
	size <- function(d) {
		set.seed(1)
		sort(eval(parse(text = call_of(d)))$size)
	}
	expect_identical(size(big), size(plain))
	## Beside a skewed column, whose log1p is taken after the conversion
	set.seed(2)
	big$s <- bit64::as.integer64(round(1e3 * stats::rexp(180)^3))
	plain$s <- as.numeric(big$s)
	expect_identical(size(big), size(plain))

	## The other calls
	local_device()
	for (args in list(list(response = "a"), list(goal = "cluster"), list())) {
		calls <- do.call(agent_report, c(list(big, data_expr = "big", max_findings = 100L), args))$findings$call
		for (call in calls[!is.na(calls)]) expect_no_error(suppressWarnings(eval(parse(text = call))))
	}
})

test_that("infinite values are not outliers", {
	set.seed(1)
	d <- data.frame(x = c(stats::rnorm(95), 50, 60, Inf, Inf, -Inf), y = c(stats::rnorm(97), Inf, Inf, Inf))
	t <- agent_section(d, "distribution")
	expect_equal(t$pct_outlier, c(0.02, 0))
	expect_identical(t$n_infinite, c(3L, 3L))
	f <- agent_report(d, max_findings = 100L)$findings
	expect_identical(f$columns[f$rule == "outliers"], list("x"))
	outliers <- f$evidence[[which(f$rule == "outliers")]]
	expect_identical(outliers$outliers, 2L)
	expect_equal(outliers$extreme, 60)
	expect_setequal(unlist(f$columns[f$rule == "infinite_values"]), c("x", "y"))
})
