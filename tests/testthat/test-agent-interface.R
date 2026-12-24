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
	expect_true("Setup: d <- replace(as.data.frame(data), 3L, lapply(as.data.frame(data)[3L], as.POSIXct))  # run this before any Call line" %in% out)
	expect_lte(sum(nchar(out)) + length(out), 8000)

	## A short name is kept when the places of the date-times make the line long
	many <- as.data.frame(matrix(1, 10, 600))
	many[2 * 1:300] <- as.POSIXct("2024-01-01", tz = "UTC") + 1:10
	many[2 * 1:300] <- lapply(many[2 * 1:300], as.POSIXlt, origin = "1970-01-01")
	r <- agent_report(many, data_expr = "e")
	expect_gt(nchar(r$header$setup), 1000)
	expect_match(r$header$setup, "^d <- replace\\(as.data.frame\\(e\\), ")
	expect_identical(r$header$data_expr, "e")
	expect_false(any(grepl("stands for an expression", format(r))))

	## One as long as a file's path is still repeated once
	path <- paste0("data.table::fread(\"", strrep("folder/", 60), "x.csv\")")
	expect_true(paste0("Setup: d <- ", path, "  # run this before any Call line") %in% format(agent_report(iris, data_expr = path)))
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
	expect_match(call_of(plain), "^stats::kmeans\\(scale\\(na.omit\\(as.data.frame\\(d\\)\\[c\\(\"a\", \"b\"\\)\\]\\)\\)")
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
	grDevices::pdf(NULL)
	on.exit(grDevices::dev.off())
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
