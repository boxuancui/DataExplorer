test_that("agent_report prints the note, header and ranked findings", {
	r <- agent_report(airquality)
	expect_s3_class(r, "de_agent_report")
	out <- format(r)
	expect_identical(out[1], "DataExplorer findings for AI agents.")
	expect_true("Data: airquality" %in% out)
	expect_true(any(grepl("^153 rows x 6 columns: 6 continuous, 0 discrete, 0 date, 0 all-missing$", out)))
	expect_identical(r$findings$id, paste0("F", seq_len(nrow(r$findings))))
	expect_true(all(diff(r$findings$score) <= 0))
})

test_that("agent_report is deterministic and leaves the random seed alone", {
	set.seed(42); before <- .Random.seed
	a <- format(agent_report(iris)); b <- format(agent_report(iris))
	expect_identical(a, b)
	expect_identical(.Random.seed, before)
})

test_that("agent_report handles degenerate data without failing (Review Focus 2)", {
	for (d in list(iris[0, ], data.frame(a = 1:3), data.frame(a = c(NA, NA), b = c(NA, NA)), data.frame(a = rep(1, 5), b = rep("x", 5)))) {
		r <- expect_no_error(agent_report(d))
		expect_true(length(format(r)) > 3)
	}
	expect_true(any(grepl("have no values", format(agent_report(data.frame(a = c(NA, NA), b = 1:2))))))
})

test_that("calls use the data expression as given (Review Focus 5)", {
	r <- agent_report(data.frame(x = c(1, 2, 3, 1000), id = 1:4), data_expr = 'data.table::fread("x.csv")')
	calls <- stats::na.omit(r$findings$call)
	expect_true(all(startsWith(calls, "DataExplorer::")))
	expect_true(all(grepl('data.table::fread("x.csv")', calls, fixed = TRUE)))
})

test_that("the data expression is \"data\" when the data did not come as code", {
	r <- do.call(agent_report, list(iris))
	out <- format(r)
	expect_true("Data: data" %in% out)
	expect_identical(r$header$data_expr, "data")
	expect_true(all(grepl("^DataExplorer::[a-z_]+\\(([a-z.:]+\\()*data[,)]", stats::na.omit(r$findings$call))))
	expect_lt(sum(nchar(out)), 3000)
	expect_identical(.data_expr(quote(iris)), "iris")
	expect_identical(.data_expr(iris), "data")
	expect_identical(.data_expr(1:3), "data")
	expect_identical(agent_report(iris)$header$data_expr, "iris")
	expect_identical(agent_report(datasets::iris)$header$data_expr, "datasets::iris")
})

test_that("agent_section returns a section's full numbers", {
	r <- agent_report(iris)
	expect_s3_class(agent_section(r, "overview"), "data.frame")
	expect_error(agent_section(r, "nope"), "Unknown section: nope")
})

test_that("agent_section builds the report from data, and gives an empty data.frame for sections without numbers", {
	s <- agent_section(iris, "structure")
	expect_s3_class(s, "data.frame")
	expect_identical(s$name, names(iris))
	expect_identical(agent_section(agent_report(iris), "forecast"), data.frame())
	expect_identical(agent_section(data.frame(a = c(NA, NA), b = c(NA, NA)), "pca"), data.frame())
	expect_error(agent_section(iris, c("overview", "structure")), "one section name")
})

test_that("agent_report handles more degenerate data: no columns, no rows, vectors", {
	for (d in list(data.frame(), iris[0, 0], 1:5, letters, data.frame(a = NA))) {
		r <- expect_no_error(agent_report(d))
		expect_true("shape" %in% r$findings$rule)
	}
	expect_true("0 rows x 0 columns: 0 continuous, 0 discrete, 0 date, 0 all-missing" %in% format(agent_report(data.frame())))
})

test_that("agent_report checks its arguments", {
	expect_error(agent_report(NULL), "nothing to explore")
	expect_error(agent_report(iris, goal = "nope"), "should be one of")
	expect_error(agent_report(iris, values = NA), "`values` must be TRUE or FALSE")
	expect_error(agent_report(iris, max_findings = 0), "`max_findings` must be")
	expect_error(agent_report(iris, max_rows = -1), "`max_rows` must be")
	expect_error(agent_report(iris, data_expr = 1), "`data_expr` must be")
})

test_that("the header records the response, the goal and whether it was assumed", {
	r <- agent_report(iris)
	expect_identical(r$header$goal, "explore")
	expect_true(r$header$goal_assumed)
	expect_null(r$header$sampled)
	expect_true("Goal: explore (assumed)" %in% format(r))
	expect_true("Response: none" %in% format(r))
	r <- agent_report(iris, response = "Species", goal = "predict")
	expect_identical(r$header$response, "Species")
	expect_false(r$header$goal_assumed)
	expect_true(all(c("Goal: predict", "Response: Species") %in% format(r)))
	expect_identical(r$header$kinds, c(continuous = 4L, discrete = 1L, date = 0L, all_missing = 0L))
})

test_that("sections the plan skips are listed with its reason, and sections that ran quietly are listed", {
	r <- agent_report(data.frame(a = c(NA, NA), b = c(NA, NA)))
	expect_identical(r$skipped$section, c("correlation", "pca"))
	expect_identical(r$skipped$reason[1], "No continuous or discrete features! Skipping correlation analysis.")
	out <- format(r)
	expect_true("Skipped sections:" %in% out)
	expect_true("- correlation: No continuous or discrete features! Skipping correlation analysis." %in% out)
	expect_true("Checked, nothing notable: structure, correlation" %in% format(agent_report(airquality)))
	expect_false(any(startsWith(format(agent_report(airquality)), "Skipped sections")))
})

test_that("findings are cut to max_findings, and the rest are counted", {
	d <- as.data.frame(stats::setNames(lapply(1:8, function(i) as.character(1:4 + i)), paste0("t", 1:8)))
	r <- agent_report(d, max_findings = 2)
	expect_identical(nrow(r$findings), 2L)
	expect_identical(r$omitted, 9L)
	out <- format(r)
	expect_true("Findings (2 of 11, most important first):" %in% out)
	expect_identical(
		out[length(out)],
		'9 more findings: agent_section(report, "overview") and agent_section(report, "structure") and agent_section(report, "pca") and agent_section(report, "targets") have them.'
	)
	r <- agent_report(d, max_findings = 4)
	expect_identical(format(r)[length(format(r))], '7 more findings: agent_section(report, "overview") and agent_section(report, "structure") and agent_section(report, "pca") and agent_section(report, "targets") have them.')
	r <- agent_report(d[1:3], max_findings = 3)
	expect_identical(format(r)[length(format(r))], '5 more findings: agent_section(report, "overview") and agent_section(report, "pca") and agent_section(report, "targets") have them.')
})

test_that("print shows the formatted lines and returns the report invisibly", {
	r <- agent_report(airquality)
	out <- utils::capture.output(res <- withVisible(print(r)))
	expect_identical(out, format(r))
	expect_false(res$visible)
	expect_identical(res$value, r)
})

test_that("the agent report snapshot is stable", {
	expect_snapshot(print(agent_report(airquality)))
	expect_snapshot(print(agent_report(data.frame(id = 1:25, n = as.character(1:25), d = "2020-01-01", k = 1, e = NA))))
})

test_that("wide data stays within the output budget (Review Focus 1)", {
	set.seed(1)
	wide <- as.data.frame(replicate(500, rexp(200), simplify = FALSE))
	## Names of 200 characters or more, so the findings reach the cap (with these rules, 100-character names give
	## 7,475 characters)
	names(wide) <- paste0(strrep("long_name_", 20), 1:500)
	wide[paste0("g", 1:100)] <- replicate(100, sample(letters, 200, TRUE), simplify = FALSE)
	out <- format(agent_report(wide))
	expect_lte(sum(nchar(out)) + length(out), 8000)
	expect_true(any(grepl("more findings: agent_section", out)))
})

test_that("large data is sampled with a fixed seed and the header says so", {
	big <- data.frame(x = seq_len(2e5), y = rnorm(2e5))
	r <- agent_report(big, max_rows = 1e5)
	expect_identical(r$header$sampled$rows_used, 100000L)
	expect_true(any(grepl("^Sampled: 100000 of 200000 rows \\(seed 1\\)$", format(r))))
	expect_identical(format(r), format(agent_report(big, max_rows = 1e5)))
})

test_that("every call parses and runs, for awkward names and inputs (Review Focus 3)", {
	d <- data.frame(`a b` = c(rnorm(98), 50, 60), `c-d` = rep(c("u", "v"), 50), `1x` = rexp(100),
	                when = as.Date("2020-01-01") + 0:99, check.names = FALSE)
	inputs <- list(d, data.table::as.data.table(d))
	if (requireNamespace("tibble", quietly = TRUE)) inputs <- c(inputs, list(tibble::as_tibble(d)))
	for (x in inputs) {
		calls <- expect_calls_run(x, response = "1x", quiet = FALSE)
		expect_gt(length(calls), 3L)
		expect_calls_run(x, goal = "forecast", quiet = FALSE)
		expect_calls_run(x, goal = "cluster", quiet = FALSE)
	}
})

test_that(".with_seed restores the random state, or its absence", {
	set.seed(42); before <- .Random.seed
	a <- .with_seed(1L, stats::runif(3))
	expect_identical(.Random.seed, before)
	expect_identical(a, .with_seed(1L, stats::runif(3)))
	saved <- .Random.seed
	on.exit(assign(".Random.seed", saved, envir = globalenv()), add = TRUE)
	rm(".Random.seed", envir = globalenv())
	.with_seed(1L, stats::runif(1))
	expect_false(exists(".Random.seed", envir = globalenv(), inherits = FALSE))
	## A different generator kind gives the same sample, and is restored
	RNGkind("L'Ecuyer-CMRG"); set.seed(3); lecuyer <- .Random.seed
	expect_identical(.with_seed(1L, stats::runif(3)), a)
	expect_identical(.Random.seed, lecuyer)
	RNGkind("default", "default", "default")
})

test_that(".sample_rows leaves small data alone and samples large data in row order", {
	dt <- data.table::data.table(a = 1:10, rows = 10:1)
	s <- .sample_rows(dt, 10)
	expect_identical(s$dt, dt)
	expect_null(s$sampled)
	s <- .sample_rows(dt, 4)
	expect_identical(nrow(s$dt), 4L)
	expect_false(is.unsorted(s$dt$a))
	expect_identical(s$dt$rows, 11L - s$dt$a)
	expect_identical(s$sampled, list(rows_used = 4L, rows_total = 10L, seed = 1L))
	expect_identical(.sample_rows(dt, 4), s)
	expect_false(identical(.sample_rows(dt, 4, seed = 2L)$dt, s$dt))
	expect_null(agent_report(iris, max_rows = 150)$header$sampled)
	expect_false(any(startsWith(format(agent_report(iris)), "Sampled:")))
})

test_that("counts come from the full data and pairwise statistics from the sample", {
	n <- 20000L
	d <- data.frame(
		day = as.Date("2000-01-01") + seq_len(n) - 1L,
		id = seq_len(n),
		x = stats::rnorm(n),
		g = c("rare", rep(c("a", "b"), length.out = n - 1L)),
		m = ifelse(seq_len(n) %% 3 == 0, NA, 1) * stats::rnorm(n)
	)
	d$y <- d$x + stats::rnorm(n)
	d <- rbind(d, d[1:100, ])
	r <- agent_report(d, max_rows = 5000, max_findings = 100L)
	out <- format(r)
	expect_identical(r$header$rows, n + 100L)
	expect_true(any(grepl(paste0("^", n + 100L, " rows x 6 columns"), out)))
	expect_true(any(grepl(paste0("^Sampled: 5000 of ", n + 100L, " rows \\(seed 1\\)$"), out)))
	## Counts: duplicated rows, missing values, distinct values, levels, the time column's steps
	expect_identical(agent_section(r, "overview")$rows, n + 100L)
	expect_identical(agent_section(r, "overview")$duplicate_rows, 100L)
	s <- agent_section(r, "structure")
	expect_identical(s$n_unique[s$name == "day"], n)
	expect_identical(s$n_missing[s$name == "m"], sum(is.na(d$m)))
	cats <- agent_section(r, "categories")
	expect_identical(cats$n_levels[cats$feature == "g"], 3L)
	expect_identical(cats$n[cats$feature == "g"], n + 100L)
	dist <- agent_section(r, "distribution")
	expect_identical(dist$n_gaps[dist$feature == "day"], 0L)
	expect_identical(dist$n[dist$feature == "x"], n + 100L)
	expect_identical(dist$n_unique[dist$feature == "x"], length(unique(d$x)))
	expect_false("date_gaps" %in% r$findings$rule)
	## Pairwise statistics: from the sampled rows
	rows <- .sample_rows(data.table::as.data.table(d), 5000)$dt
	cor_xy <- agent_section(r, "correlation")
	cor_xy <- cor_xy$r[cor_xy$feature_1 == "x" & cor_xy$feature_2 == "y"]
	expect_equal(cor_xy, stats::cor(rows$x, rows$y))
	expect_equal(dist$skewness[dist$feature == "x"], {
		x <- rows$x - mean(rows$x)
		mean(x^3) / mean(x^2)^1.5
	})
	## The forecast goal reads the full time column: no gaps opened by sampling
	f <- agent_report(d, response = "y", goal = "forecast", max_rows = 5000)
	expect_false("irregular_time" %in% f$findings$rule)
	expect_identical(agent_section(f, "forecast")$n_gaps[1], 0L)
	## Calls are written against the full data's expression
	expect_true(all(grepl("\\(d\\)|as.data.frame\\(d\\)", stats::na.omit(r$findings$call))))
})

test_that("the output cap keeps findings in rank order while they fit, and counts the rest", {
	set.seed(2)
	wide <- as.data.frame(stats::setNames(replicate(300, rexp(50), simplify = FALSE), paste0(strrep("long_name_", 20), 1:300)))
	r <- agent_report(wide, max_findings = 100L)
	out <- format(r)
	expect_lte(sum(nchar(out)) + length(out), 8000)
	shown <- as.integer(sub("^([0-9]+)\\..*", "\\1", grep("^[0-9]+\\. \\[", out, value = TRUE)))
	expect_lt(length(shown), nrow(r$findings))
	expect_identical(shown[1], 1L)
	expect_false(is.unsorted(shown, strictly = TRUE))
	expect_true(paste0("Findings (", length(shown), " of ", nrow(r$findings) + r$omitted, ", most important first):") %in% out)
	dropped <- nrow(r$findings) - length(shown) + r$omitted
	expect_true(startsWith(out[length(out)], paste0(dropped, " more findings: agent_section(report, ")))
	## Shown findings keep their rank's number
	expect_identical(sub("^[0-9]+\\. \\[[a-z]+\\] ", "", grep("^[0-9]+\\. \\[", out, value = TRUE)), r$findings$statement[shown])
	## Small reports are unchanged
	expect_false(any(grepl("more findings", format(agent_report(airquality)))))
})

test_that("a finding too long to print is skipped, and lower-ranked ones that fit are kept", {
	set.seed(3)
	base <- stats::rnorm(60)
	## A correlated group of 10 columns with 1,000-character names: its call alone is over 10,000 characters
	d <- as.data.frame(stats::setNames(replicate(10, base + stats::rnorm(60, sd = 0.1), simplify = FALSE),
	                                   paste0(strrep("n", 1000), 1:10)))
	d$short <- stats::rexp(60)
	r <- agent_report(d, goal = "cluster", max_findings = 100L)
	expect_true("correlated_groups" %in% r$findings$rule)
	out <- format(r)
	expect_lte(sum(nchar(out)) + length(out), 8000)
	expect_false(any(grepl("form a group of correlated columns", out)))
	shown <- grep("^[0-9]+\\. \\[", out, value = TRUE)
	expect_gt(length(shown), 0L)
	group <- match("correlated_groups", r$findings$rule)
	expect_true(any(as.integer(sub("\\..*", "", shown)) > group))
	expect_true(any(grepl("agent_section(report, \"cluster\")", out[length(out)], fixed = TRUE)))
})

test_that("a call draws at most 10 columns and says so, and long evidence vectors are cut", {
	set.seed(4)
	base <- stats::rnorm(50)
	d <- as.data.frame(stats::setNames(replicate(300, base + stats::rnorm(50, sd = 0.3), simplify = FALSE), paste0("c", 1:300)))
	d[paste0("na", 1:300)] <- NA
	r <- agent_report(d, goal = "cluster", max_findings = 100L, data_expr = "d")
	for (rule_id in c("correlated_groups", "all_missing")) {
		f <- r$findings[which(r$findings$rule == rule_id)]
		expect_identical(nrow(f), 1L, info = rule_id)
		expect_identical(length(f$columns[[1]]), 300L, info = rule_id)
		expect_identical(f$evidence[[1]]$call_draws, "10 of 300 columns", info = rule_id)
		expect_lt(nchar(f$statement), 300L)
		expect_lt(nchar(f$call), 300L)
		expect_true(grepl("[c(\"", f$call, fixed = TRUE))
		expect_true(grepl("10 of 300 columns", paste(format(r), collapse = "\n"), fixed = TRUE))
	}
	expect_calls_run(d, goal = "cluster")
	expect_lte(sum(nchar(format(r))) + length(format(r)), 8000)
	## Calls of fewer columns say nothing
	expect_null(agent_report(airquality)$findings$evidence[[1]]$call_draws)
	expect_identical(.format_evidence(list(v = 1:25)), "v=1, 2, 3, 4, 5, 6, 7, 8, 9, 10, ... (15 more)")
	expect_identical(.format_evidence(list(v = 1:10)), "v=1, 2, 3, 4, 5, 6, 7, 8, 9, 10")
	## With a response, the principal components call drops it rather than naming the other columns
	d2 <- d[1:20]
	d2$y <- stats::rnorm(50)
	calls <- stats::na.omit(agent_report(d2, response = "y", data_expr = "d2")$findings$call)
	expect_true('DataExplorer::plot_prcomp(as.data.frame(d2)[setdiff(names(as.data.frame(d2)), "y")])' %in% calls)
	expect_calls_run(d2, response = "y")
})

test_that("agent_report prints nothing but its result, also for columns with many levels", {
	d <- data.frame(x = stats::rnorm(200), z = stats::rnorm(200), g = paste0("level", 1:200), h = rep(letters[1:4], 50))
	expect_silent(r <- agent_report(d))
	expect_silent(agent_report(d, response = "x"))
	expect_silent(agent_report(d, goal = "cluster"))
})
