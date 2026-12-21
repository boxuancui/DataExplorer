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
