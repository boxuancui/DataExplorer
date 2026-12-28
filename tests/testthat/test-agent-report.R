test_that("agent_report prints the note, header and ranked findings", {
	r <- agent_report(airquality)
	expect_s3_class(r, "de_agent_report")
	out <- format(r)
	expect_identical(out[seq_along(r$note)], r$note)
	expect_true("Data: airquality" %in% out)
	expect_true(any(grepl("^153 rows x 6 columns: 6 continuous, 0 discrete, 0 date, 0 all-missing$", out)))
	expect_identical(r$findings$id, paste0("F", seq_len(nrow(r$findings))))
	expect_true(all(diff(r$findings$score) <= 0))
})

test_that("a session with a decimal comma gives the same text, with a point (#325)", {
	n <- 1200L
	d <- withr::with_seed(1, data.frame(
		when = as.Date("2020-01-01") + seq_len(n), a = stats::rnorm(n), g = sample(c(0.5, 1.5), n, TRUE), code = c(rep(-99.5, 60), stats::rnorm(n - 60))
	))
	## A value far from all the others, in the response and beside it (#325)
	d$b <- c(1048.361, round(42.579 * stats::ppoints(n - 1L), 3))
	d$y <- d$a + c(rep(0, n - 1L), 1e4)
	said <- function(...) utils::capture.output(print(...))
	text <- function() {
		c(
			unlist(lapply(.agent_goals, function(goal) {
				r <- agent_report(d, response = "y", goal = goal, max_findings = 100L)
				s <- agent_section(r, .agent_sections)
				c(said(r), said(s$structure), said(s$baseline), unlist(lapply(s, function(t) unlist(Filter(is.character, as.list(t))))))
			})),
			said(agent_baseline(d, "y")), said(agent_baseline(d, "y", goal = "forecast")), said(agent_baseline(iris, "Species"))
		)
	}
	point <- text()
	comma <- withr::with_options(list(OutDec = ","), {
		out <- text()
		## The session's own setting is back, after an error too
		expect_error(agent_report(d, response = "none"))
		expect_identical(getOption("OutDec"), ",")
		out
	})
	expect_identical(comma, point)
	expect_true(any(grepl("1048, while the rest run from", comma, fixed = TRUE)))
})

test_that("a call holds numbers R can read, whatever the decimal mark (#325)", {
	withr::local_options(OutDec = ",")
	d <- data.frame(a = c(stats::qnorm(stats::ppoints(1200)), 1e4), b = 1:1201 / 7)
	r <- agent_report(d[d$b > 0.5, ], max_rows = 1000.5)
	calls <- r$findings$call[!is.na(r$findings$call)]
	expect_true(any(grepl("d[d$b > 0.5, ]", calls, fixed = TRUE)))
	line <- grep("agent_section(", utils::capture.output(print(r)), fixed = TRUE, value = TRUE)
	expect_match(line, "max_rows = 1000.5)", fixed = TRUE)
	local_device()
	for (call in calls) expect_no_error(suppressWarnings(eval(parse(text = call), list(d = d))))
	## The data is made in the session's own way
	expect_identical(agent_section(data.frame(x = rep(as.character(c(0.5, 0.5, 1.5)), 50)), "categories")$top_level, "0,5")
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
	expect_true(any(grepl("1 column has no values: a.", format(agent_report(data.frame(a = c(NA, NA), b = 1:2))), fixed = TRUE)))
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
	line <- paste0("Data: data  # the data was not given by a name: replace `data` in the lines below by the name of your data, or give that ",
	               "name as `data_expr`")
	expect_true(line %in% out)
	expect_identical(r$header$data_expr, "data")
	expect_true(all(grepl("^DataExplorer::[a-z_]+\\(([a-z.:]+\\()*data[,)]", stats::na.omit(r$findings$call))))
	expect_lt(sum(nchar(out)), 3000)
	expect_identical(.data_expr(quote(iris)), "iris")
	expect_null(.data_expr(iris))
	expect_null(.data_expr(1:3))
	## Data that has this name needs no such line
	data <- iris
	expect_true("Data: data" %in% format(agent_report(data)))
	expect_true("Data: data" %in% format(agent_report(iris, data_expr = "data")))

	## Names that hold the data only inside a pipe or a loop (#357)
	. <- .x <- iris
	for (expr in expression(
		., .[1:4], .x, .x[["a"]], .y, .x_i, .y_i, .l_1_i, .x[[i]], ..1, X[[i]], dots[[1L]][[2L]], data[x, , drop = FALSE], (.)$a
	)) expect_null(.data_expr(expr))
	expect_identical(.data_expr(quote(dots$a)), "dots$a")
	expect_identical(.data_expr(quote(.x_items)), ".x_items")
	expect_identical(.data_expr(quote(X[["a"]])), "X[[\"a\"]]")
	expect_identical(.data_expr(quote(model.frame(y ~ ., d))), "model.frame(y ~ ., d)")
	r <- agent_report(.)
	expect_identical(r$findings$call, do.call(agent_report, list(iris))$findings$call)
	expect_true(line %in% format(r))
	expect_true(line %in% format(lapply(list(iris), agent_report)[[1L]]))
	expect_identical(agent_section(., "overview"), agent_section(iris, "overview"))
	## Beside a line that converts the data
	d <- data.frame(x = 1:30, t = as.difftime(1:30, units = "mins"))
	out <- format(lapply(list(d), agent_report)[[1L]])
	expect_identical(which(out == line) + 1L, which(startsWith(out, "Setup: d <- as.data.frame(data); ")))
	expect_identical(agent_report(iris)$header$data_expr, "iris")
	expect_identical(agent_report(datasets::iris)$header$data_expr, "datasets::iris")
})

test_that("agent_section returns a section's full details", {
	r <- agent_report(iris)
	expect_s3_class(agent_section(r, "overview"), "data.frame")
	expect_error(agent_section(r, "nope"), "Unknown section: nope")
})

test_that("agent_section builds the report from data, and gives an empty data.frame for sections without numbers", {
	s <- agent_section(iris, "structure")
	expect_s3_class(s, "data.frame")
	expect_identical(s$feature, names(iris))
	expect_identical(agent_section(agent_report(iris), "forecast"), data.frame())
	expect_identical(agent_section(data.frame(a = c(NA, NA), b = c(NA, NA)), "pca"), data.frame())
	expect_error(agent_section(iris, character()), "section names")
	expect_error(agent_section(iris, NA_character_), "section names")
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
	for (goal in list("nope", NA_character_, 1, c("predict", "cluster"), "")) {
		expect_error(agent_report(iris, goal = goal), "`goal` must be one of explore, predict, cluster or forecast.", fixed = TRUE)
	}
	expect_identical(agent_report(iris, goal = "clust")$header$goal, "cluster")
	expect_error(agent_report(iris, values = NA), "`values` must be TRUE or FALSE")
	expect_error(agent_report(iris, max_findings = 0), "`max_findings` must be")
	expect_error(agent_report(iris, max_rows = -1), "`max_rows` must be")
	expect_error(agent_report(iris, data_expr = 1), "`data_expr` must be")
})

test_that("a file path or a function in the place of the data stops, saying what to do (#357)", {
	dir <- withr::local_tempdir()
	withr::local_dir(dir)
	message_of <- function(expr) tryCatch(expr, error = conditionMessage)
	expect_identical(
		message_of(agent_report("sales.csv", response = "y")),
		"`data` is a file path, not data: read the file first, for example data.table::fread(\"sales.csv\")."
	)
	expect_match(message_of(agent_report("a/B.TSV")), "data.table::fread(\"a/B.TSV\")", fixed = TRUE)
	expect_match(message_of(agent_report("x.csv.gz")), "data.table::fread(\"x.csv.gz\")", fixed = TRUE)
	expect_match(message_of(agent_report("x.parquet")), "nanoparquet::read_parquet(\"x.parquet\")", fixed = TRUE)
	writeLines("1", "sales.dat")
	expect_identical(message_of(agent_section("sales.dat", "overview")), "`data` is a file path, not data: read the file first.")
	## Files that are not there, of the usual kinds
	for (file in c("a.xlsx", "b.rds", "c.SAV")) expect_identical(message_of(agent_report(file)), "`data` is a file path, not data: read the file first.")
	dir.create("sales")
	expect_identical(message_of(agent_report("sales")), "`data` is the path of a folder, not data: read a file in it first.")
	unlink("sales", recursive = TRUE)
	## Text that is no path, and a column of paths, are data
	for (d in list("sales", c("a.csv", "b.csv"), data.frame(file = "a.csv"), NA_character_)) expect_s3_class(agent_report(d), "de_agent_report")

	## Names of functions, which R finds when no data has them
	expect_identical(message_of(agent_report(df)), "`df` is a function, not data: assign your data to that name first.")
	expect_match(message_of(agent_section(data, "overview")), "`data` is a function, not data", fixed = TRUE)
	expect_match(message_of(agent_report(function(x) x)), "is a function, not data", fixed = TRUE)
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
	expect_identical(r$skipped$section, c("structure", "distribution", "correlation", "pca"))
	expect_identical(r$skipped$reason[3], "No continuous or discrete features! Skipping correlation analysis.")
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
	expect_identical(r$omitted, 6L)
	out <- format(r)
	expect_true("Findings (2 of 8, most important first):" %in% out)
	expect_identical(
		out[length(out) - 2:0],
		c(
			'Full details: DataExplorer::agent_section(d, c("targets", "overview", "structure"))',
			"Run it before you suggest next steps. It prints every row of these sections.",
			"6 findings did not fit above; their sections are included."
		)
	)
	r <- agent_report(d, max_findings = 4)
	expect_identical(format(r)[length(format(r))], "4 findings did not fit above; their sections are included.")
	r <- agent_report(d[1:3], max_findings = 3)
	expect_identical(
		format(r)[length(format(r)) - 2L],
		'Full details: DataExplorer::agent_section(d[1:3], c("targets", "overview"))'
	)
	expect_identical(format(r)[length(format(r))], "2 findings did not fit above; their sections are included.")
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
	expect_true(startsWith(out[length(out) - 2L], "Full details: DataExplorer::agent_section(wide, "))
	expect_match(out[length(out)], "^[0-9]+ findings did not fit above; their sections are included\\.$")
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
	expect_identical(s$n_unique[s$feature == "day"], n)
	expect_identical(s$n_missing[s$feature == "m"], sum(is.na(d$m)))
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
	expect_identical(out[length(out)], paste0(dropped, " findings did not fit above; their sections are included."))
	expect_true(startsWith(out[length(out) - 2L], "Full details: DataExplorer::agent_section(wide, "))
	## Shown findings keep their rank's number
	expect_identical(sub("^[0-9]+\\. \\[[a-z]+\\] ", "", grep("^[0-9]+\\. \\[", out, value = TRUE)), r$findings$statement[shown])
	## Small reports leave nothing out
	expect_false(any(grepl("did not fit above", format(agent_report(airquality)))))
})

test_that("a finding too long to print is skipped, and lower-ranked ones that fit are kept", {
	set.seed(3)
	base <- stats::rnorm(60)
	## A correlated group of 10 columns with 2,300-character names: its call alone is over 10,000 characters
	d <- as.data.frame(stats::setNames(replicate(10, base + stats::rnorm(60, sd = 0.1), simplify = FALSE),
	                                   paste0(strrep("n", 2300), 1:10)))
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
	full <- grep("^Full details: ", out, value = TRUE)
	expect_length(full, 1L)
	expect_true(grepl("\"cluster\"", full, fixed = TRUE))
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

## Full details

## The Full details block: its lines, from "Full details: " to the end, or NULL
full_details <- function(out) {
	i <- which(startsWith(out, "Full details: "))
	if (!length(i)) return(NULL)
	expect_length(i, 1L)
	expect_identical(out[i - 1L], "")
	out[i:length(out)]
}

predict_data <- function() {
	set.seed(5)
	d <- data.frame(x1 = stats::rnorm(200), x2 = stats::rnorm(200), g = sample(c("a", "b", "c"), 200, TRUE))
	d$y <- 2 * d$x1 + stats::rnorm(200)
	d
}

test_that("a predict report ends with the Full details call of its goal's sections, and the call runs", {
	d <- predict_data()
	r <- agent_report(d, goal = "predict", response = "y")
	block <- full_details(format(r))
	expect_identical(block, c(
		'Full details: DataExplorer::agent_section(d, c("response", "predict", "baseline"), goal = "predict", response = "y")',
		paste0(
			"Run it before you suggest next steps. It prints every row of these sections, including the ",
			"baseline's scores, every column's importance and the cleaning recipe."
		)
	))
	numbers <- eval(parse(text = sub("^Full details: ", "", block[1])))
	expect_type(numbers, "list")
	expect_identical(names(numbers), c("response", "predict", "baseline"))
	for (s in names(numbers)) {
		expect_s3_class(numbers[[s]], "data.frame")
		expect_gt(nrow(numbers[[s]]), 0L)
		expect_identical(numbers[[s]], r$sections[[s]])
	}
})

test_that("the flights report names the response, predict and baseline sections in its Full details call", {
	skip_on_cran()
	skip_if_not_installed("nycflights13")
	flights7 <- nycflights13::flights[seq(1, nrow(nycflights13::flights), by = 7), ]
	r <- agent_report(flights7, goal = "predict", response = "arr_delay")
	out <- format(r)
	expect_lte(sum(nchar(out)) + length(out), 8000)
	block <- full_details(out)
	expect_true(startsWith(block[1], 'Full details: DataExplorer::agent_section(flights7, c("response", "predict", "baseline"'))
	expect_true(endsWith(block[1], '), goal = "predict", response = "arr_delay")'))
	numbers <- eval(parse(text = sub("^Full details: ", "", block[1])))
	expect_true(all(c("response", "predict", "baseline") %in% names(numbers)))
	expect_true(all(vapply(numbers, NROW, 0L) > 0L))
})

test_that("an explore report with nothing left out has no Full details block, and one with findings cut lists their sections", {
	expect_null(full_details(format(agent_report(airquality, goal = "explore"))))
	r <- agent_report(airquality, goal = "explore", max_findings = 3)
	expect_gt(r$omitted, 0L)
	sections <- r$omitted_sections[vapply(r$omitted_sections, function(s) NROW(r$sections[[s]]) > 0L, TRUE)]
	expect_identical(full_details(format(r)), c(
		paste0("Full details: DataExplorer::agent_section(airquality, ", deparse1(sections), ", goal = \"explore\")"),
		"Run it before you suggest next steps. It prints every row of these sections.",
		paste0(r$omitted, " findings did not fit above; their sections are included.")
	))
})

test_that("an assumed goal is left out of the call, and the likely targets are listed", {
	expect_identical(
		full_details(format(agent_report(airquality)))[1],
		'Full details: DataExplorer::agent_section(airquality, "targets")'
	)
	d <- predict_data()
	block <- full_details(format(agent_report(d, response = "y")))
	expect_identical(block[1], 'Full details: DataExplorer::agent_section(d, c("response", "predict", "baseline"), response = "y")')
})

test_that("values = FALSE is in the call", {
	d <- predict_data()
	block <- full_details(format(agent_report(d, goal = "predict", response = "y", values = FALSE)))
	expect_true(endsWith(block[1], ', goal = "predict", response = "y", values = FALSE)'))
	numbers <- eval(parse(text = sub("^Full details: ", "", block[1])))
	expect_identical(numbers$baseline, agent_report(d, goal = "predict", response = "y", values = FALSE)$sections$baseline)
})

test_that("a report at the 8,000-character cap still ends with the Full details block", {
	set.seed(6)
	wide <- as.data.frame(stats::setNames(replicate(300, rexp(50), simplify = FALSE), paste0(strrep("long_name_", 20), 1:300)))
	wide$y <- stats::rnorm(50)
	r <- agent_report(wide, response = "y", goal = "predict", max_findings = 100L)
	out <- format(r)
	expect_lte(sum(nchar(out)) + length(out), 8000)
	block <- full_details(out)
	expect_length(block, 3L)
	expect_match(block[1], '^Full details: DataExplorer::agent_section\\(wide, c\\("response", "predict", "baseline", .*\\), goal = "predict", response = "y", n = 50\\)$')
	expect_match(block[3], "^[0-9]+ findings did not fit above; their sections are included\\.$")
})

test_that("agent_section gives several sections as a named list, in the order given", {
	r <- agent_report(iris)
	both <- agent_section(r, c("structure", "overview", "forecast"))
	expect_identical(names(both), c("structure", "overview", "forecast"))
	expect_identical(both$structure, agent_section(r, "structure"))
	expect_identical(both$overview, agent_section(r, "overview"))
	expect_identical(both$forecast, data.frame())
	expect_error(agent_section(r, c("overview", "nope")), "Unknown section: nope")
	expect_identical(names(agent_section(iris, c("overview", "pca"))), c("overview", "pca"))
})

test_that("the goal's sections come first in the call, then those of the findings left out", {
	d <- predict_data()
	r <- agent_report(d, goal = "predict", response = "y", max_findings = 2)
	cut <- setdiff(intersect(.agent_sections, r$omitted_sections), c("response", "predict", "baseline"))
	cut <- cut[vapply(cut, function(s) NROW(r$sections[[s]]) > 0L, TRUE)]
	expect_gt(length(cut), 0L)
	expect_identical(
		full_details(format(r))[1],
		paste0("Full details: DataExplorer::agent_section(d, ", deparse1(c("response", "predict", "baseline", cut)),
		       ", goal = \"predict\", response = \"y\")")
	)
})

test_that("a max_rows other than the default is in the call", {
	d <- predict_data()
	r <- agent_report(d, goal = "predict", response = "y", max_rows = 150)
	expect_identical(r$header$max_rows, 150)
	block <- full_details(format(r))
	expect_true(endsWith(block[1], ', goal = "predict", response = "y", max_rows = 150)'))
	numbers <- eval(parse(text = sub("^Full details: ", "", block[1])))
	expect_identical(numbers$baseline, r$sections$baseline)
	expect_false(grepl("max_rows", full_details(format(agent_report(d, goal = "predict", response = "y", max_rows = 5e5)))[1]))
	expect_false(grepl("max_rows", full_details(format(agent_report(d, goal = "predict", response = "y")))[1]))
})

test_that("the count of findings left out says their sections are included only when they all are", {
	r <- agent_report(airquality, goal = "explore", max_findings = 3)
	expect_identical(full_details(format(r))[3], paste0(r$omitted, " findings did not fit above; their sections are included."))
	## A left-out finding's section without numbers is not listed
	gone <- r$omitted_sections[1]
	r$sections[[gone]] <- data.frame()
	block <- full_details(format(r))
	expect_false(grepl(deparse1(gone), block[1], fixed = TRUE))
	expect_identical(block[3], paste0(r$omitted, " findings did not fit above."))
})

## Long tables

## 100 numeric columns, two near-duplicate pairs
long_data <- function() {
	set.seed(7)
	d <- as.data.frame(matrix(stats::rnorm(100 * 300), 300, 100))
	d$V1 <- d$V2 + stats::rnorm(300, sd = 0.1)
	d$V3 <- d$V4 + stats::rnorm(300, sd = 0.01)
	d
}

test_that("agent_section(n =) gives the strongest correlation pairs, strongest first", {
	r <- agent_report(long_data(), goal = "explore")
	all <- agent_section(r, "correlation")
	expect_identical(agent_section(r, "correlation", n = Inf), all)
	expect_identical(all, r$sections$correlation)
	top <- agent_section(r, "correlation", n = 7)
	expect_identical(names(top), names(all))
	expect_identical(nrow(top), 7L)
	expect_identical(abs(top$r), sort(abs(all$r), decreasing = TRUE)[1:7])
	expect_identical(paste(top$feature_1, top$feature_2)[1:2], c("V3 V4", "V1 V2"))
	expect_identical(nrow(agent_section(r, "correlation", n = 1e6)), nrow(all))
})

test_that("agent_section(n =) gives each component's 10 largest loadings, in component order, up to n rows", {
	r <- agent_report(long_data(), goal = "explore")
	all <- agent_section(r, "pca")
	expect_identical(agent_section(r, "pca", n = Inf), all)
	top <- agent_section(r, "pca", n = 25)
	expect_identical(names(top), names(all))
	comps <- unique(all$component)
	expect_identical(top$component, rep(comps[1:3], c(10, 10, 5)))
	for (cmp in comps[1:3]) {
		got <- abs(top$loading[top$component == cmp])
		expect_identical(got, sort(abs(all$loading[all$component == cmp]), decreasing = TRUE)[seq_along(got)])
	}
})

test_that("a table with n rows or fewer comes back whole and in its own order", {
	r <- agent_report(long_data(), goal = "explore")
	for (s in c("correlation", "pca")) {
		all <- agent_section(r, s)
		expect_identical(agent_section(r, s, n = nrow(all)), all)
		expect_identical(agent_section(r, s, n = 1e6), all)
	}
	## A short pca table with more than 10 features per component
	short <- agent_report(as.data.frame(matrix(stats::rnorm(20 * 100), 100, 20)), goal = "explore")
	short$sections$pca <- short$sections$pca[1:40, ]
	expect_identical(agent_section(short, "pca", n = 50), short$sections$pca)
})

test_that("a larger n gives at least the same rows, up to all of them", {
	r <- agent_report(long_data(), goal = "explore")
	for (s in c("correlation", "pca")) {
		all <- agent_section(r, s)
		key <- function(t) do.call(paste, t[1:2])
		before <- character()
		for (n in c(50, 200, nrow(all) - 1L, nrow(all))) {
			got <- agent_section(r, s, n = n)
			expect_identical(nrow(got), as.integer(n))
			expect_true(all(before %in% key(got)))
			before <- key(got)
		}
	}
	## Past 10 per component, the rows are shared evenly, still component by component
	all <- agent_section(r, "pca")
	comps <- unique(all$component)
	n <- 12L * length(comps) + 3L
	got <- agent_section(r, "pca", n = n)
	expect_identical(got$component, rep(comps, c(rep(13L, 3), rep(12L, length(comps) - 3L))))
	first <- abs(got$loading[got$component == comps[1]])
	expect_identical(first, sort(abs(all$loading[all$component == comps[1]]), decreasing = TRUE)[1:13])
	expect_true(all(do.call(paste, got[1:2]) %in% do.call(paste, agent_section(r, "pca", n = n + 1L)[1:2])))
})

test_that("agent_section ignores n for other sections, and takes it with several sections or data", {
	r <- agent_report(long_data(), goal = "explore")
	expect_identical(agent_section(r, "distribution", n = 3), agent_section(r, "distribution"))
	both <- agent_section(r, c("distribution", "correlation"), n = 3)
	expect_identical(nrow(both$distribution), 100L)
	expect_identical(nrow(both$correlation), 3L)
	expect_identical(nrow(agent_section(airquality, "correlation", n = 2)), 2L)
	for (bad in list(0, -1, NA, "5", c(1, 2), NULL)) {
		expect_error(agent_section(r, "correlation", n = bad), "`n` must be a positive number.", fixed = TRUE)
	}
})

test_that("the Full details call limits long correlation and pca tables, and its output is small", {
	d <- long_data()
	r <- agent_report(d, goal = "explore", max_findings = 1)
	expect_true(all(c("correlation", "pca") %in% r$omitted_sections))
	block <- full_details(format(r))
	expect_true(endsWith(block[1], ', goal = "explore", n = 50)'))
	expect_identical(block[2], paste0(
		"Run it before you suggest next steps. It prints the numbers of these sections; ",
		"correlation and pca show only the strongest rows (n = Inf gives all)."
	))
	numbers <- eval(parse(text = sub("^Full details: ", "", block[1])))
	expect_identical(numbers$correlation, agent_section(r, "correlation", n = 50))
	expect_identical(numbers$pca, agent_section(r, "pca", n = 50))
	expect_lt(sum(nchar(utils::capture.output(print(numbers))) + 1L), 50000)
})

test_that("line 2 names one cut table, after the baseline clause when there is one", {
	d <- long_data()
	d$y <- d$V5 + stats::rnorm(300)
	r <- agent_report(d, goal = "predict", response = "y", max_findings = 1)
	r$sections$pca <- r$sections$pca[1:5, ]
	block <- full_details(format(r))
	expect_true(endsWith(block[1], ", n = 50)"))
	expect_identical(block[2], paste0(
		"Run it before you suggest next steps. It prints the numbers of these sections, including the ",
		"baseline's scores, every column's importance and the cleaning recipe; ",
		"correlation shows only the strongest rows (n = Inf gives all)."
	))
})

test_that("a Full details call without a long table has no n", {
	r <- agent_report(airquality, goal = "explore", max_findings = 1)
	block <- full_details(format(r))
	expect_false(grepl("n = ", block[1], fixed = TRUE))
	expect_identical(block[2], "Run it before you suggest next steps. It prints every row of these sections.")
})

test_that("agent_baseline() evaluates the time column with the session's decimal mark", {
	d <- data.frame(day = as.Date("2024-01-01") + 0:99, y = sin(0:99 / 5) + 0:99 / 50)
	names(d)[1L] <- "t0,5"
	withr::local_options(OutDec = ",")
	expect_s3_class(agent_baseline(d, "y", goal = "forecast", time = paste0("t", 0.5)), "de_agent_baseline")
})

test_that("correlations of pairs need no row that is complete in all columns (#354)", {
	set.seed(1)
	x <- stats::rnorm(100)
	d <- data.frame(a = x, b = x + stats::rnorm(100) / 9, c = rep(c(NA, 1:2, 1), 25), e = rep(c(1:3, NA), each = 25))
	d$a[76:100] <- NA
	d$c[1:75] <- NA
	r <- agent_report(d, max_findings = 100L)
	expect_false("correlation" %in% r$skipped$section)
	expect_true(any(r$findings$rule %in% c("near_duplicate", "strong_correlation")))
	expect_true("pca" %in% r$skipped$section)
})

test_that("a skipped section gives the reason that is true (#354)", {
	reason <- function(d, section, ...) {
		s <- agent_report(d, ...)$skipped
		s$reason[s$section == section]
	}
	d <- data.frame(t = as.Date("2020-01-01") + 0:99, y = withr::with_seed(1, stats::rnorm(100)))
	expect_match(reason(d, "pca", response = "y"), "No column is left besides dates and the response (y), and components need two or more.", fixed = TRUE)
	expect_identical(reason(d, "predict", response = "y"), "There is no column besides dates to compare with y.")
	d <- data.frame(a = c(Inf, withr::with_seed(1, stats::rnorm(99))), b = 1:100)
	expect_match(reason(d, "correlation"), "^No two numeric columns without infinite values \\(a has some\\) have enough rows in common")
	d <- data.frame(k = as.character(1:60)[rep(1:60, 2)], y = withr::with_seed(1, stats::rnorm(120)))
	expect_identical(reason(d, "predict", response = "y"), "No column could be tested against y: k (over 50 levels).")
})
