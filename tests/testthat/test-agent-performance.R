## Time budgets of agent_report() on large data. Slow, so it runs only with DATAEXPLORER_PERF=true (the weekly
## agent-performance workflow). The overall budget is 3 times the time measured on a developer's machine, rounded up
## to a whole second; each part's is that or 3 seconds, whichever is more, to absorb the variance of CI machines.
## The measured times are in the comments.

## 1e6 rows x 30 columns: numbers (some missing, skewed, correlated), text (few, many and unique values), dates,
## date-times and binary columns
perf_data <- function(n = 1e6L) {
	set.seed(1)
	x <- stats::rnorm(n)
	d <- data.frame(
		y = x + stats::rnorm(n),
		x = x,
		x2 = 2 * x + stats::rnorm(n, sd = 0.1),
		e = stats::rexp(n),
		u = stats::runif(n),
		p = stats::rpois(n, 3),
		z = ifelse(stats::runif(n) < 0.6, 0, stats::rexp(n)),
		m1 = ifelse(stats::runif(n) < 0.3, NA, stats::rnorm(n)),
		m2 = ifelse(stats::runif(n) < 0.05, NA, stats::rlnorm(n)),
		big = stats::rnorm(n, 1e6, 1e5),
		k = sample.int(1000L, n, TRUE),
		w = stats::rt(n, 3),
		g = sample(letters[1:5], n, TRUE),
		g2 = sample(c("a", "b"), n, TRUE, prob = c(0.95, 0.05)),
		g3 = sample(paste0("lvl", 1:1000), n, TRUE),
		g4 = ifelse(stats::runif(n) < 0.1, NA, sample(c("p", "q", "r"), n, TRUE)),
		id = paste0("id", seq_len(n)),
		num_text = as.character(sample.int(500L, n, TRUE)),
		date_text = format(as.Date("2000-01-01") + sample.int(3000L, n, TRUE)),
		f = factor(sample(c("lo", "mid", "hi"), n, TRUE)),
		day = as.Date("2000-01-01") + sample.int(5000L, n, TRUE),
		day2 = as.Date("1990-01-01") + seq_len(n) %/% 100L,
		day3 = as.Date(ifelse(stats::runif(n) < 0.2, NA, as.Date("2010-01-01") + sample.int(365L, n, TRUE))),
		when = as.POSIXct("2020-01-01", tz = "UTC") + sample.int(1e7L, n, TRUE),
		when2 = as.POSIXct("2021-01-01", tz = "UTC") + 3600 * seq_len(n),
		b1 = sample(0:1, n, TRUE),
		b2 = sample(c(TRUE, FALSE), n, TRUE),
		b3 = sample(c(0, 1), n, TRUE, prob = c(0.9, 0.1)),
		b4 = sample(c("yes", "no"), n, TRUE),
		b5 = sample(c(NA, 1L), n, TRUE, prob = c(0.5, 0.5)),
		stringsAsFactors = FALSE
	)
	d$day3 <- as.Date(d$day3, origin = "1970-01-01")
	d
}

elapsed <- function(expr) unname(system.time(expr)[["elapsed"]])

test_that("agent_report profiles 1e6 rows x 30 columns within its time budgets", {
	skip_if_not(identical(Sys.getenv("DATAEXPLORER_PERF"), "true"), "Set DATAEXPLORER_PERF=true to run.")
	big <- perf_data()
	expect_identical(dim(big), c(1000000L, 30L))
	## Budgets in seconds, from the slowest of three runs on an Apple M5 Pro (macOS, R 4.6.2): overall 3 times, rounded
	## up; each part max(3, 3 times rounded up)
	budgets <- c(
		overall = 17, # 5.618
		## All the rows: column facts, structure checks, duplicates, counts, levels and dates
		col_meta = 3, # 0.270
		structure = 3, # 0.613
		duplicates = 3, # 0.573
		intro = 3, # 0.071
		missing = 3, # 0.003
		time = 3, # 0.095
		levels = 3, # 0.468
		## The sample of 500,000 rows: the plan, moments, pairs and models
		plan = 3, # 0.242
		shape = 3, # 0.202
		association = 3, # 0.183
		missing_pattern = 3, # 0.037
		correlation = 3, # 0.175
		prcomp = 6 # 1.797
	)
	times <- c(overall = elapsed(r <- agent_report(big, response = "y", data_expr = "big")))
	expect_identical(r$header$sampled$rows_used, 500000L)

	## Each part as agent_report computes it: the full data's column facts, the sample's plan, then each statistic
	input <- .as_dt(big)$dt
	dt <- .plottable(input)
	times[["col_meta"]] <- elapsed(meta <- .col_meta(dt))
	sample <- .sample_rows(dt, 5e5)
	times[["plan"]] <- elapsed(.plan_sections(sample$dt, "y", configure_report()))
	ctx <- .agent_context(dt, meta, "y", "predict", TRUE, "big", TRUE, FALSE, sample$dt)
	times[["structure"]] <- elapsed(.agent_structure(ctx))
	times[["duplicates"]] <- elapsed(.agent_duplicates(ctx))
	for (name in c("intro", "missing", "time", "levels", "shape", "association", "missing_pattern", "correlation", "prcomp")) {
		times[[name]] <- elapsed(s <- ctx$stats(name))
		expect_false(is.character(s), info = name)
	}
	message("agent_report timings (s): ", paste(names(times), format(times, digits = 3), sep = " = ", collapse = ", "))
	for (name in names(budgets)) expect_lte(times[[name]], budgets[[name]], label = paste(name, "time"))
})

test_that("reversal checks 100 columns x 1e5 rows with 10 categories within its time budget", {
	skip_if_not(identical(Sys.getenv("DATAEXPLORER_PERF"), "true"), "Set DATAEXPLORER_PERF=true to run.")
	set.seed(1)
	n <- 1e5
	y <- stats::rnorm(n)
	## Every number is related to the response, so all 89 x 10 pairs are compared
	d <- data.table::as.data.table(c(
		stats::setNames(lapply(1:89, function(j) 0.5 * y + stats::rnorm(n)), paste0("x", 1:89)),
		stats::setNames(lapply(1:10, function(j) sample(paste0("L", seq_len(2 * j)), n, TRUE)), paste0("g", 1:10)),
		list(y = y)
	))
	ctx <- .agent_context(d, .col_meta(d), "y", "predict", TRUE, "d")
	ctx$stats("association")
	time <- elapsed(w <- .within_groups(ctx)) # 0.55
	expect_identical(dim(w)[1L], 890L)
	message("reversal timing (s): ", format(time, digits = 3))
	expect_lte(time, 3)
})

test_that("reversal checks 89 x 10 pairs that all reverse within its time budget", {
	skip_if_not(identical(Sys.getenv("DATAEXPLORER_PERF"), "true"), "Set DATAEXPLORER_PERF=true to run.")
	set.seed(1)
	n <- 1e5
	k <- sample(5L, n, TRUE)
	u <- stats::rnorm(n)
	## Each category is k with a few rows of another level
	d <- data.table::as.data.table(c(
		stats::setNames(lapply(1:89, function(j) 4 * k + u + stats::rnorm(n, sd = 0.3)), paste0("x", 1:89)),
		stats::setNames(lapply(1:10, function(j) {
			paste0("L", ifelse(stats::runif(n) < 0.002, sample(5L, n, TRUE), k))
		}), paste0("g", 1:10)),
		list(y = -3 * k + 0.7 * u + 0.7 * stats::rnorm(n))
	))
	ctx <- .agent_context(d, .col_meta(d), "y", "predict", TRUE, "d")
	ctx$stats("association")
	time <- elapsed(f <- .rule_reversal(ctx))
	expect_identical(nrow(f), 3L)
	message("reversal timing, all reversing (s): ", format(time, digits = 3))
	expect_lte(time, 3)
})

test_that("the rules about bad values are quick on wide and long data", {
	skip_if_not(identical(Sys.getenv("DATAEXPLORER_PERF"), "true"), "Set DATAEXPLORER_PERF=true to run.")
	set.seed(1)
	n <- 1e5
	## 100 columns of 1e5 rows, half with a code; then a text column of 1e5 distinct values
	wide <- data.table::as.data.table(stats::setNames(lapply(1:100, function(j) {
		x <- round(stats::rnorm(n, 50, 10), 1)
		if (j %% 2L) x[1:50] <- -999
		x
	}), paste0("x", 1:100)))
	long <- data.table::data.table(t = paste("Road", c("Main  St", "main st"), seq_len(n)), g = rep(c("a", "b"), n / 2))
	long$t[1:2] <- "N/A"
	for (d in list(wide, long)) {
		ctx <- .agent_context(d, .col_meta(d), NULL, "explore", TRUE, "d")
		.agent_structure(ctx)
		rules <- c(".rule_coded_missing", ".rule_text_missing", ".rule_spelling_variants", ".rule_infinite_values", ".rule_lone_values")
		time <- elapsed(f <- lapply(rules, function(rule) get(rule)(ctx))) # 0.11 and 0.15
		message("bad values timing (s): ", format(time, digits = 3))
		expect_gt(sum(vapply(f, nrow, 0L)), 0L)
		expect_lte(time, 3)
	}
})

test_that("500 columns that all go together are reported within their time budget", {
	skip_if_not(identical(Sys.getenv("DATAEXPLORER_PERF"), "true"), "Set DATAEXPLORER_PERF=true to run.")
	set.seed(1)
	f <- stats::rnorm(500)
	## 124,750 strongly correlated pairs
	d <- as.data.frame(matrix(f + stats::rnorm(500 * 500, sd = 0.3), 500))
	time <- elapsed(r <- agent_report(d, data_expr = "d", max_findings = 100L)) # 0.7
	expect_true(any(startsWith(r$findings$statement, "124745 more pairs")))
	message("500 correlated columns (s): ", format(time, digits = 3))
	expect_lte(time, 5)
})
