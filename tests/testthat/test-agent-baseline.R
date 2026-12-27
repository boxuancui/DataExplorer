## agent_baseline() and the baseline and cluster tendency findings

baseline_flights <- function() {
	skip_if_not_installed("nycflights13")
	skip_on_cran()
	## Every 7th flight: the same relations, in a seventh of the time
	f <- as.data.frame(nycflights13::flights)
	f[seq(1, nrow(f), by = 7), c("arr_delay", "dep_delay", "distance", "carrier", "month", "hour")]
}

test_that("a regression baseline explains arr_delay and flags dep_delay as dominant", {
	d <- baseline_flights()
	r <- agent_report(d, response = "arr_delay", max_findings = 100L, data_expr = "d")
	f <- r$findings
	fit <- f[f$rule == "baseline_fit"]
	expect_identical(nrow(fit), 1L)
	expect_gt(fit$evidence[[1]]$r2, 0.7)
	expect_match(fit$statement, "^A linear regression on 5 cleaned features explains R² = ")
	expect_identical(fit$call, 'DataExplorer::agent_baseline(d, "arr_delay")')
	dom <- f[f$rule == "baseline_dominant"]
	expect_identical(dom$columns[[1]][1], "dep_delay")
	expect_match(dom$statement, "^dep_delay alone carries .*% of the baseline's importance: check that it is known at prediction time")
	## Said once
	expect_false("dep_delay" %in% unlist(f$columns[f$rule == "baseline_importance"]))
	expect_equal(f$score[f$rule == "baseline_fit"], 0.9 * 1.4)
	expect_true("baseline" %in% names(r$sections))
	n <- agent_section(r, "baseline")
	expect_true(all(c("metric", "importance", "recipe") %in% n$part))
})

test_that("binary and multiclass responses are typed and fitted", {
	b <- agent_baseline(mtcars, "am")
	expect_s3_class(b, "de_agent_baseline")
	expect_identical(b$type, "binary")
	expect_true(b$metrics$auc >= 0 && b$metrics$auc <= 1)
	expect_named(b$metrics, c("auc", "accuracy", "accuracy_majority", "n_train", "n_test"))
	expect_identical(b$split, "random 80/20")
	expect_s3_class(b$model, "glm")
	m <- agent_baseline(iris, "Species")
	expect_identical(m$type, "multiclass")
	expect_gt(m$metrics$accuracy, 0.8)
	expect_named(m$metrics, c("accuracy", "balanced_accuracy", "accuracy_majority", "n_train", "n_test"))
	expect_length(m$model, 3L)
	r <- agent_baseline(mtcars, "mpg")
	expect_identical(r$type, "regression")
	expect_s3_class(r$model, "lm")
	expect_named(r$metrics, c("r2", "rmse", "rmse_mean", "n_train", "n_test"))
	expect_equal(sum(r$importance$importance), 1)
	expect_false(is.unsorted(rev(r$importance$importance)))
	expect_output(print(r), "r2")
	## A positive class is the less frequent one
	d <- data.frame(x = rep(1:5, 20), y = rep(c("a", "b"), c(80, 20)))
	expect_identical(agent_baseline(d, "y")$positive, "b")
})

test_that("the report words the binary and multiclass statements, and hides class names without values", {
	r <- agent_report(infert, response = "case", max_findings = 100L)
	s <- r$findings$statement[r$findings$rule == "baseline_fit"]
	expect_match(s, "^A logistic regression on [0-9]+ cleaned features reaches AUC [0-9.]+ for case = 1 on held-out rows \\(accuracy [0-9.]+ vs [0-9.]+ always guessing 0\\)\\.$")
	r <- agent_report(infert, response = "case", max_findings = 100L, values = FALSE)
	s <- r$findings$statement[r$findings$rule == "baseline_fit"]
	expect_match(s, "for the less frequent class of case on held-out rows \\(accuracy [0-9.]+ vs [0-9.]+ always guessing the majority class\\)")
	expect_false(grepl("case = ", s))
	r <- agent_report(iris, response = "Species", max_findings = 100L)
	s <- r$findings$statement[r$findings$rule == "baseline_fit"]
	expect_match(s, "^One-vs-rest logistic regressions on [0-9]+ cleaned features reach accuracy [0-9.]+ for Species \\(balanced [0-9.]+; [0-9.]+ always guessing ")
	r <- agent_report(iris, response = "Species", max_findings = 100L, values = FALSE)
	s <- r$findings$statement[r$findings$rule == "baseline_fit"]
	expect_match(s, "always guessing the majority class\\)")
	expect_false(any(grepl("setosa|versicolor|virginica", format(r))))
})

test_that("a date column adds the time-split note", {
	set.seed(1)
	d <- data.frame(x = rnorm(200), when = as.Date("2020-01-01") + 0:199)
	d$y <- d$x * 2 + rnorm(200)
	s <- agent_report(d, response = "y", max_findings = 100L)$findings$statement
	expect_true(any(grepl("The split is random; if rows are ordered in time, a time-based split is more honest.", s, fixed = TRUE)))
})

test_that("pure noise fires baseline_weak", {
	set.seed(1)
	d <- as.data.frame(matrix(rnorm(500 * 5), 500))
	d$y <- rnorm(500)
	f <- agent_report(d, response = "y", max_findings = 100L)$findings
	expect_true("baseline_weak" %in% f$rule)
	expect_match(f$statement[f$rule == "baseline_weak"], "^The baseline barely beats a trivial guess: ")
	expect_false("baseline_dominant" %in% f$rule)
})

test_that("the baseline is deterministic and leaves the random state alone", {
	set.seed(5)
	before <- .Random.seed
	a <- agent_baseline(mtcars, "mpg", seed = 3L)
	expect_identical(.Random.seed, before)
	b <- agent_baseline(mtcars, "mpg", seed = 3L)
	expect_identical(a$metrics, b$metrics)
	expect_identical(a$importance, b$importance)
	expect_false(identical(a$metrics, agent_baseline(mtcars, "mpg", seed = 4L)$metrics))
})

test_that("messy columns are cleaned and recorded in the recipe", {
	set.seed(2)
	n <- 300
	d <- data.frame(
		id = seq_len(n), const = "a", empty = NA_real_, x = rexp(n), g = sample(letters, n, TRUE),
		when = as.POSIXct("2020-01-01 00:00:00", tz = "UTC") + 3600 * seq_len(n)
	)
	d$y <- 2 * d$x + rnorm(n)
	d$x[seq(5, 150, by = 10)] <- NA
	d$g[seq(7, 150, by = 10)] <- NA
	b <- agent_baseline(d, "y")
	act <- function(col) b$recipe$action[b$recipe$column == col]
	expect_identical(act("id"), "dropped: id-like")
	expect_identical(act("const"), "dropped: constant")
	expect_identical(act("empty"), "dropped: all missing")
	expect_true(all(c("imputed median + missing flag", "log1p") %in% act("x")))
	expect_true(all(c("imputed mode + missing flag", "rare levels lumped (top 10 and >= 1% kept)") %in% act("g")))
	expect_identical(act("when"), "date split into weekday, hour (year and month constant, left out)")
	expect_setequal(b$importance$feature, c("x", "g", "when"))
	expect_true("x_missing" %in% names(b$model$coefficients))
	## A response with missing values loses those rows
	d$y[1:3] <- NA
	expect_identical(agent_baseline(d, "y")$rows_dropped, 3L)
})

test_that("near-constant columns are dropped or lumped, and the recipe says so", {
	set.seed(3)
	n <- 1000
	d <- data.frame(
		x = rnorm(n), z = c(rep(0, 995), rnorm(5)), g = sample(c("a", "b"), n, TRUE),
		h = c(rep(NA, 996), "r1", "r2", "r3", "r4")
	)
	d$k <- sample(c(letters[1:3], "tiny"), n, TRUE, prob = c(0.5, 0.3, 0.195, 0.005))
	d$y <- d$x + rnorm(n)
	b <- agent_baseline(d, "y")
	act <- function(col) b$recipe$action[b$recipe$column == col]
	expect_identical(act("z"), "dropped: near-constant")
	## Every level of h is under 1%: no level is kept
	expect_identical(act("h"), "dropped: all levels rare")
	expect_true("rare levels lumped (top 10 and >= 1% kept)" %in% act("k"))
	expect_false("z" %in% b$features)
	expect_true(all(c("x", "g", "k") %in% b$features))
})

test_that("of two near-duplicate columns only the one more related to the response is kept", {
	set.seed(4)
	n <- 500
	a <- rnorm(n)
	d <- data.frame(a = a, b = a + rnorm(n, sd = 0.1), c = rnorm(n))
	d$y <- d$a * 2 + d$c + rnorm(n)
	b <- agent_baseline(d, "y")
	expect_gt(abs(cor(d$a, d$b)), 0.95)
	dropped <- b$recipe[grepl("^dropped: near-duplicate", b$recipe$action), ]
	expect_identical(nrow(dropped), 1L)
	expect_match(dropped$action, "^dropped: near-duplicate of [ab] \\(r = 0\\.99[0-9]*\\)$")
	kept <- setdiff(c("a", "b"), dropped$column)
	expect_length(kept, 1L)
	expect_true(kept %in% b$features)
	expect_false(dropped$column %in% b$features)
	expect_identical(b$importance$importance[b$importance$feature == dropped$column], 0)
	expect_equal(sum(b$importance$importance), 1)
	expect_true(grepl(kept, dropped$action))
})

test_that("a column the fit cannot estimate is dropped as aliased", {
	set.seed(5)
	n <- 200
	d <- data.frame(a = rnorm(n), g = sample(c("p", "q", "r"), n, TRUE))
	d$b <- ifelse(d$g == "p", 1, 0) + rnorm(n, sd = 0)
	d$y <- d$a + rnorm(n)
	## b is the indicator of level p: aliased with g's dummy, and not a near-duplicate of a numeric column
	b <- agent_baseline(d, "y")
	expect_true(any(b$recipe$action == "dropped: aliased in the fit"))
	expect_false(anyNA(stats::coef(b$model)))
})

test_that("columns missing in the same rows share one missing flag", {
	set.seed(6)
	n <- 400
	d <- data.frame(a = rnorm(n), b = rnorm(n), c = rnorm(n), g = sample(c("u", "v"), n, TRUE))
	d$y <- d$c + rnorm(n)
	d$a[1:60] <- NA
	d$b[1:60] <- NA
	d$g[1:60] <- NA
	d$c[100:130] <- NA
	b <- agent_baseline(d, "y")
	act <- function(col) b$recipe$action[b$recipe$column == col]
	expect_true("imputed median + missing flag" %in% act("a"))
	expect_true("imputed median (missing flag shared with a)" %in% act("b"))
	expect_true("imputed mode (missing flag shared with a)" %in% act("g"))
	expect_true("imputed median + missing flag" %in% act("c"))
	nm <- names(b$model$coefficients)
	expect_true(all(c("a_missing", "c_missing") %in% nm))
	expect_false(any(c("b_missing", "g_missing") %in% nm))
})

test_that("a shared missing flag stays with a column in the model when the first column is a duplicate", {
	set.seed(8)
	n <- 400
	b0 <- rnorm(n)
	d <- data.frame(a = b0 + rnorm(n, sd = 0.3), b = b0, c = rnorm(n))
	expect_gt(abs(cor(d$a, d$b)), 0.95)
	d$y <- d$c + d$b + rnorm(n)
	d[1:60, c("a", "b", "c")] <- NA
	b <- agent_baseline(d, "y")
	r <- b$recipe
	expect_match(r$action[r$column == "a"][2], "^dropped: near-duplicate of b")
	nm <- names(b$model$coefficients)
	flags <- grep("_missing$", nm, value = TRUE)
	expect_length(flags, 1L)
	shared <- r$action[grepl("missing flag shared with", r$action)]
	expect_length(shared, 1L)
	named <- sub(".*shared with ([a-z]+)\\)$", "\\1", shared)
	expect_true(named %in% b$features)
	expect_identical(flags, paste0(named, "_missing"))
	expect_false(any(grepl("shared with a", r$action)))
})

test_that("one aliased dummy is left out and the rest of its feature stays", {
	set.seed(5)
	n <- 300
	g <- sample(c("p", "q", "r"), n, TRUE)
	## b comes first and is the indicator of p, so the fit cannot estimate one of g's dummies
	d <- data.frame(b = as.numeric(g == "p"), g = g, a = rnorm(n))
	d$y <- d$a + rnorm(n)
	b <- agent_baseline(d, "y")
	act <- b$recipe$action[b$recipe$column == "g"]
	expect_match(act, "^level [pqr] aliased, left out$")
	expect_false("dropped: aliased in the fit" %in% act)
	expect_true(all(c("b", "g", "a") %in% b$features))
	expect_false(anyNA(stats::coef(b$model)))
	r <- agent_report(d, response = "y", max_findings = 100L, values = FALSE)
	detail <- agent_section(r, "baseline")$detail
	expect_true("a level aliased, left out" %in% detail)
	expect_false(any(grepl("^level ", detail), na.rm = TRUE))

	## So does the call that the report gives for its baseline (#357)
	call <- r$findings$call[r$findings$rule == "baseline_fit"]
	expect_identical(call, "DataExplorer::agent_baseline(d, \"y\", values = FALSE)")
	hidden <- eval(parse(text = call))
	expect_identical(hidden$recipe$action[hidden$recipe$column == "g"], "a level aliased, left out")
	expect_false(any(grepl("level [pqr] aliased", utils::capture.output(print(hidden)))))
	expect_identical(hidden$metrics, b$metrics)
	shown <- rule_of(agent_report(d, response = "y"), "baseline_fit")$call
	expect_identical(shown, "DataExplorer::agent_baseline(d, \"y\")")
	expect_error(agent_baseline(d, "y", values = NA), "`values` must be TRUE or FALSE.", fixed = TRUE)
})

test_that("the call of the forecast baseline passes values = FALSE on, and runs (#357)", {
	set.seed(1)
	d <- data.frame(day = as.Date("2024-01-01") + 0:199, y = stats::rnorm(200))
	call <- rule_of(agent_report(d, response = "y", goal = "forecast", values = FALSE), "forecast_baseline")$call
	expect_identical(call, "DataExplorer::agent_baseline(d, \"y\", goal = \"forecast\", values = FALSE)")
	expect_s3_class(eval(parse(text = call)), "de_agent_baseline")
})

test_that("a date's parts are permuted together", {
	set.seed(2)
	n <- 400
	d <- data.frame(when = as.Date("2020-01-01") + sample(0:700, n, TRUE), z = rnorm(n))
	d$y <- as.numeric(format(d$when, "%m")) * 3 + rnorm(n, sd = 0.1)
	b <- agent_baseline(d, "y")
	expect_identical(b$importance$feature[1], "when")
	expect_identical(nrow(b$importance), 2L)
})

test_that("cleaning statistics come from the training rows only", {
	set.seed(1)
	n <- 200
	d <- data.frame(x = rnorm(n), g = sample(c("a", "b"), n, TRUE))
	d$y <- d$x + rnorm(n)
	## The rows the seeded split puts in test (as .baseline_run draws them)
	perm <- .with_seed(1L, sample.int(n))
	test_rows <- sort(perm[seq_len(round(0.2 * n))])
	train_rows <- setdiff(seq_len(n), test_rows)
	d$x[train_rows[1:20]] <- NA
	d$x[test_rows] <- 1e9
	## A level that only the test rows have
	d$g[test_rows[1:3]] <- "zzz"
	b <- agent_baseline(d, "y", seed = 1L)
	expect_identical(b$cleaning$x$median, stats::median(d$x[train_rows], na.rm = TRUE))
	expect_lt(b$cleaning$x$median, 10)
	expect_false("zzz" %in% b$cleaning$g$levels)
	## and the same encoding maps such a level to the mode
	enc <- .baseline_encode(b$cleaning, data.table::as.data.table(d[test_rows[1:3], ]))
	expect_true(all(is.finite(enc$x)))
})

test_that("unusable responses and small data", {
	r <- agent_report(transform(iris, y = 1), response = "y")
	expect_identical(r$skipped$reason[r$skipped$section == "baseline"], "Response y has no variation.")
	expect_false("baseline" %in% r$checked)
	set.seed(1)
	d <- data.frame(a = rnorm(500), y = sample(letters[1:12], 500, TRUE))
	expect_error(agent_baseline(d, "y"), "agent_baseline() needs a numeric response or one with 2-10 classes: y", fixed = TRUE)
	r <- agent_report(d, response = "y", max_findings = 100L)
	expect_match(r$skipped$reason[r$skipped$section == "baseline"], "needs a numeric response or one with 2-10 classes: y", fixed = TRUE)
	expect_false(any(r$findings$section == "baseline"))
	expect_output(print(r), "baseline: ")
	r <- agent_report(iris[c(1:20, 51:70, 101:109), ], response = "Species", max_findings = 100L)
	expect_false(any(r$findings$section == "baseline"))
	expect_identical(r$skipped$reason[r$skipped$section == "baseline"], "Too few rows with Species for a baseline model (49; it needs 50).")
	expect_error(agent_baseline(iris, "nope"), "not a column")
	for (goal in list("x", "cluster", NA_character_, 1)) {
		expect_error(agent_baseline(mtcars, "mpg", goal = goal), "`goal` must be one of predict or forecast.", fixed = TRUE)
	}
})

test_that("a perfectly separated response is noted, not warned about", {
	set.seed(1)
	d <- data.frame(x = rnorm(200))
	d$y <- as.integer(d$x > 0)
	expect_no_warning(b <- agent_baseline(d, "y"))
	expect_identical(b$note, "perfect separation")
})

test_that("baseline weights, section and thresholds are registered", {
	expect_identical(.goal_weight("predict", "baseline"), 1.4)
	expect_identical(.goal_weight("explore", "baseline"), 1)
	expect_identical(match("baseline", .agent_sections), match("predict", .agent_sections) + 1L)
	th <- .agent_thresholds
	expect_identical(th$baseline_min_rows, 50L)
	expect_identical(th$baseline_dominant, 0.8)
	expect_identical(th$baseline_share, 0.05)
	expect_identical(th$cluster_strong, 0.5)
	expect_identical(th$cluster_weak, 0.25)
})

test_that("every baseline and cluster tendency call runs", {
	## Only the calls of the new findings are run here (the plots' calls are run by the other tests)
	run_calls <- function(d, pattern, ...) {
		calls <- agent_report(d, max_findings = 100L, data_expr = "d", ...)$findings$call
		calls <- grep(pattern, calls, value = TRUE)
		for (call in calls) expect_no_error(suppressWarnings(eval(parse(text = call), list(d = d))))
		length(calls)
	}
	expect_gt(run_calls(ChickWeight[1:150, ], "^DataExplorer::agent_baseline", response = "weight"), 0L)
	expect_gt(run_calls(iris, "^DataExplorer::agent_baseline", response = "Species"), 0L)
	expect_gt(run_calls(iris[1:4], "stats::kmeans", goal = "cluster"), 0L)
	expect_gt(run_calls(mtcars, "stats::kmeans", goal = "cluster", response = "mpg"), 0L)
})

## Cluster tendency

test_that("three blobs give strong structure at k = 3, and noise gives none", {
	set.seed(1)
	blob <- function(cx, cy) data.frame(a = rnorm(100, cx, 0.5), b = rnorm(100, cy, 0.5))
	d <- rbind(blob(0, 0), blob(6, 0), blob(3, 6))
	f <- agent_report(d, goal = "cluster", max_findings = 100L, data_expr = "d")$findings
	t <- f[f$rule == "cluster_tendency"]
	expect_match(t$statement, "^The best k-means split is k = 3 with mean silhouette [0-9.]+: strong cluster structure\\.$")
	expect_identical(t$evidence[[1]]$k, 3L)
	expect_identical(t$call, paste0(
		"{ set.seed(1); stats::kmeans(scale(na.omit(as.data.frame(d)[c(\"a\", \"b\")])), centers = 3, nstart = 5)",
		"[c(\"size\", \"centers\")] }"
	))
	## A few lines, not one number per row, and the same ones each time (#357)
	printed <- function() utils::capture.output(print(eval(parse(text = t$call))))
	expect_lte(length(printed()), 10L)
	expect_identical(printed(), printed())
	expect_equal(t$score, 0.7 * 1.5)
	set.seed(1)
	u <- as.data.frame(matrix(runif(300 * 8), 300))
	t <- agent_report(u, goal = "cluster", max_findings = 100L)$findings
	expect_match(t$statement[t$rule == "cluster_tendency"], "no clear cluster structure")
	expect_false("cluster_tendency" %in% agent_report(d, goal = "explore", max_findings = 100L)$findings$rule)
	expect_false("cluster_tendency" %in% agent_report(d[1:20, ], goal = "cluster", max_findings = 100L)$findings$rule)
	expect_false("cluster_tendency" %in% agent_report(d["a"], goal = "cluster", max_findings = 100L)$findings$rule)
})

test_that("cluster tendency leaves out identifier-like columns", {
	set.seed(1)
	blob <- function(cx, cy) data.frame(a = rnorm(100, cx, 0.5), b = rnorm(100, cy, 0.5))
	d <- rbind(blob(0, 0), blob(6, 6))
	d <- cbind(row = seq_len(nrow(d)), d)
	r <- agent_report(d, goal = "cluster", max_findings = 100L, data_expr = "d")
	expect_true(agent_section(r, "cluster")$id_like[1])
	t <- r$findings[r$findings$rule == "cluster_tendency"]
	expect_identical(t$columns[[1]], c("a", "b"))
	expect_false(grepl("row", t$call, fixed = TRUE))
	expect_identical(t$evidence[[1]]$k, 2L)
	## Fewer than 2 columns left: no cluster tendency
	f <- agent_report(d[c("row", "a")], goal = "cluster", max_findings = 100L)$findings
	expect_false("cluster_tendency" %in% f$rule)
})

test_that("a cluster tendency call over more than 10 columns says how many it draws", {
	set.seed(1)
	d <- as.data.frame(matrix(rnorm(100 * 12), 100))
	t <- agent_report(d, goal = "cluster", max_findings = 100L)$findings
	t <- t[t$rule == "cluster_tendency"]
	expect_identical(t$evidence[[1]]$call_draws, "10 of 12 columns")
})

test_that("cluster tendency is deterministic and leaves the random state alone", {
	set.seed(1)
	d <- data.frame(a = rnorm(100), b = rnorm(100))
	set.seed(9)
	before <- .Random.seed
	a <- agent_report(d, goal = "cluster", max_findings = 100L)$findings
	expect_identical(.Random.seed, before)
	b <- agent_report(d, goal = "cluster", max_findings = 100L)$findings
	expect_identical(a$statement, b$statement)
})

test_that("dep_delay carries the most importance in the flights, and is dominant", {
	skip_if_not_installed("nycflights13")
	skip_on_cran()
	fl <- as.data.frame(nycflights13::flights)
	fl <- fl[seq(1, nrow(fl), by = 7), ]
	b <- agent_baseline(fl, "arr_delay")
	expect_identical(b$importance$feature[1], "dep_delay")
	expect_gt(b$importance$importance[1], 0.8)
	r <- b$recipe
	expect_true(any(grepl("^dropped: near-duplicate of distance", r$action[r$column == "air_time"])))
	f <- agent_report(fl, response = "arr_delay", max_findings = 100L)$findings
	expect_true("baseline_dominant" %in% f$rule)
})

## Names and arguments (#335)

test_that("levels are lumped under a name that no level has", {
	set.seed(1)
	n <- 600
	rare <- paste0("r", 1:60)
	lumped <- function(kept, few = character()) {
		g <- sample(c(rep(kept, each = 100), rep_len(c(few, rare), 60)), n, TRUE)
		d <- data.frame(g = g, x = stats::rnorm(n))
		d$y <- 2 * (g == kept[1]) + d$x + stats::rnorm(n)
		d
	}
	## "Other" is a level of its own here, kept or rare
	d <- lumped(c("Other", "a", "b"))
	b <- agent_baseline(d, "y")
	expect_identical(b$cleaning$g$lumped_name, "Other levels")
	expect_setequal(b$cleaning$g$levels, c("Other", "a", "b", "Other levels"))
	expect_identical(b$recipe$action[b$recipe$column == "g"], "rare levels lumped (top 10 and >= 1% kept) as \"Other levels\"")
	x <- .encode_one("g", b$cleaning$g, c("Other", "r1", "a", "never seen"))
	columns <- paste0("g=", b$cleaning$g$levels[-1L])
	expect_named(x, columns)
	is <- function(level) unname(vapply(x, `[`, 0, level))
	expect_identical(is(1), as.numeric(columns == "g=Other"))
	expect_identical(is(2), as.numeric(columns == "g=Other levels"))
	expect_identical(is(4), is(2))
	expect_identical(agent_baseline(lumped(c("a", "b", "c"), "Other"), "y")$cleaning$g$lumped_name, "Other levels")
	expect_identical(agent_baseline(lumped(c("Other levels", "Other", "Other levels 2")), "y")$cleaning$g$lumped_name, "Other levels 3")
	b <- agent_baseline(lumped(c("a", "b", "c")), "y")
	expect_identical(b$cleaning$g$lumped_name, "Other")
	expect_identical(b$recipe$action[b$recipe$column == "g"], "rare levels lumped (top 10 and >= 1% kept)")
	## The name says that the data has the level "Other"
	detail <- function(values) agent_section(d, "baseline", response = "y", values = values)$detail
	expect_true("rare levels lumped (top 10 and >= 1% kept) as \"Other levels\"" %in% detail(TRUE))
	expect_true("rare levels lumped (top 10 and >= 1% kept)" %in% detail(FALSE))
	expect_false(any(grepl("Other", detail(FALSE))))
})

test_that("a missing value that is a level of a factor is missing", {
	set.seed(1)
	x <- stats::rnorm(200)
	y <- ifelse(x + stats::rnorm(200) > 0, "yes", "no")
	g <- sample(c("a", "b"), 200, TRUE)
	y[1:20] <- NA
	g[31:60] <- NA
	plain <- data.frame(y = factor(y), x = x, g = factor(g))
	level <- data.frame(y = addNA(factor(y)), x = x, g = addNA(factor(g)))
	b <- agent_baseline(level, "y")
	expect_identical(b$type, "binary")
	expect_identical(b$rows_dropped, 20L)
	same <- c("type", "metrics", "importance", "recipe", "rows_dropped", "cleaning", "positive", "majority")
	expect_equal(b[same], agent_baseline(plain, "y")[same])
	## The data given stays as it was
	keyed <- data.table::as.data.table(level)
	agent_baseline(keyed, "y")
	expect_true(anyNA(levels(keyed$y)))
	r <- agent_report(level, response = "y", max_findings = 100L)
	expect_equal(agent_section(r, "baseline"), agent_section(plain, "baseline", response = "y"))
})

test_that("`time` is for a forecast only, and the arguments come in the order of agent_report()", {
	expect_named(formals(agent_baseline), c("data", "response", "goal", "time", "seed", "max_rows", "values"))
	d <- data.frame(when = as.Date("2020-01-01") + 1:100, y = stats::rnorm(100), x = stats::rnorm(100))
	message <- "`time` is only used with goal = \"forecast\"."
	expect_error(agent_baseline(d, "y", time = "when"), message, fixed = TRUE)
	expect_error(agent_baseline(d, "y", "predict", "when"), message, fixed = TRUE)
	expect_identical(agent_baseline(d, "y", "forecast", "when")$type, "forecast")
})

## Columns that add up (#340)

test_that("columns that follow exactly from others are found, in the columns' order", {
	found <- function(d) {
		d <- data.table::as.data.table(d)
		lapply(.exact_relations(d, names(d)), function(r) c(if (r$sum) "sum" else "other", r$columns))
	}
	set.seed(1)
	n <- 300
	a <- stats::rexp(n)
	b <- round(stats::rnorm(n), 2)
	c <- sample(0:9, n, TRUE)
	z <- stats::rnorm(n)
	expect_identical(found(data.frame(z, a, b, total = a + b + c, c)), list(c("sum", "a", "b", "total", "c")))
	expect_identical(found(data.frame(a, b, less = a - b, z)), list(c("sum", "a", "b", "less")))
	## Parts of 100, and a mean, which follows from its parts but is not their sum
	expect_identical(found(data.frame(a, b, rest = 100 - a - b)), list(c("sum", "a", "b", "rest")))
	expect_identical(found(data.frame(a, b, mean = (a + b) / 2)), list(c("other", "a", "b", "mean")))
	## Two sums
	expect_identical(found(data.frame(a, b, ab = a + b, c, z, cz = c + z)), list(c("sum", "a", "b", "ab"), c("sum", "c", "z", "cz")))
	## The 0/1 columns of a category
	g <- sample(3, n, TRUE)
	expect_identical(found(data.frame(z, g1 = +(g == 1), g2 = +(g == 2), g3 = +(g == 3))), list(c("sum", "g1", "g2", "g3")))
	## Neither a near sum, one that fails in a single row, a copy in other units nor a sum of logs
	expect_identical(found(data.frame(a, b, total = a + b + stats::rnorm(n, sd = 1e-4))), list())
	expect_identical(found(data.frame(a, b, total = round(a + b, 1))), list())
	expect_identical(found(data.frame(a, b, total = a + b + (seq_len(n) == 7))), list())
	expect_identical(found(data.frame(a, km = a / 1000, z)), list())
	expect_identical(found(data.frame(a, c, product = a * c)), list())
	## Rows with a missing value of these columns say nothing, and one column mostly missing hides no sum
	d <- data.frame(a, b, total = a + b, gone = replace(z, 1:280, NA))
	d$a[1:20] <- NA
	d$total[31:50] <- Inf
	expect_identical(found(d), list(c("sum", "a", "b", "total")))
	## Values far apart in size
	expect_identical(found(data.frame(a = a * 1e9, b = b * 1e9, total = a * 1e9 + b * 1e9, tiny = z * 1e-9)), list(c("sum", "a", "b", "total")))
	## Seconds since 1970: a duration rounded to seconds is exact, one that is off by up to half a second is not
	start <- 1.6e9 + round(stats::runif(n, 0, 1e7))
	secs <- sample(1000, n, TRUE)
	expect_identical(found(data.frame(start, end = start + secs, secs)), list(c("sum", "start", "end", "secs")))
	expect_identical(found(data.frame(start, end = start + secs + stats::runif(n, -0.5, 0.5), secs)), list())
	## Whole numbers, or cents, that are off by one somewhere do not add up exactly, however large they are
	m <- round(stats::rlnorm(217, 15.5, 2))
	m[1] <- 7.2e8
	w <- round(m * stats::runif(217, 0.9, 1.1))
	off <- sample(-1:1, 217, TRUE)
	expect_identical(found(data.frame(m, w, total = m + w + off)), list())
	expect_identical(found(data.frame(m, w, total = m + w)), list(c("sum", "m", "w", "total")))
	expect_identical(found(data.frame(m, w, total = m + w) / 100), list(c("sum", "m", "w", "total")))
	expect_identical(found(data.frame(m, w, total = m + w + off) / 100), list())
	expect_identical(found(data.frame(m, w, mean = (m + w) / 2)), list(c("other", "m", "w", "mean")))
	expect_identical(found(data.frame(m, w, mean = round((m + w) / 2))), list())
	expect_identical(found(data.frame(m, w, coded = 100 * m + w + off)), list())
	expect_identical(found(data.frame(m, w, coded = 100 * m + w)), list(c("other", "m", "w", "coded")))
	## More columns than the model takes are not searched: that would take as long as the model
	wide <- as.data.frame(matrix(stats::rnorm(1200 * 501), 1200))
	wide$V500 <- wide$V1 + wide$V2
	expect_identical(found(wide[1:500]), list(c("sum", "V1", "V2", "V500")))
	expect_identical(found(wide), list())
	## With few rows any columns follow from others
	expect_identical(found(as.data.frame(matrix(stats::rnorm(10 * 9), 10))), list())
	expect_identical(found(data.frame(a, b)), list())
	expect_identical(found(data.frame(a, b, one = 1)), list())
})

sums_data <- function(n = 400) {
	set.seed(1)
	d <- data.frame(first = stats::rnorm(n, 100, 20), second = stats::rnorm(n, 50, 20), low = stats::rexp(n, 1 / 20), other = stats::rnorm(n))
	d$total <- d$first + d$second + d$low
	d$y <- d$first + 2 * d$second + d$low + 20 * d$other + stats::rnorm(n, sd = 10)
	d
}

test_that("the importance of a column that adds up with others says that the split is arbitrary", {
	d <- sums_data()
	r <- agent_report(d, response = "y", max_findings = 100L, data_expr = "d")
	f <- r$findings[r$findings$rule == "baseline_importance"]
	of <- function(name) f$statement[vapply(f$columns, function(x) x[1L] == name, TRUE)]
	expect_match(of("second"), paste0(
		"^second carries [0-9.]+% of the baseline's importance, but adds up exactly with first, low and total: the split between them ",
		"is arbitrary\\.$"
	))
	expect_match(of("other"), "^other carries [0-9.]+% of the baseline's importance\\.$")
	n <- agent_section(r, "baseline")
	n <- n[n$part == "importance", ]
	expect_match(n$detail[n$name == "second"], "; adds up exactly with first, low and total$")
	expect_no_match(n$detail[n$name == "other"], "adds up")
	## The baseline by itself says so too, of the columns it prints
	b <- agent_baseline(d, "y")
	out <- utils::capture.output(print(b))
	expect_true("first, second, low and total add up exactly: the split of the importance between them is arbitrary." %in% out)
	expect_false(any(grepl("arbitrary", utils::capture.output(print(agent_baseline(d[names(d) != "total"], "y"))))))
	d$total <- (d$first + 3 * d$second) / 4
	d$low <- NULL
	f <- agent_report(d, response = "y", max_findings = 100L)$findings
	expect_match(f$statement[f$rule == "baseline_importance"], "^total carries [0-9.]+% .*, but follows exactly from first and second: the split between them", all = FALSE)
	expect_true("first, second and total follow exactly from each other: the split of the importance between them is arbitrary." %in%
		utils::capture.output(print(agent_baseline(d, "y"))))
})

test_that("a dominant feature that adds up with others says so", {
	d <- sums_data()
	d$y <- d$second + stats::rnorm(400)
	f <- agent_report(d, response = "y", max_findings = 100L)$findings
	expect_match(f$statement[f$rule == "baseline_dominant"], paste0(
		"^second alone carries [0-9.]+% of the baseline's importance, but adds up exactly with first, low and total: the split between ",
		"them is arbitrary\\. Check that it is known at prediction time\\.$"
	))
})

test_that("Ames: the floor areas and the basement areas add up exactly", {
	skip_if_not_installed("AmesHousing")
	skip_on_cran()
	b <- agent_baseline(AmesHousing::ames_raw, "SalePrice")
	expect_identical(lapply(b$relations, `[[`, "columns"), list(
		c("BsmtFin SF 1", "BsmtFin SF 2", "Bsmt Unf SF", "Total Bsmt SF"), c("1st Flr SF", "2nd Flr SF", "Low Qual Fin SF", "Gr Liv Area")
	))
})

## Text spelled "NaN", and huge values (#349)

## Does `f` print the same for `d` as for `d` with another spelling of "NaN", apart from the spelling?
expect_same_as_nan_respelled <- function(d, f) {
	other <- d
	for (col in names(d)) if (is.character(d[[col]])) other[[col]] <- sub("^NaN$", "Nan", d[[col]])
	out <- utils::capture.output(print(f(d)))
	expect_identical(gsub("NaN", "Nan", out), utils::capture.output(print(f(other))))
}

test_that("the text \"NaN\" is a class or a level like any other (#349)", {
	set.seed(1)
	d <- data.frame(y = rep(c("NaN", "b", "c"), c(200, 100, 100)), g = sample(c("NaN", "u", "v", NA), 400, TRUE))
	d$x <- rnorm(400) + 2 * (d$y == "NaN") + (d$g %in% "NaN")
	b <- agent_baseline(d, "y")
	expect_identical(b$type, "multiclass")
	expect_named(b$model, c("NaN", "b", "c"))
	expect_identical(b$majority, "NaN")
	expect_identical(agent_baseline(d[d$y != "c", ], "y")$majority, "NaN")
	## As a level, and missing values are still none
	expect_setequal(agent_baseline(d, "x")$cleaning$g$levels, c("NaN", "u", "v"))
	for (y in c("y", "x", "g")) {
		expect_same_as_nan_respelled(d, function(d) agent_baseline(d, y))
		expect_same_as_nan_respelled(d, function(d) agent_report(d, response = y, max_findings = 100L, data_expr = "d"))
	}
})

test_that("a test value whose squared error is infinite drops its column, not the baseline (#349)", {
	set.seed(1)
	d <- data.frame(x = rnorm(400), g = c("a", "b"))
	d$y <- d$x + rnorm(400)
	test <- .with_seed(1L, sample.int(400L))[1:80]
	far <- "dropped: a test value is too far from the training ones"
	for (size in c(1e160, -1e200, 1e300)) {
		d$f <- replace(rnorm(400), test[1], size)
		b <- agent_baseline(d, "y")
		expect_identical(b$recipe$action[b$recipe$column == "f"], far)
		expect_identical(b$features, c("x", "g"))
		without <- agent_baseline(d[names(d) != "f"], "y")
		expect_identical(b$metrics, without$metrics)
		expect_identical(b$importance$importance, c(without$importance$importance, 0))
		expect_false("baseline" %in% agent_report(d, response = "y")$skipped$section)
	}
	## Two such columns, and no other column
	d$h <- replace(rnorm(400), test[2], 1e250)
	b <- agent_baseline(d, "y")
	expect_setequal(b$recipe$column[b$recipe$action == far], c("f", "h"))
	expect_error(agent_baseline(d[c("y", "f")], "y"), "agent_baseline() has no features left after cleaning.", fixed = TRUE)
	## A model of classes has no such error, and neither has a model that saw the value in training
	expect_true("f" %in% agent_baseline(d, "g")$features)
	d$f <- replace(rnorm(400), setdiff(1:400, test)[1], 1e200)
	expect_true("f" %in% agent_baseline(d, "y")$features)
})

test_that("values just below the largest squares leave no importance empty (#349)", {
	set.seed(1)
	d <- data.frame(x = rnorm(400), z = rnorm(400), f = rnorm(400))
	d$y <- d$x + rnorm(400)
	test <- .with_seed(1L, sample.int(400L))[1:80]
	for (size in 10^c(150, 152, 153, 154, 155)) {
		b <- agent_baseline(transform(d, f = replace(f, test[1], size)), "y")
		expect_true(all(is.finite(b$importance$importance)))
	}
	## A response this large is refused, and no feature is blamed for it
	for (large in list(replace(d$y, test[1], 1e154), d$y * 6e152)) {
		expect_error(agent_baseline(transform(d, y = large), "y"), "cannot use a response with values this large: y. Rescale it first.", fixed = TRUE)
	}
})
