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
	expect_match(f$statement[f$rule == "baseline_weak"], "^The baseline does not beat a trivial guess: the features as given carry little linear signal for y; ")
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
	d$y <- 5 * log1p(d$x) + rnorm(n, 0, 0.2)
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

## What the cleaning keeps (#355)

action_of <- function(b, column) b$recipe$action[b$recipe$column == column]

said_of <- function(d, response, rule, ...) {
	f <- agent_report(d, response = response, goal = "predict", max_findings = 100L, ...)$findings
	f$statement[f$rule == rule]
}

test_that("a whole number that never repeats is a feature, and a row number is not (#355)", {
	set.seed(71)
	d <- data.frame(row = 1:150, area = sample(10000:40000, 150), customer_id = sample(1e6, 150), age = sample(1:60, 150, TRUE))
	d$price <- 1500 * d$area + rnorm(150, 0, 5e6)
	b <- agent_baseline(d, "price")
	expect_setequal(b$features, c("area", "age"))
	expect_gt(b$metrics$r2, 0.7)
	expect_identical(action_of(b, "row"), "dropped: id-like")
	expect_identical(action_of(b, "customer_id"), "dropped: id-like")
	## All the rows say so, not those of the sample or the training rows, in which a row number has gaps and a value with a copy may have none
	expect_identical(action_of(agent_baseline(d, "price", max_rows = 50), "row"), "dropped: id-like")
	d$key <- c(1L, 1:149)
	expect_false("dropped: id-like" %in% unlist(lapply(1:5, function(seed) action_of(agent_baseline(d, "price", seed = seed), "key"))))
	## Text of which each value is there once in training has no level to learn from
	d <- d[1:60, ]
	d$name <- paste0("n", 1:60)
	split <- .with_seed(1L, sample.int(60))
	d$name[split[1]] <- d$name[split[60]]
	expect_identical(action_of(agent_baseline(d, "price"), "name"), "dropped: all levels rare")
})

test_that("log1p is applied where it brings a right-skewed column closer to the response, and only there (#355)", {
	set.seed(41)
	x <- rlnorm(1500, 3, 1.3)
	straight <- data.frame(x = x, y = 5 + 0.7 * x + rnorm(1500, 0, 0.1 * sd(x)))
	b <- agent_baseline(straight, "y")
	expect_false("log1p" %in% action_of(b, "x"))
	expect_gt(b$metrics$r2, 0.95)
	bent <- data.frame(x = x, y = log1p(x) + rnorm(1500, 0, 0.2))
	b <- agent_baseline(bent, "y")
	expect_true("log1p" %in% action_of(b, "x"))
	expect_gt(b$metrics$r2, 0.95)
	## A log makes a left skew worse, also where it goes with the response a little better
	left <- 100 - rexp(500, 1 / 12)
	left <- pmax(left, 0)
	expect_false("log1p" %in% action_of(agent_baseline(data.frame(x = left, y = log1p(left)), "y"), "x"))
	expect_false(.learn_numeric(left, TRUE)$log)
	expect_true(.learn_numeric(100 - left, TRUE)$log)
	## A column that hardly goes with the response keeps its log, whichever way the two correlations differ: without it, one far
	## held-out value moves the prediction a lot
	kept <- vapply(1:20, function(seed) {
		set.seed(seed)
		d <- data.frame(x = rlnorm(100, 3, 1.5), z = rnorm(100))
		d$y <- d$z + rnorm(100)
		"log1p" %in% action_of(agent_baseline(d, "y", seed = seed), "x")
	}, TRUE)
	expect_gte(sum(kept), 19L)
	file <- withr::local_tempfile(fileext = ".csv")
	utils::write.csv(state.x77, file, row.names = FALSE)
	expect_true("log1p" %in% action_of(agent_baseline(utils::read.csv(file), "Life.Exp", seed = 7), "Area"))
	## A class response is compared through its classes
	d <- data.frame(x = x, y = ifelse(log(x) + rnorm(1500, 0, 0.5) > 3, "a", "b"))
	expect_true("log1p" %in% action_of(agent_baseline(d, "y"), "x"))
})

test_that("a time difference is a number, in its own unit (#355)", {
	set.seed(6)
	start <- as.POSIXct("2025-01-01", tz = "UTC") + runif(400, 0, 1e6)
	minutes <- rexp(400, 1 / 15) + 1
	d <- data.frame(z = rnorm(400), fare = 3 + 0.8 * minutes + rnorm(400))
	number <- agent_baseline(cbind(d, trip = minutes), "fare")
	expect_gt(number$metrics$r2, 0.9)
	d$trip <- start + minutes * 60 - start
	units(d$trip) <- "mins"
	b <- agent_baseline(d, "fare")
	expect_equal(b$metrics, number$metrics)
	expect_equal(b$recipe, number$recipe)
	expect_s3_class(d$trip, "difftime")
	## As the response too, also of a forecast
	expect_identical(agent_baseline(d, "trip")$type, "regression")
	d$when <- as.Date("2025-01-01") + 0:399
	expect_identical(agent_baseline(d[c("when", "trip")], "trip", goal = "forecast")$type, "forecast")
})

test_that("where a column of one value is missing can say something (#355)", {
	set.seed(10)
	n <- 800
	left <- rbinom(n, 1, 0.3) == 1
	d <- data.frame(cancel = ifelse(left & runif(n) < 0.9, "yes", NA), z = rnorm(n), churn = ifelse(left, "left", "stay"))
	b <- agent_baseline(d, "churn")
	expect_identical(action_of(b, "cancel"), "constant: only its missing flag is used")
	expect_gt(b$metrics$auc, 0.9)
	expect_identical(names(stats::coef(b$model)), c("(Intercept)", "cancel_missing", "z"))
	expect_identical(b$importance$feature[1], "cancel")
	## Other columns whose values say nothing: numbers, dates, nearly one value, and text that is different in each row
	gone <- is.na(d$cancel)
	values <- list(
		number = ifelse(gone, NA, 1), date = as.Date("2024-01-01") + ifelse(gone, NA, 0), near = ifelse(gone, NA, 1), text = ifelse(gone, NA, paste("note", seq_len(n)))
	)
	values$near[which(!gone)[1:3]] <- 2
	reason <- c(number = "constant", date = "constant", near = "near-constant", text = "all levels rare")
	for (kind in names(values)) {
		d$cancel <- values[[kind]]
		b <- agent_baseline(d, "churn")
		expect_identical(action_of(b, "cancel"), paste0(reason[[kind]], ": only its missing flag is used"), info = kind)
		expect_gt(b$metrics$auc, 0.9)
	}
	## A column that keeps its values takes the flag they share
	d$cancel <- ifelse(gone, NA, "yes")
	d$fee <- ifelse(gone, NA, rnorm(n))
	b <- agent_baseline(d, "churn")
	expect_identical(action_of(b, "cancel"), "dropped: constant, and missing in the same rows as fee")
	expect_identical(action_of(b, "fee"), "imputed median + missing flag")
	expect_identical(b$features, c("z", "fee"))
	## Too few gaps, or too few values, to tell
	d <- data.frame(few = replace(rep("yes", n), 1:4, NA), most = replace(rep(NA, n), 1:4, "yes"), z = rnorm(n), y = rnorm(n))
	b <- agent_baseline(d, "y")
	expect_identical(action_of(b, "few"), "dropped: constant")
	expect_identical(action_of(b, "most"), "dropped: constant")
})

test_that("the model has at most half as many columns as training rows (#355)", {
	set.seed(4)
	d <- cbind(as.data.frame(matrix(rnorm(60 * 150), 60)), signal = rnorm(60))
	d$y <- 3 * d$signal + rnorm(60)
	b <- agent_baseline(d, "y")
	expect_identical(b$recipe$action[b$recipe$column == "model"], "the 24 of 151 model columns most correlated with the response are kept")
	expect_length(b$features, 24L)
	expect_true("signal" %in% b$features)
	expect_gt(b$metrics$r2, 0.4)
	expect_false(any(grepl("aliased", b$recipe$action)))
	expect_match(said_of(d, "y", "baseline_fit"), paste0(
		" It left out 127 of 151 model columns, those least correlated with y, as it uses at most half as many columns as there are ",
		"training rows (48)."
	), fixed = TRUE)
	## Many modest predictors all stay
	set.seed(5)
	x <- matrix(rnorm(150 * 40), 150)
	d <- cbind(as.data.frame(x), y = rowSums(x) / 3 + rnorm(150, 0, 0.5))
	expect_length(agent_baseline(d, "y")$features, 40L)
	expect_no_match(said_of(d, "y", "baseline_fit"), "left out")
	local_mocked_bindings(.agent_thresholds = utils::modifyList(.agent_thresholds, list(baseline_columns = 39L)))
	expect_match(said_of(d, "y", "baseline_fit"), " It left out 1 of 40 model columns, the one least correlated with y, as it uses at most 39 columns.", fixed = TRUE)
})

test_that("both columns of a near-duplicate pair stay when their difference goes with the response (#355)", {
	set.seed(8)
	open <- cumsum(rnorm(1000)) + 100
	d <- data.frame(open = open, close = open + rnorm(1000), other = rnorm(1000))
	expect_gt(cor(d$open, d$close), 0.95)
	d$gain <- d$close - d$open + rnorm(1000, 0, 0.1)
	b <- agent_baseline(d, "gain")
	expect_setequal(b$features, c("open", "close", "other"))
	expect_gt(b$metrics$r2, 0.95)
	d$level <- d$open + rnorm(1000)
	expect_match(action_of(agent_baseline(d[c("open", "close", "other", "level")], "level"), "close"), "^dropped: near-duplicate of open")
	## What is left of a copy is rounding, also where that goes with the response
	rounding <- rnorm(1000) * 1e-9
	expect_identical(.own_relevance(d$open + rounding, d$open, list(rounding)), 0)
	expect_gt(.own_relevance(d$open + 1e6 * rounding, d$open, list(rounding)), 0.99)
	## A copy, and one in another unit, have no difference
	d$copy <- d$open / 3
	b <- agent_baseline(d[c("open", "copy", "level")], "level")
	expect_length(b$features, 1L)
})

## Classes, splits and arguments (#355)

test_that("a small class is in both parts of the split, and other splits are as before (#355)", {
	for (seed in 1:30) {
		set.seed(seed)
		d <- data.frame(x = rnorm(400), y = sample(rep(c("a", "b"), c(395, 5))))
		b <- agent_baseline(d, "y", seed = seed)
		expect_identical(sum(b$model$y), 4)
		expect_identical(c(b$metrics$n_train, b$metrics$n_test), c(320L, 80L))
		expect_true(is.finite(b$metrics$auc))
	}
	## Two rows of a class: one in each part
	d$y <- rep(c("a", "b"), c(398, 2))
	expect_identical(sum(agent_baseline(d, "y")$model$y), 1)
	## Classes of 50 rows or more are drawn together
	split <- .split_rows(iris$Species, "multiclass", 1L)
	expect_identical(split, sort(.with_seed(1L, sample.int(150))[1:30]))
	expect_identical(.split_rows(1:10, "regression", 1L), sort(.with_seed(1L, sample.int(10))[1:2]))
})

test_that("a response without two classes of 2 rows is refused, with the reason (#355)", {
	d <- data.frame(x = as.numeric(1:100), y = rep(c("a", "b"), c(99, 1)))
	message <- "agent_baseline() needs at least 2 classes with 2 or more rows each: y"
	expect_error(agent_baseline(d, "y"), paste0(message, "."), fixed = TRUE)
	r <- agent_report(d, response = "y")
	expect_identical(r$skipped$reason[r$skipped$section == "baseline"], paste0(message, "."))
	set.seed(1)
	d <- data.frame(x = rnorm(5000), y = sample(rep(c("a", "b"), c(4998, 2))))
	expect_error(agent_baseline(d, "y", max_rows = 100), paste0(message, ", in the 100 rows sampled. A larger `max_rows` reads more."), fixed = TRUE)
	## One stray row is no reason to refuse the other classes
	d <- iris
	d$Species <- as.character(d$Species)
	d$Species[1] <- "stray"
	b <- agent_baseline(d, "Species")
	expect_gt(b$metrics$balanced_accuracy, 0.8)
	expect_identical(b$class_rows, c(versicolor = 10L, virginica = 10L, setosa = 10L, stray = 0L))
})

test_that("perfect separation is noted only where the training rows are separated (#355)", {
	set.seed(1)
	x <- rnorm(4000)
	y <- rbinom(4000, 1, plogis(4 * x))
	b <- expect_no_warning(agent_baseline(data.frame(x = c(x, 40), y = c(y, 1)), "y"))
	expect_gt(max(stats::fitted(b$model)), 1 - 1e-15)
	expect_null(b$note)
	expect_null(agent_baseline(data.frame(x = x, y = findInterval(x + rnorm(4000), c(-1, 1))), "y")$note)
	expect_identical(agent_baseline(data.frame(x = x, y = as.integer(x > 0)), "y")$note, "perfect separation")
	d <- data.frame(x = c(x, rnorm(500, 20)), y = c(ifelse(y == 1, "b", "c"), rep("a", 500)))
	expect_identical(agent_baseline(d, "y")$note, "perfect separation of 1 of the 3 classes from the others")
})

test_that("the type of a baseline goes by the values as they are used (#355)", {
	## Two doubles that print alike are one class
	d <- data.frame(x = rnorm(100), y = rep(c(0.3, 0.1 + 0.2), 50))
	expect_error(agent_baseline(d, "y"), "agent_baseline() needs a numeric response or one with 2-10 classes: y", fixed = TRUE)
	## Ten different numbers in ten rows are no classes
	set.seed(1)
	d <- data.frame(x = rnorm(10), y = rnorm(10))
	expect_identical(agent_baseline(d, "y")$type, "regression")
	d <- data.frame(x = rnorm(20), y = rep(1:10, 2))
	expect_identical(agent_baseline(d, "y")$type, "multiclass")
})

test_that("arguments that cannot give a baseline are refused (#355)", {
	expect_error(agent_baseline(mtcars, "mpg", max_rows = 9), "`max_rows` must be at least 10.", fixed = TRUE)
	expect_identical(agent_baseline(mtcars, "mpg", max_rows = 10)$metrics$n_train, 8L)
	for (seed in list(1e10, -1e10, Inf, NA, "1", 1:2)) {
		expect_error(agent_baseline(mtcars, "mpg", seed = seed), "`seed` must be one number from -2147483647 to 2147483647.", fixed = TRUE)
	}
	expect_identical(agent_baseline(mtcars, "mpg", seed = 2147483647)$seed, .Machine$integer.max)
})

test_that("the recipe says that numbers are standardised (#355)", {
	action <- "standardised: mean 0 and standard deviation 1 in the training rows"
	expect_identical(action_of(agent_baseline(mtcars, "mpg"), "(numeric columns)"), action)
	expect_false("(numeric columns)" %in% agent_baseline(data.frame(g = rep(c("a", "b"), 50), y = rnorm(100)), "y")$recipe$column)
	expect_true(action %in% agent_section(iris, "baseline", response = "Species")$detail)
})

## What the findings claim (#355)

test_that("the statement says when few rows were held out (#355)", {
	few <- "Only 30 rows were held out: another split can give a clearly different score."
	expect_match(said_of(iris, "Sepal.Length", "baseline_fit"), few, fixed = TRUE)
	expect_match(said_of(iris, "Species", "baseline_fit"), few, fixed = TRUE)
	set.seed(1)
	d <- data.frame(x = rnorm(400), y = sample(rep(c("a", "b"), c(380, 20))))
	expect_match(said_of(d, "y", "baseline_fit"), " Only 4 of the 80 held-out rows have y = b: another split can give a clearly different score.", fixed = TRUE)
	expect_match(said_of(d, "y", "baseline_fit", values = FALSE), "Only 4 of the 80 held-out rows are of the less frequent class: another", fixed = TRUE)
	d$y <- rnorm(400)
	expect_no_match(said_of(d, "y", "baseline_fit"), "another split")
	d$y <- rep(c("a", "b"), 200)
	expect_no_match(said_of(d, "y", "baseline_fit"), "another split")
	## The smallest of more classes; a class of one row is not held out at all
	d$y <- rep(c("a", "b", "c", "stray"), c(359, 30, 10, 1))
	expect_match(said_of(d, "y", "baseline_fit"), " Only 2 of the 80 held-out rows have y = c: how well the model finds that class is uncertain.", fixed = TRUE)
	expect_match(said_of(d, "y", "baseline_fit", values = FALSE), " Only 2 of the 80 held-out rows are of the smallest class: how well the model finds that class is uncertain.", fixed = TRUE)
	d$y <- rep(c("a", "b", "c", "a"), 100)
	expect_no_match(said_of(d, "y", "baseline_fit"), "another split|uncertain")
})

test_that("a score below a trivial guess is called that (#355)", {
	set.seed(3)
	d <- as.data.frame(matrix(rnorm(300 * 20), 300))
	d$y <- rnorm(300)
	expect_lt(agent_baseline(d, "y")$metrics$r2, 0)
	expect_match(said_of(d, "y", "baseline_fit"),
		"^A linear regression on 20 cleaned features predicts y worse than its average does on held-out rows: R\u00b2 = -0[.][0-9]+ \\(RMSE [0-9.]+ vs [0-9.]+ predicting the mean\\)\\.$")
	expect_match(said_of(d, "y", "baseline_weak"), "^The baseline does not beat a trivial guess: the features as given carry little linear signal for y; ")
})

test_that("a weak baseline of many columns does not blame the features (#355)", {
	set.seed(9)
	d <- as.data.frame(matrix(rnorm(100 * 60), 100))
	d$y <- rnorm(100)
	b <- agent_baseline(d, "y")
	expect_true(.baseline_weak(b))
	expect_match(said_of(d, "y", "baseline_weak"),
		": its 40 model columns are many for 80 training rows, which can hide a signal; try fewer features or more data.", fixed = TRUE)
})

test_that("a multiclass baseline is weak only when it tells no class apart (#355)", {
	set.seed(12)
	n <- 3000
	k <- sample(c("ok", "bad", "worse"), n, TRUE, c(0.985, 0.0075, 0.0075))
	d <- data.frame(x = rnorm(n) + c(ok = 0, bad = 9, worse = -9)[k], z = rnorm(n), k = k)
	b <- agent_baseline(d, "k")
	expect_lt(b$metrics$accuracy - b$metrics$accuracy_majority, 0.02)
	expect_gt(b$metrics$balanced_accuracy, 0.9)
	expect_false(.baseline_weak(b))
	expect_length(said_of(d, "k", "baseline_weak"), 0L)
	expect_match(said_of(d, "k", "baseline_dominant"), "^x alone carries")
	d$x <- rnorm(n)
	expect_true(.baseline_weak(agent_baseline(d, "k")))
	## Its accuracy is what was tested
	b <- agent_baseline(iris, "Species")
	b$p_value <- 0.2
	local_mocked_bindings(.baseline_run = function(...) b)
	expect_identical(said_of(iris, "Species", "baseline_weak"), paste0(
		"The baseline's accuracy could be chance: always guessing the most frequent class is as accurate on 30 held-out rows 20% of ",
		"the time; get more data, or repeat it with other seeds, before relying on it."
	))
})

test_that("numbers with few values and ordered factors are said to be taken as classes (#355)", {
	set.seed(21)
	d <- data.frame(x = rnorm(1500), z = rnorm(1500))
	d$r <- pmin(7, pmax(1, round(4 + 0.1 * d$x + rnorm(1500, 0, 0.8))))
	expect_true(.baseline_weak(agent_baseline(d, "r")))
	ordered <- "does not beat a trivial guess: it takes the values of r as classes without an order. If their order has a meaning, try a model that uses it."
	expect_match(said_of(d, "r", "baseline_weak"), ordered, fixed = TRUE)
	d$r <- factor(d$r, ordered = TRUE)
	expect_match(said_of(d, "r", "baseline_weak"), ordered, fixed = TRUE)
	d$r <- as.character(d$r)
	expect_match(said_of(d, "r", "baseline_weak"), "carry little linear signal for r", fixed = TRUE)
	## So is a rating whose accuracy could be chance, which more data would not mend
	b <- agent_baseline(iris, "Species")
	b$p_value <- 0.123
	local_mocked_bindings(.baseline_run = function(...) b)
	d <- iris
	for (order in list(as.integer(iris$Species), factor(iris$Species, ordered = TRUE))) {
		d$Species <- order
		expect_identical(said_of(d, "Species", "baseline_weak"), paste0(
			"The baseline's accuracy could be chance: always guessing the most frequent class is as accurate on 30 held-out rows 12.3% of ",
			"the time. It takes the values of Species as classes without an order. If their order has a meaning, try a model that uses it."
		))
	}
})

test_that("the only feature of a model is not said to carry all of it (#355)", {
	set.seed(1)
	d <- data.frame(x = rnorm(300), row = 1:300)
	d$y <- d$x + rnorm(300)
	for (d in list(d, d[c("x", "y")], cbind(d, copy = d$x))) {
		expect_length(agent_baseline(d, "y")$features, 1L)
		expect_length(said_of(d, "y", "baseline_dominant"), 0L)
		expect_length(said_of(d, "y", "baseline_importance"), 0L)
	}
	d$z <- rnorm(300)
	expect_match(said_of(d, "y", "baseline_dominant"), "alone carries")
})

test_that("a baseline of classes is weak up to its limits, and not above them (#359)", {
	binary <- function(auc) .baseline_weak(list(type = "binary", metrics = list(auc = auc)))
	expect_true(binary(0.55))
	expect_false(binary(0.65))
	## Half of the rows in one of 4 classes: guessing it has an accuracy of 0.5, and a balanced one of 0.25
	classes <- function(accuracy, balanced) {
		.baseline_weak(list(type = "multiclass", class_rows = c(a = 50L, b = 20L, c = 20L, d = 10L), metrics = list(
			accuracy = accuracy, accuracy_majority = 0.5, balanced_accuracy = balanced
		)))
	}
	expect_true(classes(0.51, 0.26))
	expect_false(classes(0.55, 0.26))
	expect_false(classes(0.51, 0.3))
})
