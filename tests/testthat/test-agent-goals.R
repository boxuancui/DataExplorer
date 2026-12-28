## The brief's tests

test_that("a response without a goal means predict, and leakage is flagged (nycflights)", {
	skip_if_not_installed("nycflights13")
	f <- as.data.frame(nycflights13::flights)[seq(1, 336776, by = 100), c("dep_delay", "arr_delay", "distance", "carrier", "month")]
	r <- agent_report(f, response = "arr_delay", data_expr = "nycflights13::flights")
	expect_identical(r$header$goal, "predict")
	expect_true(r$header$goal_assumed)
	leak <- r$findings[r$findings$rule == "leakage", ]
	expect_true("dep_delay" %in% unlist(leak$columns))
	expect_identical(r$findings$rule[1], "leakage")
})

test_that("likely targets are offered when no goal or response is given", {
	set.seed(1)
	d <- data.frame(id = 1:100, age = sample(20:60, 100, TRUE), churn = rep(0:1, 50))
	r <- agent_report(d)
	t <- r$findings[r$findings$rule == "likely_targets", ]
	expect_identical(unlist(t$columns)[1], "churn")
	expect_match(t$statement[1], "name looks like an outcome")
})

test_that("outcome words inside a name count (SalePrice)", {
	set.seed(1)
	d <- data.frame(Order = 1:100, `MS SubClass` = sample(c(20L, 60L, 120L), 100, TRUE),
	                `Lot Area` = rexp(100) * 1e4, SalePrice = rexp(100) * 1e5, check.names = FALSE)
	t <- agent_report(d)$findings
	t <- t[t$rule == "likely_targets", ]
	expect_identical(unlist(t$columns)[1], "SalePrice")
	expect_false("Order" %in% unlist(t$columns))
	## Outcome words of 4 or more letters also start a word (churned, Fraud); short ones (y) match only whole
	first_target <- function(d) {
		f <- agent_report(d)$findings
		unlist(f$columns[f$rule == "likely_targets"])[1]
	}
	d <- data.frame(id = 1:100, amount = rexp(100), is_churned = rep(0:1, 50), x = rnorm(100))
	expect_identical(first_target(d), "is_churned")
	d <- data.frame(id = 1:100, amount = rexp(100), isFraud = rep(0:1, 50), x = rnorm(100))
	expect_identical(first_target(d), "isFraud")
	d <- data.frame(year = sample(2000:2010, 100, TRUE), x = rnorm(100))
	t <- agent_section(d, "targets")
	expect_false(grepl("name looks like an outcome", t$reason[t$feature == "year"]))
	expect_true(all(vapply(c("delayed", "prices", "targets", "Labels", "results", "scored", "defaulted", "y_val"), .outcome_name, TRUE)))
	expect_false(any(vapply(c("year", "yield", "is_rich", "my"), .outcome_name, TRUE)))
})

test_that("class and label name an outcome by themselves, not inside another name (#340)", {
	named <- function(names) vapply(names, .outcome_name, TRUE, USE.NAMES = FALSE)
	expect_true(all(named(c(
		"class", "Class", "CLASS", "classes", "label", "Labels", "class_label", "target_class", "y_class", "TargetClass", "outcome.class",
		"churn_label", "class_flag", "price class"
	))))
	expect_false(any(named(c(
		"MS SubClass", "SubClass", "PassengerClass", "Passenger Class", "first_class", "class_size", "ClassSize", "travel.class", "label_size",
		"axis label", "Pclass", "", "_"
	))))
	## Such a column is no outcome by its name, but can still be a guess by its position and type
	d <- data.frame(a = 1:40 + 0.5, `MS SubClass` = rep(c(20L, 60L, 120L, 180L), 10), x = rep(1:20, 2), check.names = FALSE)
	expect_false("MS SubClass" %in% unlist(rule_findings(d, "likely_targets")$columns))
	d <- data.frame(a = 1:40 + 0.5, PassengerClass = rep(c("first", "second"), 20))
	f <- rule_findings(d, "likely_targets")
	expect_identical(f$columns, list("PassengerClass"))
	expect_identical(f$statement, "PassengerClass could be an outcome, judging only by its position and type (last column; binary).")
	d <- data.frame(a = 1:40 + 0.5, class = rep(c("first", "second"), 20))
	expect_identical(rule_findings(d, "likely_targets")$statement, "class looks like an outcome (name looks like an outcome; last column; binary).")
})

test_that("likely targets have a chart of the column (#340)", {
	call <- function(d) {
		f <- rule_findings(d, "likely_targets")
		expect_calls_run(d)
		f$call[1L]
	}
	expect_identical(call(data.frame(a = 1:40 + 0.5, price = 40:1 / 3)), 'DataExplorer::plot_histogram(as.data.frame(d)["price"])')
	expect_identical(call(data.frame(a = 1:40 + 0.5, churn = rep(0:1, 20))), 'DataExplorer::plot_bar(as.data.frame(d)["churn"])')
	expect_identical(call(data.frame(a = 1:40 + 0.5, churn = rep(c(TRUE, FALSE), 20))), 'DataExplorer::plot_bar(as.data.frame(d)["churn"])')
	expect_identical(call(data.frame(a = 1:40 + 0.5, class = rep(c("a", "b", "c", "d"), 10))), 'DataExplorer::plot_bar(as.data.frame(d)["class"])')
	## A name of few numbers, and one of too many levels for bars
	expect_identical(call(data.frame(a = 1:40 + 0.5, score = rep(1:4, 10))), 'DataExplorer::plot_histogram(as.data.frame(d)["score"])')
	expect_identical(call(data.frame(a = 1:120 + 0.5, outcome = c(sprintf("l%03d", 1:119), "l001"))), NA_character_)
	expect_calls_run(iris)
	expect_calls_run(mtcars)
})

test_that("bad responses fail clearly or skip (Review Focus 4)", {
	expect_error(agent_report(iris, response = "nope"), "`response` is not a column: nope")
	expect_error(agent_report(iris, goal = "predict"), "needs a response column")
	r <- agent_report(transform(iris, y = NA_real_), response = "y")
	expect_true(any(grepl("has no values", r$skipped$reason)))
})

## Goal resolution

test_that("the goal is resolved from the response, and responses are checked as columns", {
	r <- agent_report(iris)
	expect_identical(r$header$goal, "explore")
	expect_true(r$header$goal_assumed)
	r <- agent_report(iris, response = "Species", goal = "cluster")
	expect_identical(r$header$goal, "cluster")
	expect_false(r$header$goal_assumed)
	## A position is the column's name
	r <- agent_report(iris, response = 5)
	expect_identical(r$header$response, "Species")
	expect_identical(r$header$goal, "predict")
	expect_error(agent_report(iris, response = 9), "`response` is not a column: 9")
	expect_error(agent_report(iris, goal = "predict"), 'goal = "predict" needs a response column.', fixed = TRUE)
})

test_that("an all-missing or constant response skips the predict and response sections", {
	r <- agent_report(transform(iris, y = NA_real_), response = "y")
	expect_identical(r$skipped$reason[r$skipped$section == "predict"], "Response y has no values.")
	expect_identical(r$skipped$reason[r$skipped$section == "response"], "Response y has no values.")
	r <- agent_report(transform(iris, y = 1), response = "y")
	expect_identical(r$skipped$reason[r$skipped$section == "predict"], "Response y has no variation.")
	expect_identical(r$skipped$reason[r$skipped$section == "response"], "Response y has no variation.")
	expect_false(any(c("predict", "response") %in% r$findings$section))
	expect_false(any(c("predict", "response") %in% r$checked))
	expect_identical(agent_section(r, "predict"), data.frame())
	expect_true("- predict: Response y has no variation." %in% format(r))
})

test_that("a goal section with nothing applicable is absent from Checked and Skipped", {
	r <- agent_report(airquality, goal = "explore")
	expect_false(any(c("targets", "predict", "cluster", "forecast") %in% c(r$checked, r$skipped$section)))
	expect_false(any(c("targets", "predict", "cluster", "forecast") %in% r$findings$section))
	expect_false(any(c("targets", "predict", "cluster", "forecast") %in% names(r$sections)))
	r <- agent_report(iris, response = "Species")
	expect_false(any(c("targets", "cluster", "forecast") %in% c(r$checked, r$skipped$section)))
	## A goal whose rules ran and found nothing is checked
	set.seed(3)
	r <- agent_report(data.frame(a = c(rnorm(15), rep(NA, 15)), b = c(rep(NA, 15), rnorm(15))), goal = "cluster")
	expect_true("cluster" %in% r$checked)
})

test_that("goals weigh their sections", {
	expect_identical(.goal_weight("predict", "predict"), 1.5)
	expect_identical(.goal_weight("predict", "response"), 1.3)
	expect_identical(.goal_weight("predict", "missing"), 1.1)
	expect_identical(.goal_weight("cluster", "cluster"), 1.5)
	expect_identical(.goal_weight("cluster", "correlation"), 1.3)
	expect_identical(.goal_weight("cluster", "pca"), 1.3)
	expect_identical(.goal_weight("cluster", "distribution"), 1.1)
	expect_identical(.goal_weight("forecast", "forecast"), 1.5)
	expect_identical(.goal_weight("forecast", "distribution"), 1.1)
	expect_identical(.goal_weight("explore", "pca"), 1)
	expect_identical(.goal_weight("predict", "overview"), 1)
	f <- agent_report(iris, goal = "cluster")$findings
	expect_equal(f$score[f$rule == "pca_drivers"], rep(0.3 * 1.3, 2L))
})

## Likely targets

test_that("likely-target words split at separators and case changes", {
	expect_identical(.name_words("SalePrice"), c("sale", "price"))
	expect_identical(.name_words("arr_delay"), c("arr", "delay"))
	expect_identical(.name_words("MS SubClass"), c("ms", "sub", "class"))
	expect_identical(.name_words("a.b-c(d)"), c("a", "b", "c", "d"))
})

test_that("likely-target scores add their terms, cap at 1 and list every candidate in the numbers", {
	set.seed(1)
	d <- data.frame(id = 1:100, age = sample(20:60, 100, TRUE), when = as.Date("2020-01-01") + 0:99,
	                k = 1, is_flag = rep(c("a", "b", "c", "d"), 25), churn = rep(0:1, 50))
	r <- agent_report(d, data_expr = "d")
	t <- agent_section(r, "targets")
	expect_identical(names(t), c("feature", "score", "reason"))
	expect_setequal(t$feature, names(d))
	expect_identical(t$feature[1], "churn")
	expect_equal(t$score[t$feature == "churn"], 0.9)
	expect_identical(t$reason[t$feature == "churn"], "name looks like an outcome; last column; binary")
	expect_equal(t$score[t$feature == "is_flag"], 0.7)
	expect_equal(t$score[t$feature == "age"], 0.2)
	expect_true(all(t$score[t$feature %in% c("id", "when", "k")] < 0))
	f <- r$findings[r$findings$rule == "likely_targets"]
	expect_identical(unlist(f$columns), c("churn", "is_flag"))
	expect_identical(f$statement[1], "churn looks like an outcome (name looks like an outcome; last column; binary).")
	expect_identical(f$section, c("targets", "targets"))
	expect_equal(f$score, c(0.9, 0.7))
	## Explicit goals and responses leave likely targets out
	expect_false("likely_targets" %in% agent_report(d, goal = "explore")$findings$rule)
	expect_false("likely_targets" %in% agent_report(d, response = "churn")$findings$rule)
	expect_identical(agent_section(d, "targets", goal = "explore"), data.frame())
})

test_that("likely targets are at most 3, scoring 0.4 or more", {
	d <- data.frame(price = rnorm(30), score = rnorm(30), sales = rnorm(30), revenue = rnorm(30), x = rnorm(30))
	f <- rule_findings(d, "likely_targets")
	expect_identical(nrow(f), 3L)
	expect_true(all(f$score >= 0.4))
	expect_identical(nrow(rule_findings(data.frame(a = rnorm(30), b = rep(1:3, 10)), "likely_targets")), 0L)
})

## Predict

test_that("predict does not repeat response_strongest; top_predictors and leakage replace it", {
	r <- agent_report(iris, response = "Species", max_findings = 100L, data_expr = "d")
	expect_false("response_strongest" %in% r$findings$rule)
	leak <- r$findings[r$findings$rule == "leakage"]
	expect_true(all(c("Petal.Length", "Petal.Width") %in% vapply(leak$columns, `[`, "", 1L)))
	expect_identical(leak$columns[[1]][2], "Species")
	expect_match(leak$statement[1], "may only be known after the outcome")
	expect_match(leak$statement[1], "correlation ratio 0.9")
	top <- r$findings[r$findings$rule == "top_predictors"]
	expect_false(any(vapply(top$columns, `[`, "", 1L) %in% vapply(leak$columns, `[`, "", 1L)))
	expect_true(all(top$score <= 0.8 * 1.5))
	## Under another goal response_strongest runs as before
	expect_true("response_strongest" %in% agent_report(iris, response = "Species", goal = "explore")$findings$rule)
	expect_calls_run(iris, response = "Species")
})

test_that("leakage scores 0.95 and top_predictors value x 0.8, weighted for predict", {
	set.seed(5)
	n <- 200
	y <- rnorm(n)
	d <- data.frame(y = y, leak = y + rnorm(n, sd = 0.05), some = y + rnorm(n, sd = 2), none = rnorm(n))
	r <- agent_report(d, response = "y", max_findings = 100L, data_expr = "d")
	leak <- r$findings[r$findings$rule == "leakage"]
	expect_identical(leak$columns, list(c("leak", "y")))
	expect_equal(leak$score, 0.95 * 1.5)
	expect_identical(leak$evidence[[1]]$measure, "pearson")
	top <- r$findings[r$findings$rule == "top_predictors"]
	expect_identical(top$columns, list(c("some", "y")))
	expect_equal(top$score, top$evidence[[1]]$value * 0.8 * 1.5)
	expect_equal(top$evidence[[1]]$value, abs(stats::cor(d$some, d$y)))
	expect_match(top$call, "^DataExplorer::plot_scatterplot\\(.*by = \"y\"\\)$")
	expect_identical(r$findings$rule[1], "leakage")
	p <- agent_section(r, "predict")
	expect_identical(names(p), c("feature", "measure", "value", "p_adjusted", "leakage", "missing_difference",
	                              "missing_p_adjusted"))
	expect_identical(p$leakage[p$feature == "leak"], TRUE)
	expect_calls_run(d, response = "y")
})

test_that("target_balance fires for a rare class or a skewed number", {
	d <- data.frame(x = 1:100, y = c(rep("a", 95), rep("b", 5)))
	f <- rule_findings(d, "target_balance", response = "y")
	expect_identical(nrow(f), 1L)
	expect_identical(f$section, "predict")
	expect_equal(f$score, 0.8 * 1.5)
	expect_identical(f$statement, "y is imbalanced: its smallest class, 'b', holds 5% of rows.")
	expect_identical(f$call, 'DataExplorer::plot_bar(as.data.frame(d)["y"])')
	f <- rule_findings(d, "target_balance", response = "y", values = FALSE)
	expect_identical(f$statement, "y is imbalanced: its smallest class holds 5% of rows.")
	expect_identical(nrow(rule_findings(data.frame(x = 1:100, y = rep(c("a", "b"), 50)), "target_balance", response = "y")), 0L)
	set.seed(6)
	d <- data.frame(x = rnorm(200), y = rexp(200))
	f <- rule_findings(d, "target_balance", response = "y")
	expect_match(f$statement, "^y is skewed to the right \\(skewness [0-9.]+\\)\\.$")
	expect_identical(f$call, 'DataExplorer::plot_histogram(as.data.frame(d)["y"])')
	expect_identical(nrow(rule_findings(data.frame(x = rnorm(200), y = rnorm(200)), "target_balance", response = "y")), 0L)
	expect_calls_run(d, response = "y")
})

test_that("missing_by_target fires when the response differs where a feature is missing", {
	set.seed(7)
	n <- 200
	y <- rnorm(n)
	m <- rnorm(n)
	m[y > 0.5] <- NA
	d <- data.frame(y = y, m = m, x = rnorm(n))
	f <- rule_findings(d, "missing_by_target", response = "y")
	expect_identical(f$columns, list(c("m", "y")))
	expect_equal(f$score, 0.6 * 1.5)
	expect_match(f$statement, "^y differs where m is missing")
	expect_true(f$evidence[[1]]$difference >= 0.2)
	## Missing where the response has its usual mean: no finding
	d <- data.frame(y = rep(1:10, 20), m = c(rep(NA, 20), rnorm(180)), x = rnorm(200))
	expect_identical(nrow(rule_findings(d, "missing_by_target", response = "y")), 0L)
})

test_that("missing_by_target draws the response by where the feature is missing (#340)", {
	set.seed(7)
	n <- 200
	y <- rnorm(n)
	m <- replace(rnorm(n), y > 0.5, NA)
	draw <- function(d, ...) {
		f <- rule_findings(d, "missing_by_target", ...)
		expect_identical(nrow(f), 1L)
		local_device()
		list(call = f$call, plot = expect_no_warning(eval(parse(text = f$call), list(d = d)))[[1L]])
	}
	d <- data.frame(y = y, m = m, x = rnorm(n))
	p <- draw(d, response = "y")
	expect_identical(p$call, paste0(
		'DataExplorer::plot_boxplot(local({x <- as.data.frame(d)[c("m", "y")]; x[["m is missing"]] <- as.character(is.na(x[[1]])); x[-1]}), ',
		'by = "m is missing")'
	))
	expect_identical(draw(d, response = "y", values = FALSE)$call, p$call)
	expect_equal(sort(p$plot$data$value), sort(y))
	## A discrete response: its classes where the feature is missing and elsewhere
	d$y <- ifelse(y > 0.5, "high", ifelse(y > -0.5, "mid", "low"))
	p <- draw(d, response = "y")
	expect_identical(p$call, paste0(
		'DataExplorer::plot_bar(local({x <- as.data.frame(d)[c("m", "y")]; x[["m is missing"]] <- as.character(is.na(x[[1]])); x[-1]}), by = "y")'
	))
	expect_setequal(as.character(p$plot$data$value), c("TRUE", "FALSE"))
	d$y <- +(y > 0.5)
	draw(d, response = "y")
	d$y <- y > 0.5
	draw(d, response = "y")
	## Names a call must quote, a response that already has the new column's name, and a name that is not valid UTF-8, for which the
	## call has the column's position
	high <- ifelse(y > 0.5, "high", "low")
	latin <- "caf\xe9"
	for (names in list(c("y `1` \"a\"", "m\nb"), c("m is missing", "m"), c("y", latin), c(latin, "m"))) {
		for (response in list(y, high)) {
			d <- stats::setNames(data.frame(response, m), names)
			p <- draw(d, response = if (identical(names[1L], latin)) "caf\u00e9" else names[1L])
			expect_identical(nrow(p$plot$data), if (is.character(response)) 2L else 200L, info = p$call)
		}
	}
	## Text, a factor and dates
	gone <- y > 0.5
	text <- replace(rep(letters[1:4], 50), gone, NA)
	for (m in list(text, replace(as.Date("2020-01-01") + 1:n, gone, NA), factor(text))) {
		p <- draw(data.frame(y = y, m = m), response = "y")
		expect_identical(sum(p$plot$data$by_f == "TRUE"), sum(gone))
	}
	draw(data.table::data.table(y = y, m = replace(y, gone, NA)), response = "y")
	## No chart of a date by a category
	d <- data.frame(y = as.Date("2020-01-01") + rank(y), m = replace(y, gone, NA))
	expect_true(all(is.na(rule_findings(d, "missing_by_target", response = "y")$call)))
})

## Reversal within groups

## y falls (direction 1) or rises (-1) with x overall, and the other way within each of `groups` groups of the sizes given
reversed <- function(sizes = c(100, 100, 100), direction = 1) {
	k <- rep(seq_along(sizes), sizes)
	x <- rnorm(length(k))
	data.frame(x = 4 * k + x, g = letters[k], y = direction * (0.7 * x - 3 * k + 0.7 * rnorm(length(k))))
}

test_that("reversal: bill depth and flipper length of penguins", {
	skip_if(getRversion() < "4.5", "datasets::penguins needs R 4.5")
	r <- agent_report(datasets::penguins, response = "flipper_len", max_findings = 100L, data_expr = "datasets::penguins")
	f <- r$findings[r$findings$rule == "reversal"]
	f <- f[vapply(f$columns, `[`, "", 1L) == "bill_dep"]
	expect_identical(f$statement, paste0(
		"bill_dep goes with lower flipper_len overall (correlation -0.584) but with higher flipper_len within every group ",
		"of species (0.308 to 0.707): compare within species before using it, unless species was computed from both."
	))
	expect_identical(f$columns, list(c("bill_dep", "flipper_len", "species")))
	## The predictor's own finding stays, after it
	top <- which(r$findings$rule == "top_predictors" & vapply(r$findings$columns, `[`, "", 1L) == "bill_dep")
	expect_length(top, 1L)
	expect_lt(which(r$findings$id == f$id), top)
	expect_identical(f$call, paste0(
		"DataExplorer::plot_scatterplot(as.data.frame(datasets::penguins)[c(\"bill_dep\", \"flipper_len\")], ",
		"by = \"flipper_len\", geom_point_args = with(as.data.frame(datasets::penguins), ",
		"list(ggplot2::aes(colour = as.character(species)))))"
	))
})

test_that("reversal finds both directions, with the numbers of a regression within groups", {
	for (direction in c(1, -1)) {
		set.seed(41)
		d <- reversed(direction = direction)
		f <- rule_findings(d, "reversal", response = "y")
		expect_identical(nrow(f), 1L)
		expect_identical(f$section, "predict")
		expect_equal(f$score, 0.85 * 1.5)
		within <- vapply(split(d, d$g), function(s) stats::cor(s$x, s$y), 0)
		residual <- function(v) stats::resid(stats::lm(v ~ d$g))
		e <- f$evidence[[1L]]
		expect_identical(names(e), c("overall", "within", "within_min", "within_max", "groups", "group_column"))
		expect_equal(e$overall, stats::cor(d$x, d$y))
		expect_equal(e$within, stats::cor(residual(d$x), residual(d$y)))
		expect_equal(c(e$within_min, e$within_max), range(within))
		expect_identical(e$groups, 3L)
		expect_identical(e$group_column, "g")
		words <- if (direction == 1) c("lower", "higher") else c("higher", "lower")
		expect_identical(f$statement, paste0(
			"x goes with ", words[1L], " y overall (correlation ", .num(e$overall), ") but with ", words[2L],
			" y within every group of g (", .num(min(within)), " to ", .num(max(within)), "): compare within g before using it, unless g was computed from both."
		))
		expect_identical(sign(e$overall), -direction)
	}
	## The pooled correlation's test is that of the slope beside the groups
	p <- .p_correlation(e$within, nrow(d) - 3 + 1)
	expect_equal(p, summary(stats::lm(y ~ g + x, d))$coefficients["x", 4L])
})

test_that("reversal needs the opposite sign in every group, and groups that hold most of the rows", {
	none <- function(d, ...) expect_identical(nrow(rule_findings(d, "reversal", response = "y", ...)), 0L)
	set.seed(42)
	d <- reversed()
	expect_identical(nrow(rule_findings(d, "reversal", response = "y")), 1L)
	## The same sign within groups as overall
	none(transform(d, y = -y - 6 * match(g, letters)))
	## One group keeps the overall sign
	none(transform(d, y = ifelse(g == "c", -(x - 12) - 9, y)))
	## A group where the correlation cannot be computed
	none(transform(d, y = ifelse(g == "c", -9, y)))
	## No relationship within groups
	none(transform(d, y = -3 * match(g, letters) + rnorm(300)))
	## Groups hold under 80% of the rows: too small, or missing
	none(transform(d, g = ifelse(g == "c", paste0("c", rep(1:10, 30)), g)))
	none(transform(d, g = ifelse(seq_len(300) %% 4 == 0, NA, g)))
	## Not a category of 2 to 20 levels
	none(transform(d, g = "a"))
	set.seed(43)
	none(reversed(rep(40, 21)))
	expect_identical(nrow(rule_findings(reversed(rep(40, 20)), "reversal", response = "y")), 1L)
	## Only a numeric response, for the predict goal
	none(transform(d, y = ifelse(y > mean(y), "high", "low")))
	none(transform(d, y = as.numeric(y > mean(y))))
	none(d, goal = "explore")
	expect_identical(nrow(rule_findings(d, "reversal", response = "y", goal = "predict")), 1L)
})

test_that("reversal leaves small groups out and says so", {
	set.seed(44)
	d <- reversed(c(100, 100, 60, 29))
	## The smallest group keeps the overall sign: it does not count
	d$y[d$g == "d"] <- -d$x[d$g == "d"]
	## Nor does one of 100 rows, 29 of them with both numbers
	d <- rbind(d, data.frame(x = c(rnorm(29), rep(NA, 71)), g = "e", y = 0))
	d$y[d$g == "e"] <- -c(d$x[d$g == "e"][1:29], rnorm(71))
	f <- rule_findings(d, "reversal", response = "y")
	expect_match(f$statement, " within every group of g with 30 or more rows where both are present (", fixed = TRUE)
	expect_identical(f$evidence[[1L]]$groups, 3L)
	large <- d[d$g %in% c("a", "b", "c"), ]
	residual <- function(v) stats::resid(stats::lm(v ~ large$g))
	expect_equal(f$evidence[[1L]]$within, stats::cor(residual(large$x), residual(large$y)))
	expect_equal(f$evidence[[1L]]$overall, stats::cor(d$x, d$y, use = "complete.obs"))
})

test_that("reversal counts the pairs that are there: missing and infinite values are left out", {
	set.seed(45)
	d <- reversed()
	d$x[1:10] <- NA
	d$x[101:103] <- c(Inf, -Inf, NaN)
	d$y[c(11:15, 201)] <- c(NA, NA, NA, NA, Inf, -Inf)
	d$g[c(16:20, 299)] <- NA
	f <- rule_findings(d, "reversal", response = "y")
	pairs <- d[is.finite(d$x) & is.finite(d$y), ]
	kept <- pairs[!is.na(pairs$g), ]
	residual <- function(v) stats::resid(stats::lm(v ~ kept$g))
	expect_equal(f$evidence[[1L]]$overall, stats::cor(pairs$x, pairs$y))
	expect_equal(f$evidence[[1L]]$within, stats::cor(residual(kept$x), residual(kept$y)))
	## 30 pairs, not 30 rows
	d <- reversed(c(100, 100, 30))
	d$x[230] <- NA
	expect_identical(rule_findings(d, "reversal", response = "y")$evidence[[1L]]$groups, 2L)
})

test_that("reversal names no level, one category per predictor and at most 3 predictors", {
	set.seed(46)
	d <- reversed()
	d$g <- c(a = "secret1", b = "secret2", c = "secret3")[d$g]
	## Groups that explain less, and a flag that is a category too
	d$noisy <- ifelse(runif(300) < 0.03, sample(d$g), d$g)
	d$flag <- as.numeric(d$g == "secret3")
	for (j in 2:4) d[[paste0("x", j)]] <- d$x + rnorm(300, sd = 0.1 * j)
	f <- rule_findings(d, "reversal", response = "y", values = FALSE)
	expect_identical(nrow(f), 3L)
	expect_identical(anyDuplicated(vapply(f$columns, `[`, "", 1L)), 0L)
	expect_true(all(vapply(f$evidence, `[[`, "", "group_column") == "g"))
	r <- agent_report(d, response = "y", values = FALSE, max_findings = 100L)
	expect_false(any(grepl("secret", c(format(r), unlist(lapply(r$findings$evidence, unlist))))))
})

test_that("reversal's calls colour the groups, whatever the columns are called", {
	set.seed(47)
	d <- reversed()
	colours <- function(d) {
		f <- rule_findings(d, "reversal", response = names(d)[3L])
		local_device()
		p <- eval(parse(text = f$call), list(d = d))
		length(unique(ggplot2::layer_data(p[[1L]])$colour))
	}
	expect_identical(colours(d), 3L)
	expect_identical(colours(stats::setNames(d, c("my x", "a group", "the y"))), 3L)
	## Names the plot uses itself
	for (name in c("value", "variable", "PANEL")) expect_identical(colours(stats::setNames(d, c("x", name, "y"))), 3L)
	listed <- d
	listed$g <- as.list(d$g)
	expect_identical(colours(listed), 3L)
	d <- d[d$g != "c", ]
	d$g <- as.numeric(d$g == "a")
	expect_identical(colours(d), 2L)
	expect_calls_run(d, response = "y")
})

## Cluster

test_that("scale_spread fires when standard deviations differ 100-fold", {
	set.seed(1)
	d <- data.frame(a = rnorm(50), b = rnorm(50, sd = 1000))
	r <- agent_report(d, goal = "cluster", data_expr = "d")
	f <- r$findings[r$findings$rule == "scale_spread"]
	expect_identical(nrow(f), 1L)
	expect_identical(f$section, "cluster")
	expect_identical(f$columns[[1]], c("b", "a"))
	expect_equal(f$score, 0.7 * 1.5)
	expect_equal(f$evidence[[1]]$ratio, stats::sd(d$b) / stats::sd(d$a))
	expect_match(f$statement, "scale")
	## It ties with cluster_tendency on rank, and the column order breaks the tie
	expect_true("scale_spread" %in% r$findings$rule[1:2])
	expect_identical(nrow(rule_findings(data.frame(a = rnorm(50), b = rnorm(50, sd = 10)), "scale_spread", goal = "cluster")), 0L)
	expect_false("scale_spread" %in% agent_report(d)$findings$rule)
})

test_that("a column that ids_to_drop names has no finding of its own as an identifier (#357)", {
	set.seed(1)
	d <- data.frame(replicate(7, paste0("u", sample(1e6L, 300))))
	names(d) <- paste0("k", 1:7)
	d$row1 <- 1:300
	d$row2 <- 301:600
	d$x <- stats::rnorm(300)
	d$y <- stats::rnorm(300)
	r <- agent_report(d, goal = "cluster", data_expr = "d", max_findings = 100L)
	said <- rule_of(r, "ids_to_drop")$statement
	expect_match(said, "^k1, k2, k3, k4, k5 and 2 more look like identifiers .* row1 and row2 count up")
	## Only those it counts without naming them
	expect_setequal(unlist(rule_of(r, "id_like")$columns), c("k6", "k7"))
})

test_that("correlated_groups, ids_to_drop and pca_structure fire for clustering", {
	d <- cbind(id = as.character(seq_len(nrow(iris))), iris)
	r <- agent_report(d, goal = "cluster", max_findings = 100L, data_expr = "d")
	g <- r$findings[r$findings$rule == "correlated_groups"]
	expect_identical(g$columns, list(c("Sepal.Length", "Petal.Length", "Petal.Width")))
	expect_equal(g$score, 0.6 * 1.5)
	ids <- r$findings[r$findings$rule == "ids_to_drop"]
	expect_identical(ids$columns, list("id"))
	expect_equal(ids$score, 0.7 * 1.5)
	expect_identical(ids$statement, "id looks like an identifier (unique per row); leave it out of the clustering.")
	p <- r$findings[r$findings$rule == "pca_structure"]
	## The pca section says the same without the advice, so only this one is reported
	expect_false("pca_compact" %in% r$findings$rule)
	pc <- agent_report(iris, data_expr = "iris")$findings
	expect_identical(p$evidence, pc$evidence[pc$rule == "pca_compact"])
	expect_identical(p$call, paste0(
		"DataExplorer::plot_prcomp(as.data.frame(d)[c(\"Sepal.Length\", \"Sepal.Width\", \"Petal.Length\", ",
		"\"Petal.Width\", \"Species\")])"
	))
	expect_equal(p$score, 0.5 * 1.5)
	n <- agent_section(r, "cluster")
	expect_identical(names(n), c("feature", "kind", "sd", "sd_ratio", "correlated_group", "id_like", "counts_rows"))
	expect_identical(n$id_like[n$feature == "id"], TRUE)
	expect_identical(sum(!is.na(n$correlated_group)), 3L)
	expect_calls_run(d, goal = "cluster")
})

## Why no scales are compared
scale_reason <- function(d) {
	ctx <- .agent_context(data.table(d), .col_meta(data.table(d)), NULL, "cluster", TRUE, "d")
	attr(.rule_scale_spread(ctx), "not_checked", exact = TRUE)
}

test_that("identifiers of every kind stay out of the comparison of scales (#323)", {
	report <- function(d) agent_report(d, goal = "cluster", max_findings = 100L)
	d <- withr::with_seed(1, data.frame(id = sample.int(400L) * 7L, a = stats::rnorm(400), b = stats::rnorm(400, sd = 3)))
	r <- report(d)
	expect_true("ids_to_drop" %in% r$findings$rule)
	expect_false("scale_spread" %in% r$findings$rule)
	n <- agent_section(r, "cluster")
	expect_identical(is.na(n$sd_ratio), c(TRUE, FALSE, FALSE))
	expect_equal(n$sd_ratio[2:3], stats::sd(d$b)^(0:1) / stats::sd(d$a)^(0:1))
	## The other columns are still compared
	d$b <- d$b * 1000
	f <- report(d)$findings
	expect_identical(f$columns[f$rule == "scale_spread"], list(c("b", "a")))
	expect_equal(f$evidence[f$rule == "scale_spread"][[1]]$ratio, stats::sd(d$b) / stats::sd(d$a))
	## An identifier with the least spread
	d$b <- d$b * 1000
	d$a <- d$a * 1e5
	expect_false("scale_spread" %in% report(d)$findings$rule)
	## Nothing but an identifier to compare a column with
	r <- report(d[c("id", "a")])
	expect_false("scale_spread" %in% r$findings$rule)
	expect_match(scale_reason(d[c("id", "a")]), "besides those to leave out", fixed = TRUE)
	expect_identical(scale_reason(d["a"]), "Fewer than two numeric columns with values that vary.")
})

## Three groups of birds, numbered within each
counted_rows <- function() {
	n <- c(120, 100, 120)
	withr::with_seed(1, data.frame(
		no = unlist(lapply(n, seq_len)), a = stats::rnorm(340, rep(c(0, 0.04, 0.08), n), 0.01),
		b = stats::rnorm(340, rep(c(0, 0.08, 0), n), 0.01)
	))
}

test_that("a column that counts up row by row is left out of the clustering, and named (#323)", {
	d <- counted_rows()
	report <- function(d, ...) agent_report(d, goal = "cluster", max_findings = 100L, data_expr = "d", ...)
	r <- report(d)
	ids <- rule_of(r, "ids_to_drop")
	expect_identical(ids$statement, "no counts up by one and starts again; leave it out of the clustering unless it is a real measure.")
	expect_identical(ids$columns, list("no"))
	expect_identical(ids$evidence[[1]], list(columns = 1L))
	t <- rule_of(r, "cluster_tendency")
	expect_identical(t$columns[[1]], c("a", "b"))
	expect_no_match(t$call, "\"no\"", fixed = TRUE)
	## Its standard deviation is thousands of times the others'
	expect_identical(nrow(rule_of(r, "scale_spread")), 0L)
	expect_match(rule_of(r, "pca_structure")$statement, "of 2 components")
	expect_no_match(rule_of(r, "pca_structure")$call, "\"no\"", fixed = TRUE)
	expect_identical(unique(agent_section(r, "pca")$feature), c("a", "b"))
	n <- agent_section(r, "cluster")
	expect_identical(n$counts_rows, c(TRUE, FALSE, FALSE))
	expect_identical(is.na(n$sd_ratio), c(TRUE, FALSE, FALSE))
	expect_equal(min(n$sd_ratio, na.rm = TRUE), 1)
	expect_calls_run(d, goal = "cluster")

	## Judged on all the rows: a sample breaks the runs
	expect_identical(rule_of(report(d, max_rows = 200), "ids_to_drop")$statement, ids$statement)
	expect_identical(rule_of(report(d, max_rows = 200), "cluster_tendency")$columns[[1]], c("a", "b"))
	expect_identical(rule_of(report(d, values = FALSE), "ids_to_drop")$statement, ids$statement)

	## With identifiers, and with more columns than are named
	d$id <- paste0("bird", 1:340)
	expect_identical(rule_of(report(d), "ids_to_drop")$statement, paste(
		"id looks like an identifier (unique per row); leave it out of the clustering.",
		"no counts up by one and starts again; leave it out of the clustering unless it is a real measure."
	))
	expect_identical(rule_of(report(d), "ids_to_drop")$columns, list(c("id", "no")))
	d$n1 <- d$no
	expect_match(rule_of(report(d), "ids_to_drop")$statement, paste(
		"no and n1 count up by one and start again; leave them out of the clustering unless they are real measures."
	), fixed = TRUE)
	d[paste0("n", 2:6)] <- d$no
	d$key <- rev(d$id)
	expect_identical(rule_of(report(d), "ids_to_drop")$statement, paste(
		"id, key look like identifiers (unique per row); leave them out of the clustering.",
		"no, n1, n2, n3, n4 and 2 more count up by one and start again;",
		"leave them out of the clustering unless they are real measures."
	))
	## An identifier that counts up is named once
	d <- cbind(row = 1:340, counted_rows()[c("a", "b")])
	expect_identical(rule_of(report(d), "ids_to_drop")$statement,
	                 "row counts up by one from row to row; leave it out of the clustering unless it is a real measure.")
	expect_identical(nrow(rule_of(report(d), "scale_spread")), 0L)
	expect_true(agent_section(d, "cluster", goal = "cluster")$counts_rows[1L])

	## Only to cluster by, and not the response
	d <- counted_rows()
	for (goal in c("explore", "predict")) {
		r <- agent_report(d, "a", goal = goal, max_findings = 100L)
		expect_false("ids_to_drop" %in% r$findings$rule)
		expect_true("no" %in% agent_section(r, "pca")$feature)
	}
	expect_false("ids_to_drop" %in% report(d, response = "no")$findings$rule)
})

test_that("a column that starts to count again is not said to count from row to row (#340)", {
	statement <- function(...) {
		d <- data.frame(...)
		d <- cbind(d, withr::with_seed(1, data.frame(a = stats::rnorm(nrow(d)), b = stats::rnorm(nrow(d)))))
		f <- agent_report(d, goal = "cluster", max_findings = 100L)$findings
		f$statement[f$rule == "ids_to_drop"]
	}
	advice <- "leave it out of the clustering unless it is a real measure."
	expect_identical(statement(no = c(1:60, 1:40)), paste("no counts up by one and starts again;", advice))
	## Also after a missing value
	expect_identical(statement(no = c(1:60, NA, 1:40, NA, 41:78)), paste("no counts up by one and starts again;", advice))
	## Missing values where the numbers go on are no other step
	expect_identical(statement(no = c(1:50, NA, 52:100)), paste("no counts up by one from row to row;", advice))
	expect_identical(statement(no = c(1:50, NA, 51:100)), paste("no counts up by one from row to row;", advice))
	## Columns that differ in this
	expect_identical(statement(row = 1:100, no = c(1:60, 1:40), x = c(1:40, 1:60), y = c(1:33, 1:34, 1:33)), paste(
		"row counts up by one from row to row; leave it out of the clustering unless it is a real measure.",
		"no, x and y count up by one and start again; leave them out of the clustering unless they are real measures."
	))
	expect_identical(statement(no = c(1:60, 1:40), x = c(1:40, 1:60)),
	                 "no and x count up by one and start again; leave them out of the clustering unless they are real measures.")
	## More than are named
	d <- as.data.frame(lapply(stats::setNames(33:39, paste0("n", 1:7)), function(k) c(seq_len(k), seq_len(100 - k))))
	d <- cbind(d, withr::with_seed(1, data.frame(a = stats::rnorm(100), b = stats::rnorm(100))))
	f <- agent_report(d, goal = "cluster", max_findings = 100L)$findings
	f <- f[f$rule == "ids_to_drop"]
	expect_match(f$statement, "^n1, n2, n3, n4, n5 and 2 more count up by one and start again; leave them out")
	expect_identical(f$evidence[[1L]], list(columns = 7L))
})

test_that("late, swapped and missing rows are no new start of a count (#340)", {
	of <- function(...) {
		d <- data.frame(...)
		d <- cbind(d, withr::with_seed(1, data.frame(a = stats::rnorm(nrow(d)), b = stats::rnorm(nrow(d)))))
		f <- agent_report(d, goal = "cluster", max_findings = 100L)$findings
		f[f$rule == "ids_to_drop"]
	}
	advice <- "leave it out of the clustering unless it is a real measure."
	nearly <- paste("no counts up by one in nearly all rows;", advice)
	late <- withr::with_seed(7, order(1:5000 + stats::rexp(5000, 1 / 2) * stats::rbinom(5000, 1, 0.02)))
	expect_gt(sum(diff(late) < 0), 20)
	f <- of(no = late)
	expect_identical(f$statement, nearly)
	swapped <- replace(1:400, c(100, 101, 300, 301), c(101, 100, 301, 300))
	for (x in list(
		c(1:100, 37, 101:300), swapped, c(1:60, 62:100), c(1, 2, 4:100),
		## The first number itself comes late, twice, or last
		c(2:3, 1, 4:300), c(3, 4, 1, 2, 5:300), c(1:100, 1, 101:300), c(2:300, 1)
	)) {
		expect_identical(of(no = as.numeric(x))$statement, nearly)
	}
	nearly_again <- paste("no counts up by one in nearly all rows and starts again;", advice)
	again <- paste("no counts up by one and starts again;", advice)
	## Blocks in another order, a code between the numbers, also in the last row, and a first row that is there twice
	zeros <- replace(1:300, c(50, 120, 300), 0)
	for (x in list(c(1:100, 201:300, 101:200), c(101:200, 1:100), zeros, c(1, 1:300))) expect_identical(of(no = as.numeric(x))$statement, nearly)
	## A number that was there before, from which the count goes on, is one, wherever each group begins and ends
	first <- withr::with_seed(3, sample(c(1950, 1960, 1971, 1980), 40, TRUE))
	## The sample numbers of datasets::penguins_raw, which older versions of R do not have
	sample_no <- c(1:152, 1:124, 1:68)
	for (x in list(
		unlist(lapply(first, function(year) year:2023)), c(1:365, 32:365, 60:365, 1:365), sample_no, sample_no[-153], c(1:100, NA, 2:100)
	)) {
		expect_identical(of(no = as.numeric(x))$statement, again)
	}
	## Also when the smallest number comes with a later group
	expect_identical(of(no = c(30:100, 1:100, 30:100))$statement, again)
	## Or when the first fall goes below all numbers so far; not when none comes again
	expect_identical(of(no = c(20:200, 1:150))$statement, again)
	expect_identical(of(no = c(200:365, 1:50))$statement, nearly)
	## Also when some rows are out of line
	for (x in list(c(late, late), c(1:40, late), c(1:50, 1:49, 51:100), c(1:40, 1, 1:40), datasets::infert$stratum)) {
		expect_identical(of(no = as.numeric(x))$statement, nearly_again)
	}
	## Several columns at once
	expect_identical(of(row = 1:400, no = c(1:200, 1:200), gap = c(1:200, 202:401), late = swapped, both = c(swapped[1:350], 1:50))$statement, paste(
		"row counts up by one from row to row; leave it out of the clustering unless it is a real measure.",
		"gap and late count up by one in nearly all rows; leave them out of the clustering unless they are real measures.",
		"no counts up by one and starts again; leave it out of the clustering unless it is a real measure.",
		"both counts up by one in nearly all rows and starts again; leave it out of the clustering unless it is a real measure."
	))
})

test_that("a column that counts up is described the same way as integers and as doubles (#323)", {
	statement <- function(...) {
		d <- cbind(data.frame(...), withr::with_seed(1, data.frame(a = stats::rnorm(61), b = stats::rnorm(61))))
		f <- agent_report(d, goal = "cluster", max_findings = 100L)$findings
		## The finding on identifiers of the structure section is not repeated
		expect_false("id_like" %in% f$rule)
		expect_identical(sum(f$rule == "ids_to_drop"), 1L)
		f$statement[f$rule == "ids_to_drop"]
	}
	for (x in list(1:61, 1960:2020)) {
		expect_identical(statement(year = x), "year counts up by one from row to row; leave it out of the clustering unless it is a real measure.")
		expect_identical(statement(year = as.numeric(x)), statement(year = x))
	}
	## One that does not count up, or is text, can only be an identifier
	expect_identical(statement(key = 61:1), "key looks like an identifier (unique per row); leave it out of the clustering.")
	expect_identical(statement(year = 1960:2020, no = as.numeric(1:61), key = 61:1, id = paste0("bird", 1:61)), paste(
		"key, id look like identifiers (unique per row); leave them out of the clustering.",
		"no and year count up by one from row to row; leave them out of the clustering unless they are real measures."
	))
	## The other goals and the table call the row numbers an identifier, and the years not
	d <- data.frame(row = 1:61, year = 1960:2020, a = withr::with_seed(1, stats::rnorm(61)))
	expect_identical(rule_findings(d, "id_like", goal = "explore")$columns, list("row"))
	n <- agent_section(d, "cluster", goal = "cluster")
	expect_identical(n$id_like, c(TRUE, FALSE, FALSE))
	expect_identical(n$counts_rows, c(TRUE, TRUE, FALSE))
})

test_that("a column that the clustering leaves out is in no group and no near duplicate (#323)", {
	d <- counted_rows()
	n <- nrow(d)
	noise <- withr::with_seed(2, matrix(stats::rnorm(4 * n), n))
	d$x <- d$no + noise[, 1]
	d$y <- d$no + 20 * noise[, 2]
	advice <- c("near_duplicate", "correlated_groups")
	report <- function(d, goal = "cluster", ...) agent_report(d, goal = goal, max_findings = 100L, data_expr = "d", ...)$findings
	f <- report(d)
	expect_false(any(f$rule %in% advice))
	## A plain fact, once per pair, however strong
	strong <- f[f$rule == "strong_correlation"]
	expect_identical(strong$columns, list(c("no", "x"), c("no", "y"), c("x", "y")))
	expect_gt(abs(strong$evidence[[1]]$r), .agent_thresholds$near_duplicate)
	expect_match(strong$statement[1L], "^no and x are strongly correlated \\(r = [0-9.]+\\)[.]$")
	expect_equal(strong$score[1L], 1.3 * 0.7 * abs(strong$evidence[[1]]$r))
	expect_false(any(grepl("almost perfectly correlated|keep one", f$statement)))
	## Two columns and the counter were a group of three
	expect_true(all(is.na(agent_section(d, "cluster", goal = "cluster")$correlated_group)))
	d$z <- d$x + noise[, 3]
	f <- report(d)
	expect_identical(f$columns[f$rule == "correlated_groups"], list(c("x", "y", "z")))
	expect_identical(agent_section(d, "cluster", goal = "cluster")$correlated_group, c(NA, NA, NA, 1L, 1L, 1L))
	expect_identical(f$columns[f$rule == "near_duplicate"], list(c("x", "z")))
	expect_true(all(lengths(lapply(f$columns[f$rule == "strong_correlation"], intersect, c("no", "y"))) > 0L))
	## Nor an identifier, but for the other goals nothing is left out
	d$no <- seq_len(n)
	d$x <- d$no + noise[, 1]
	f <- report(d)
	expect_identical(f$columns[f$rule == "ids_to_drop"], list("no"))
	expect_false("no" %in% unlist(f$columns[f$rule %in% advice]))
	expect_true(list(c("no", "x")) %in% f$columns[f$rule == "strong_correlation"])
	f <- report(d, "explore")
	expect_true(list(c("no", "x")) %in% f$columns[f$rule == "near_duplicate"])
	expect_false(list(c("no", "x")) %in% f$columns[f$rule == "strong_correlation"])
	## With a response its own finding has the pair, and says no more about it
	f <- report(d[c("no", "x", "a")], response = "x")
	pair <- f[vapply(f$columns, setequal, TRUE, c("no", "x"))]
	expect_identical(pair$rule, "response_strongest")
	expect_no_match(pair$statement, "almost perfectly correlated")
	expect_match(report(d[c("no", "x", "a")], "explore", response = "x")[rule == "response_strongest"]$statement[1L], "almost perfectly correlated")
	## The report doesn't say that the correlations hold nothing notable
	r <- agent_report(infert, goal = "cluster", max_findings = 100L)
	expect_true(list(c("stratum", "pooled.stratum")) %in% r$findings$columns[r$findings$rule == "strong_correlation"])
	expect_false("correlation" %in% r$checked)
	## A call that cannot name columns would cluster by it, but not by text
	call <- function(no) {
		d <- as.data.table(replace(counted_rows(), "no", no))
		.rule_cluster_tendency(.agent_context(d, .col_meta(d), NULL, "cluster", TRUE, "d", select = FALSE))$call
	}
	expect_identical(call(counted_rows()$no), NA_character_)
	expect_identical(call(seq_len(n)), NA_character_)
	expect_match(call(paste0("bird", seq_len(n))), "Filter(is.numeric", fixed = TRUE)
})

test_that("only long runs of steps of one count up row by row (#323)", {
	withr::local_options(warn = 2)
	th <- .agent_thresholds
	expect_true(.counts_rows(1:th$counter_run))
	expect_true(.counts_rows(rep(as.numeric(1:th$counter_run), 40)))
	expect_false(.counts_rows(rep(seq_len(th$counter_run - 1L), 40)))
	## Parts of a date or a time, in data of any length and wherever it starts: a run has at most 31 rows
	day <- as.POSIXlt(as.Date("2023-01-01") + 0:1500)
	for (from in c(1L, 15L, 182L, 335L)) for (n in c(1:70, 153L, 365L, 1000L)) {
		rows <- seq(from, length.out = n)
		expect_false(any(.counts_rows(day$mday[rows]), .counts_rows(day$wday[rows]), .counts_rows((rows - 1L) %% 24L),
		                 .counts_rows((rows - 1L) %% 12L + 1L)), info = paste(n, "rows from", from))
	}
	expect_false(.counts_rows(airquality$Day))
	expect_false("ids_to_drop" %in% agent_report(airquality, goal = "cluster", max_findings = 100L)$findings$rule)
	## The same number for several rows
	expect_false(.counts_rows(rep(1:200, each = 2)))
	expect_false(.counts_rows(400:1))
	expect_false(.counts_rows(seq(1, 800, by = 2)))
	expect_false(.counts_rows(1:400 + 0.5))
	expect_false(.counts_rows(rep(5, 400)))
	expect_false(.counts_rows(rep(c(-.Machine$integer.max, .Machine$integer.max), th$counter_run)))
	## Missing values break a run, and 95% of the steps must be of one
	x <- 1:1001
	expect_true(.counts_rows(replace(x, seq(20, 1000, by = 40), NA)))
	expect_false(.counts_rows(replace(x, seq(10, 1000, by = 20), NA)))
	expect_true(.counts_rows(c(1:952, rep(0, 49))))
	expect_false(.counts_rows(c(1:949, rep(0, 52))))
	expect_false(.counts_rows(c(1:400, Inf, 1:20 / 2)))
	expect_false(.counts_rows(rep(NA_real_, 50)))
	expect_false(.counts_rows(numeric()))
})

## Forecast

test_that("forecast finds the time column, its gaps and a trend", {
	set.seed(8)
	day <- as.Date("2020-01-01") + c(0:49, 60:99)
	d <- data.frame(day = day, sales = seq_along(day) + rnorm(length(day), sd = 3))
	r <- agent_report(d, goal = "forecast", response = "sales", max_findings = 100L, data_expr = "d")
	expect_identical(r$header$goal, "forecast")
	tc <- r$findings[r$findings$rule == "time_column"]
	expect_identical(tc$columns, list("day"))
	expect_equal(tc$score, 0.8 * 1.5)
	expect_identical(tc$statement, "day is the time column: it runs from 2020-01-01 to 2020-04-09 (99 days), with a usual step of 1 day.")
	ir <- r$findings[r$findings$rule == "irregular_time"]
	expect_identical(ir$columns, list("day"))
	expect_identical(ir$evidence[[1]]$gaps, 1L)
	expect_equal(ir$score, 0.7 * 1.5)
	tr <- r$findings[r$findings$rule == "trend"]
	expect_identical(tr$columns, list(c("sales", "day")))
	expect_equal(tr$evidence[[1]]$rho, stats::cor(d$sales, as.numeric(d$day), method = "spearman"))
	expect_match(tr$statement, "^sales trends upward over day")
	expect_equal(tr$score, 0.6 * 1.5)
	expect_identical(nrow(agent_section(r, "forecast")), 1L)
	expect_calls_run(d, goal = "forecast", response = "sales")
	## values = FALSE: no dates
	r <- agent_report(d, goal = "forecast", response = "sales", values = FALSE)
	expect_false(any(grepl("2020", format(r))))
	## Without a numeric response, no trend or seasonality
	r <- agent_report(d, goal = "forecast")
	expect_false(any(c("trend", "seasonality") %in% r$findings$rule))
	expect_true("time_column" %in% r$findings$rule)
})

test_that("forecast without a date column is skipped with the reason", {
	r <- agent_report(iris, goal = "forecast")
	expect_identical(r$skipped$reason[r$skipped$section == "forecast"], "No date or date-time column to forecast with.")
	expect_false("forecast" %in% r$checked)
	expect_false("forecast" %in% r$findings$section)
	expect_identical(agent_section(r, "forecast"), data.frame())
	r <- agent_report(data.frame(when = as.Date("2020-01-01") + 0:9, x = 1:10), response = "when", goal = "forecast")
	expect_true("forecast" %in% r$skipped$section)
})

test_that("seasonality fires by month over 2 years, and monthly steps are regular", {
	month <- seq(as.Date("2018-01-01"), by = "month", length.out = 36)
	d <- data.frame(month = month, sales = 10 + 5 * sin(2 * pi * (seq_along(month) - 1) / 12))
	r <- agent_report(d, goal = "forecast", response = "sales", max_findings = 100L, data_expr = "d")
	s <- r$findings[r$findings$rule == "seasonality"]
	expect_identical(nrow(s), 1L)
	expect_identical(s$evidence[[1]]$period, "month")
	expect_equal(s$evidence[[1]]$share, 1)
	expect_equal(s$score, 0.5 * 1.5)
	expect_false("irregular_time" %in% r$findings$rule)
	## Fewer than 24 months: no seasonality by month
	expect_identical(nrow(rule_findings(d[1:20, ], "seasonality", goal = "forecast", response = "sales")), 0L)
})

test_that("a trend does not hide a season, and is none (#356)", {
	month <- function(n) seq(as.Date("1949-01-01"), by = "month", length.out = n)
	d <- data.frame(month = month(144), y = as.numeric(AirPassengers))
	s <- rule_findings(d, "seasonality", goal = "forecast", response = "y")
	## The share that the months explain of what is left around lm(y ~ time), corrected for their number
	left <- function(...) deviance(lm(..., data = transform(d, t = as.numeric(month), m = factor(rep_len(1:12, 144)))))
	share <- 1 - (left(y ~ t + m) / 131) / (left(y ~ t) / 142)
	expect_equal(s$evidence[[1]]$share, share, tolerance = 0.01)
	expect_match(s$statement, "% of its variance around a straight-line trend lies between months.", fixed = TRUE)
	## The hours of a straight line are no daily cycle
	when <- as.POSIXct("2021-03-01", tz = "UTC") + 3600 * (0:999)
	expect_identical(nrow(rule_findings(data.frame(when = when, y = (0:999) / 7), "seasonality", goal = "forecast", response = "y")), 0L)
	## No season in most random walks over 2 years
	found <- vapply(1:60, function(i) {
		set.seed(i)
		s <- .detect_seasons(as.Date("2022-01-01") + 0:729, cumsum(rnorm(730)), NA, 729, 1, series = rep(1L, 730))
		nrow(.clear_seasons(transform(s, p_adjusted = p))) > 0L
	}, TRUE)
	expect_lte(sum(found), 6L)
})

test_that("with several series, the trend and the seasons are those within each (#356)", {
	set.seed(1)
	day <- as.Date("2024-01-01") + 0:399
	stores <- function(levels, starts, value) {
		do.call(rbind, lapply(seq_along(levels), function(i) {
			d <- day[starts[i]:400]
			data.frame(day = d, store = letters[i], y = levels[i] + value(d) + rnorm(length(d)))
		}))
	}
	both <- function(d) {
		r <- agent_report(d, goal = "forecast", response = "y", max_findings = 100L)
		r$findings[r$findings$rule %in% c("trend", "seasonality")]
	}
	## Later stores at higher levels: no store trends
	expect_identical(nrow(both(stores(c(10, 20, 20), c(1, 200, 200), function(d) 0))), 0L)
	## Each falls, but later ones start higher
	d <- stores(c(10, 30, 50, 70), c(1, 60, 120, 180), function(d) -as.numeric(d - day[1]) / 20)
	f <- both(d)
	expect_identical(f$rule, "trend")
	rho <- vapply(split(d, d$store), function(s) cor(as.numeric(s$day), s$y, method = "spearman"), 0)
	expect_equal(f$evidence[[1]]$rho, weighted.mean(rho, table(d$store) - 1))
	expect_identical(f$statement, paste0("y trends downward over day, on average within the 4 series of store (Spearman rho ", signif(f$evidence[[1]]$rho, 3), ")."))
	## Levels far apart do not hide a weekday effect
	f <- both(stores(c(20, 200), c(1, 1), function(d) 6 * (as.POSIXlt(d)$wday %in% c(0, 6))))
	expect_identical(f$rule, "seasonality")
	expect_match(f$statement, "variance around the straight-line trends of the 2 series of store, taken together, lies between weekdays.", fixed = TRUE)
	expect_gt(f$evidence[[1]]$share, 0.8)
})

test_that("seasonality fires by weekday over 4 weeks or more", {
	day <- as.Date("2021-01-04") + 0:55
	d <- data.frame(day = day, visits = ifelse(as.POSIXlt(day)$wday %in% c(0, 6), 20, 10))
	s <- rule_findings(d, "seasonality", goal = "forecast", response = "visits")
	expect_identical(nrow(s), 1L)
	expect_identical(s$evidence[[1]]$period, "weekday")
	expect_match(s$statement, "day of the week")
	expect_identical(nrow(rule_findings(d[1:20, ], "seasonality", goal = "forecast", response = "visits")), 0L)
})

test_that("seasonality fires by hour of the day for sub-daily data over 14 days or more", {
	set.seed(3)
	when <- as.POSIXct("2021-03-01", tz = "UTC") + 3600 * (0:(24 * 21 - 1))
	hour <- as.POSIXlt(when)$hour
	day_level <- rep(rnorm(21, sd = 5), each = 24)
	d <- data.frame(when = when, temp = 10 + day_level + 4 * sin(2 * pi * hour / 24) + rnorm(length(when)))
	s <- rule_findings(d, "seasonality", goal = "forecast", response = "temp")
	expect_identical(nrow(s), 1L)
	expect_identical(s$evidence[[1]]$period, "hour")
	expect_gt(s$evidence[[1]]$share, 0.8)
	expect_equal(s$evidence[[1]]$days, 20 + 23 / 24)
	expect_match(s$statement, "^temp follows the hour of the day: the hour explains [0-9.]+% of its variance within a day\\.$")
	expect_equal(s$score, 0.5 * 1.5)
	expect_identical(s$call, paste0('DataExplorer::plot_boxplot(local({x <- as.data.frame(d)[c("temp", "when")]; ',
	                                'x[["hour of day"]] <- factor(as.POSIXlt(x[["when"]])$hour); x[c("temp", "hour of day")]}), ',
	                                'by = "hour of day")'))
	expect_calls_run(d, goal = "forecast", response = "temp")
	expect_false(is.na(agent_section(agent_report(d, goal = "forecast", response = "temp"), "forecast")$hour_share))
	## values = FALSE quotes no time
	expect_false(any(grepl("2021", format(agent_report(d, goal = "forecast", response = "temp", values = FALSE)))))
	## No daily cycle: the day levels alone are not a cycle
	d$temp <- 10 + day_level + rnorm(length(when))
	expect_identical(nrow(rule_findings(d, "seasonality", goal = "forecast", response = "temp")), 0L)
	## Too short: 10 days
	d$temp <- 10 + day_level + 4 * sin(2 * pi * hour / 24) + rnorm(length(when))
	expect_identical(nrow(rule_findings(d[seq_len(24 * 10), ], "seasonality", goal = "forecast", response = "temp")), 0L)
	## Daily dates have no hour
	f <- rule_findings(data.frame(day = as.Date("2020-01-01") + 0:99, y = rnorm(100)), "seasonality", goal = "forecast",
	                   response = "y")
	expect_false(any(vapply(f$evidence, function(e) identical(e$period, "hour"), TRUE)))
})

test_that("series_key finds the column that tells repeated times apart", {
	when <- as.POSIXct("2021-03-01", tz = "UTC") + 3600 * (0:(24 * 10 - 1))
	## One series: no repeats, no finding
	d <- data.frame(when = when, temp = seq_along(when), site = "a")
	expect_identical(nrow(rule_findings(d, "series_key", goal = "forecast", response = "temp")), 0L)
	## Three series stacked, with a two-level column that does not tell them apart
	d <- data.frame(when = rep(when, 3), station = rep(c("EWR", "JFK", "LGA"), each = length(when)),
	                flag = rep(c("x", "y"), length.out = 3 * length(when)), temp = seq_len(3 * length(when)))
	f <- rule_findings(d, "series_key", goal = "forecast", response = "temp")
	expect_identical(f$columns, list(c("when", "station")))
	expect_identical(f$statement, paste0("when repeats: 720 rows over 240 distinct times. station (3 levels) tells them ",
	                                     "apart: this looks like 3 series in one table; forecast each separately."))
	expect_identical(f$evidence, list(list(rows = 720L, distinct_times = 240L, series = 3L, unique_share = 1)))
	expect_equal(f$score, 0.75 * 1.5)
	expect_identical(f$call, 'DataExplorer::plot_bar(as.data.frame(d)["station"])')
	expect_calls_run(d, goal = "forecast", response = "temp")
	expect_false(any(grepl("EWR", format(agent_report(d, goal = "forecast", response = "temp", values = FALSE)))))
	expect_identical(agent_section(agent_report(d, goal = "forecast"), "forecast")$series_key, "station")
	## Repeats with no key: the only other column has a level per row
	d <- data.frame(when = rep(when, 2), id = paste0("id", seq_len(2 * length(when))), temp = seq_len(2 * length(when)))
	f <- rule_findings(d, "series_key", goal = "forecast", response = "temp")
	expect_identical(f$columns, list("when"))
	expect_identical(f$statement, paste0("when repeats: 480 rows over 240 distinct times, and no text, factor or ",
	                                     "whole-number column has 2 to 50 levels to tell them apart; check whether these are ",
	                                     "separate series or repeated measurements before forecasting."))
	expect_true(is.na(f$call))
	## Repeats with candidates that do not tell them apart: says how many were tried
	d$flag <- rep(c("x", "y"), length.out = nrow(d))
	d$flag[d$when == when[1L]] <- "x"
	f <- rule_findings(d, "series_key", goal = "forecast", response = "temp")
	expect_identical(f$statement, paste0("when repeats: 480 rows over 240 distinct times, and the only column tried ",
	                                     "(a text, factor or whole-number column with 2 to 50 levels) does not tell them ",
	                                     "apart; check whether these are separate series or repeated ",
	                                     "measurements before forecasting."))
})

test_that("series_key counts series without missing keys, and tries whole-number keys", {
	when <- as.POSIXct("2021-03-01", tz = "UTC") + 3600 * (0:(24 * 10 - 1))
	n <- length(when)
	## A numeric station ID
	d <- data.frame(when = rep(when, 3), sid = rep(1:3, each = n), temp = seq_len(3 * n) / 7)
	f <- rule_findings(d, "series_key", goal = "forecast", response = "temp")
	expect_identical(f$columns, list(c("when", "sid")))
	expect_match(f$statement, "sid (3 levels) tells them apart: this looks like 3 series in one table", fixed = TRUE)
	expect_identical(f$call, 'DataExplorer::plot_histogram(as.data.frame(d)["sid"])')
	expect_calls_run(d, goal = "forecast", response = "temp")
	## Fractional numbers are not keys
	d$sid <- d$sid + 0.5
	expect_identical(rule_findings(d, "series_key", goal = "forecast", response = "temp")$columns, list("when"))
	## Missing keys: 30 random rows of a 3-station table are not a fourth series
	set.seed(4)
	d <- data.frame(when = rep(when, 3), station = rep(c("EWR", "JFK", "LGA"), each = n), temp = seq_len(3 * n))
	d$station[sample(nrow(d), 30)] <- NA
	f <- rule_findings(d, "series_key", goal = "forecast", response = "temp")
	expect_identical(f$evidence[[1L]]$series, 3L)
	expect_identical(f$evidence[[1L]]$rows_without_key, 30L)
	expect_match(f$statement, "station (3 levels) tells them apart: this looks like 3 series in one table; forecast each separately. 30 rows have no station.", fixed = TRUE)
	## A whole series without a station: two levels, two series
	d$station <- rep(c("EWR", "JFK", NA), each = n)
	f <- rule_findings(d, "series_key", goal = "forecast", response = "temp")
	expect_identical(f$evidence[[1L]]$series, 2L)
	expect_match(f$statement, "station (2 levels)", fixed = TRUE)
})

test_that("date-times in daylight-saving time zones are evenly spaced; a real gap is not", {
	when <- seq(as.POSIXct("2020-01-01", tz = "America/New_York"), by = "DSTday", length.out = 400)
	d <- data.frame(when = when, x = seq_along(when))
	r <- agent_report(d, goal = "forecast", max_findings = 100L, data_expr = "d")
	expect_false("irregular_time" %in% r$findings$rule)
	expect_true(agent_section(r, "forecast")$regular)
	when <- seq(as.POSIXct("2018-01-01", tz = "Europe/London"), by = "month", length.out = 36)
	r <- agent_report(data.frame(when = when, x = seq_along(when)), goal = "forecast")
	expect_false("irregular_time" %in% r$findings$rule)
	## Hourly in UTC with 10 hours missing
	when <- as.POSIXct("2021-01-01", tz = "UTC") + 3600 * c(0:299, 310:400)
	f <- rule_findings(data.frame(when = when, x = seq_along(when)), "irregular_time", goal = "forecast")
	expect_identical(nrow(f), 1L)
	expect_identical(f$evidence[[1]]$gaps, 1L)
})

## Snapshots

test_that("the goal snapshots are stable", {
	expect_snapshot(print(agent_report(iris, goal = "cluster")))
	expect_snapshot(print(agent_report(airquality, response = "Ozone")))
})

test_that("a target suggested without a hint in its name is given as a guess, after the findings about the data (#331)", {
	r <- agent_report(airquality)
	f <- r$findings[r$findings$rule == "likely_targets", ]
	expect_identical(
		f$statement,
		"Day could be an outcome, judging only by its position and type (last column; numeric with many values)."
	)
	expect_identical(tail(r$findings$rule, 1L), "likely_targets")
	expect_match(paste(format(r), collapse = "\n"), "Evidence: score=0.4", fixed = TRUE)
	expect_equal(agent_section(r, "targets")$score[1L], 0.4)
	f <- rule_findings(iris, "likely_targets")
	expect_identical(f$statement, "Species could be an outcome, judging only by its position and type (last column; discrete with 3 levels).")
	## A name that looks like an outcome is still said to, and first
	d <- data.frame(price = rexp(100), area = rexp(100), rooms = rep(1:4, 25), note = rnorm(100))
	f <- rule_findings(d, "likely_targets")
	expect_identical(sub(" \\(.*", "", f$statement), c("price looks like an outcome", "note could be an outcome, judging only by its position and type"))
})

test_that("a rare class does not hide what separates it (#354)", {
	set.seed(1)
	n <- 20000
	fraud <- stats::rbinom(n, 1, 0.01)
	d <- data.frame(risk = stats::rnorm(n) + 2.1 * fraud, z = stats::rnorm(n), leak = stats::runif(n) + 1.01 * fraud, fraud = fraud)
	f <- agent_report(d, response = "fraud", max_findings = 100L)$findings
	expect_match(f$statement[f$rule == "leakage"], "^leak almost determines fraud \\(AUC 1\\)")
	expect_match(f$statement[f$rule == "top_predictors"], "^risk helps predict fraud \\(AUC 0\\.9[0-9]+\\)\\.$")
	expect_false("no_predictors" %in% f$rule)
	expect_identical(agent_section(d, "predict", response = "fraud")$measure[1L], "rank_biserial")
	## An AUC of 0.97 is no leak
	two <- iris[51:150, ]
	two$Species <- factor(two$Species)
	expect_identical(nrow(rule_findings(two, "leakage", response = "Species")), 0L)
	## The other goals keep the measure of the section's numbers
	expect_no_match(rule_findings(d, "response_strongest", response = "fraud", goal = "explore")$statement, "AUC")
})

test_that("a response of numeric codes is read as the classes the baseline takes it for (#354)", {
	set.seed(1)
	n <- 1000
	segment <- sample(4, n, TRUE, c(5, 5, 5, 0.5))
	d <- data.frame(x = stats::rnorm(n) + 4 * (segment == 2), z = stats::rnorm(n), segment = segment)
	f <- agent_report(d, response = "segment", max_findings = 100L)$findings
	expect_match(f$statement[f$rule == "top_predictors"], "^x helps predict segment \\(correlation ratio 0\\.[89][0-9]*, reading the values of segment as classes\\)\\.$")
	expect_match(f$statement[f$rule == "target_balance"], "^segment is imbalanced: its smallest class, '4', holds [0-9.]+% of rows\\.$")
	## By an even share, eight even classes are balanced
	d <- data.frame(x = stats::rnorm(1200), month = rep(month.abb, 100))
	expect_identical(nrow(rule_findings(d, "target_balance", response = "month", goal = "predict")), 0L)
	d$month[d$month == "Jan"][1:70] <- "Feb"
	expect_identical(nrow(rule_findings(d, "target_balance", response = "month", goal = "predict")), 1L)
})

test_that("no_predictors names the columns that were not compared (#354)", {
	set.seed(1)
	n <- 1000
	d <- data.frame(shop = paste0("s", sample(80, n, TRUE)), z = stats::rnorm(n), open = as.Date("2020-01-01") + sample(400, n, TRUE),
	                y = stats::rnorm(n))
	expect_identical(rule_findings(d, "no_predictors", response = "y")$statement, paste0(
		"The 1 column compared with y does not show a straight-line relationship beyond chance; a curved relationship is not ruled out. ",
		"Not compared: shop (over 50 levels), open (a date)."
	))
	d <- data.frame(a = rep(c("u", "v"), n / 2), b = rep(c("u", "v", "w", "x"), each = n / 4), y = sample(c("s", "t"), n, TRUE))
	expect_identical(rule_findings(d, "no_predictors", response = "y")$statement,
	                 "None of the 2 columns compared with y shows a difference in the mix of classes beyond chance; each was tested on its own.")
})

test_that("a column filled only after the outcome is said to be so (#354)", {
	set.seed(1)
	left <- stats::rbinom(1000, 1, 0.3)
	d <- data.frame(fee = ifelse(left == 1, stats::runif(1000), NA), z = stats::rnorm(1000), left = c("no", "yes")[left + 1])
	expect_match(rule_findings(d, "missing_by_target", response = "left")$statement,
	             "; fee may only be filled after the outcome, so check it before using it as a predictor.", fixed = TRUE)
	d$fee[sample(1000, 400)] <- 1
	expect_no_match(rule_findings(d, "missing_by_target", response = "left")$statement, "outcome")
})

test_that("y beside x and z is no outcome (#354)", {
	expect_true(.outcome_name("y", c("x1", "x2", "y")))
	expect_false(.outcome_name("y", c("carat", "x", "y", "z")))
	expect_true(.outcome_name("price", c("price", "x", "y", "z")))
})

test_that("k-means groups without a gap between them are not called clusters (#354)", {
	set.seed(1)
	said <- function(d) rule_findings(d, "cluster_tendency", goal = "cluster")
	x <- stats::runif(400, -1, 1)
	f <- said(data.frame(a = x, b = x^2 + stats::rnorm(400) / 20))
	expect_match(f$statement, paste0(
		", but there is no clear gap between the groups: a curved relationship or a spread that grows looks like this too, ",
		"so plot it before calling them clusters."
	), fixed = TRUE)
	expect_equal(f$score, 0.4 * 1.5)
	expect_false(f$evidence[[1L]]$gap)
	f <- said(faithful)
	expect_match(f$statement, ": strong cluster structure.", fixed = TRUE)
	expect_true(f$evidence[[1L]]$gap)
	expect_null(f$evidence[[1L]]$rows_share)
})

test_that("the clustering says of how many rows it is (#354)", {
	d <- iris[1:4]
	d$Petal.Width[1:75] <- NA
	f <- rule_findings(d, "cluster_tendency", goal = "cluster")
	expect_match(f$statement, "with mean silhouette [0-9.]+ in the 50% of rows with a value in all the columns clustered[:,]")
	expect_identical(f$evidence[[1L]]$rows_share, 0.5)
})

test_that("a predictor of a skewed amount is not called chance beside its AUC (#354)", {
	skip_if_not_installed("ggplot2")
	f <- agent_report(as.data.frame(ggplot2::midwest), response = "inmetro", goal = "predict", max_findings = 100L)$findings
	expect_false("popother" %in% unlist(f$columns[f$rule == "uncertain_predictors"]))
	set.seed(2)
	y <- stats::rbinom(900, 1, 0.2)
	d <- data.frame(amount = stats::rlnorm(900, 4 + 0.8 * y, 1.8), z = stats::rnorm(900), y = y)
	expect_match(rule_findings(d, "top_predictors", response = "y")$statement, "^amount helps predict y \\(AUC 0\\.[67][0-9]*\\)\\.$")
	expect_identical(nrow(rule_findings(d, "no_predictors", response = "y")), 0L)
})
