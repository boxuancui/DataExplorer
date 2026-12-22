## Random noise must not come out as findings: rules claiming a relationship need an effect and a test beyond chance

## Rules that claim a relationship. uncertain_predictors says it could be chance, so it is not one of them.
relationship_rules <- c(
	"response_strongest", "top_predictors", "leakage", "missing_by_target", "strong_correlation", "near_duplicate",
	"correlated_groups", "response_time_trend", "trend", "seasonality", "baseline_importance", "baseline_dominant",
	"forecast_drivers", "reversal", "level_shift"
)

noise_numbers <- function(n, p) as.data.frame(matrix(stats::rnorm(n * p), n))
noise_zeros <- function(n, p) as.data.frame(matrix(ifelse(stats::runif(n * p) < 0.05, stats::rexp(n * p), 0), n))
noise_lognormal <- function(n, p) as.data.frame(matrix(stats::rlnorm(n * p, 0, 2), n))
## Levels from common to rare
noise_uneven <- function(n, p, levels) {
	draw <- function() paste0("L", sample.int(levels, n, TRUE, seq_len(levels)^-1.5))
	as.data.frame(replicate(p, draw()), stringsAsFactors = FALSE)
}
noise_levels <- function(n, p, levels) {
	as.data.frame(replicate(p, sample(paste0("L", seq_len(levels)), n, TRUE)), stringsAsFactors = FALSE)
}
## Columns of every shape that differ between groups, or do not (shift = 0), and never go together within them
noise_shapes <- function(n, group, shift) {
	at <- shift * (group - 1)
	data.frame(
		number = at + rnorm(n), skewed = rlnorm(n, at / 2, 1.5), extreme = at + stats::rt(n, 2),
		zeros = ifelse(runif(n) < 0.05 + 0.1 * abs(at), rexp(n), 0), count = rpois(n, 0.3 + abs(at)),
		scale = pmin(5, pmax(1, round(3 + at / 2 + rnorm(n)))), mostly = ifelse(runif(n) < 0.95, abs(at), rlnorm(n, 0, 2))
	)
}
with_y <- function(d, y) {
	d$y <- y
	d
}
with_missing <- function(d, share) {
	for (j in seq_along(d)) d[sample(nrow(d), round(share * nrow(d))), j] <- NA
	d
}

## The rules of a report on each of `reps` data sets
rules_of <- function(make, ..., reps = 20L) {
	lapply(seq_len(reps), function(i) {
		set.seed(100 + i)
		agent_report(make(), ..., max_findings = 500L)$findings$rule
	})
}
## A context to run one rule in
rule_context <- function(d, response, goal = "predict") {
	dt <- data.table::as.data.table(d)
	.agent_context(dt, .col_meta(dt), response, goal, TRUE, "d")
}
count_any <- function(rules, which) sum(vapply(rules, function(r) any(which %in% r), TRUE))

test_that("pure noise gives no predictors, and the report says so", {
	skip_on_cran()
	settings <- list(
		numeric = function() with_y(noise_numbers(100, 20), rnorm(100)),
		levels_20 = function() with_y(noise_levels(500, 10, 20), rnorm(500)),
		levels_40 = function() with_y(noise_levels(1000, 10, 40), rnorm(1000)),
		classes = function() with_y(noise_levels(200, 10, 8), sample(c("a", "b", "c"), 200, TRUE)),
		skewed = function() {
			with_y(as.data.frame(matrix(rlnorm(200 * 20), 200)), sample(letters[1:5], 200, TRUE, c(0.6, 0.3, 0.06, 0.03, 0.01)))
		},
		binary = function() with_y(noise_numbers(100, 20), sample(c("a", "b"), 100, TRUE)),
		uneven_rare_2 = function() with_y(noise_uneven(300, 10, 30), sample(c("a", "b"), 300, TRUE, c(0.02, 0.98))),
		uneven_rarer_2 = function() with_y(noise_uneven(1000, 20, 40), sample(c("a", "b"), 1000, TRUE, c(0.01, 0.99))),
		uneven_rare_5 = function() {
			with_y(noise_uneven(200, 10, 30), sample(letters[1:5], 200, TRUE, c(0.6, 0.3, 0.06, 0.03, 0.01)))
		},
		zeros = function() with_y(noise_zeros(100, 20), ifelse(runif(100) < 0.05, rexp(100), 0)),
		zeros_missing = function() with_y(with_missing(noise_numbers(100, 20), 0.03), ifelse(runif(100) < 0.05, rexp(100), 0)),
		groups_and_shapes = function() {
			d <- cbind(noise_shapes(150, 1, 0), uneven = noise_uneven(150, 5, 8), even = noise_levels(150, 5, 3))
			with_y(d, rlnorm(150))
		}
	)
	for (name in names(settings)) {
		rules <- rules_of(settings[[name]], response = "y", goal = "predict")
		claims <- vapply(rules, function(r) any(relationship_rules %in% r), TRUE)
		## Measured over 600 other seeds, 0.2% to 5% of reports (5% for the 3 classes)
		expect_lte(sum(claims), 3L, label = paste(name, "reports with a relationship finding"))
		expect_true(all(vapply(rules[!claims], function(r) "no_predictors" %in% r, TRUE)), label = name)
	}
})

test_that("pure noise gives no findings about missing values, correlations, trends, seasons or clusters", {
	skip_on_cran()
	predict <- list(response = "y", goal = "predict")
	forecast <- list(response = "y", goal = "forecast")
	settings <- list(
		missing = list(function() with_y(with_missing(noise_numbers(200, 10), 0.1), rnorm(200)), predict),
		few_missing = list(function() with_y(with_missing(noise_numbers(200, 10), 0.02), ifelse(runif(200) < 0.6, 0, rexp(200))), predict),
		missing_rare_class = list(function() {
			with_y(with_missing(noise_numbers(200, 10), 0.02), sample(letters[1:5], 200, TRUE, c(0.6, 0.3, 0.06, 0.03, 0.01)))
		}, predict),
		few_rows = list(function() noise_numbers(12, 20), list(goal = "cluster")),
		lognormal = list(function() noise_lognormal(50, 20), list(goal = "explore")),
		lognormal_cluster = list(function() noise_lognormal(100, 20), list(goal = "cluster")),
		zeros = list(function() noise_zeros(100, 20), list(goal = "explore")),
		zeros_cluster = list(function() noise_zeros(250, 20), list(goal = "cluster")),
		date_response = list(function() with_y(noise_numbers(20, 10), as.Date("2024-01-01") + sample(400, 20)),
		                     list(response = "y", goal = "explore")),
		monthly = list(function() data.frame(when = seq(as.Date("2015-01-01"), by = "month", length.out = 60), y = rnorm(60)), forecast),
		daily = list(function() data.frame(when = as.Date("2024-01-01") + 0:59, y = rnorm(60)), forecast),
		hourly = list(function() data.frame(when = as.POSIXct("2024-01-01", tz = "UTC") + 3600 * (0:335), y = rnorm(336)), forecast)
	)
	for (name in names(settings)) {
		rules <- do.call(rules_of, c(list(settings[[name]][[1L]]), settings[[name]][[2L]]))
		expect_lte(count_any(rules, relationship_rules), 3L, label = paste(name, "reports with a relationship finding"))
	}
	clusters <- list(
		numbers = function() noise_numbers(200, 2),
		lognormal = function() noise_lognormal(100, 5),
		lognormal_wide = function() noise_lognormal(100, 20),
		heavy_tails = function() as.data.frame(matrix(stats::rt(2500, 2), 500)),
		zeros = function() noise_zeros(100, 5),
		counts = function() as.data.frame(matrix(stats::rpois(500, 0.3), 100)),
		grid = function() as.data.frame(matrix(sample(5, 1000, TRUE), 500)),
		weekday_flags = function() {
			data.frame(weekday = sample(7, 300, TRUE), flag = stats::rbinom(300, 1, 0.3), count = stats::rpois(300, 0.5))
		},
		weekday_month = function() data.frame(weekday = sample(7, 300, TRUE), month = sample(12, 300, TRUE)),
		zeros_missing = function() with_missing(noise_zeros(100, 5), 0.03)
	)
	for (name in names(clusters)) {
		structure <- vapply(seq_len(20L), function(i) {
			set.seed(100 + i)
			f <- agent_report(clusters[[name]](), goal = "cluster", max_findings = 100L)$findings
			any(grepl("(weak|strong) cluster structure", f$statement[f$rule == "cluster_tendency"]))
		}, TRUE)
		expect_lte(sum(structure), 3L, label = paste(name, "reports with cluster structure"))
	}
})

cluster_finding <- function(d) {
	f <- agent_report(d, goal = "cluster", max_findings = 100L, data_expr = "d")$findings
	f[f$rule == "cluster_tendency"]
}

test_that("groups that may only separate zeros or extreme values are not called clusters", {
	only <- function(what) paste0(", but it may only separate ", what, " in V1, V2: plot it before calling the groups clusters.")
	set.seed(18)
	f <- cluster_finding(noise_zeros(200, 2))
	expect_match(f$statement, only("zeros from non-zeros"), fixed = TRUE)
	expect_match(f$statement, "The best k-means split on log1p of V1, V2 is k = ", fixed = TRUE)
	expect_no_match(f$statement, "cluster structure")
	expect_identical(f$evidence[[1L]]$log1p, c("V1", "V2"))
	expect_identical(f$evidence[[1L]]$shape_only, c("V1", "V2"))
	expect_equal(f$score, 0.4 * 1.5)
	f <- cluster_finding(as.data.frame(matrix(sample(5, 1000, TRUE), 500)))
	expect_match(f$statement, only("repeated values from the rest"), fixed = TRUE)
	f <- cluster_finding(noise_lognormal(500, 2))
	expect_match(f$statement, only("extreme values from the rest"), fixed = TRUE)
	## A real group of few rows is one too
	small <- rep(c(0, 5), c(255, 45))
	f <- cluster_finding(data.frame(V1 = small + rnorm(300), V2 = small + rnorm(300)))
	expect_match(f$statement, "k = 2 with mean silhouette [0-9.]+, but it may only separate extreme values from the rest in V1, V2: ")
})

test_that("clusters beside columns that form groups by themselves are found and described without them", {
	purity <- function(a, b) sum(apply(table(a, b), 1L, max)) / length(a)
	## 3 groups in a and b, and columns with the share of non-zeros given
	planted <- function(columns, share) {
		group <- sample(3, 300, TRUE)
		d <- data.frame(a = c(0, 6, 0)[group] + rnorm(300), b = c(0, 0, 6)[group] + rnorm(300))
		for (j in seq_len(columns)) d[[paste0("z", j)]] <- ifelse(runif(300) < share, rexp(300), 0)
		list(data = d, group = group)
	}
	set.seed(22)
	## With half the values non-zero the columns together have no structure to see
	for (case in list(c(3, 0.3), c(4, 0.5), c(6, 0.6))) {
		p <- planted(case[1L], case[2L])
		d <- p$data
		d$z1[1:20] <- NA
		f <- cluster_finding(d)
		z <- paste0("z", seq_len(case[1L]))
		listed <- paste0(paste(utils::head(z, 3L), collapse = ", "), if (case[1L] > 3) paste0(" and ", case[1L] - 3, " more"))
		expect_match(f$statement, paste0(
			"^The best k-means split of a, b is k = 3 with mean silhouette [0-9.]+: strong cluster structure\\. ",
			"Left out, as k-means may only separate zeros from non-zeros in ", listed, "\\.$"
		))
		expect_identical(f$columns[[1L]], c("a", "b"))
		e <- f$evidence[[1L]]
		expect_identical(e$k, 3L)
		expect_identical(e$left_out, z)
		expect_null(e$shape_only)
		expect_null(e$log1p)
		expect_equal(f$score, 0.7 * 1.5)
		expect_identical(f$call, "stats::kmeans(scale(na.omit(as.data.frame(d)[c(\"a\", \"b\")])), centers = 3, nstart = 5)")
		## The call clusters all the rows, those with a missing z1 too
		expect_gt(purity(eval(parse(text = f$call))$cluster, p$group), 0.98)
	}
	## The numbers are those of the two columns alone
	alone <- cluster_finding(d[c("a", "b")])$evidence[[1L]]
	expect_identical(e[names(alone)], alone)
	## One column left, and the transformed ones of those left are named
	d$b <- NULL
	expect_match(cluster_finding(d)$statement, "^The best k-means split of a is k = 2 with mean silhouette [0-9.]+: strong")
	d$a <- exp(rep(c(0, 6), 150) + rnorm(300))
	expect_match(cluster_finding(d)$statement, "^The best k-means split of a, on log1p of a, is k = 2 with mean silhouette [0-9.]+: strong")
	expect_match(cluster_finding(d)$call, "transform(as.data.frame(d)[\"a\"], a = log1p(a))", fixed = TRUE)
})

test_that("a column of few distinct values is not clustered alone, and does not hide the groups of the others", {
	set.seed(23)
	weekday <- sample(7, 300, TRUE)
	f <- cluster_finding(data.frame(weekday = weekday, z1 = noise_zeros(300, 1)[[1L]], z2 = noise_zeros(300, 1)[[1L]]))
	expect_match(f$statement, paste0(
		", but it may only separate the few distinct values in weekday, or zeros from non-zeros in z1, z2: ",
		"plot it before calling the groups clusters."
	), fixed = TRUE)
	## Up to 15 values, even when each is rare
	expect_identical(.shape_groups(rep(1:15, 20)), "the few distinct values")
	expect_identical(.shape_groups(rep(1:16, 20)), NA_character_)
	group <- sample(3, 300, TRUE)
	d <- data.frame(a = c(0, 6, 0)[group] + rnorm(300), b = c(0, 0, 6)[group] + rnorm(300), weekday = weekday)
	f <- cluster_finding(d)
	expect_match(f$statement, "^The best k-means split of a, b is k = 3 with mean silhouette [0-9.]+: strong cluster structure\\. ")
	expect_match(f$statement, "Left out, as k-means may only separate the few distinct values in weekday.", fixed = TRUE)
	expect_identical(f$evidence[[1L]]$left_out, "weekday")
	## Few rows are not few distinct values: nothing is left out of small data with groups
	for (rows in c(30, 60)) {
		group <- rep(1:2, length.out = rows)
		d <- data.frame(a = c(0, 6)[group] + rnorm(rows), b = round(c(0, 6)[group] + rnorm(rows), 1))
		f <- cluster_finding(d)
		expect_match(f$statement, "^The best k-means split is k = 2 with mean silhouette [0-9.]+: strong cluster structure\\.$")
	}
})

test_that("clusters are found on the log scale of skewed columns, and the call repeats it", {
	set.seed(19)
	d <- data.frame(exp(rep(c(0, 4), c(60, 60)) + rnorm(120)), rep(c(0, 4), c(60, 60)) + rnorm(120))
	names(d) <- c("a b", "c")
	f <- cluster_finding(d)
	expect_match(f$statement, "^The best k-means split on log1p of a b is k = 2 with mean silhouette [0-9.]+: strong cluster structure\\.$")
	expect_identical(f$call, paste0(
		"stats::kmeans(scale(na.omit(transform(as.data.frame(d)[c(\"a b\", \"c\")], `a b` = log1p(`a b`)))), ",
		"centers = 2, nstart = 5)"
	))
	fit <- eval(parse(text = f$call))
	expect_gte(min(fit$size), 58L)
	expect_equal(unname(fit$centers), unname(rowsum(scale(cbind(log1p(d[[1L]]), d$c)), fit$cluster) / fit$size))
})

test_that("real and planted groups are found", {
	skip_on_cran()
	found <- function(make) {
		sum(vapply(seq_len(20L), function(i) {
			set.seed(200 + i)
			f <- agent_report(make(), goal = "cluster", max_findings = 100L)$findings
			grepl("(weak|strong) cluster structure", f$statement[f$rule == "cluster_tendency"])
		}, TRUE))
	}
	for (groups in 2:3) {
		for (columns in c(2, 6)) {
			planted <- function() {
				centers <- vapply(seq_len(columns), function(j) sample(4 * seq_len(groups)), numeric(groups))
				as.data.frame(centers[sample(groups, 300, TRUE), ] + rnorm(300 * columns))
			}
			expect_gte(found(planted), 19L, label = paste("reports that find", groups, "groups in", columns, "columns"))
		}
	}
})

test_that("planted signal is found among noise", {
	skip_on_cran()
	found <- function(make) {
		sum(vapply(seq_len(20L), function(i) {
			set.seed(200 + i)
			f <- agent_report(make(), response = "y", goal = "predict", max_findings = 500L)$findings
			any(f$rule == "top_predictors" & vapply(f$columns, function(cols) cols[1L] == "signal", TRUE))
		}, TRUE))
	}
	expect_gte(found(function() {
		signal <- as.numeric(scale(rnorm(100)))
		noise <- as.numeric(scale(stats::resid(stats::lm(rnorm(100) ~ signal))))
		cbind(noise_numbers(100, 20), signal = signal, y = 0.5 * signal + sqrt(0.75) * noise)
	}), 18L)
	expect_gte(found(function() {
		signal <- sample(letters[1:5], 300, TRUE)
		level <- as.numeric(scale(1:5)) * sqrt(5 / 4)
		cbind(noise_numbers(300, 20), signal = signal,
		      y = sqrt(0.25) * level[match(signal, letters)] + sqrt(0.75) * rnorm(300), stringsAsFactors = FALSE)
	}), 18L)
})

test_that("a noise column is not named beside a real one in a working baseline", {
	skip_on_cran()
	reports <- function(make) {
		vapply(seq_len(20L), function(i) {
			set.seed(300 + i)
			f <- agent_report(make(), response = "y", goal = "predict", max_findings = 500L)$findings
			named <- vapply(f$columns[f$rule %in% c("baseline_importance", "baseline_dominant")], `[`, "", 1L)
			found <- c(named, vapply(f$columns[f$rule %in% c("top_predictors", "leakage")], `[`, "", 1L))
			c(signal = "signal" %in% named, found = "signal" %in% found, noise = any(named != "signal"))
		}, c(TRUE, TRUE, TRUE))
	}
	numeric <- reports(function() {
		signal <- rnorm(300)
		cbind(noise_numbers(300, 20), signal = signal, y = 0.6 * signal + 0.8 * rnorm(300))
	})
	expect_gte(sum(numeric["found", ]), 19L)
	expect_lte(sum(numeric["noise", ]), 2L)
	classes <- reports(function() {
		signal <- rnorm(400)
		cbind(noise_numbers(400, 20), signal = signal, y = ifelse(runif(400) < stats::plogis(1.5 * signal), "a", "b"))
	})
	expect_gte(sum(classes["found", ]), 19L)
	expect_lte(sum(classes["noise", ]), 2L)
	## The baseline itself names the real column once there are rows enough held out
	many <- reports(function() {
		signal <- rnorm(1000)
		cbind(noise_numbers(1000, 5), signal = signal, y = 0.5 * signal + sqrt(0.75) * rnorm(1000))
	})
	expect_gte(sum(many["signal", ]), 19L)
	expect_lte(sum(many["noise", ]), 2L)
})

test_that("importances have p-values of the rise in each held-out row's loss", {
	set.seed(6)
	d <- data.frame(x = rnorm(200), z = rnorm(200), k = 1)
	d$y <- d$x + rnorm(200)
	d$copy <- d$x
	b <- agent_baseline(d, "y")
	i <- b$importance
	expect_identical(names(i), c("feature", "importance", "p_adjusted"))
	## Again by hand: the split and the shuffles of seed 1
	set.seed(1)
	test <- d[sort(sample.int(200)[1:40]), ]
	error <- function(rows) {
		X <- vapply(b$features, function(f) (rows[[f]] - b$cleaning[[f]]$center) / b$cleaning[[f]]$scale, rows[[1L]])
		(test$y - drop(cbind(1, X) %*% stats::coef(b$model)))^2
	}
	by_hand <- function(shuffles) {
		set.seed(1)
		out <- vapply(b$features, function(f) {
			loss <- rowMeans(vapply(seq_len(shuffles), function(k) {
				shuffled <- test
				shuffled[[f]] <- test[[f]][sample.int(40)]
				error(shuffled)
			}, numeric(40)))
			c(rise = max(0, sqrt(mean(loss)) - sqrt(mean(error(test)))),
			  p = stats::t.test(loss - error(test), alternative = "greater")$p.value)
		}, c(rise = 0, p = 0))
		data.frame(importance = unname(out["rise", ] / sum(out["rise", ])), p_adjusted = unname(stats::p.adjust(out["p", ], "BH")))
	}
	at <- match(b$features, i$feature)
	expect_equal(as.list(i[at, c("importance", "p_adjusted")]), as.list(by_hand(10L)))
	expect_identical(agent_baseline(d, "y")$importance, i)
	## One shuffle when more rows are held out than baseline_shuffle_rows
	local({
		few <- utils::modifyList(.agent_thresholds, list(baseline_shuffle_rows = 39L))
		testthat::local_mocked_bindings(.agent_thresholds = few, .package = "DataExplorer")
		one <- agent_baseline(d, "y")$importance
		expect_equal(as.list(one[at, c("importance", "p_adjusted")]), as.list(by_hand(1L)))
	})
	## Dropped as a duplicate, so not tested
	dropped <- setdiff(c("x", "copy"), b$features)
	expect_identical(i$p_adjusted[i$feature == dropped], NA_real_)
	n <- agent_section(d, "baseline", response = "y", goal = "predict")
	n <- n[n$part == "importance", ]
	expect_identical(n$detail[n$name == dropped], "not tested")
	expect_match(n$detail[n$name == "z"], "^p_adjusted = [0-9.e-]+$")
})

test_that("a baseline's column needs a share and a p-value to be named", {
	b <- agent_baseline(iris, "Petal.Length")
	named <- function(share, p) {
		b$importance <- data.frame(feature = c("Petal.Width", "Species", "Sepal.Length"), importance = share, p_adjusted = p)
		testthat::local_mocked_bindings(.baseline_run = function(...) b, .package = "DataExplorer")
		f <- agent_report(iris, response = "Petal.Length", goal = "predict", max_findings = 100L)$findings
		lapply(c(importance = "baseline_importance", dominant = "baseline_dominant"),
		       function(rule) vapply(f$columns[f$rule == rule], `[`, "", 1L))
	}
	expect_identical(named(c(0.85, 0.11, 0.04), c(0, 0.2, 0)), list(importance = character(), dominant = "Petal.Width"))
	expect_identical(named(c(0.85, 0.11, 0.04), c(0.06, 0.01, NA)), list(importance = "Species", dominant = character()))
})

test_that("shuffling several times works for every kind of response and column", {
	set.seed(7)
	d <- data.frame(x = rnorm(200), g = sample(letters[1:4], 200, TRUE), when = as.Date("2024-01-01") + sample(700, 200))
	d$x[1:30] <- NA
	x <- ifelse(is.na(d$x), 2, d$x)
	for (y in list(x + rnorm(200) / 4, ifelse(x > 0, "a", "b"), cut(x, c(-Inf, -0.5, 1, Inf), c("a", "b", "c")))) {
		b <- suppressWarnings(agent_baseline(transform(d, y = y), "y"))
		expect_identical(b$importance$feature[1L], "x")
		expect_lt(b$importance$p_adjusted[1L], 0.05)
		expect_false(anyNA(b$importance$p_adjusted))
	}
})

test_that("near-duplicates of skewed and mostly-zero columns are still found", {
	rules <- function(d) agent_report(d, max_findings = 500L)$findings
	pairs <- function(f) vapply(f$columns[f$rule == "near_duplicate"], paste, "", collapse = "=")
	set.seed(11)
	d <- noise_zeros(200, 60)
	d$copy <- d$V1
	d$scaled <- 3 * d$V2
	expect_setequal(pairs(rules(d)), c("V1=copy", "V2=scaled"))
	d <- noise_lognormal(100, 20)
	d$copy <- d$V1
	d$near <- d$V2 * exp(rnorm(100, sd = 0.01))
	expect_setequal(pairs(rules(d)), c("V1=copy", "V2=near"))
	d <- noise_zeros(200, 5)
	d$copy_1 <- d$copy_2 <- d$V1
	f <- agent_report(d, goal = "cluster", max_findings = 500L)$findings
	expect_identical(f$columns[f$rule == "correlated_groups"], list(c("V1", "copy_2", "copy_1")))
})

test_that("p-values of sparse tables are those of tables with the same margins", {
	tab <- rbind(c(3, 1, 0, 1), c(20, 30, 25, 10))
	set.seed(12)
	expect_equal(.p_table(tab), stats::chisq.test(tab, simulate.p.value = TRUE, B = 1e5)$p.value, tolerance = 0.15)
	tab <- rbind(c(3, 1, 0, 2, 0), c(20, 3, 25, 1, 40))
	expect_equal(.p_table(tab), stats::chisq.test(tab, simulate.p.value = TRUE, B = 1e5)$p.value, tolerance = 0.1)
	expect_identical(.p_table(tab), .p_table(tab))
	dense <- rbind(c(20, 30), c(40, 30))
	expect_equal(.p_table(dense), stats::chisq.test(dense, correct = FALSE)$p.value)
	## No floor: a strong relationship stays beyond chance among any number of columns
	expect_lt(.p_table(rbind(c(20, 0, 2, 0), c(0, 200, 0, 3))), 1e-10)
	expect_identical(.p_table(rbind(1:3)), NA_real_)
	expect_identical(.p_table(rbind(c(1, 0), c(0, 1))), 1)
	before <- .Random.seed
	.p_table(tab)
	expect_identical(.Random.seed, before)
})

test_that("p-values of ranks hold for columns of mostly one value", {
	set.seed(13)
	n <- 200
	p <- replicate(400, {
		x <- ifelse(seq_len(n) %in% sample.int(n, 6), rexp(n), 0)
		y <- ifelse(seq_len(n) %in% sample.int(n, 8), rexp(n), 0)
		c(.p_spearman(x, y), .p_two_groups(y, seq_len(n) %in% sample.int(n, 5)))
	})
	expect_lte(max(rowMeans(p <= 0.05)), 0.08)
	expect_lte(max(rowMeans(p <= 0.005)), 0.015)
	x <- rnorm(50)
	y <- x + rnorm(50)
	expect_equal(.p_spearman(x, y), stats::cor.test(x, y, method = "spearman", exact = FALSE)$p.value)
})

test_that("missing values are tested against the response only for the predict goal, and only where it could matter", {
	set.seed(14)
	d <- with_missing(noise_numbers(400, 6), 0.1)
	d$V1 <- NULL
	d$y <- sample(c("a", "b"), 400, TRUE)
	d$V2[d$y == "a"] <- NA
	n <- agent_section(d, "predict", response = "y", goal = "predict")
	tested <- !is.na(n$missing_p_adjusted)
	expect_identical(tested, !is.na(n$missing_difference) & n$missing_difference >= 0.2)
	expect_true(any(tested) && !all(tested))
	testthat::local_mocked_bindings(.missing_p = function(...) stop("tested"), .package = "DataExplorer")
	expect_no_error(agent_report(d, response = "y", goal = "explore"))
	expect_error(agent_report(d, response = "y", goal = "predict"), "tested")
})

test_that("a column with more levels than classes that determines the response is a leak", {
	d <- data.frame(code = rep(letters[1:10], 4), y = rep(rep(c("no", "yes"), each = 5), 4))
	d$x <- rep(c(1, 2, 3, 4), 10)
	f <- agent_report(d, response = "y", goal = "predict", max_findings = 100L)$findings
	leak <- f[f$rule == "leakage"]
	expect_identical(leak$columns[[1L]], c("code", "y"))
	expect_match(leak$statement, "^code almost determines y \\(Cramer's V 1, or 0.889 corrected for the number of levels\\)")
	expect_equal(leak$evidence[[1L]]$uncorrected, 1)
	expect_false("top_predictors" %in% f$rule)
	expect_false("no_predictors" %in% f$rule)
	n <- agent_section(d, "predict", response = "y", goal = "predict")
	expect_identical(n$leakage[n$feature == "code"], TRUE)
	## The other shapes a review found: 12 levels in 45 rows of 3 classes, 40 in 200 and 50 in 250 of 2
	determined <- function(n, levels, classes) {
		code <- rep_len(seq_len(levels), n)
		d <- data.frame(code = paste0("L", code), y = letters[code %% classes + 1L])
		"leakage" %in% agent_report(d, response = "y", goal = "predict", max_findings = 100L)$findings$rule
	}
	expect_true(determined(45, 12, 3))
	expect_true(determined(200, 40, 2))
	expect_true(determined(250, 50, 2))
	## With under 3 rows per level V without the correction is high by itself
	set.seed(20)
	leaks <- vapply(seq_len(20L), function(i) {
		code <- sample(50, 60, TRUE)
		y <- ifelse(runif(60) < 0.8, code %% 2, sample(0:1, 60, TRUE))
		d <- data.frame(code = paste0("L", code), y = c("no", "yes")[y + 1])
		"leakage" %in% agent_report(d, response = "y", goal = "predict", max_findings = 100L)$findings$rule
	}, TRUE)
	expect_lte(sum(leaks), 1L)
	## Many levels alone look alike without the correction, but are not beyond chance
	set.seed(15)
	for (n in c(60, 400)) {
		leaks <- vapply(seq_len(10L), function(i) {
			d <- noise_levels(n, 5, if (n == 60) 50 else 300)
			"leakage" %in% agent_report(with_y(d, sample(c("a", "b"), n, TRUE)), response = "y", goal = "predict")$findings$rule
		}, TRUE)
		expect_false(any(leaks))
	}
})

test_that("a class baseline is compared with the majority's share of the training rows", {
	set.seed(16)
	d <- with_y(noise_numbers(300, 4), sample(c("a", "b", "c"), 300, TRUE, c(0.5, 0.3, 0.2)))
	b <- agent_baseline(d, "y")
	set.seed(1)
	test <- sample.int(300)[1:60]
	share <- max(table(d$y[-test])) / 240
	expect_equal(b$p_value, stats::pbinom(round(b$metrics$accuracy * 60) - 1, 60, share, lower.tail = FALSE))
})

## Measures

test_that(".eta is the square root of epsilon squared", {
	## Groups 1, 2, 3 | 3, 4, 5: between 6, within 4, total 10, so eta squared is 0.6 and epsilon squared 0.5
	x <- c(1, 2, 3, 3, 4, 5)
	g <- c(1L, 1L, 1L, 2L, 2L, 2L)
	expect_equal(.eta(x, g), sqrt(0.5))
	expect_equal(.eta(x, g), sqrt(summary(stats::lm(x ~ factor(g)))$adj.r.squared))
	expect_identical(.eta(rep(1:4, 3), rep(1:3, each = 4)), 0)
	expect_equal(.eta(rep(c(1, 5, 9), 4), rep(1:3, 4)), 1)
	expect_identical(.eta(rep(2, 6), g), NA_real_)
	expect_identical(.eta(x, 1:6), NA_real_)
	set.seed(1)
	expect_lt(mean(replicate(50, .eta(rnorm(1000), sample.int(40L, 1000, TRUE)))), 0.07)
})

test_that("Cramer's V is corrected for bias as Bergsma does", {
	v <- function(...) .cramers_v_test(...)$value
	## A 2 x 2 table of 40, 20, 10, 30: chi-squared 16.67 of 100 rows
	a <- rep(c(1L, 1L, 2L, 2L), c(40, 20, 10, 30))
	b <- rep(c(1L, 2L, 1L, 2L), c(40, 20, 10, 30))
	expect_equal(v(a, b, 2L, 2L), sqrt((1 / 6 - 1 / 99) / (1 - 1 / 99)))
	expect_equal(v(a, a, 2L, 2L), 1)
	k <- rep(1:5, 20)
	expect_equal(v(k, k, 5L, 5L), 1)
	expect_identical(v(1:10, 1:10, 10L, 10L), NA_real_)
	expect_identical(v(rep(1L, 10), rep(1:2, 5), 1L, 2L), NA_real_)
	set.seed(1)
	chance <- replicate(50, v(sample.int(20L, 500, TRUE), sample.int(20L, 500, TRUE), 20L, 20L))
	expect_lt(mean(chance), 0.05)
})

test_that("p-values are those of the tests in stats", {
	set.seed(2)
	n <- 80
	d <- data.table::data.table(y = rnorm(n), g = sample(letters[1:4], n, TRUE), h = sample(c("u", "v", "w"), n, TRUE))
	d[, x := 0.3 * y + rnorm(n)]
	d$x[1:7] <- NA
	a <- .stats_association(d, .col_meta(d), "y")$tables$association
	p <- c(x = stats::cor.test(d$x, d$y)$p.value, g = stats::oneway.test(y ~ g, d, var.equal = TRUE)$p.value,
	       h = stats::oneway.test(y ~ h, d, var.equal = TRUE)$p.value)
	expect_equal(a$p_adjusted, unname(stats::p.adjust(p, "BH")[a$feature]))
	## Twice over, so that every cell expects 5 rows
	d <- rbind(d, d)[, c("g", "h")]
	a <- .stats_association(d, .col_meta(d), "g")$tables$association
	expect_equal(a$p_adjusted, stats::chisq.test(d$g, d$h, correct = FALSE)$p.value)
	## Spearman, as cor.test approximates it
	x <- rnorm(30)
	y <- x + rnorm(30)
	expect_equal(.p_correlation(stats::cor(x, y, method = "spearman"), 30),
	             stats::cor.test(x, y, method = "spearman", exact = FALSE)$p.value)
})

test_that("a few extreme values do not make an association", {
	set.seed(9)
	d <- data.table::data.table(y = rnorm(100), x = rnorm(100), z = rnorm(100))
	d$y[1] <- d$x[1] <- 60
	a <- .stats_association(d, .col_meta(d), "y")$tables$association
	expect_gt(a$value[1L], 0.9)
	## One row raises z's correlation too, so both are tested again on ranks
	p <- vapply(d[, c("x", "z")], function(v) stats::cor.test(v, d$y, method = "spearman", exact = FALSE)$p.value, 0)
	expect_equal(a$p_adjusted, unname(stats::p.adjust(p, "BH")[a$feature]))
	d[, g := rep(c("a", "b"), c(2, 98))]
	a <- .stats_association(d, .col_meta(d), "y")$tables$association
	expect_gt(a$p_adjusted[a$feature == "g"], 0.05)
})

test_that("a group of a few equal values is not taken for a difference", {
	## The 3 rows with x missing are all zeros, as are 60% of the others: Welch's test gives p < 0.001
	y <- c(0, 0, 0, rep(0, 58), seq(0.5, 3, length.out = 39))
	d <- data.table::data.table(x = c(NA, NA, NA, seq_len(97)), y = y)
	expect_lt(stats::t.test(y ~ is.na(x), d)$p.value, 0.001)
	b <- .stats_missing_pattern(d, .col_meta(d), "y")$tables$by_target
	expect_gt(b$difference, 0.2)
	expect_gt(.missing_p(d, .col_meta(d), "y", b, 0.2), 0.05)
	expect_identical(.missing_p(d, .col_meta(d), "y", b, 5), NA_real_)
})

test_that("a slow drift is not a season, and a season on top of one is", {
	skip_on_cran()
	seasonal <- function(season) {
		sum(vapply(seq_len(20L), function(i) {
			set.seed(100 + i)
			d <- data.frame(day = as.Date("2015-01-01") + 0:1094)
			d$y <- cumsum(rnorm(1095, sd = 0.1)) + season(as.POSIXlt(d$day)$mon)
			"seasonality" %in% agent_report(d, response = "y", goal = "forecast")$findings$rule
		}, TRUE))
	}
	expect_lte(seasonal(function(month) 0), 3L)
	expect_gte(seasonal(function(month) 4 * sin(2 * pi * month / 12)), 18L)
})

test_that("a level shift is found in a jump, and hardly ever without one", {
	skip_on_cran()
	fires <- function(make, reps = 20L) {
		sum(vapply(seq_len(reps), function(i) {
			set.seed(100 + i)
			d <- make()
			ctx <- rule_context(d, "y", "forecast")
			nrow(.rule_level_shift(ctx)) > 0L
		}, TRUE))
	}
	days <- function(y) data.frame(when = as.Date("2024-01-01") + seq_along(y) - 1, y = y)
	ar <- function(n, r) as.numeric(stats::arima.sim(list(ar = r), n))
	at <- function(n) seq_len(n) / n
	week <- function(n) 3 * sin(2 * pi * seq_len(n) / 7)
	no_jump <- list(
		white = function(n) rnorm(n), heavy = function(n) stats::rt(n, 2), ar_3 = function(n) ar(n, 0.3),
		ar_7 = function(n) ar(n, 0.7), ar_9 = function(n) ar(n, 0.9), walk = function(n) cumsum(rnorm(n)),
		line = function(n) 5 * at(n) + rnorm(n), steep = function(n) 20 * at(n) + rnorm(n),
		curve = function(n) 8 * at(n)^2 + rnorm(n), growth = function(n) exp(4 * at(n)) / 8 + rnorm(n),
		saturating = function(n) 5 * (1 - exp(-6 * at(n))) + rnorm(n), week = function(n) week(n) + rnorm(n),
		week_line = function(n) week(n) + 5 * at(n) + rnorm(n),
		outliers = function(n) replace(rnorm(n), sample(n, 3), 15),
		bump = function(n) 5 * (at(n) > 0.4 & at(n) <= 0.7) + rnorm(n), steps = function(n) 5 * floor(2.99 * at(n)) + rnorm(n),
		spread = function(n) rnorm(n, sd = 1 + 4 * (at(n) > 0.5)), zeros = function(n) rpois(n, 0.2)
	)
	for (name in names(no_jump)) for (n in c(30, 100, 400)) {
		expect_lte(fires(function() days(no_jump[[name]](n))), 1L, label = paste(name, n))
	}
	months <- function(y) data.frame(when = seq(as.Date("2010-01-01"), by = "month", length.out = length(y)), y = y)
	expect_lte(fires(function() months(4 * sin(2 * pi * (1:72) / 12) + rnorm(72))), 1L)
	## A bump that is over for the last 5% of the days: under 3 of them would be too few to tell
	for (n in c(100, 400)) {
		expect_lte(fires(function() days(5 * (at(n) > 0.6 & at(n) <= 0.95) + rnorm(n))), 1L, label = paste("late bump", n))
	}
	jump <- list(
		middle = function() days(4 * (1:100 > 50) + rnorm(100)), early = function() days(4 * (1:100 > 15) + rnorm(100)),
		late = function() days(-4 * (1:1000 > 850) + rnorm(1000)),
		week = function() days(4 * (1:200 > 100) + week(200) + rnorm(200)),
		months = function() months(4 * (1:120 > 40) + 3 * sin(2 * pi * (1:120) / 12) + rnorm(120))
	)
	for (name in names(jump)) expect_gte(fires(jump[[name]]), 18L, label = name)
})

test_that("days that differ are not weekdays that differ", {
	skip_on_cran()
	## Hourly values over 5 weeks, each day at a level of its own
	weekday <- vapply(seq_len(20L), function(i) {
		set.seed(100 + i)
		d <- data.frame(time = as.POSIXct("2024-01-01", tz = "UTC") + 3600 * (0:839), y = rep(rnorm(35), each = 24) + rnorm(840))
		any(grepl("day of the week|weekday", agent_report(d, response = "y", goal = "forecast")$findings$statement))
	}, TRUE)
	expect_lte(sum(weekday), 3L)
})

test_that("correlation pairs have p-values from their own rows, adjusted over all pairs", {
	d <- airquality[1:4]
	n <- agent_section(d, "correlation")
	p <- mapply(function(a, b) stats::cor.test(d[[a]], d[[b]])$p.value, n$feature_1, n$feature_2)
	expect_equal(n$p_adjusted, unname(stats::p.adjust(p, "BH")))
})

test_that("columns that only differ between groups give no reversal", {
	skip_on_cran()
	## Few rows per group, so that chance gives correlations of the size the rule asks for
	sizes <- list(even = c(60, 60), uneven = c(150, 40, 35, 6, 3), many = rep(31, 5), noise = c(70, 50))
	responses <- list(
		number = function(at) at + rnorm(length(at)), skewed = function(at) rlnorm(length(at), at / 2, 1.5),
		zeros = function(at) ifelse(runif(length(at)) < 0.1 + 0.1 * at, rexp(length(at)), 0),
		scale = function(at) pmin(5, pmax(1, round(3 + at / 2 + rnorm(length(at)))))
	)
	for (size in names(sizes)) {
		group <- rep(seq_along(sizes[[size]]), sizes[[size]])
		shift <- if (size == "noise") 0 else 1
		for (y in names(responses)) {
			fires <- vapply(seq_len(20L), function(i) {
				set.seed(100 + i)
				n <- length(group)
				d <- cbind(noise_shapes(n, group, shift), noise_shapes(n, group, -shift))
				names(d) <- paste0("x", seq_along(d))
				d$g <- letters[group]
				d$other <- sample(letters[1:2], n, TRUE)
				d$y <- responses[[y]](shift * (group - 1))
				r <- .rule_reversal(rule_context(d, "y"))
				nrow(r) > 0L
			}, TRUE)
			expect_lte(sum(fires), 1L, label = paste("reports with a reversal,", size, "groups and response", y))
		}
	}
})

test_that("reversal's test on ranks within groups is the Spearman test, and holds for sparse and extreme columns", {
	set.seed(48)
	x <- rnorm(60)
	y <- x + rnorm(60, sd = 3)
	one <- .spearman_within(x, y, rep(1L, 60))
	expect_equal(one$value, stats::cor(x, y, method = "spearman"))
	expect_equal(one$p, .p_spearman(x, y))
	## Mostly zeros: drawn, in one group as .p_spearman does
	x <- c(rexp(4), rep(0, 56))
	y <- c(rexp(3), rep(0, 57))
	expect_equal(.spearman_within(x, y, rep(1L, 60))$p, .p_spearman(x, y))
	## Several groups: the groups' correlations weighted by their size, whatever each one's scale and level
	g <- rep(1:3, c(40, 60, 100))
	x <- rnorm(200)
	y <- 0.4 * x + rnorm(200)
	each <- vapply(1:3, function(k) stats::cor(x[g == k], y[g == k], method = "spearman"), 0)
	within <- .spearman_within(x * 10^g + g, exp(y) * g, g)
	expect_equal(within$value, stats::weighted.mean(each, c(39, 59, 99)))
	expect_equal(within$p, .p_correlation(within$value, 200 - 3 + 1))
	expect_equal(within$groups, each)
	## A group with one value says nothing
	expect_identical(.spearman_within(rep(1:2, each = 5), rnorm(10), rep(1:2, each = 5))$value, 0)
	skip_on_cran()
	rejected <- function(make) {
		mean(vapply(seq_len(400L), function(i) {
			set.seed(1000 + i)
			.spearman_within(make(), make(), rep(1:3, c(120, 50, 30)))$p <= 0.05
		}, TRUE))
	}
	## At most 0.05, give or take 2.5 standard errors
	expect_lte(rejected(function() ifelse(runif(200) < 0.03, rexp(200), 0)), 0.078)
	expect_lte(rejected(function() ifelse(runif(200) < 0.1, rexp(200), 0)), 0.078)
	expect_lte(rejected(function() rlnorm(200, 0, 3)), 0.078)
	expect_lte(rejected(function() rpois(200, 0.1)), 0.078)
})

test_that("a few extreme rows make no reversal", {
	set.seed(49)
	k <- rep(1:2, each = 100)
	u <- rnorm(200)
	fires <- function(x, y) {
		d <- data.frame(x = x, g = letters[k], y = y)
		within <- vapply(split(d, d$g), function(s) stats::cor(s$x, s$y), 0)
		c(looks = all(within > 0.2) && stats::cor(x, y) < -0.2, reversal = nrow(.rule_reversal(rule_context(d, "y"))) > 0L)
	}
	only_extreme <- c(looks = TRUE, reversal = FALSE)
	## Two rows far out in each group make the correlations within groups
	far <- 20 * (seq_len(200) %in% c(1:2, 101:102))
	expect_identical(fires(20 * k + u + far, -20 * k + rnorm(200) + far), only_extreme)
	## Also where the other rows go the overall way, which ranks are sure of
	y <- -20 * k - 0.6 * u + 0.8 * rnorm(200) + far
	expect_lt(.spearman_within(u + far, y, k)$p, 0.001)
	expect_identical(fires(20 * k + u + far, y), only_extreme)
	## Without them there is a reversal
	expect_identical(fires(20 * k + u, -20 * k + 0.6 * u + 0.8 * rnorm(200)), c(looks = TRUE, reversal = TRUE))
	## One row far out in one group of three, whose other rows go the overall way or nowhere
	for (slope in c(-0.5, 0)) {
		k <- rep(1:3, c(200, 200, 60))
		u <- rnorm(460)
		y <- -20 * k + ifelse(k == 3, slope, 0.7) * u + 0.7 * rnorm(460)
		far <- 15 * (seq_len(460) == 460)
		expect_identical(fires(20 * k + u + far, y + far), only_extreme)
		## Pooled over the groups, ranks are sure
		expect_lt(.spearman_within(u + far, y + far, k)$p, 0.001)
	}
})

test_that("rows outside the groups, and a small group far away, make no reversal", {
	reversals <- function(d) nrow(.rule_reversal(rule_context(d, "y")))
	for (seed in 51:55) {
		set.seed(seed)
		x <- rnorm(600)
		d <- data.frame(x = x, g = sample(c("a", "b", "c"), 600, TRUE), y = 0.6 * x + 0.8 * rnorm(600))
		far <- d
		far$x[1:5] <- 20 + rnorm(5)
		far$y[1:5] <- -20 + rnorm(5)
		## Codes for missing values in 1% of the rows
		coded <- transform(d, y = -y)
		coded$x[1:6] <- -999
		coded$y[1:6] <- -99
		for (case in list(far, coded)) {
			## No category there, or a rare level: the overall correlation turns around, and not within the groups
			for (outside in c(NA, "z")) {
				case$g[1:6] <- outside
				within <- vapply(split(case, case$g)[c("a", "b", "c")], function(s) stats::cor(s$x, s$y), 0)
				expect_true(all(sign(within) == -sign(stats::cor(case$x, case$y))))
				expect_identical(reversals(case), 0L)
			}
			case$g[1:6] <- d$g[1:6]
			expect_identical(reversals(case), 0L)
		}
		## Enough rows outside the groups turn the overall ranks around too, but not the groups together
		many <- transform(d, y = 0.5 * x + 0.9 * rnorm(600))
		outside <- 1:115
		many$x[outside] <- 5 + rnorm(115)
		many$y[outside] <- -5 + rnorm(115)
		many$g[outside] <- NA
		expect_lt(stats::cor(many$x, many$y, method = "spearman"), 0)
		expect_gt(stats::cor(many$x[-outside], many$y[-outside]), 0.2)
		expect_identical(reversals(many), 0L)
		## The correlation of the groups together turns around, but not that of their ranks
		k <- rep(1:2, c(560, 40))
		d <- data.frame(x = x + 30 * (k == 2), g = letters[k], y = 0.6 * x + 0.8 * rnorm(600) - 30 * (k == 2))
		expect_lt(stats::cor(d$x, d$y), -0.2)
		expect_gt(stats::cor(d$x, d$y, method = "spearman"), 0.2)
		expect_identical(reversals(d), 0L)
	}
})

test_that("only reversals that can become findings are confirmed on ranks, best category first", {
	w <- data.frame(row = c(1, 1, 2, 2, 3, 4, 5), p_adjusted = 1e-9)
	run <- function(p) {
		tested <- integer()
		out <- .confirm_first(w, c(1:5, 7L), function(k) {
			tested <<- c(tested, k)
			p[k]
		}, 3L)
		list(reversed = which(out$reversed), tested = tested, p = out$p_adjusted)
	}
	expect_identical(run(rep(0, 7))[1:2], list(reversed = c(1L, 3L, 5L), tested = c(1L, 3L, 5L)))
	## The first predictor's best category fails, and both of the second's; row 6 never looked like one
	r <- run(c(1, 0, 1, 1, 0, 0, 0))
	expect_identical(r[1:2], list(reversed = c(2L, 5L, 7L), tested = c(1L, 3L, 5L, 2L, 4L, 7L)))
	expect_identical(r$p, c(1, 0, 1, 1, 0, 0, 0) + c(0, 1e-9, 0, 0, 1e-9, 1e-9, 1e-9))
	expect_identical(run(rep(1, 7))$reversed, integer())
})

test_that("reversal needs a relationship in every group", {
	## A correlation of exactly r in the second group
	pair <- function(r) {
		k <- rep(1:2, each = 300)
		u <- rnorm(600)
		e <- rnorm(600)
		for (i in 1:2) {
			u[k == i] <- scale(u[k == i])
			e[k == i] <- scale(stats::resid(stats::lm(e[k == i] ~ u[k == i])))
		}
		r <- c(0.7, r)[k]
		data.frame(x = 4 * k + u, g = letters[k], y = -4 * k + r * u + sqrt(1 - r^2) * e)
	}
	for (seed in 1:5) {
		set.seed(seed)
		expect_identical(nrow(.rule_reversal(rule_context(pair(0.09), "y"))), 0L)
		expect_identical(nrow(.rule_reversal(rule_context(pair(0.2), "y"))), 1L)
	}
	expect_identical(.agent_thresholds$reversal_each, 0.1)
})

test_that("planted reversals are found among noise", {
	skip_on_cran()
	for (direction in c(1, -1)) {
		found <- vapply(seq_len(20L), function(i) {
			set.seed(200 + i)
			k <- rep(1:4, c(100, 80, 70, 50))
			x <- rnorm(300)
			d <- cbind(noise_numbers(300, 10), noise_levels(300, 3, 5), x = 3 * k + x, g = letters[k],
			           y = direction * (-2 * k + 0.5 * x + sqrt(0.75) * rnorm(300)))
			names(d)[11:13] <- paste0("g", 1:3)
			f <- agent_report(d, response = "y", goal = "predict", max_findings = 500L)$findings
			identical(f$columns[f$rule == "reversal"], list(c("x", "y", "g")))
		}, TRUE)
		expect_gte(sum(found), 19L, label = paste("reports that find the reversal, direction", direction))
	}
})

test_that("p-values of degenerate data are missing or 0, never NaN", {
	expect_identical(.p_correlation(c(1, -1, NA, 1), c(5, 5, 5, 2)), c(0, 0, NA, NA))
	expect_identical(.p_ratio(1, 10, 3), 0)
	expect_identical(.p_ratio(0.5, 3, 3), NA_real_)
	expect_identical(.p_ratio(0.5, 10, 1), NA_real_)
	expect_identical(.adjust_p(c(NA_real_, NA_real_)), c(NA_real_, NA_real_))
	expect_identical(.p_rise(c(0, 0, 0)), 1)
	expect_identical(.p_rise(c(1, 1, 1)), 0)
	expect_identical(.p_rise(1), NA_real_)
	expect_identical(.p_rise(c(1, Inf, 1)), NA_real_)
	expect_identical(.beyond_chance(c(0, 0.05, 0.051, NA)), c(TRUE, TRUE, FALSE, FALSE))
})

test_that("edge cases neither fail nor print NaN", {
	set.seed(3)
	sets <- list(
		few_rows = data.frame(y = c(1, 2, 4), x = c(2, 1, 5), g = c("a", "b", "c")),
		level_per_row = data.frame(y = rnorm(15), g = letters[1:15]),
		classes = data.frame(y = letters[1:12], x = rnorm(12), g = rep(c("a", "b"), 6)),
		constant = data.frame(y = rnorm(60), k = 1, x = rnorm(60)),
		few_pairs = data.frame(y = c(rnorm(10), rep(NA, 10)), x = c(rep(NA, 8), rnorm(12)), z = rnorm(20)),
		perfect = data.frame(y = 1:60, x = 2 * (1:60), g = rep(c("a", "b"), each = 30))
	)
	for (name in names(sets)) {
		for (goal in c("explore", "predict", "cluster")) {
			r <- suppressWarnings(agent_report(sets[[name]], response = "y", goal = goal, max_findings = 100L))
			expect_false(any(grepl("NaN", format(r))), label = paste(name, goal))
		}
	}
	f <- agent_report(sets$perfect, response = "y")$findings
	expect_identical(f$columns[f$rule == "leakage"][[1L]], c("x", "y"))
	## The 2 rows with both always correlate perfectly
	expect_false(any(relationship_rules %in% agent_report(sets$few_pairs, response = "y")$findings$rule))
})

## The new rules

test_that("no_predictors says how many columns were compared and what the closest was", {
	finding <- function(d, wanted) {
		f <- agent_report(d, response = "y", goal = "predict", max_findings = 100L)$findings
		f[which(f$rule == wanted)]
	}
	set.seed(4)
	y <- rep(c(-1, 1), 100)
	noise <- function() rep(rnorm(100), each = 2)
	f <- finding(data.frame(a = noise(), b = noise(), y = y + noise() / 10), "no_predictors")
	expect_identical(f$statement, paste0("None of the 2 columns compared with y is related to it beyond what chance ",
	                                     "would give; each was tested on its own."))
	expect_identical(f$section, "predict")
	expect_equal(f$score, 0.7 * 1.5)
	expect_identical(f$evidence[[1L]]$compared, 2L)
	expect_identical(finding(data.frame(a = noise(), y = y), "no_predictors")$statement,
	                 "The 1 column compared with y is not related to it beyond what chance would give.")
	## Related but weakly: r = -0.1 over 5,000 rows
	x <- as.numeric(scale(rnorm(5000)))
	e <- as.numeric(scale(stats::resid(stats::lm(rnorm(5000) ~ x))))
	d <- data.frame(x = x, z = stats::resid(stats::lm(rnorm(5000) ~ x + e)), y = -0.1 * x + sqrt(0.99) * e)
	expect_identical(finding(d, "no_predictors")$statement,
	                 "Of the 2 columns compared with y, 1 is related to it beyond chance, but weakly (x, correlation -0.1).")
	d$w <- d$x + stats::resid(stats::lm(rnorm(5000) ~ x + e))
	expect_identical(finding(d, "no_predictors")$statement, paste0(
		"Of the 3 columns compared with y, 2 are related to it beyond chance, but all weakly (the strongest is x, ",
		"correlation -0.1)."
	))
	expect_identical(finding(d[c("x", "y")], "no_predictors")$statement,
	                 "The 1 column compared with y is related to it beyond chance, but weakly (correlation -0.1).")
	## Not with a predictor or a leak, nor for a response that cannot be used
	expect_identical(nrow(finding(transform(iris, y = Petal.Length), "no_predictors")), 0L)
	expect_identical(nrow(finding(transform(iris, y = 1), "no_predictors")), 0L)
})

test_that("uncertain_predictors names the columns that could be chance", {
	uncertain <- function(d) {
		f <- agent_report(d, response = "y", goal = "predict", max_findings = 100L)$findings
		f[which(f$rule == "uncertain_predictors")]
	}
	set.seed(5)
	basis <- scale(qr.Q(qr(scale(matrix(rnorm(40 * 9), 40), scale = FALSE))))
	y <- basis[, 1L]
	column <- function(r, j) r * y + sqrt(1 - r^2) * basis[, j]
	d <- data.frame(a = column(0.1, 2), b = column(-0.25, 3), y = y)
	f <- uncertain(d)
	expect_identical(f$statement, paste0("b looks related to y but could be chance with this many rows and columns ",
	                                     "(correlation -0.25)."))
	expect_equal(f$score, 0.3 * 1.5)
	expect_identical(f$section, "predict")
	d <- data.frame(a = column(0.21, 2), b = column(0.26, 3), c = column(-0.25, 4), d = column(0.24, 5),
	                e = column(0.23, 6), f = column(0.22, 7), g = column(0.05, 8), y = y)
	f <- uncertain(d)
	expect_identical(f$statement, paste0("6 columns look related to y but could be chance with this many rows and ",
	                                     "columns: b, c, d, e, f and 1 more."))
	expect_identical(f$evidence[[1L]], list(columns = 6L, compared = 7L))
	expect_identical(nrow(uncertain(iris[1:4] |> transform(y = Petal.Length))), 0L)
})

test_that("predictors' evidence says how many columns were compared", {
	f <- agent_report(mtcars, response = "mpg", goal = "predict")$findings
	expect_identical(f$evidence[f$rule == "top_predictors"][[1L]]$compared, 10L)
	f <- agent_report(mtcars, response = "mpg", goal = "explore")$findings
	expect_identical(f$evidence[f$rule == "response_strongest"][[1L]]$compared, 10L)
})

test_that("penguins: bill depth is not said to differ for the nine birds of unknown sex", {
	skip_if(getRversion() < "4.5", "datasets::penguins needs R 4.5")
	d <- get("penguins", envir = asNamespace("datasets"))
	f <- agent_report(d, response = "bill_dep")$findings
	expect_false("missing_by_target" %in% f$rule)
	expect_true("top_predictors" %in% f$rule)
})

test_that("the response section has numbers when every predictor is categorical", {
	set.seed(6)
	d <- data.frame(g = sample(letters[1:3], 90, TRUE), h = sample(letters[1:3], 90, TRUE))
	d$y <- match(d$g, letters) + rnorm(90)
	r <- agent_report(d, response = "y", goal = "predict")
	n <- agent_section(r, "response")
	expect_identical(n$feature[1L], "g")
	expect_identical(names(n), c("feature", "measure", "value", "n", "sign", "p_adjusted"))
	expect_true(any(grepl('c("response", "predict", "baseline")', format(r), fixed = TRUE)))
})

## Baselines

test_that("a baseline that could be chance claims no importances", {
	set.seed(7)
	d <- with_y(noise_numbers(100, 20), rnorm(100))
	f <- agent_report(d, response = "y", max_findings = 100L)$findings
	expect_true("baseline_weak" %in% f$rule)
	expect_false(any(c("baseline_importance", "baseline_dominant") %in% f$rule))
	## The score's test: a t test of the correlation of the predictions with the held-out response, and so on
	b <- agent_baseline(iris, "Petal.Length")
	expect_lt(b$p_value, 1e-6)
	expect_lt(agent_baseline(iris, "Species")$p_value, 1e-6)
	## An AUC above 0.6 on a handful of rows
	b$metrics$r2 <- 0.3
	b$p_value <- 0.2
	expect_false(.baseline_weak(b))
	local_mocked_bindings(.baseline_run = function(...) b)
	r <- agent_report(iris, response = "Petal.Length", max_findings = 100L)
	f <- r$findings
	expect_identical(f$statement[f$rule == "baseline_weak"], paste0(
		"The baseline's score could be chance: a model that predicts nothing scores as well on 30 held-out rows 20% of ",
		"the time; get more data, or repeat it with other seeds, before relying on it."
	))
	expect_false(any(c("baseline_importance", "baseline_dominant") %in% f$rule))
	n <- agent_section(r, "baseline")
	expect_identical(n$value[n$name == "p_value"], 0.2)
})

test_that("a weak forecast names no drivers, and a trend in the model is one beyond chance", {
	set.seed(8)
	d <- data.frame(when = as.Date("2023-01-01") + 0:199, y = rnorm(200))
	b <- agent_baseline(d, "y", goal = "forecast")
	expect_true(is.na(b$metrics$season))
	expect_identical(b$recipe$action[b$recipe$column == "model"],
	                 "model: level only (trend left out: no trend beyond chance in the training part)")
	f <- agent_report(d, response = "y", goal = "forecast", max_findings = 100L)$findings
	expect_false("forecast_drivers" %in% f$rule)
	local_mocked_bindings(.forecast_weak = function(m) TRUE)
	d$y <- d$y + (0:199) / 10
	f <- agent_report(d, response = "y", goal = "forecast", max_findings = 100L)$findings
	expect_true("forecast_weak" %in% f$rule)
	expect_false("forecast_drivers" %in% f$rule)
})

test_that("the forecast numbers name their p-values as adjusted", {
	set.seed(17)
	d <- data.frame(when = as.Date("2022-01-01") + 0:799, y = 1:800 / 100 + rnorm(800))
	n <- agent_section(d, "forecast", response = "y", goal = "forecast")
	expect_true(all(paste0(c("trend", "month", "weekday", "hour"), "_p_adjusted") %in% names(n)))
	expect_false(any(c("trend_p", "month_p", "weekday_p", "hour_p") %in% names(n)))
	expect_lt(n$trend_p_adjusted, 0.001)
})

test_that("infinite values are left out of the tests, and every p-value is a number", {
	set.seed(21)
	n <- 200
	d <- data.frame(
		a = rnorm(n), b = rnorm(n), g = sample(c("x", "y", "z"), n, TRUE), when = as.Date("2020-01-01") + seq_len(n),
		stringsAsFactors = FALSE
	)
	d$m <- d$b + rnorm(n, sd = 0.2)
	d$y <- d$b + rnorm(n, sd = 0.5)
	d$class <- ifelse(d$y > 0, "p", "q")
	d$gaps <- ifelse(runif(n) < plogis(3 * d$y), d$a, NA)
	spoil <- list(
		posinf = function(d) replace(d, "b", replace(d$b, 3L, Inf)),
		neginf = function(d) replace(d, "b", replace(d$b, 3L, -Inf)),
		both = function(d) replace(d, "b", replace(d$b, c(3L, 7L), c(Inf, -Inf))),
		response = function(d) replace(d, "y", replace(d$y, c(3L, 7L), c(Inf, -Inf))),
		date = function(d) replace(d, "when", replace(d$when, c(4L, 50L), as.Date(c(Inf, -Inf))))
	)
	for (kind in names(spoil)) {
		x <- spoil[[kind]](d)
		for (y in c("y", "class")) {
			s <- agent_section(x, c("response", "correlation", "predict"), response = y, goal = "predict")
			compared <- setdiff(names(d), c("when", y))
			for (part in c("response", "predict")) {
				expect_setequal(s[[part]]$feature, compared)
				expect_true(all(is.finite(s[[part]]$p_adjusted)), label = paste(kind, y, part, "p-values are finite"))
				expect_lt(s[[part]]$p_adjusted[s[[part]]$feature == "b"], 1e-10)
			}
			expect_lt(s$predict$missing_p_adjusted[s$predict$feature == "gaps"], 1e-10)
			expect_false(any(is.nan(s$predict$missing_p_adjusted)))
			expect_true(all(is.finite(s$correlation$p_adjusted)))
			b <- agent_baseline(x, y)
			expect_true(is.finite(b$p_value))
			## NA for a feature that was not tested, as its importance is 0
			expect_true(all(is.finite(b$importance$p_adjusted[b$importance$importance > 0])))
			expect_false(any(is.nan(b$importance$p_adjusted)))
			f <- agent_report(x, response = y, goal = "predict", max_findings = 100L)$findings
			expect_true("top_predictors" %in% f$rule || "leakage" %in% f$rule)
			expect_false(any(grepl("NaN", f$statement)))
		}
		p <- agent_section(x, "forecast", response = "y", goal = "forecast")
		expect_true(all(is.finite(p$trend_p_adjusted[p$feature == "when"]), is.finite(p$weekday_p_adjusted[p$feature == "when"])))
		## A date as the response
		p <- agent_section(x, "response", response = "when", goal = "explore")$p_adjusted
		expect_length(p, 7L)
		expect_true(all(is.finite(p)))
		k <- agent_report(x, goal = "cluster", max_findings = 100L)$findings
		expect_false(any(grepl("NaN", k$statement)))
	}
})

test_that("the counts of large data do not overflow (#321)", {
	withr::local_options(warn = 2)
	## Half of 100,000 rows times half of them is above the largest integer
	n <- 1e5
	x <- rep(c(0, 0, 1, 2), n / 4)
	y <- rep(1:2, each = n / 2)
	expect_equal(.p_rank_ratio(x + y * (x > 0), y), .eta_test(frank(x + y * (x > 0)), y)$p)
	expect_equal(.auc(rep(c(0.2, 0.8), each = n), rep(c(FALSE, TRUE), each = n)), 1)
	expect_equal(.auc(rep(0.5, 2 * n), rep(c(FALSE, TRUE), n)), 0.5)
	## 430 columns of 5 million rows, and the missing values of two columns
	expect_identical(.count_values(5000000L, 430L), 2.15e9)
	expect_identical(.count_values(c(1500000000L, 1500000000L)), 3e9)
	expect_identical(.count_values(5000000L, 429L), 2145000000L)
	expect_identical(.count_values(integer()), 0L)
	d <- data.table(a = 1:3, b = 4:6)
	meta <- .col_meta(d)
	set(meta, j = "n_missing", value = rep(1500000000L, 2L))
	expect_identical(.stats_intro(d, meta)$tables$intro$total_missing_values, 3e9)
	## The days of years past two million are numbered by year
	x <- as.POSIXct(as.Date(1.1e9 + 0:400))
	s <- .detect_seasons(x, rep_len(c(1, 1, 1, 1, 1, 5, 5), 401) + sin(1:401) / 10, NA, 400, 1)
	expect_equal(s$share[s$period == "weekday"], 1, tolerance = 0.01)
	## The sum over the categories
	d <- data.frame(k = c("a", "b"), m = .Machine$integer.max)
	expect_equal(group_category(d, "k", 0, "m")$pct, c(0.5, 0.5))
})

test_that("a two-class response and a column of many zeros in 100,000 rows are reported (#321)", {
	skip_on_cran()
	withr::local_options(warn = 2)
	n <- 1e5
	y <- rep(0:1, n / 2)
	d <- withr::with_seed(1, data.frame(x = ifelse(runif(n) < 0.52, 0, rexp(n) + y), z = rnorm(n), y = y))
	f <- agent_report(d, "y", goal = "predict")$findings
	expect_true("x" %in% unlist(f$columns[f$rule == "top_predictors"]))
	expect_lt(agent_section(d, "predict", response = "y")$p_adjusted[1L], 1e-10)
})
