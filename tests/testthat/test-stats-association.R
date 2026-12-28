test_that(".stats_association measures each feature against the target", {
	set.seed(1)
	x <- rnorm(200)
	dt <- data.table::data.table(y = 2 * x + rnorm(200, sd = 0.1), x = x, noise = rnorm(200),
	                             g = rep(c("a", "b"), 100), k = rep(1, 200))
	a <- .stats_association(dt, .col_meta(dt), "y")$tables$association
	expect_identical(a$feature[1], "x")
	expect_identical(a$measure[1], "pearson")
	expect_gt(a$value[1], 0.99)
	expect_equal(a$sign[1], 1)
	expect_true(all(is.na(a$sign[a$measure != "pearson"])))
	expect_false("k" %in% a$feature)                 # constant
	expect_identical(a$measure[a$feature == "g"], "eta")
	d <- .stats_association(dt, .col_meta(dt), "g")$tables$association
	expect_identical(d$measure[d$feature == "x"], "eta")
})

test_that(".stats_association treats binary numbers as discrete and gives Cramer's V", {
	set.seed(2)
	b <- rep(0:1, 100)
	dt <- data.table::data.table(
		t = factor(ifelse(b == 1, "u", "v")), bin = b, f = rep(c("p", "q", "r", "s"), each = 50), x = b + rnorm(200, sd = 0.1)
	)
	a <- .stats_association(dt, .col_meta(dt), "t")$tables$association
	expect_identical(a$measure[a$feature == "bin"], "cramers_v")
	expect_equal(a$value[a$feature == "bin"], 1)
	expect_identical(a$measure[a$feature == "x"], "eta")
	expect_gt(a$value[a$feature == "x"], 0.9)
	expect_equal(a$value[a$feature == "f"], 0)
	tab <- table(rep(c("a", "b"), c(60, 40)), rep(c("c", "d", "c", "d"), c(40, 20, 10, 30)))
	dt2 <- data.table::data.table(g = rep(c("a", "b"), c(60, 40)), h = rep(c("c", "d", "c", "d"), c(40, 20, 10, 30)))
	## Corrected for bias (Bergsma): a 2 x 2 table's chi-squared / n, less 1 / (n - 1)
	phi2 <- unname(suppressWarnings(stats::chisq.test(tab, correct = FALSE)$statistic)) / 100
	expect_equal(.stats_association(dt2, .col_meta(dt2), "g")$tables$association$value, sqrt((phi2 - 1 / 99) / (1 - 1 / 99)))
})

test_that(".stats_association applies maxcat to features, not the target, and checks the target", {
	dt <- data.table::data.table(y = rep(letters[1:5], 20), many = as.character(1:100), x = rep(c(1, 2, 4, 3, 9), 20) + 0.1 * (1:100))
	m <- .stats_association(dt, .col_meta(dt), "y", maxcat = 4L)$tables$association
	expect_identical(m$feature, "x")
	expect_error(.stats_association(dt, .col_meta(dt), "nope"), "`target` is not a column: nope", fixed = TRUE)
	expect_error(.stats_association(dt[, "y"], .col_meta(dt[, "y"]), "y"), class = "dataexplorer_skip")
})

test_that(".stats_missing_pattern finds columns missing together and missingness tied to the target", {
	m <- rep(c(TRUE, FALSE), c(30, 70))
	dt <- data.table::data.table(a = ifelse(m, NA, 1), b = ifelse(m, NA, 2), y = ifelse(m, 10, 0) + seq_len(100) / 100)
	p <- .stats_missing_pattern(dt, .col_meta(dt), target = "y")
	expect_identical(p$tables$together$jaccard, 1)
	expect_gt(p$tables$by_target$difference[p$tables$by_target$feature == "a"], 1)
})

test_that(".stats_missing_pattern returns empty tables and handles a discrete target", {
	dt <- data.table::data.table(a = c(NA, 1:99), y = rep(c("u", "v"), 50))
	p <- .stats_missing_pattern(dt, .col_meta(dt))
	expect_identical(nrow(p$tables$together), 0L)
	expect_named(p$tables$together, c("feature_1", "feature_2", "jaccard"))
	expect_null(p$tables$by_target)
	m <- rep(c(TRUE, FALSE), c(20, 80))
	dt <- data.table::data.table(a = ifelse(m, NA, 1), y = c(rep("u", 20), rep(c("u", "v"), 40)))
	b <- .stats_missing_pattern(dt, .col_meta(dt), "y")$tables$by_target
	expect_identical(b$feature, "a")
	expect_equal(c(b$pct_missing, b$target_when_missing, b$target_when_present, b$difference), c(0.2, 1, 0.5, 0.5))
	expect_error(.stats_missing_pattern(dt, .col_meta(dt), "z"), "`target` is not a column: z", fixed = TRUE)
})

test_that(".eta pairs group sums with counts when codes first appear out of order", {
	x <- c(1, 2, 3, 11, 12, 13)
	g <- c(2L, 2L, 2L, 1L, 1L, 3L)
	expect_equal(.eta(x, g), sqrt(summary(stats::lm(x ~ factor(g)))$adj.r.squared))
	dt <- data.table::data.table(t = c(NA, 1, 2, 3, 11, 12, 13), f = c("z", "b", "b", "b", "a", "a", "c"))
	a <- .stats_association(dt, .col_meta(dt), "t")$tables$association
	expect_equal(a$value, sqrt(summary(stats::lm(t ~ f, dt))$adj.r.squared))
})

test_that("the rows missing in both columns are counted in blocks of rows", {
	set.seed(1)
	nas <- replicate(4, stats::runif(25) < 0.4, simplify = FALSE)
	by_pair <- outer(1:4, 1:4, Vectorize(function(i, j) sum(nas[[i]] & nas[[j]])))
	expect_equal(.rows_missing_both(nas), by_pair)
	for (block in c(1L, 7L, 25L)) expect_equal(.rows_missing_both(nas, block), by_pair)
	expect_equal(.rows_missing_both(list(TRUE, FALSE)), diag(c(1, 0)))
})

test_that("Welch's test is that of oneway.test(), and none without a spread (#354)", {
	set.seed(1)
	g <- rep(1:3, c(50, 20, 10))
	x <- stats::rnorm(80, sd = c(1, 3, 5)[g]) + 1e6
	expect_equal(.p_welch(x, g), stats::oneway.test(x ~ g)$p.value)
	expect_equal(.p_welch(x[g < 3], g[g < 3]), stats::t.test(x[g < 3] ~ g[g < 3])$p.value)
	expect_identical(.p_welch(c(x, 1), c(g, 4L)), NA_real_)
	expect_identical(.p_welch(c(1, 1, 2, 3), c(1, 1, 2, 2)), NA_real_)
	## The larger p-value counts
	d <- data.table::data.table(x = x, g = letters[g])
	expect_gte(.associate(.assoc_column(d, .col_meta(d), "x"), .assoc_column(d, .col_meta(d), "g"))$p, stats::oneway.test(x ~ g)$p.value)
})

test_that("separation is |2 AUC - 1|, whatever the size of the classes (#354)", {
	expect_equal(.rank_biserial(c(1, 2, 3, 4), c(1L, 1L, 2L, 2L)), 1)
	expect_equal(.rank_biserial(c(1, 1, 1, 1), c(1L, 1L, 2L, 2L)), 0)
	set.seed(1)
	x <- round(stats::rnorm(200), 1)
	g <- sample(2L, 200, TRUE, c(9, 1))
	expect_equal(.rank_biserial(x, g), abs(2 * .auc(x, g == 2L) - 1))
	expect_identical(.rank_biserial(1:3, c(1L, 1L, 1L)), NA_real_)
	dt <- data.table::data.table(x = x, y = c("a", "b")[g], n = stats::rnorm(200))
	a <- .stats_association(dt, .col_meta(dt), "y")$tables$association
	expect_equal(a$separation[a$feature == "x"], .rank_biserial(x, g))
	expect_true(all(is.na(.stats_association(dt, .col_meta(dt), "n")$tables$association$separation)))
})

test_that("a number of few values is read as classes when that shows clearly more (#354)", {
	set.seed(1)
	n <- 600
	k <- sample(4, n, TRUE)
	dt <- data.table::data.table(x = c(0, 4, 0, 0)[k] + stats::rnorm(n), line = k + stats::rnorm(n, sd = 0.5), k = k)
	a <- .stats_association(dt, .col_meta(dt), "k")$tables$association
	expect_identical(a[feature == "x", c("measure", "classes")], data.table::data.table(measure = "eta", classes = "k"))
	expect_gt(a[feature == "x"]$value, 0.8)
	## A rating keeps its order and sign
	expect_identical(a[feature == "line", c("measure", "sign", "classes")],
	                 data.table::data.table(measure = "pearson", sign = 1, classes = NA_character_))
	## As a feature too
	b <- .stats_association(dt, .col_meta(dt), "x")$tables$association
	expect_identical(b[feature == "k"]$classes, "k")
	expect_equal(b[feature == "k"]$value, a[feature == "x"]$value)
	expect_null(.as_classes(.assoc_column(dt, .col_meta(dt), "x")))
})

test_that("columns nearly empty are missing together only beyond chance (#354)", {
	set.seed(1)
	n <- 1000
	d <- data.table::data.table(a = replace(rep(NA_real_, n), 1:30, 1), b = replace(rep(NA_real_, n), 101:130, 1),
	                            c = replace(rep(NA_real_, n), 1:29, 1))
	t <- .stats_missing_pattern(d, .col_meta(d))$tables$together
	expect_identical(paste(t$feature_1, t$feature_2), "a c")
})

test_that("the p-value counts the ways in which a number of few values was read (#354)", {
	set.seed(1)
	dt <- data.table::data.table(y = stats::rnorm(200), rating = sample(5, 200, TRUE))
	dt$y <- dt$y + dt$rating / 5
	p <- stats::cor.test(dt$y, dt$rating)$p.value
	a <- .stats_association(dt, .col_meta(dt), "y")$tables$association
	expect_identical(a$measure, "pearson")
	expect_equal(a$p_adjusted, 2 * p)
})

test_that("tiny groups neither hide what large ones show nor are hidden by them (#354)", {
	beyond <- function(sizes, shifts) {
		mean(vapply(1:40, function(i) {
			set.seed(i)
			g <- rep(seq_along(sizes), sizes)
			d <- data.table::data.table(y = stats::rnorm(length(g)) + shifts[g], g = letters[g])
			.beyond_chance(.stats_association(d, .col_meta(d), "y")$tables$association$p_adjusted)
		}, TRUE))
	}
	expect_gte(beyond(c(200, 200, 2, 2), c(0, 0.6, 0, 0)), 0.95)
	expect_gte(beyond(c(50, 50, 2), c(0, 1, 0)), 0.95)
	expect_gte(beyond(c(rep(2, 10), 30, 30), c(rep(0, 11), 1.5)), 0.95)
	## The tiny group is the one that differs
	expect_gte(beyond(c(100, 100, 4), c(0, 0, 4)), 0.95)
	x <- c(1, 2, 3, 5, 8, 2, 4, 7, 11, 12, 30, 31)
	g <- rep(1:3, c(5, 5, 2))
	expect_equal(.p_unequal(x, g), 2 * min(.p_welch(x, g), stats::t.test(x[1:5], x[6:10])$p.value))
	expect_equal(.p_unequal(x[1:10], g[1:10]), stats::t.test(x[1:5], x[6:10])$p.value)
	expect_identical(.p_unequal(1:3 + 0, 1:3), NA_real_)
})

test_that("an AUC has the p-value of a test on ranks (#354)", {
	hits <- vapply(1:40, function(i) {
		set.seed(i)
		y <- stats::rbinom(900, 1, 0.2)
		d <- data.table::data.table(amount = stats::rlnorm(900, 4 + 0.8 * y, 1.8), y = y)
		.beyond_chance(.stats_association(d, .col_meta(d), "y")$tables$association$p_separated)
	}, TRUE)
	expect_gte(mean(hits), 0.95)
	## Without a difference, also with 5 rows in a class, or classes of another spread
	false <- function(rows, few, sd) {
		mean(vapply(1:400, function(i) {
			set.seed(i)
			g <- rep(1:2, c(rows - few, few))
			.p_biserial(stats::rnorm(rows, sd = c(1, sd)[g]), g) <= 0.05
		}, TRUE))
	}
	expect_lte(false(500, 5, 1), 0.08)
	expect_lte(false(500, 20, 3), 0.08)
})

test_that("means taken out of the values count as degrees of freedom of the test (#359)", {
	set.seed(6)
	## Two readings on each of 30 days, without the days' means
	d <- data.frame(day = rep(1:30, each = 2), hour = rep(1:2, 30), y = rnorm(60))
	own <- d$y - ave(d$y, d$day)
	expected <- stats::anova(stats::lm(y ~ factor(day) + factor(hour), d))[["Pr(>F)"]][2L]
	expect_equal(.eta_test(own, d$hour, absorbed = 29)$p, expected)
})
