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
