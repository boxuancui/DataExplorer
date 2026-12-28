test_that(".stats_shape summarises numeric columns without keeping data", {
	dt <- data.table::data.table(x = c(0, 0, 0, 1, 2, 3, 100, NA), g = letters[1:8])
	s <- .stats_shape(dt, .col_meta(dt))
	expect_s3_class(s, "de_stats")
	t <- s$tables$numeric
	expect_identical(t$feature, "x")
	expect_identical(t$n_missing, 1L)
	expect_equal(t$pct_zero, 3 / 7)
	expect_equal(t$pct_outlier, 1 / 7)        # 100 is beyond q3 + 3 * IQR
	expect_gt(t$skewness, 1)
	expect_identical(nrow(.stats_shape(data.table::as.data.table(iris), .col_meta(data.table::as.data.table(iris)))$tables$numeric), 4L)
	expect_error(.stats_shape(dt[, "g"], .col_meta(dt[, "g"])), class = "dataexplorer_skip")
})

test_that(".stats_time finds the step and the gaps", {
	d <- as.Date("2020-01-01") + c(0:9, 20:29, NA)
	dt <- data.table::data.table(d = d)
	t <- .stats_time(dt, .col_meta(dt))$tables$dates
	expect_identical(t$step_days, 1)
	expect_identical(t$n_gaps, 1L)
	expect_identical(t$longest_gap_days, 11)
	expect_identical(c(t$min, t$max), c("2020-01-01", "2020-01-30"))
	expect_false(t$regular)
})

test_that(".stats_time handles date-times and single values", {
	dt <- data.table::data.table(
		p = as.POSIXct("2020-01-01 00:00:00", tz = "UTC") + 3600 * 0:3,
		s = as.Date("2020-01-01") + c(0L, 0L, 0L, 0L)
	)
	t <- .stats_time(dt, .col_meta(dt))$tables$dates
	expect_equal(t$step_days[1], 1 / 24)
	expect_true(t$regular[1])
	expect_identical(t$min[1], "2020-01-01 00:00:00")
	expect_true(is.na(t$step_days[2]))
	expect_identical(t$n_gaps[2], 0L)
	expect_error(.stats_time(data.table::data.table(x = 1), .col_meta(data.table::data.table(x = 1))), class = "dataexplorer_skip")
})

test_that(".stats_levels flags dominant, rare and high-cardinality levels", {
	dt <- data.table::data.table(a = c(rep("x", 95), "y", "z", "w", "v", NA), id = as.character(1:100))
	t <- .stats_levels(dt, .col_meta(dt))$tables$discrete
	expect_identical(t$top_level[t$feature == "a"], "x")
	expect_equal(t$top_share[t$feature == "a"], 95 / 99)
	expect_identical(t$n_rare[t$feature == "a"], 0L)   # each of y, z, w, v is 1/99 > 0.01
	expect_true(t$high_cardinality[t$feature == "id"])
	expect_error(.stats_levels(data.table::data.table(x = 1), .col_meta(data.table::data.table(x = 1))), class = "dataexplorer_skip")
})
