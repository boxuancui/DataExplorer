test_that("test data.table return object", {
	set.seed(1)
	dt <- data.table(iris)
	for (j in 1:4) set(dt, i = sample(150, j * 30), j, value = NA_integer_)
	dt_missing <- profile_missing(dt)
	expect_s3_class(dt_missing, "data.table")
	expect_equal(dim(dt_missing), c(5, 3))
})

test_that("test data.frame return object", {
	set.seed(1)
	dt <- data.table(iris)
	for (j in 1:4) set(dt, i = sample(150, j * 30), j, value = NA_integer_)
	df <- as.data.frame(dt)
	df_missing <- profile_missing(df)
	expect_s3_class(df_missing, "data.frame")
	expect_equal(dim(df_missing), c(5, 3))
})

test_that("test return object name", {
	expect_equal(names(profile_missing(airquality)), c("feature", "num_missing", "pct_missing"))
})

test_that("profile_missing gives a vector the profile of one column named data (#237)", {
  out <- profile_missing(c(1, NA, 3))
  expect_s3_class(out, "data.frame")
  expect_equal(out, profile_missing(data.frame(data = c(1, NA, 3))), ignore_attr = ".internal.selfref")
  expect_identical(as.character(out$feature), "data")
  expect_identical(out$num_missing, 1L)
})
