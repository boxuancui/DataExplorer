context("internal")

test_that(".ignoreCat", {
  suppressWarnings(RNGversion("3.5.0"))
  set.seed(1)
  dt <- data.table(
    "a" = as.factor(rep(1, 10)),
    "b" = as.factor(sample.int(2, 10, replace = TRUE)),
    "c" = as.factor(sample.int(5, 10, replace = TRUE)),
    "d" = as.factor(sample.int(10))
  )
  expect_equal(as.numeric(.ignoreCat(dt, 0)), c(1L, 2L, 5L, 10L))
  expect_equal(as.numeric(.ignoreCat(dt, 1)), c(2L, 5L, 10L))
  expect_equal(as.numeric(.ignoreCat(dt, 2)), c(5L, 10L))
  expect_equal(as.numeric(.ignoreCat(dt, 5)), 10L)
  expect_equal(names(.ignoreCat(dt, 0)), letters[1L:4L])
  expect_equal(names(.ignoreCat(dt, 1)), letters[2L:4L])
  expect_equal(names(.ignoreCat(dt, 2)), letters[3L:4L])
  expect_equal(names(.ignoreCat(dt, 5)), letters[4L])
})

test_that(".getAllMissing", {
  dt <- data.table(
    "a" = seq.int(10L),
    "b" = rep(NA_character_, 10L),
    "c" = rep(NA_integer_, 10L),
    "d" = rnorm(10L)
  )
  expect_equal(
    .getAllMissing(dt),
    c("a" = FALSE, "b" = TRUE, "c" = TRUE, "d" = FALSE))
})

test_that(".getPageLayout", {
	expect_equal(.getPageLayout(2, 2, 6), list("Page 1" = seq.int(4L), "Page 2" = c(5L, 6L)))
	expect_equal(.getPageLayout(3, 3, 6), list("Page 1" = seq.int(6L)))
})

test_that(".groupBy", {
  ## Numeric: 5 equal ranges, as before
  expect_identical(levels(.groupBy(c(0, 10, 20, 100))), c("[0,20]", "(20,40]", "(40,60]", "(60,80]", "(80,100]"))
  ## Discrete: unchanged
  expect_identical(.groupBy(c("a", "b")), c("a", "b"))
  expect_identical(.groupBy(factor(c("a", "b"))), factor(c("a", "b")))
  ## Date: 5 equal time periods labelled with dates; nothing dropped except NA
  d <- as.Date("2025-01-01") + c(0, 30, 100, 200, 364, NA)
  g <- .groupBy(d)
  expect_s3_class(g, "factor")
  expect_identical(nlevels(g), 5L)
  expect_identical(levels(g)[c(1, 5)], c("[2025-01-01,2025-03-14]", "(2025-10-19,2025-12-31]"))
  expect_identical(as.integer(g), c(1L, 1L, 2L, 3L, 5L, NA))
  ## Date-time
  t <- as.POSIXct("2025-01-01", tz = "UTC") + c(0, 1e5, 5e6, 3e7, NA)
  gt <- .groupBy(t)
  expect_identical(nlevels(gt), 5L)
  expect_identical(as.integer(gt), c(1L, 1L, 1L, 5L, NA))
  expect_match(levels(gt)[1], "^\\[2025-01-01")
})
