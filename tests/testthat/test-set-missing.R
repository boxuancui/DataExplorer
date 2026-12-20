test_that("test single numerical value", {
  dt <- data.table(iris)
  for (j in 1:4) set(dt, i = sample.int(150, j * 30), j, value = NA_integer_)
  num_missing <- sum(is.na(dt))
  set_missing(dt, 10000000)
  expect_equal(sum(is.na(dt)), 0)
  expect_equal(sum(dt == 10000000), num_missing)
})

test_that("test single string value", {
  dt <- data.table(iris)
  set(dt, i = sample.int(150, 25), 5L, value = NA_character_)
  num_missing <- sum(is.na(dt))
  set_missing(dt, "unknown")
  expect_equal(sum(is.na(dt)), 0)
  expect_equal(sum(dt == "unknown"), num_missing)
})

test_that("test single value excluding columns", {
  dt <- data.table(iris)
  set(dt, i = sample.int(150, 25), 5L, value = NA_character_)
  num_missing <- sum(is.na(dt))
  set_missing(dt, "unknown", names(dt)[5L])
  expect_equal(sum(is.na(dt)), num_missing)
})

my_dt <- data.table(
  "a" = c(1, 4, NA, NA, 3, NA),
  "b" = c(1, NA, 5, 2, 3, NA),
  "c" = c(1, "abc", NA, NA, 3, NA),
  "d" = c(1, "4", NA, "def", 3, 2),
  "e" = c(1, 4, 2, 3, 3, 1)
)
my_dt2 <- copy(my_dt)

test_that("test list of both value", {
  set_missing(my_dt, list(50L, "unknown"))
  expect_equal(sum(is.na(my_dt)), 0L)
  expect_equal(sum(my_dt == 50L), 5L)
  expect_equal(sum(my_dt == "unknown"), 4L)
})

test_that("test multiple values excluding columns", {
  set_missing(my_dt2, list(50L, "unknown"), c("a", "e"))
  expect_equal(sum(is.na(my_dt2$a)), 3L)
  expect_equal(sum(my_dt2$b == 50L), 2L)
  expect_equal(sum(is.na(my_dt2$e)), 0L)
})

test_that("test list of numerical values", {
  expect_error(set_missing(my_dt, list(50, 50)))
})

test_that("test list of string values", {
  expect_error(set_missing(my_dt, list("qwerty", "uiop")))
})

test_that("test non-list", {
  expect_error(set_missing(my_dt, c(0, "qwerty")))
})

test_that("test more than two values", {
  expect_error(set_missing(my_dt, list(0, 3, 4)))
})

test_that("test non-data.table objects", {
  expect_equal(class(set_missing(airquality, 0L)), class(airquality))
  expect_equal(dim(set_missing(airquality, 0L)), dim(airquality))
  expect_equal(introduce((set_missing(airquality, 0L)))[["total_missing_values"]], 0L)
})

test_that("a character value does not claim to fill Date or logical columns (#228)", {
  dt <- data.table(d = as.Date(c("2020-01-01", NA)), l = c(NA, NA), s = c("a", NA))
  msgs <- capture_messages(expect_no_warning(set_missing(dt, "unknown")))
  expect_identical(msgs, "Column [s]: Set 1 missing values to unknown\n")
  expect_identical(dt$s, c("a", "unknown"))
  expect_identical(dt$d, as.Date(c("2020-01-01", NA)))
  expect_identical(dt$l, c(NA, NA))
})

test_that("a fractional value is not truncated into an integer column (#228)", {
  dt <- data.table(i = c(1L, NA), n = c(1, NA))
  msgs <- capture_messages(expect_no_warning(set_missing(dt, 0.5)))
  expect_identical(msgs, "Column [n]: Set 1 missing values to 0.5\n")
  expect_identical(dt$i, c(1L, NA))
  expect_identical(dt$n, c(1, 0.5))
  ## An integer-valued double fills an integer column and keeps its type
  set_missing(dt, 2)
  expect_identical(dt$i, c(1L, 2L))
})

test_that("a list of two values reports only what it set (#228)", {
  dt <- data.table(i = c(1L, NA), l = c(NA, NA), s = c("a", NA))
  msgs <- capture_messages(set_missing(dt, list(0.5, "unknown")))
  expect_identical(msgs, "Column [s]: Set 1 missing values to unknown\n")
  expect_identical(dt$i, c(1L, NA))
  expect_identical(dt$l, c(NA, NA))
})

test_that("a character value does not try to fill date-time or difftime columns (#228)", {
  t <- as.POSIXct(c("2020-01-01 10:00:00", NA), tz = "UTC")
  d <- as.difftime(c(1, NA), units = "secs")
  for (value in list("x", list(0L, "x"))) {
    dt <- data.table(t = t, d = d, s = c("a", NA))
    expect_no_warning(suppressMessages(set_missing(dt, value)))
    expect_identical(dt$t, t)
    expect_identical(dt$d, d)
    expect_identical(dt$s, c("a", "x"))
  }
})

test_that("columns with duplicated names are filled (#227)", {
  df <- setNames(data.frame(c(1L, NA), c(NA, 4L), c("x", NA)), c("a", "a", "b"))
  out <- set_missing(df, list(0L, "unknown"))
  expect_identical(names(out), c("a", "a", "b"))
  expect_identical(out[[1]], c(1L, 0L))
  expect_identical(out[[2]], c(0L, 4L))
  expect_identical(out[[3]], c("x", "unknown"))
  dt <- data.table::as.data.table(df)
  expect_message(set_missing(dt, 9L, exclude = 1L), "Column [a]: Set 1 missing values to 9", fixed = TRUE)
  expect_identical(dt[[1]], c(1L, NA))
  expect_identical(dt[[2]], c(9L, 4L))
})

test_that("the message says when a character value added a factor level (#251)", {
  dt <- data.table(f = factor(c("a", NA)), g = factor(c("z", NA)), s = c("a", NA))
  msgs <- capture_messages(set_missing(dt, "z"))
  expect_identical(msgs, c("Column [f]: Set 1 missing values to z (added as a new level)\n",
                           "Column [g]: Set 1 missing values to z\n",
                           "Column [s]: Set 1 missing values to z\n"))
  expect_identical(levels(dt$f), c("a", "z"))
  expect_identical(levels(dt$g), "z")
})
