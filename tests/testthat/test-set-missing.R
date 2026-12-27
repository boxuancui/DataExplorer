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
  expect_identical(msgs, c("Column [n]: Set 1 missing values to 0.5\n",
                           "Not filled, since integer columns cannot hold 0.5: i (1 missing). Give a whole number, or make them numeric first.\n"))
  expect_identical(dt$i, c(1L, NA))
  expect_identical(dt$n, c(1, 0.5))
  ## An integer-valued double fills an integer column and keeps its type
  set_missing(dt, 2)
  expect_identical(dt$i, c(1L, 2L))
})

test_that("a list of two values reports only what it set (#228)", {
  dt <- data.table(i = c(1L, NA), l = c(NA, NA), s = c("a", NA))
  msgs <- capture_messages(set_missing(dt, list(0.5, "unknown")))
  expect_identical(msgs, c("Column [s]: Set 1 missing values to unknown\n",
                           "Not filled, since integer columns cannot hold 0.5: i (1 missing). Give a whole number, or make them numeric first.\n"))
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

test_that("one message names every column a value of its kind did not fill (#353)", {
  value <- mean(airquality$Ozone, na.rm = TRUE)
  msgs <- capture_messages(expect_no_warning(out <- set_missing(airquality, value)))
  expect_identical(msgs, paste0("Not filled, since integer columns cannot hold ", value,
                                ": Ozone (37 missing), Solar.R (7 missing). Give a whole number, or make them numeric first.\n"))
  expect_identical(c(out), c(airquality))
  ## Excluded columns, and columns without missing values, are not named
  expect_no_message(set_missing(airquality, 0.5, exclude = c("Ozone", "Solar.R")))
  expect_message(set_missing(data.frame(i = c(1L, NA)), 3e9), "integer columns cannot hold 3e+09", fixed = TRUE)
})

test_that("a logical value leaves text missing, and says so (#353)", {
  dt <- data.table(s = c("a", NA), f = factor(c(NA, "b")), l = c(TRUE, NA), d = as.Date(c(NA, "2020-01-01")))
  msgs <- capture_messages(set_missing(dt, FALSE))
  expect_identical(msgs, c("Column [l]: Set 1 missing values to FALSE\n",
                           "Not filled, since FALSE is logical: s (1 missing), f (1 missing). To fill text, give \"FALSE\" as text.\n"))
  expect_identical(dt$l, c(TRUE, FALSE))
  expect_identical(dt$s, c("a", NA))
})

test_that("date-time and difftime values fill columns of their type (#353)", {
  t <- as.POSIXct(c("2020-01-01 10:00:00", NA), tz = "UTC")
  value <- as.POSIXct("2000-01-01 12:30:00", tz = "UTC")
  for (v in list(value, as.POSIXlt(value), list(value))) {
    dt <- data.table(t = t, d = as.Date(c("2020-01-01", NA)))
    msgs <- capture_messages(expect_no_warning(set_missing(dt, v)))
    expect_identical(dt$t, c(t[1], value))
    expect_identical(msgs, c("Column [t]: Set 1 missing values to 2000-01-01 12:30:00\n",
                             "Not filled, since 2000-01-01 12:30:00 is a date-time: d (1 missing). To fill dates, give a Date.\n"))
  }
  dt <- data.table(t = t, d = as.Date(c("2020-01-01", NA)))
  expect_message(set_missing(dt, as.Date("2000-01-01")),
                 "Not filled, since 2000-01-01 is a date: t (1 missing). To fill date-times, give a POSIXct.", fixed = TRUE)
  expect_identical(dt$d, as.Date(c("2020-01-01", "2000-01-01")))
  ## A difference in time is converted to the units of each column
  dt <- data.table(m = as.difftime(c(1, NA), units = "mins"), h = as.difftime(c(NA, 2), units = "hours"), n = c(1, NA))
  msgs <- capture_messages(expect_no_warning(set_missing(dt, as.difftime(90, units = "mins"))))
  expect_identical(dt$m, as.difftime(c(1, 90), units = "mins"))
  expect_identical(dt$h, as.difftime(c(1.5, 2), units = "hours"))
  expect_identical(dt$n, c(1, NA))
  expect_identical(msgs, c("Column [m]: Set 1 missing values to 90 mins\n", "Column [h]: Set 1 missing values to 1.5 hours\n"))
  ## Nor is it truncated when the column is stored as whole numbers
  hours <- structure(c(NA, 2L), units = "hours", class = "difftime")
  dt <- data.table(h = hours)
  expect_message(set_missing(dt, as.difftime(90, units = "mins")), "cannot hold 1.5 hours: h (1 missing)", fixed = TRUE)
  expect_identical(dt$h, hours)
})

test_that("a factor is read as its label, and a list of one as its value (#353)", {
  for (v in list(factor("u"), list("u"), list(factor("u", levels = c("z", "u"))))) {
    out <- suppressMessages(set_missing(data.frame(s = c("a", NA), f = factor(c("b", NA))), v))
    expect_identical(out$s, c("a", "u"))
    expect_identical(as.character(out$f), c("b", "u"))
  }
  out <- suppressMessages(set_missing(data.frame(n = c(1.5, NA), s = c("a", NA)), list(0)))
  expect_identical(c(out), list(n = c(1.5, 0), s = c("a", NA)))
  out <- suppressMessages(set_missing(data.frame(n = c(1.5, NA), s = c("a", NA)), list(factor("u"), 0)))
  expect_identical(c(out), list(n = c(1.5, 0), s = c("a", "u")))
})

test_that("integer64 columns take whole numbers only (#353)", {
  skip_if_not_installed("bit64")
  dt <- data.table(a = bit64::as.integer64(c(1, NA, 3)))
  msgs <- capture_messages(expect_no_warning(set_missing(dt, 0.5)))
  expect_match(msgs, "integer columns cannot hold 0.5: a (1 missing)", fixed = TRUE)
  expect_identical(is.na(dt$a), c(FALSE, TRUE, FALSE))
  suppressMessages(set_missing(dt, 3e9))
  expect_identical(as.character(dt$a), c("1", "3000000000", "3"))
})

test_that("a character value fills list columns of text, and names other list columns (#353)", {
  dt <- data.table(l = list("a", NA, c("b", "c")), m = list(1, NA, "b"), s = c("a", NA, "b"))
  msgs <- capture_messages(set_missing(dt, "u"))
  expect_identical(dt$l, list("a", "u", c("b", "c")))
  expect_identical(dt$m, list(1, NA, "b"))
  expect_identical(msgs, c("Column [l]: Set 1 missing values to u\n", "Column [s]: Set 1 missing values to u\n",
                           "Not filled, since these list columns do not hold only text: m (1 missing).\n"))
  dt <- data.table(z = c(1i, NA))
  suppressMessages(set_missing(dt, 2i))
  expect_identical(dt$z, c(1i, 2i))
})

test_that("a missing value fills nothing, and says so (#353)", {
  d <- data.frame(s = c("a", NA), i = c(1L, NA), x = c(1.5, NA), l = c(TRUE, NA))
  for (value in list(NA, NA_real_, NA_character_, NaN, as.Date(NA))) {
    msgs <- capture_messages(out <- set_missing(d, value))
    expect_identical(msgs, paste0("Nothing is filled with ", value, ", since it is a missing value.\n"))
    expect_identical(c(out), c(d))
  }
  msgs <- capture_messages(out <- set_missing(d, list(0L, NA)))
  expect_identical(msgs[3L], "Nothing is filled with NA, since it is a missing value.\n")
  expect_identical(out$x, c(1.5, 0))
})
