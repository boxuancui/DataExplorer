data("diamonds", package = "ggplot2")

test_that("test return object class", {
  expect_equal(class(diamonds), class(dummify(diamonds, maxcat = 5L)))
  expect_equal(class(iris), class(dummify(iris)))
  expect_s3_class(dummify(data.table("D" = letters[1:5])), "data.table")
})

test_that("test messages and warnings", {
  expect_message(dummify(diamonds, maxcat = 5L))
  expect_silent(dummify(diamonds, maxcat = 5L, select = "cut"))
  expect_warning(dummify(iris, maxcat = 2L))
  expect_warning(dummify(airquality))
  expect_warning(dummify(iris, select = c("Sepal.Length")))
})

test_that("test feature count", {
  expect_equal(ncol(dummify(diamonds)), 27L)
  expect_equal(ncol(dummify(diamonds, maxcat = 5L)), 14L)
  expect_equal(ncol(suppressWarnings(dummify(diamonds, select = c("cut", "price")))), 14L)
  expect_equal(ncol(dummify(diamonds, maxcat = 5L, select = c("cut", "color", "clarity"))), 14L)
  expect_equal(ncol(dummify(data.table("A" = letters[1:5]))), 5L)
  expect_equal(ncol(dummify(data.table("A" = letters[1:5], "B" = letters[6:10]))), 10L)
})

test_that("test binary outcome", {
  expect_equal(max(dummify(data.table("A" = letters[1:5]))), 1L)
  expect_equal(min(dummify(data.table("A" = letters[1:5]))), 0L)
})

test_that("test continuous features", {
  expect_equal(split_columns(diamonds)$continuous, split_columns(dummify(diamonds))$continuous[, 1:7], ignore_attr = TRUE)
})

test_that("the key column does not take the name of a dummy column (#304)", {
  d <- data.frame(discrete = c("id", "x", "y", "x"), n = 1:4)
  expect_identical(c(dummify(d)), list(n = 1:4, discrete_id = c(1L, 0L, 0L, 0L), discrete_x = c(0L, 1L, 0L, 1L),
                                         discrete_y = c(0L, 0L, 1L, 0L)))
})

test_that("categories with the same syntactic name keep a column each", {
  d <- data.frame(grade = c("A-", "A+", "B", "A+"))
  expect_identical(c(dummify(d)), list(grade_A. = c(0L, 1L, 0L, 1L), grade_A..1 = c(1L, 0L, 0L, 0L), grade_B = c(0L, 0L, 1L, 0L)))
  expect_identical(c(dummify(data.frame(a = c("NA", NA)))), list(a_NA = 0:1, a_NA.1 = 1:0))
  ## UTF-8 without a mark, as read.csv(fileEncoding = "latin1") returns it
  city <- c("Montr\u00e9al", "Paris")
  Encoding(city) <- "unknown"
  expect_named(dummify(data.frame(city = city)), c("city_Montr\u00e9al", "city_Paris"))
})
