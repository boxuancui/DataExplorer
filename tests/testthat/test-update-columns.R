test_that("test basic functionality", {
  iris_dt <- data.table(iris)
  update_columns(iris_dt, 1L, as.character)
  update_columns(iris_dt, c("Sepal.Width", "Petal.Length"), as.factor)
  update_columns(iris_dt, "Petal.Width", as.integer)
  expect_type(iris_dt[[1]], "character")
  expect_s3_class(iris_dt$Sepal.Width, "factor")
  expect_s3_class(iris_dt$Petal.Length, "factor")
  expect_type(iris_dt$Petal.Width, "integer")
  expect_s3_class(iris_dt, "data.table")
})

test_that("test non-data.table objects", {
  expect_s3_class(update_columns(iris, 1L, as.character), "data.frame")
})

test_that("unknown column names are reported, not added (#231)", {
  dt <- data.table(a = 1:2)
  expect_error(update_columns(dt, "nope", as.character), "Column(s) not found: nope", fixed = TRUE)
  expect_error(update_columns(iris, c("Species", "x", "y"), as.character), "Column(s) not found: x, y", fixed = TRUE)
  expect_identical(names(dt), "a")
})

test_that("out-of-range positions are reported (#231)", {
  dt <- data.table(a = 1:2, b = 3:4)
  expect_error(update_columns(dt, 5L, as.character), "Column(s) not found: 5", fixed = TRUE)
  expect_error(update_columns(dt, c(1, 3, 0), as.character), "Column(s) not found: 3, 0", fixed = TRUE)
  expect_error(update_columns(dt, c(-1L, NA), as.character), "Column(s) not found: -1, NA", fixed = TRUE)
  expect_identical(dt$a, 1:2)
})
