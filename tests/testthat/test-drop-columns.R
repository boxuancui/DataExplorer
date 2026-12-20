test_that("test basic functionality", {
  set.seed(1)
  dt <- data.table(sapply(setNames(letters, letters), function(x) {
    assign(x, rnorm(100))
  }))
  dt2 <- copy(dt)
  n <- nrow(dt)
  drop_columns(dt, letters[2:25])
  drop_columns(dt2, seq(2, 25))
  expect_equal(dim(dt), c(n, 2))
  expect_equal(names(dt), c("a", "z"))
  expect_equal(dim(dt2), c(n, 2))
  expect_equal(names(dt2), c("a", "z"))
})

test_that("test non-data.table objects", {
  set.seed(1)
  df <- data.frame(sapply(setNames(letters, letters), function(x) {
    assign(x, rnorm(10))
  }))
  expect_equal(class(drop_columns(df, 2:25)), class(df))
  expect_equal(names(drop_columns(df, 2:25)), c("a", "z"))
  expect_equal(dim(drop_columns(df, 2:25)), c(nrow(df), 2))
})

test_that("duplicated column names can be dropped by position (#227)", {
  df <- setNames(data.frame(1:2, 3:4), c("a", "a"))
  out <- drop_columns(df, 2L)
  expect_identical(class(out), "data.frame")
  expect_identical(names(out), "a")
  expect_identical(out$a, 1:2)
  dt <- data.table::as.data.table(df)
  drop_columns(dt, 1L)
  expect_identical(names(dt), "a")
  expect_identical(dt$a, 3:4)
})
