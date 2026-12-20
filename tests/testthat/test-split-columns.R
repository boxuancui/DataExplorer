data("diamonds", package = "ggplot2")

test_that("test data.table return object", {
  dt <- data.table(diamonds)
  dt_output <- split_columns(dt)
  expect_equal(
    names(dt_output)[order(names(dt_output))],
    c("continuous", "discrete", "num_all_missing", "num_continuous", "num_discrete")
  )
  expect_s3_class(dt_output$discrete, "data.table")
  expect_s3_class(dt_output$continuous, "data.table")
  expect_equal(
    sum(dt_output$num_discrete, dt_output$num_continuous, dt_output$num_all_missing),
    ncol(dt)
  )
})

test_that("test data.frame return object", {
  df <- data.frame(diamonds)
  df_output <- split_columns(df)
  expect_equal(
    names(df_output)[order(names(df_output))],
    c("continuous", "discrete", "num_all_missing", "num_continuous", "num_discrete")
  )
  expect_s3_class(df_output$discrete, "data.frame")
  expect_s3_class(df_output$continuous, "data.frame")
  expect_equal(
    sum(df_output$num_discrete, df_output$num_continuous, df_output$num_all_missing),
    ncol(df)
  )
})

test_that("test data.frame with all missing columns", {
  set.seed(1)
  df <- data.frame(
    "a" = letters,
    "b" = rnorm(26L),
    "c" = rep(NA_character_, 26L),
    "d" = rnorm(26L),
    "e" = rep(NA_integer_, 26L),
    "f" = LETTERS,
    "g" = rep(NA, 26L)
  )
  df_output <- split_columns(df)
  expect_equal(names(df_output$discrete), c("a", "f"))
  expect_equal(names(df_output$continuous), c("b", "d"))
  expect_equal(df_output$num_discrete, 2L)
  expect_equal(df_output$num_continuous, 2L)
  expect_equal(df_output$num_all_missing, 3L)
  expect_equal(sum(df_output$num_discrete, df_output$num_continuous, df_output$num_all_missing), ncol(df))
})

test_that("test binary categories", {
  set.seed(1)
  df <- data.frame(
    "a" = sample.int(n = 2L, size = 26L, replace = TRUE),
    "b" = rep(c(-1L, 1L), each = 13L),
    "c" = LETTERS,
    "d" = as.factor(rep(c(-1L, 1L), each = 13L)),
    "e" = letters,
    "f" = rnorm(26L),
    "g" = c(NA, rep(1:2, 12L), NA),
    "h" = rep(c(1L, NA), each = 13L)
  )
  df_output_false <- split_columns(df)
  df_output_true <- split_columns(df, binary_as_factor = TRUE)
  expect_equal(df_output_false$num_discrete, 3L)
  expect_equal(df_output_false$num_continuous, 5L)
  expect_equal(df_output_false$num_all_missing, 0L)
  expect_setequal(names(df_output_false$discrete), c("c", "d", "e"))
  expect_setequal(names(df_output_false$continuous), c("a", "b", "f", "g", "h"))
  expect_equal(df_output_true$num_discrete, 7L)
  expect_equal(df_output_true$num_continuous, 1L)
  expect_equal(df_output_true$num_all_missing, 0L)
  expect_setequal(names(df_output_true$discrete), c("a", "b", "c", "d", "e", "g", "h"))
  expect_setequal(names(df_output_true$continuous), "f")
})

test_that("all-missing columns are counted and left out of both feature types", {
  dt <- data.table(
    "a" = seq.int(10L),
    "b" = rep(NA_character_, 10L),
    "c" = rep(NA_integer_, 10L),
    "d" = as.numeric(seq.int(10L)) / 3
  )
  for (input in list(dt, as.data.frame(dt))) {
    out <- split_columns(input)
    expect_equal(out$num_all_missing, 2L)
    expect_equal(names(out$continuous), c("a", "d"))
    expect_equal(out$num_continuous, 2L)
    expect_equal(out$num_discrete, 0L)
    expect_equal(ncol(out$discrete), 0L)
  }
  ## Partly missing columns are not all-missing
  out <- split_columns(data.table("a" = c(1, NA), "b" = c(NA_character_, "x"), "c" = c(NA_real_, NA)))
  expect_equal(out$num_all_missing, 1L)
  expect_equal(names(out$continuous), "a")
  expect_equal(names(out$discrete), "b")
})
