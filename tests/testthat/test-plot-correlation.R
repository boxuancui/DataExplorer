context("plot correlation heatmap")
data(diamonds, package = "ggplot2")

test_that("test normal functions", {
  expect_silent(plot_correlation(data.frame("a" = rnorm(10))))
  expect_silent(plot_correlation(data.frame("a" = rnorm(10), "b" = rnorm(10))))
  expect_silent(plot_correlation(data.frame("a" = rnorm(10), "b" = rnorm(10)), type = "c"))
})

test_that("test maximum categories for discrete features", {
  expect_message(plot_correlation(diamonds, type = "d", maxcat = 5))
  expect_silent(plot_correlation(iris, type = "d"))
})

test_that("test error messages", {
  expect_error(plot_correlation(split_columns(iris)$continuous, type = "d"))
  expect_error(plot_correlation(split_columns(iris)$discrete, type = "c"))
})

test_that("test return object", {
	plot_obj <- plot_correlation(iris)
	expect_true(is_ggplot(plot_obj))
})

test_that("heatmap data keeps every pair of features in column order", {
  dt <- data.frame("b" = c(1, 2, 3, 4, 5), "a" = c(2, 1, 4, 3, 5), "c" = c(5, 3, 1, 2, 4))
  plot_data <- plot_correlation(dt)$data
  expect_equal(levels(plot_data$Var1), c("b", "a", "c"))
  expect_equal(levels(plot_data$Var2), c("b", "a", "c"))
  expect_equal(nrow(plot_data), 9L)
  expect_equal(plot_data$value[plot_data$Var1 == "a" & plot_data$Var2 == "b"], cor(dt$a, dt$b))
})
