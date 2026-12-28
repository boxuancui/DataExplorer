data(diamonds, package = "ggplot2")

test_that("test normal functions", {
  set.seed(1)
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

test_that("heatmap keeps every pair of features in column order", {
  dt <- data.frame("b" = c(1, 2, 3, 4, 5), "a" = c(2, 1, 4, 3, 5), "c" = c(5, 3, 1, 2, 4))
  p <- plot_correlation(dt)
  expect_equal(axis_labels(p, "x"), c("b", "a", "c"))
  expect_equal(axis_labels(p, "y"), c("b", "a", "c"))
  ## One tile and one printed coefficient per pair
  tiles <- ggplot2::layer_data(p, 1L)
  ## The printed coefficients are the text layer, found by geom rather than position (#253)
  labels <- ggplot2::layer_data(p, which(vapply(p$layers, function(l) inherits(l$geom, "GeomText"), TRUE))[1L])
  expect_equal(nrow(tiles), 9L)
  expect_equal(nrow(labels), 9L)
  ## Coefficient of a (x = 2) against b (y = 1)
  expect_equal(as.numeric(labels$label[labels$x == 2 & labels$y == 1]), round(cor(dt$a, dt$b), 2))
})

test_that("an all-missing text column beside numbers is left out (#353)", {
  d <- data.frame(a = c(1, 2, 4), b = c(3, 1, 2), empty = NA_character_)
  expect_identical(axis_labels(plot_correlation(d), "x"), c("a", "b"))
  expect_error(plot_correlation(d["empty"]), "No continuous or discrete features found!", class = "dataexplorer_skip")
})

test_that("a warning from cor() does not print the data (#353)", {
  warning <- tryCatch(plot_correlation(data.frame(a = c(1, 2, 4), b = 1)), warning = identity)
  expect_match(conditionMessage(warning), "standard deviation is zero")
  expect_identical(deparse1(conditionCall(warning)), "cor(x = final_data)")
})
