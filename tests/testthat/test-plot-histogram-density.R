test_that("test column names containing spaces", {
  set.seed(1)
  df <- data.frame("a b" = rnorm(10), " b" = rnorm(10), "c " = rnorm(10), "d" = rnorm(10))
  expect_silent(plot_histogram(df))
  expect_silent(plot_density(df))
})

test_that("test return object", {
	histogram_list <- plot_histogram(iris)
	expect_type(histogram_list, "list")
	expect_equal(names(histogram_list), "page_1")
	expect_true(is_ggplot(histogram_list[[1]]))

	histogram_list2 <- plot_histogram(iris, nrow = 1L, ncol = 1L)
	expect_type(histogram_list2, "list")
	expect_equal(names(histogram_list2), c("page_1", "page_2", "page_3", "page_4"))
	expect_true(all(vapply(histogram_list2, is_ggplot, TRUE)))

	density_list <- plot_density(iris)
	expect_type(density_list, "list")
	expect_equal(names(density_list), "page_1")
	expect_true(is_ggplot(density_list[[1]]))

	density_list2 <- plot_density(iris, nrow = 1L, ncol = 1L)
	expect_type(density_list2, "list")
	expect_equal(names(density_list2), c("page_1", "page_2", "page_3", "page_4"))
	expect_true(all(vapply(density_list2, is_ggplot, TRUE)))
})

test_that("test binary categories and error messages", {
  set.seed(1)
  df <- sample.int(n = 2L, size = 26L, replace = TRUE)
  expect_silent(plot_histogram(sample.int(n = 2L, size = 26L, replace = TRUE), binary_as_factor = FALSE))
  expect_error(plot_histogram(sample.int(n = 2L, size = 26L, replace = TRUE)))
  expect_silent(plot_density(sample.int(n = 2L, size = 26L, replace = TRUE), binary_as_factor = FALSE))
  expect_error(plot_density(sample.int(n = 2L, size = 26L, replace = TRUE)))
})

test_that("test by argument for plot_histogram and plot_density", {
  expect_silent(plot_histogram(iris, by = "Species", ncol = 2L))
  expect_silent(plot_density(iris, by = "Species", ncol = 2L))
  expect_error(plot_histogram(iris, by = "Nonexistent"))
  expect_error(plot_density(iris, by = "Nonexistent"))
})

test_that("a constant `by` is one group (#226)", {
  p <- plot_histogram(data.frame(x = rep(1, 5), y = 1:5), by = "x")
  expect_identical(levels(p[[1]]$data$by_f), "[1,1]")
  p2 <- plot_density(data.frame(t = rep(as.POSIXct("2020-01-01 10:00", tz = "UTC"), 5), y = 1:5), by = "t")
  expect_length(levels(p2[[1]]$data$by_f), 1L)
})
