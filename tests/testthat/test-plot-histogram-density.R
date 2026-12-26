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

test_that("a `by` that is not a column stops with a clear message (#251)", {
  for (fun in list(plot_histogram, plot_density)) {
    err <- tryCatch(fun(iris, by = "misspelt"), error = identity)
    expect_identical(conditionMessage(err), "`by` is not a column: misspelt")
    expect_null(conditionCall(err))
    expect_false(inherits(err, "dataexplorer_skip"))
  }
})

test_that("a constant numeric `by` is labelled like the other groups (#251)", {
  d <- data.frame(x = c(1, 2, 3), k = 2.123456789)
  expect_identical(levels(DataExplorer:::.groupBy(d$k)), "[2.12,2.12]")
  expect_identical(levels(DataExplorer:::.groupBy(c(1234567.891, NA))), "[1.23e+06,1.23e+06]")
  expect_identical(levels(DataExplorer:::.groupBy(c(2.5, 2.5))), "[2.5,2.5]")
  expect_identical(levels(DataExplorer:::.groupBy(c(123456L, 123456L))), levels(DataExplorer:::.groupBy(c(123456, 123456))))
  expect_identical(levels(DataExplorer:::.groupBy(as.Date(c("2025-01-01", "2025-01-01")))), "[2025-01-01,2025-01-01]")
})

test_that("geom arguments replace the defaults with a `by` (#353)", {
  alpha <- function(p) unique(ggplot2::layer_data(p[[1]])$alpha)
  p <- expect_no_warning(plot_histogram(iris, by = "Species", geom_histogram_args = list(alpha = 0.1, position = "stack", bins = 10L)))
  expect_identical(alpha(p), 0.1)
  expect_s3_class(p[[1]]$layers[[1]]$position, "PositionStack")
  ## The other defaults stay
  p <- plot_histogram(iris, by = "Species", geom_histogram_args = list(bins = 10L))
  expect_identical(alpha(p), 0.5)
  expect_s3_class(p[[1]]$layers[[1]]$position, "PositionIdentity")
  expect_warning(plot_density(airquality, geom_density_args = list(na.rm = FALSE)), "non-finite")
})

test_that("dates without a density leave their panels empty (#353)", {
  days <- as.Date("2020-01-01") + c(0, 31, 60)
  d <- data.frame(day = days, late = c(days[1:2], NA), m = c("a", "b", "a"))
  for (data in list(d, transform(d, m = c("a", "b", "c")), transform(d, day = as.POSIXct(day), late = as.POSIXct(late)), d[2L, ])) {
    suppressWarnings({
      p <- plot_density(data, by = "m")
      expect_identical(facet_names(p), list(page_1 = c("day", "late")))
      drawn <- ggplot2::layer_data(p[[1]])
    })
    ## Only the first panel has a group of two dates
    expect_identical(sum(is.finite(drawn$density)) > 0L, identical(data$m, d$m))
  }
})

test_that("values too large to bin are left out with a warning (#353)", {
  d <- data.frame(size = c(-1e308, 1, 2, 3, NA), y = c(1.5, 2, 3, 4, 5))
  for (fun in list(plot_histogram, plot_density)) {
    expect_warning(p <- fun(d), "Values beyond 1e+307 are too large to draw and are left out: size", fixed = TRUE)
    drawn <- ggplot2::layer_data(p[[1]])
    expect_true(all(abs(drawn$x[drawn$PANEL == 1]) < 10))
    expect_warning(fun(d["size"][1, , drop = FALSE], binary_as_factor = FALSE), "are left out: size")
  }
  ## They fit on a log scale
  expect_no_warning(plot_histogram(data.frame(size = c(1e308, 1, 2, 3)), scale_x = "log10"))
})
