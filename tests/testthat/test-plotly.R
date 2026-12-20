test_that("plotly = TRUE runs when plotly package is installed", {
  skip_if_not_installed("plotly")

  # Multiple-panel plots return list of ggplots (unchanged structure when plotly = TRUE)
  expect_silent(plot_bar(iris, plotly = TRUE))
  out_bar <- plot_bar(iris, plotly = TRUE)
  expect_type(out_bar, "list")
  expect_true(length(out_bar) >= 1L)

  expect_silent(plot_histogram(iris, ncol = 2L, plotly = TRUE))
  out_hist <- plot_histogram(iris, ncol = 2L, plotly = TRUE)
  expect_type(out_hist, "list")
  expect_true(all(vapply(out_hist, is_ggplot, TRUE)))

  expect_silent(plot_density(iris, ncol = 2L, plotly = TRUE))
  out_dens <- plot_density(iris, ncol = 2L, plotly = TRUE)
  expect_type(out_dens, "list")
  expect_true(all(vapply(out_dens, is_ggplot, TRUE)))

  # Single-panel plots
  expect_silent(plot_missing(airquality, plotly = TRUE))
  out_miss <- plot_missing(airquality, plotly = TRUE)
  expect_true(is_ggplot(out_miss))

  expect_silent(plot_intro(iris, plotly = TRUE))
  out_intro <- plot_intro(iris, plotly = TRUE)
  expect_true(is_ggplot(out_intro))

  expect_silent(plot_correlation(iris, plotly = TRUE))
  out_cor <- plot_correlation(iris, plotly = TRUE)
  expect_true(is_ggplot(out_cor))
})

test_that("plotly = TRUE with plot_boxplot and plot_qq when plotly is installed", {
  skip_if_not_installed("plotly")

  expect_silent(plot_boxplot(iris, by = "Species", ncol = 2L, plotly = TRUE))
  out_box <- plot_boxplot(iris, by = "Species", ncol = 2L, plotly = TRUE)
  expect_type(out_box, "list")
  expect_true(all(vapply(out_box, is_ggplot, TRUE)))

  expect_silent(out_qq <- plot_qq(iris, ncol = 2L, plotly = TRUE))
  expect_type(out_qq, "list")
  expect_true(all(vapply(out_qq, is_ggplot, TRUE)))
})

test_that("plot_qq(plotly = TRUE) gives an interactive QQ plot with its lines (#239)", {
  skip_if_not_installed("plotly")
  trace_modes <- function(p) {
    built <- plotly::plotly_build(suppressWarnings(plotly::ggplotly(p)))
    vapply(built$x$data, function(trace) trace$mode, "")
  }
  expect_silent(out <- plot_qq(iris, plotly = TRUE))
  ## One panel per feature, each with its points and its QQ line
  expect_identical(sort(trace_modes(out[[1]])), rep(c("lines", "markers"), each = 4L))
  expect_silent(out_by <- plot_qq(iris, by = "Species", plotly = TRUE))
  expect_identical(sort(trace_modes(out_by[[1]])), rep(c("lines", "markers"), each = 12L))
  ## The line is drawn as a path for plotly only, and a geom given in geom_qq_line_args is kept
  expect_s3_class(out[[1]]$layers[[2]]$geom, "GeomPath")
  expect_s3_class(plot_qq(iris)[[1]]$layers[[2]]$geom, "GeomAbline")
  out_line <- plot_qq(iris, geom_qq_line_args = list(geom = "line"), plotly = TRUE)
  expect_s3_class(out_line[[1]]$layers[[2]]$geom, "GeomLine")
})

test_that("plotly = TRUE throws informative error when plotly is not installed", {
  skip_if(requireNamespace("plotly", quietly = TRUE), "plotly package is installed")
  expect_error(plot_bar(iris, plotly = TRUE), "plotly", fixed = TRUE)
  expect_error(plot_missing(airquality, plotly = TRUE), "plotly", fixed = TRUE)
})

test_that("plotly = FALSE is default and unchanged behavior", {
  # Regression: default remains static ggplot
  out_bar <- plot_bar(iris)
  expect_type(out_bar, "list")
  expect_true(is_ggplot(out_bar[[1]]))

  out_miss <- plot_missing(airquality)
  expect_true(is_ggplot(out_miss))

  out_intro <- plot_intro(iris)
  expect_true(is_ggplot(out_intro))
})

test_that("plotly = TRUE keeps calendar labels on date pages", {
  skip_if_not_installed("plotly")
  n <- 300
  d <- data.frame(
    amount = seq_len(n) %% 17,
    signup = as.Date("2025-01-01") + seq_len(n) - 1,
    ts = as.POSIXct("2025-01-01", tz = "UTC") + (seq_len(n) - 1) * 3600
  )
  for (fun in list(plot_histogram, plot_density)) {
    expect_silent(p <- fun(d, plotly = TRUE))
    for (page in c("page_2", "page_3")) {
      built <- plotly::plotly_build(suppressWarnings(plotly::ggplotly(p[[page]])))
      tick_text <- built$x$layout$xaxis$ticktext
      expect_true(length(tick_text) > 0)
      expect_false(any(grepl("^[-0-9.e+]+$", tick_text)))
    }
  }
})
