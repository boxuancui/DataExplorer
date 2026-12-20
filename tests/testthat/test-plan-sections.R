## The report's sections, in order: chunk label and heading of each
plan_headings <- function(...) lapply(.plan_sections(...), "[", c("id", "heading"))

with_by_config <- configure_report(
  plot_bar_args = list(with = "Sepal.Length"),
  plot_qq_args = list(by = "Species"),
  plot_boxplot_args = list(by = "Species"),
  plot_scatterplot_args = list(by = "Species")
)

test_that("plan: iris without y", {
  expect_snapshot_value(plan_headings(iris, NULL, configure_report()))
})

test_that("plan: iris with y = Species", {
  expect_snapshot_value(plan_headings(iris, "Species", configure_report()))
})

test_that("plan: iris with y = Sepal.Length", {
  expect_snapshot_value(plan_headings(iris, "Sepal.Length", configure_report()))
})

test_that("plan: airquality with y = Ozone", {
  expect_snapshot_value(plan_headings(airquality, "Ozone", configure_report()))
})

test_that("plan: `with` and `by` without y", {
  expect_snapshot_value(plan_headings(iris, NULL, with_by_config))
})

test_that("plan: `with` and `by` with y = Species", {
  expect_snapshot_value(plan_headings(iris, "Species", with_by_config))
})

test_that("sections carry a heading level and the call drawing them", {
  plan <- .plan_sections(iris, "Species", configure_report())
  for (section in plan) {
    expect_named(section, c("id", "heading", "level", "fun", "args"))
    expect_true(section$level %in% c(3L, 4L))
    expect_true(is.null(section$fun) || exists(section$fun, mode = "function"))
    expect_true(is.list(section$args))
  }
  ids <- vapply(plan, "[[", "", "id")
  expect_false(anyDuplicated(ids) > 0)
  ## Arguments are what the report passes: the data, y as `by`, and the configured arguments
  histogram <- plan[[which(ids == "plot_response_histogram")]]
  expect_identical(histogram$fun, "plot_histogram")
  expect_identical(histogram$args$by, "Species")
  expect_identical(histogram$args$ggtheme, quote(theme_gray()))
  expect_equal(as.data.frame(histogram$args$data), iris)
  ## Principal components leave y out and use complete rows only
  prcomp <- plan[[which(ids == "principal_component_analysis")]]
  expect_identical(names(prcomp$args$data), setdiff(names(iris), "Species"))
})

test_that("sections broken down by a feature drop that feature's own `by` or `with`", {
  plan <- .plan_sections(iris, NULL, with_by_config)
  ids <- vapply(plan, "[[", "", "id")
  args <- function(id) plan[[which(ids == id)]]$args
  expect_identical(args("plot_with_bar")$with, "Sepal.Length")
  expect_null(args("plot_frequency_bar")$with)
  expect_identical(args("plot_by_qq")$by, "Species")
  expect_null(args("plot_normal_qq")$by)
  expect_identical(args("plot_by_boxplot")$by, "Species")
})

test_that("skipped analyses say why", {
  plan <- .plan_sections(data.frame(a = seq.int(5L), b = rep(NA, 5L)), NULL,
                         list(plot_correlation = list(), plot_prcomp = list()))
  expect_identical(vapply(plan, "[[", "", "fun"), c("message", "message"))
  expect_identical(plan[[1]]$args, list("Insufficient complete rows! Skipping correlation analysis."))
  expect_identical(plan[[2]]$args, list("Insufficient complete rows! Skipping principal component analysis."))
})

test_that("a configuration missing sections or with unknown names plans only the known sections it has", {
  expect_identical(
    plan_headings(iris, NULL, list(plot_histogram = list(), not_a_section = list(1))),
    list(
      list(id = "univariate_distribution_header", heading = "Univariate Distribution"),
      list(id = "plot_histogram", heading = "Histogram")
    )
  )
  expect_identical(.plan_sections(iris, "Species", list()), list())
})

test_that("binary numbers do not count as continuous where the plot treats them as discrete (#223)", {
  set.seed(1)
  binary <- data.frame(y = rnorm(20), a = rep(0:1, 10), b = rep(c(1, 0), 10), g = rep(c("u", "v"), 10))
  ids <- vapply(.plan_sections(binary, "y", configure_report(add_plot_density = TRUE)), "[[", "", "id")
  ## Histograms, densities and boxplots treat a and b as discrete, so nothing else is left to break down by y
  expect_false(any(c("plot_response_histogram", "plot_response_density", "plot_response_boxplot") %in% ids))
  ## QQ plots treat them as continuous
  expect_true("plot_response_qq" %in% ids)
  ## Unless the configuration says otherwise
  config <- configure_report(plot_histogram_args = list(binary_as_factor = FALSE))
  expect_true("plot_response_histogram" %in% vapply(.plan_sections(binary, "y", config), "[[", "", "id"))
  ## With only binary numbers, there is no histogram at all
  ids <- vapply(.plan_sections(binary[c("a", "b", "g")], NULL, configure_report()), "[[", "", "id")
  expect_false("plot_histogram" %in% ids)
  expect_true("plot_normal_qq" %in% ids)
})

test_that("nothing is broken down by a number or date without values", {
  data <- data.frame(a = rnorm(10), b = rnorm(10), g = rep(c("u", "v"), 5), y = NA_real_, d = as.Date(NA))
  for (y in c("y", "d")) {
    ids <- vapply(.plan_sections(data, y, configure_report()), "[[", "", "id")
    expect_false(any(c("plot_response_histogram", "plot_response_qq", "plot_response_boxplot", "plot_response_bar") %in% ids))
    expect_true("plot_response_scatterplot" %in% ids)
  }
})
