## Safety net: fingerprints of every chart (see helper-fingerprint.R), recorded on the code as it stands,
## so that a refactor can prove no chart changed. Snapshots are skipped on CRAN by testthat.
skip_if(packageVersion("ggplot2") < "4.0.0")
skip_if_not_installed("jsonlite")
library(ggplot2)

D <- snap_data()
all_ds <- names(D)
S <- function(data, ...) list(data = data, args = list(...))
each <- function(ds = all_ds) stats::setNames(lapply(ds, S), ds)
style <- list(title = "T", ggtheme = theme_bw(), theme_config = list(legend.position = "none"))
with_style <- function(data, ...) do.call(S, c(list(data, ...), style))

## Fingerprint `fun` over every case, returning one named list
snap_cases <- function(fun, cases) {
  fun <- match.fun(fun)
  lapply(cases, function(case) snap_plots(do.call(fun, c(list(D[[case$data]]), case$args))))
}

## Combinations left out because they error on today's code:
##   plot_bar: airquality, allna, single (no discrete features); iris with by = "Species" and dates/spaces with a discrete `by`
##     (their only discrete feature: "No features left to plot after removing `Species`", #226); `by` a continuous column;
##     maxcat = 3 on diamonds (nothing left to plot)
##   plot_boxplot / plot_scatterplot: dates as the continuous `by`, and binary for plot_boxplot ("No features left to
##     plot after removing `amount`", #226)
##   plot_boxplot / plot_scatterplot: spaces with by = "a b", its only continuous column (the same error, #226; boxplot
##     plotted "a.b" against itself until #222, and scatterplot the discrete g as text until #220)
##   plot_prcomp: airquality (missing values), and the datasets with no usable columns
## The #226 errors are pinned by tests of plot_bar, plot_boxplot and plot_scatterplot.
test_that("plot_intro is unchanged", {
  skip_unless_snapshot_platform()
  expect_snapshot_value(snap_cases("plot_intro", c(each(), list(styled = with_style("iris")))), style = "json2")
})

test_that("plot_missing is unchanged", {
  skip_unless_snapshot_platform()
  cases <- c(each(), list(
    `airquality-missing_only` = S("airquality", missing_only = TRUE),
    `airquality-group` = S("airquality", group = list(A = 0.1, B = 1)),
    `allna-missing_only` = S("allna", missing_only = TRUE),
    `airquality-styled` = with_style("airquality")
  ))
  expect_snapshot_value(snap_cases("plot_missing", cases), style = "json2")
})

test_that("plot_bar is unchanged", {
  skip_unless_snapshot_platform()
  cases <- c(each(setdiff(all_ds, c("airquality", "allna", "single"))), list(
    `diamonds-by-discrete` = S("diamonds", by = "cut"),
    `dates-by-date` = S("dates", by = "signup"),
    `diamonds-with` = S("diamonds", with = "price"),
    `diamonds-order_bar` = S("diamonds", order_bar = FALSE),
    `diamonds-maxcat` = S("diamonds", maxcat = 5),
    `diamonds-paging` = S("diamonds", nrow = 1, ncol = 2),
    `diamonds-styled` = with_style("diamonds")
  ))
  expect_snapshot_value(snap_cases("plot_bar", cases), style = "json2")
})

hist_cases <- c(each(), list(
  `iris-by-discrete` = S("iris", by = "Species"),
  `dates-by-discrete` = S("dates", by = "plan"),
  `dates-by-date` = S("dates", by = "signup"),
  `mtcars-by-continuous` = S("mtcars", by = "cyl"),
  `iris-log10` = S("iris", scale_x = "log10"),
  `iris-paging` = S("iris", nrow = 1, ncol = 2),
  `iris-styled` = with_style("iris")
))

test_that("plot_histogram is unchanged", {
  skip_unless_snapshot_platform()
  expect_snapshot_value(snap_cases("plot_histogram", hist_cases), style = "json2")
})

test_that("plot_density is unchanged", {
  skip_unless_snapshot_platform()
  ## diamonds is left out: its 7 curves of 512 points each make the snapshot large and are covered by the other datasets
  expect_snapshot_value(snap_cases("plot_density", hist_cases[names(hist_cases) != "diamonds"]), style = "json2")
})

xy_cases <- function(scale_arg) {
  list(
    `iris-by-continuous` = S("iris", by = "Sepal.Length"),
    `airquality-by-continuous` = S("airquality", by = "Ozone"),
    `diamonds-by-continuous` = S("diamonds", by = "price"),
    `mtcars-by-continuous` = S("mtcars", by = "mpg"),
    `spaces-by-continuous` = S("spaces", by = "a b"),
    `dates-by-date` = S("dates", by = "signup"),
    `iris-by-discrete` = S("iris", by = "Species"),
    `diamonds-by-discrete` = S("diamonds", by = "cut"),
    `iris-log10` = do.call(S, c(list("iris", by = "Sepal.Length"), stats::setNames(list("log10"), scale_arg))),
    `iris-paging` = S("iris", by = "Sepal.Length", nrow = 1, ncol = 2),
    `iris-styled` = with_style("iris", by = "Sepal.Length")
  )
}

test_that("plot_boxplot is unchanged", {
  skip_unless_snapshot_platform()
  cases <- xy_cases("scale_y")
  expect_snapshot_value(snap_cases("plot_boxplot", cases[names(cases) != "spaces-by-continuous"]), style = "json2")
})

test_that("plot_scatterplot is unchanged", {
  skip_unless_snapshot_platform()
  cases <- xy_cases("scale_x")
  expect_snapshot_value(snap_cases("plot_scatterplot", cases[names(cases) != "spaces-by-continuous"]), style = "json2")
})

test_that("plot_qq is unchanged", {
  skip_unless_snapshot_platform()
  cases <- c(each(), list(
    `iris-by-discrete` = S("iris", by = "Species"),
    `dates-by-discrete` = S("dates", by = "plan"),
    `dates-by-date` = S("dates", by = "signup"),
    `iris-paging` = S("iris", nrow = 1, ncol = 2),
    `iris-styled` = with_style("iris")
  ))
  expect_snapshot_value(snap_cases("plot_qq", cases), style = "json2")
})

test_that("plot_correlation is unchanged", {
  skip_unless_snapshot_platform()
  cases <- c(each(), list(
    `diamonds-discrete` = S("diamonds", type = "d"),
    `diamonds-continuous` = S("diamonds", type = "c"),
    `diamonds-maxcat` = S("diamonds", maxcat = 3),
    `iris-styled` = with_style("iris")
  ))
  expect_snapshot_value(snap_cases("plot_correlation", cases), style = "json2")
})

test_that("plot_prcomp is unchanged", {
  skip_unless_snapshot_platform()
  cases <- c(each(c("iris", "diamonds", "mtcars", "spaces")), list(
    `iris-variance_cap` = S("iris", variance_cap = 0.9),
    `diamonds-maxcat` = S("diamonds", maxcat = 3),
    `iris-paging` = S("iris", nrow = 1, ncol = 2),
    `iris-styled` = with_style("iris")
  ))
  expect_snapshot_value(snap_cases("plot_prcomp", cases), style = "json2")
})

## The numbers behind the charts
test_that("introduce, profile_missing and split_columns are unchanged", {
  skip_unless_snapshot_platform()
  for (f in c("introduce", "profile_missing")) {
    expect_snapshot_value(lapply(D, function(x) snap_df(get(f)(x))), style = "json2")
  }
  expect_snapshot_value(lapply(D, function(x) lapply(split_columns(x), function(df) layer_summary(as.data.frame(df)))), style = "json2")
})

test_that("dummify is unchanged", {
  skip_unless_snapshot_platform()
  expect_snapshot_value(list(iris = layer_summary(dummify(iris)), dates = layer_summary(as.data.frame(dummify(snap_d)))), style = "json2")
})

test_that("plot_str is unchanged", {
  skip_unless_snapshot_platform()
  nested <- list(a = list(b = 1, c = list(d = "x", e = 1:3)), f = letters)
  expect_snapshot_value(list(
    iris = plot_str(iris, print_network = FALSE),
    airquality = plot_str(airquality, print_network = FALSE),
    nested = plot_str(nested, print_network = FALSE),
    nested_level1 = plot_str(nested, max_level = 1, print_network = FALSE)
  ), style = "json2")
})
