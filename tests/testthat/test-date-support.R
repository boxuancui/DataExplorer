context("date support")

## Facet labels of each page, in display order
facet_names <- function(plots) {
  lapply(plots, function(plot) {
    as.character(ggplot2::ggplot_build(plot)$layout$layout$variable)
  })
}
x_scale <- function(plot) ggplot2::ggplot_build(plot)$layout$panel_scales_x[[1]]

n <- 300
d <- data.frame(
  amount = seq_len(n) %% 17,
  plan = rep(c("free", "pro", "team"), n / 3),
  signup = as.Date("2025-01-01") + seq_len(n) - 1,
  month = as.Date(sprintf("2025-%02d-01", rep(1:12, 25))),
  ts = as.POSIXct("2025-01-01", tz = "UTC") + (seq_len(n) - 1) * 3600,
  empty_date = as.Date(NA)
)
date_pages <- list(page_1 = "amount", page_2 = c("signup", "month"), page_3 = "ts")

test_that("histograms and density plots include dates on their own pages with calendar axes", {
  for (fun in list(plot_histogram, plot_density)) {
    expect_silent(p <- fun(d))
    expect_identical(facet_names(p), date_pages)
    expect_s3_class(x_scale(p$page_1), "ScaleContinuousPosition")
    expect_s3_class(x_scale(p$page_2), "ScaleContinuousDate")
    expect_s3_class(x_scale(p$page_3), "ScaleContinuousDatetime")
    ## Grouped by a discrete feature
    expect_silent(p <- fun(d, by = "plan"))
    expect_identical(facet_names(p), date_pages)
    ## Grouped by a date: that date is not plotted
    expect_silent(p <- fun(d, by = "signup"))
    expect_identical(facet_names(p), list(page_1 = "amount", page_2 = "month", page_3 = "ts"))
    ## Dates only
    expect_identical(facet_names(fun(d[c("signup", "plan")])), list(page_1 = "signup"))
    expect_error(fun(d["plan"]), "No continuous or date features found!")
  }
})

test_that("bar charts leave dates out, and a date `by` is split into time periods", {
  expect_silent(p <- plot_bar(d))
  expect_identical(facet_names(p), list(page_1 = "plan"))
  expect_silent(p <- plot_bar(d, by = "month"))
  expect_identical(nlevels(p$page_1$data$month), 5L)
  expect_silent(p <- plot_bar(d, by = "ts"))
  expect_identical(levels(p$page_1$data$ts)[1], "[2025-01-01 00:00:00,2025-01-03 11:48:00]")
  expect_identical(nlevels(p$page_1$data$ts), 5L)
  expect_error(plot_bar(d[c("signup", "ts")]), "No discrete features found!")
})

test_that("correlation and principal component analysis leave dates out", {
  features <- c("amount", "plan_free", "plan_pro", "plan_team")
  corr <- plot_correlation(d[c("amount", "plan", "month", "signup")])
  expect_setequal(as.character(unique(corr$data$Var1)), features)
  corr_d <- plot_correlation(d[c("plan", "month")], type = "d")
  expect_setequal(as.character(unique(corr_d$data$Var1)), features[-1])
  pca <- suppressWarnings(plot_prcomp(d[c("amount", "plan", "month", "signup")]))
  expect_setequal(pca$page_1$data$Feature, features)
  expect_error(plot_correlation(d[c("signup", "ts")]), "No continuous or discrete features found!")
  expect_error(plot_prcomp(d[c("signup", "ts")]), "No continuous or discrete features found!")
})

test_that("reports handle date columns", {
  skip_on_cran()
  skip_if(!rmarkdown::pandoc_available(), "Pandoc is required to render a report")
  output <- tempfile("dataexplorer-dates-")
  on.exit(unlink(output, recursive = TRUE), add = TRUE)
  old_options <- options(browser = function(url) invisible(NULL))
  on.exit(options(old_options), add = TRUE)
  render <- function(data, ...) {
    create_report(data, output_file = "report.html", output_dir = output, quiet = TRUE, ...)
    readLines(file.path(output, "report.html"), warn = FALSE)
  }
  has_section <- function(html, id) any(grepl(paste0('id="', id, '"'), html, fixed = TRUE))
  ## Dates and a discrete feature, no continuous features
  html <- render(d[c("signup", "ts", "plan")], config = configure_report(add_plot_density = TRUE))
  expect_true(has_section(html, "histogram"))
  expect_true(has_section(html, "density-estimates"))
  expect_true(has_section(html, "bar-chart-with-frequency"))
  ## Dates only: no bar chart
  html <- render(d[c("signup", "ts")])
  expect_true(has_section(html, "histogram"))
  expect_false(has_section(html, "bar-chart-with-frequency"))
  ## A date response
  html <- render(d[c("amount", "plan", "signup")], y = "signup")
  expect_true(has_section(html, "histogram-by-signup"))
  expect_true(has_section(html, "bar-chart-by-signup"))
  ## The response is the only date and nothing else is continuous
  html <- render(d[c("plan", "signup")], y = "signup", config = configure_report(add_plot_boxplot = FALSE))
  expect_false(has_section(html, "histogram-by-signup"))
  expect_true(has_section(html, "bar-chart-by-signup"))
})

test_that("date-times keep their own time zone", {
  for (tz in c("America/New_York", "Asia/Tokyo")) {
    ts <- as.POSIXct("2025-01-01", tz = tz) + (seq_len(n) - 1) * 3600
    ## Period labels are in local time
    expect_identical(levels(DataExplorer:::.groupBy(ts))[1], "[2025-01-01 00:00:00,2025-01-03 11:48:00]")
    ## Axis breaks fall on local midnight
    scale <- x_scale(plot_histogram(data.frame(ts = ts))$page_1)
    breaks <- as.POSIXct(stats::na.omit(scale$get_breaks()), origin = "1970-01-01", tz = tz)
    expect_true(all(format(breaks, "%H:%M") == "00:00"))
  }
})
