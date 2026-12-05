test_that("Date histograms retain calendar axes when requested", {
  dates <- as.Date("2026-01-01") + 0:5
  input <- data.frame(
    value = 1:6,
    recorded = dates,
    due = dates + 30,
    missing_date = rep(as.Date(NA), 6),
    category = rep(c("A", "B"), each = 3)
  )

  expect_length(plot_histogram(input), 1L)
  mixed <- plot_histogram(input, include_dates = TRUE, by = "category")
  expect_named(mixed, c("page_1", "page_2"))
  expect_equal(unique(mixed$page_1$data$variable), "value")
  expect_s3_class(mixed$page_2$data$value, "Date")
  expect_setequal(mixed$page_2$data$variable, c("recorded", "due"))
  expect_setequal(mixed$page_2$data$by_f, c("A", "B"))
  expect_no_error(ggplot2::ggplot_build(mixed$page_2))

  dates_only <- plot_histogram(input["recorded"], include_dates = TRUE)
  expect_equal(dates_only$page_1$data$value, dates)
  expect_error(plot_histogram(input["recorded"]), "No continuous features found!")
})

test_that("reports can include a histogram for a Date-only input", {
  skip_on_cran()
  input <- data.frame(recorded = as.Date("2026-01-01") + 0:5)
  output <- tempfile(fileext = ".html")
  on.exit(unlink(output), add = TRUE)
  create_report(
    input,
    y = "recorded",
    config = list(plot_histogram = list(include_dates = TRUE)),
    output_file = basename(output),
    output_dir = dirname(output),
    quiet = TRUE
  )
  report <- readLines(output, warn = FALSE)
  expect_true(any(grepl('id="histogram"', report, fixed = TRUE)))
  expect_false(any(grepl("Histogram (by recorded)", report, fixed = TRUE)))
})
