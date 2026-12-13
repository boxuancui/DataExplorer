context("date by")

d <- data.frame(
  amount = seq(1, 300) %% 17,
  score = seq(1, 300) %% 23,
  day = as.Date("2025-01-01") + seq(0, 299),
  time = as.POSIXct("2025-01-01", tz = "UTC") + seq(0, 299) * 86400
)

test_that("a Date or date-time `by` is split into 5 time periods", {
  for (by in c("day", "time")) {
    expect_silent(h <- plot_histogram(d, by = by))
    expect_silent(dn <- plot_density(d, by = by))
    expect_silent(b <- plot_boxplot(d, by = by))
    expect_silent(q <- plot_qq(d, by = by))
    expect_identical(nlevels(h[[1]]$data$by_f), 5L)
    expect_identical(nlevels(dn[[1]]$data$by_f), 5L)
    expect_identical(nlevels(b[[1]]$data$by_f), 5L)
    expect_identical(nlevels(q[[1]]$data$group), 5L)
  }
})
