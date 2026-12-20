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
    expect_identical(length(legend_levels(h[[1]])), 5L)
    expect_identical(length(legend_levels(dn[[1]])), 5L)
    expect_identical(length(legend_levels(b[[1]])), 5L)
    expect_identical(length(legend_levels(q[[1]])), 5L)
  }
})

test_that("a numeric `by` is split into 5 equal ranges", {
  n <- data.frame(v = seq(0, 100, length.out = 50), w = rep(c(1, 2), 25), by = seq(0, 100, length.out = 50))
  ranges <- c("[0,20]", "(20,40]", "(40,60]", "(60,80]", "(80,100]")
  expect_identical(legend_levels(plot_histogram(n, by = "by")[[1]]), ranges)
  expect_identical(legend_levels(plot_density(n, by = "by")[[1]]), ranges)
  expect_identical(legend_levels(plot_qq(n, by = "by")[[1]]), ranges)
  expect_identical(legend_levels(plot_boxplot(n, by = "by")[[1]]), ranges)
})

test_that("a discrete `by` keeps its own groups", {
  g <- data.frame(v = seq_len(40), g = rep(c("a", "b"), 20), f = factor(rep(c("y", "x"), 20), levels = c("y", "x")))
  expect_identical(legend_levels(plot_histogram(g, by = "g")[[1]]), c("a", "b"))
  expect_identical(legend_levels(plot_boxplot(g, by = "g")[[1]]), c("a", "b"))
  expect_identical(legend_levels(plot_histogram(g, by = "f")[[1]]), c("y", "x"))
})

test_that("a Date `by` in plot_bar gets period labels, keeps every row and drops only missing dates", {
  dates <- data.frame(g = "u", day = as.Date("2025-01-01") + c(0, 30, 100, 200, 364, NA))
  shares <- legend_shares(plot_bar(dates, by = "day")[[1]])
  ## Periods 1, 2, 3 and 5 are used (period 4 is empty so it has no legend key); the missing date is its own group
  expect_identical(names(shares), c("[2025-01-01,2025-03-14]", "(2025-03-14,2025-05-26]", "(2025-05-26,2025-08-07]", "(2025-10-19,2025-12-31]", "NA"))
  expect_equal(unname(shares), c(2, 1, 1, 1, 1) / 6)
  ## Date-time
  times <- data.frame(g = "u", time = as.POSIXct("2025-01-01", tz = "UTC") + c(0, 1e5, 5e6, 3e7, NA))
  tshares <- legend_shares(plot_bar(times, by = "time")[[1]])
  expect_match(names(tshares)[1], "^\\[2025-01-01")
  expect_equal(unname(tshares), c(3, 1, 1) / 5)
})
