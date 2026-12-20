test_that("test return object", {
  plot_obj <- plot_missing(airquality)
  expect_true(is_ggplot(plot_obj))
})

test_that("plot_missing accepts a vector, naming its column data (#237)", {
  p <- plot_missing(c(1, NA, 3))
  expect_true(is_ggplot(p))
  expect_equal(as.character(p$data$feature), "data")
  expect_equal(p$data$num_missing, 1L)
  expect_equal(p$data$pct_missing, 1 / 3)
  ref <- plot_missing(data.frame(data = c(1, NA, 3)))
  expect_equal(p$data, ref$data)
})
