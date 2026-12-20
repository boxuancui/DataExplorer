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

test_that("features above the largest group threshold get the last band (#229)", {
  p <- plot_missing(data.frame(a = c(NA, NA, NA, 1), b = 1:4),
                    group = list(Good = 0.05, Bad = 0.5), missing_only = FALSE)
  band <- setNames(as.character(p$data$Band), as.character(p$data$feature))
  expect_equal(band[["a"]], "Bad")
  expect_equal(band[["b"]], "Good")
  expect_false(anyNA(p$data$Band))
})
