test_that("test error", {
  expect_silent(plot_prcomp(iris))
  expect_error(plot_prcomp(airquality))
})

test_that("test return object", {
  plot_list <- plot_prcomp(iris, variance_cap = 1, nrow = 2L, ncol = 2L)
  expect_type(plot_list, "list")
  expect_equal(names(plot_list), c("page_0", "page_1", "page_2"))
  expect_true(all(vapply(plot_list, is_ggplot, TRUE)))
})

test_that("test zero variance", {
  expect_warning(plot_prcomp(subset(iris, Species == "setosa")))
})

test_that("no feature with variance gives a clear error (#226)", {
  expect_error(suppressWarnings(plot_prcomp(data.frame(a = rep(1, 5), b = rep(2, 5)))),
               "No features with variance left for PCA", fixed = TRUE, class = "dataexplorer_skip")
  ## One row
  expect_error(suppressWarnings(plot_prcomp(data.frame(a = 1, b = 2))),
               "No features with variance left for PCA", fixed = TRUE, class = "dataexplorer_skip")
  ## Other prcomp errors are no longer hidden
  expect_error(plot_prcomp(iris, prcomp_args = list(tol = "a")), "non-numeric argument")
})
