test_that("test return object", {
	set.seed(1)
	df <- data.frame(replicate(8, rnorm(10)))
	plot_list <- plot_qq(df, nrow = 2L, ncol = 2L)
	expect_type(plot_list, "list")
	expect_equal(names(plot_list), c("page_1", "page_2"))
	expect_true(all(vapply(plot_list, is_ggplot, TRUE)))
})

test_that("nothing left to plot besides `by` gives a clear error (#226)", {
  expect_error(plot_qq(data.frame(x = 1:5, g = letters[1:5]), by = "x"),
               "No features left to plot after removing `x`", fixed = TRUE, class = "dataexplorer_skip")
})

test_that("a constant `by` is one group (#226)", {
  p <- plot_qq(data.frame(x = rep(1L, 5), y = 1:5), by = "x")
  expect_identical(levels(p[[1]]$data$group), "[1,1]")
})

test_that("no continuous features is a skip, naming plot_qq (#217)", {
  err <- expect_error(plot_qq(data.frame(g = letters[1:5])), "No Continuous Features!", fixed = TRUE,
                      class = "dataexplorer_skip")
  expect_identical(err$section, "qq")
  expect_identical(conditionCall(err)[[1]], quote(plot_qq))
})

test_that("a `by` that is not a column stops with a clear message (#251)", {
  err <- tryCatch(plot_qq(iris, by = "misspelt"), error = identity)
  expect_identical(conditionMessage(err), "`by` is not a column: misspelt")
  expect_null(conditionCall(err))
  expect_false(inherits(err, "dataexplorer_skip"))
})
