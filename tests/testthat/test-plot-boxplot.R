test_that("test scales", {
  expect_error(plot_boxplot(iris, by = "Species", scale_x = "log"))
})

test_that("test return object", {
  boxplot_list <- plot_boxplot(iris, by = "Species")
  expect_type(boxplot_list, "list")
  expect_equal(names(boxplot_list), "page_1")
  expect_true(is_ggplot(boxplot_list[[1]]))
  
  boxplot_list2 <- plot_boxplot(iris, by = "Species", nrow = 1L, ncol = 1L)
  expect_type(boxplot_list2, "list")
  expect_equal(names(boxplot_list2), c("page_1", "page_2", "page_3", "page_4"))
  expect_true(all(vapply(boxplot_list2, is_ggplot, TRUE)))
})

test_that("nothing left to plot besides `by` gives a clear error (#226)", {
  expect_error(plot_boxplot(data.frame(x = 1:5, g = letters[1:5]), by = "x"),
               "No features left to plot after removing `x`", fixed = TRUE, class = "dataexplorer_skip")
  ## The snapshots' spaces data by its only continuous column, `a b`
  sp <- data.frame(`a b` = c(0.3, -1.2, 0.8, 1.5, -0.4), g = c("p", "q", "p", "q", "p"), check.names = FALSE)
  expect_error(plot_boxplot(sp, by = "a b"),
               "No features left to plot after removing `a b`", fixed = TRUE, class = "dataexplorer_skip")
})

test_that("a constant numeric or date `by` is one group (#226)", {
  p <- plot_boxplot(data.frame(x = rep(2.5, 5), y = 1:5), by = "x")
  expect_identical(levels(p[[1]]$data$by_f), "[2.5,2.5]")
  p2 <- plot_boxplot(data.frame(d = rep(as.Date("2020-01-01"), 5), y = 1:5), by = "d")
  expect_identical(levels(p2[[1]]$data$by_f), "[2020-01-01,2020-01-01]")
  ## Missing values stay missing
  p3 <- plot_boxplot(data.frame(x = c(1, NA, 1), y = 1:3), by = "x")
  expect_identical(as.character(p3[[1]]$data$by_f), c("[1,1]", NA, "[1,1]"))
})

test_that("no continuous features is a skip, naming plot_boxplot (#217)", {
  err <- expect_error(plot_boxplot(data.frame(g = letters[1:5], b = c(0, 1, 0, 1, 0)), by = "g"),
                      "No Continuous Features!", fixed = TRUE, class = "dataexplorer_skip")
  expect_identical(err$section, "boxplot")
  expect_identical(conditionCall(err)[[1]], quote(plot_boxplot))
})

test_that("a `by` that is not a column stops with a clear message (#251)", {
  err <- tryCatch(plot_boxplot(iris, by = "misspelt"), error = identity)
  expect_identical(conditionMessage(err), "`by` is not a column: misspelt")
  expect_null(conditionCall(err))
  expect_false(inherits(err, "dataexplorer_skip"))
})
