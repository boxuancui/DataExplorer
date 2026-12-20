test_that("test scales", {
  expect_silent(plot_scatterplot(na.omit(airquality), by = "Ozone", scale_x = "reverse", scale_y = "sqrt"))
  expect_silent(plot_scatterplot(iris, by = "Species", scale_y = "log10"))
  expect_error(plot_scatterplot(iris, by = "Species", scale_x = "log10"))
  expect_error(plot_scatterplot(iris, by = "Species", scale_x = "log"))
})

test_that("test return object", {
  scatterplot_list <- plot_scatterplot(iris, by = "Species")
  expect_type(scatterplot_list, "list")
  expect_equal(names(scatterplot_list), "page_1")
  expect_true(is_ggplot(scatterplot_list[[1]]))
  
  scatterplot_list2 <- plot_scatterplot(iris, by = "Species", nrow = 1L, ncol = 1L)
  expect_type(scatterplot_list2, "list")
  expect_equal(names(scatterplot_list2), c("page_1", "page_2", "page_3", "page_4"))
  expect_true(all(vapply(scatterplot_list2, is_ggplot, TRUE)))
})

test_that("only continuous features are plotted, on continuous axes (#220)", {
  expect_message(p <- plot_scatterplot(iris, by = "Sepal.Length"),
                 "1 columns ignored as not continuous.\nSpecies: discrete\n", fixed = TRUE)
  expect_type(p[[1]]$data$value, "double")
  expect_equal(as.character(unique(p[[1]]$data$variable)), c("Sepal.Width", "Petal.Length", "Petal.Width"))
  b <- ggplot2::ggplot_build(p[[1]])
  expect_true(all(vapply(b$layout$panel_scales_y, function(s) inherits(s, "ScaleContinuous"), TRUE)))
  ## Dates and all-missing columns are not continuous either; a discrete `by` is kept
  d <- data.frame(x = 1:4, y = c(2, 4, 1, 3), g = c("a", "b", "a", "b"), when = as.Date("2025-01-01") + 0:3, na = NA)
  expect_message(p2 <- plot_scatterplot(d, by = "g"),
                 "2 columns ignored as not continuous.\nwhen: date\nna: all missing\n", fixed = TRUE)
  expect_equal(as.character(unique(p2[[1]]$data$variable)), c("x", "y"))
  expect_type(p2[[1]]$data$value, "double")
})

test_that("nothing left to plot besides `by` gives a clear error (#226)", {
  sp <- data.frame(`a b` = c(0.3, -1.2, 0.8, 1.5, -0.4), g = c("p", "q", "p", "q", "p"), check.names = FALSE)
  expect_error(suppressMessages(plot_scatterplot(sp, by = "a b")),
               "No features left to plot after removing `a b`", fixed = TRUE, class = "dataexplorer_skip")
})

test_that("a `by` that is not a column stops before any note (#251)", {
  d <- data.frame(a = c(1, 2, 3), g = c("x", "y", "x"))
  expect_no_message(err <- tryCatch(plot_scatterplot(d, by = "misspelt"), error = identity))
  expect_identical(conditionMessage(err), "`by` is not a column: misspelt")
  expect_null(conditionCall(err))
  expect_false(inherits(err, "dataexplorer_skip"))
})
