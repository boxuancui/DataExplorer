## Columns deliberately not in alphabetical order. Fixed, evenly spread values
## so every `by` group has enough points (random data could leave a group with
## fewer than two points and make plot_density warn).
x <- seq_len(100)
df <- data.frame(
  z = x, a = x %% 7, y = x %% 11, b = x %% 13,
  g = rep(c("p", "q"), 50)
)
column_order <- list(page_1 = c("z", "a"), page_2 = c("y", "b"))

test_that("facets follow column order within each page", {
  expect_identical(facet_names(plot_histogram(df, nrow = 1L, ncol = 2L)), column_order)
  expect_identical(facet_names(plot_histogram(df, by = "g", nrow = 1L, ncol = 2L)), column_order)
  expect_identical(facet_names(plot_density(df, nrow = 1L, ncol = 2L)), column_order)
  expect_identical(facet_names(plot_density(df, by = "g", nrow = 1L, ncol = 2L)), column_order)
  expect_identical(facet_names(plot_qq(df, nrow = 1L, ncol = 2L)), column_order)
  expect_identical(facet_names(plot_qq(df, by = "g", nrow = 1L, ncol = 2L)), column_order)
  expect_identical(facet_names(plot_boxplot(df, by = "g", nrow = 1L, ncol = 2L)), column_order)
  expect_identical(facet_names(plot_scatterplot(df[, c("g", "z", "a", "y", "b")], by = "g", nrow = 1L, ncol = 2L)), column_order)
})

test_that("a continuous `by` feature is dropped without leaving an empty facet", {
  by_z <- list(page_1 = c("a", "y"), page_2 = "b")
  expect_identical(facet_names(plot_histogram(df, by = "z", nrow = 1L, ncol = 2L)), by_z)
  expect_identical(facet_names(plot_density(df, by = "z", nrow = 1L, ncol = 2L)), by_z)
  expect_identical(facet_names(plot_qq(df, by = "z", nrow = 1L, ncol = 2L)), by_z)
  expect_identical(facet_names(plot_boxplot(df, by = "z", nrow = 1L, ncol = 2L)), by_z)
})

test_that("features are laid out nrow * ncol to a page, in several pages when needed", {
  x <- seq_len(100)
  six <- data.frame(f1 = x, f2 = x %% 7, f3 = x %% 11, f4 = x %% 13, f5 = x %% 5, f6 = x %% 3, g = rep(c("p", "q"), 50))
  four_two <- list(page_1 = c("f1", "f2", "f3", "f4"), page_2 = c("f5", "f6"))
  one_page <- list(page_1 = c("f1", "f2", "f3", "f4", "f5", "f6"))
  expect_identical(facet_names(plot_histogram(six[1:6], nrow = 2L, ncol = 2L)), four_two)
  expect_identical(facet_names(plot_histogram(six[1:6], nrow = 3L, ncol = 3L)), one_page)
  expect_identical(facet_names(plot_qq(six[1:6], nrow = 2L, ncol = 2L)), four_two)
  expect_identical(facet_names(plot_boxplot(six, by = "g", nrow = 2L, ncol = 2L)), four_two)
  expect_identical(facet_names(plot_scatterplot(six, by = "g", nrow = 2L, ncol = 2L)), four_two)
  expect_identical(facet_names(plot_scatterplot(six, by = "g", nrow = 3L, ncol = 3L)), one_page)
  ## Discrete features
  disc <- as.data.frame(lapply(six[1:6], function(v) factor(v %% 2)))
  expect_identical(facet_names(plot_bar(disc, nrow = 2L, ncol = 2L)), four_two)
  expect_identical(facet_names(plot_bar(disc, nrow = 3L, ncol = 3L)), one_page)
  ## Page names and count
  expect_identical(names(plot_bar(disc, nrow = 1L, ncol = 1L)), paste0("page_", 1:6))
})
