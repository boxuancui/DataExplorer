context("facet order")

## Facet labels of each page, in display order
facet_names <- function(plots) {
  lapply(plots, function(plot) {
    as.character(ggplot2::ggplot_build(plot)$layout$layout$variable)
  })
}

## Columns deliberately not in alphabetical order
df <- data.frame(
  z = rnorm(100), a = rnorm(100), y = rnorm(100), b = rnorm(100),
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
