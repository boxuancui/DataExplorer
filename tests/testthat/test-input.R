## Input handling: column types and names every exported function must cope with

test_that("integer64 columns do not corrupt other numeric columns (#219)", {
  skip_if_not_installed("bit64")
  pdf(NULL)
  on.exit(dev.off())
  d <- data.frame(a = bit64::as.integer64(c(1, 5, 10, 20, 100)), b = c(2, 1, 4, 3, 5))
  values <- function(p, feature) {
    page <- p[[1]]$data
    page$value[page$variable == feature]
  }
  ## Distributions show the values as they are
  h <- plot_histogram(d)
  expect_identical(values(h, "b"), c(2, 1, 4, 3, 5))
  expect_identical(values(h, "a"), c(1, 5, 10, 20, 100))
  expect_identical(values(plot_density(d), "b"), c(2, 1, 4, 3, 5))
  expect_identical(values(plot_qq(d), "b"), c(2, 1, 4, 3, 5))
  expect_identical(values(plot_boxplot(d, by = "a"), "b"), c(2, 1, 4, 3, 5))
  expect_identical(values(plot_scatterplot(d, by = "a"), "b"), c(2, 1, 4, 3, 5))
  ## Correlations are computed from the values
  cor_values <- plot_correlation(d)$data$value
  expect_false(anyNA(cor_values))
  expect_equal(cor_values, as.vector(stats::cor(data.frame(a = c(1, 5, 10, 20, 100), b = c(2, 1, 4, 3, 5)))))
  pc <- plot_prcomp(d)
  expect_equal(sort(pc[[2]]$data$Feature), c("a", "b"))
  ## Sums over an integer64 `with`
  bar <- plot_bar(data.frame(g = c("x", "y", "x", "y", "x"), a = d$a), with = "a")
  expect_equal(bar[[1]]$data$frequency, c(111, 25))
})

test_that("integer64 columns are returned unchanged by functions returning data (#219)", {
  skip_if_not_installed("bit64")
  d <- data.table::data.table(a = bit64::as.integer64(c(1, 5, 10)), b = c(2, 1, 4), g = c("x", "y", "x"))
  expect_s3_class(split_columns(d)$continuous$a, "integer64")
  expect_s3_class(dummify(d)$a, "integer64")
  expect_s3_class(drop_columns(as.data.frame(d), "g")$a, "integer64")
  expect_identical(introduce(d)$continuous_columns, 2L)
})

test_that("reports on data with integer64 columns render without warnings (#219)", {
  skip_if_not_installed("bit64")
  skip_on_cran()
  skip_if_not(rmarkdown::pandoc_available(), "Pandoc is required to render a report")
  d <- data.frame(a = bit64::as.integer64(c(1, 5, 10, 20, 100)), b = c(2, 1, 4, 3, 5), g = c("x", "y", "x", "y", "x"))
  manifest <- render_manifest(d, y = "g")
  expect_identical(manifest$errors, character(0))
  expect_true(all(c("figure: correlation_analysis-1.png", "figure: principal_component_analysis-2.png") %in% manifest$sections))
})
