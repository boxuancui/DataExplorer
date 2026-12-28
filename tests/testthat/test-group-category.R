data("diamonds", package = "ggplot2")

test_that("test non-data.table objects without update", {
  expect_s3_class(group_category(iris, "Species", 0.5), "data.frame")
  expect_lt(sum(group_category(iris, "Species", 0.5)[["cnt"]]), nrow(iris))
  expect_lt(sum(group_category(iris, "Species", 0.5, "Sepal.Length")[["cnt"]]), sum(iris$Sepal.Length))
})

test_that("test data.table objects without update", {
  dt <- data.table(iris)
  expect_s3_class(group_category(dt, "Species", 0.5), "data.table")
  expect_lt(sum(group_category(dt, "Species", 0.5)[["cnt"]]), nrow(dt))
  expect_lt(sum(group_category(dt, "Species", 0.5, "Sepal.Length")[["cnt"]]), sum(dt$Sepal.Length))
})

test_that("test update without measure", {
  dt <- data.table(diamonds)
  unique_cut_old <- levels(dt$cut)
  group_category(dt, "cut", 0.2, update = TRUE)
  unique_cut_new <- unique(dt$cut)
  expect_gte(length(unique_cut_old), length(unique_cut_new))
  expect_true("OTHER" %in% unique_cut_new)
})

test_that("test update with measure", {
  dt <- data.table(diamonds)
  unique_cut_old <- levels(dt$cut)
  group_category(dt, "cut", 0.2, measure = "price", update = TRUE)
  unique_cut_new <- unique(dt$cut)
  expect_gte(length(unique_cut_old), length(unique_cut_new))
  expect_true("OTHER" %in% unique_cut_new)
  expect_true("Ideal" %in% unique_cut_new)
  expect_true("Premium" %in% unique_cut_new)
})

test_that("test update with different name", {
  dt <- data.table(diamonds)
  group_category(dt, "cut", 0.2, update = TRUE, category_name = "New Name")
  expect_true("New Name" %in% unique(dt$cut))
})

test_that("test excluding columns", {
  dt <- data.table("a" = c(rep("c1", 25), rep("c2", 10), "c3", "c4"))
  group_category(dt, "a", 0.8, update = TRUE, exclude = c("c3", "c4"))
  expect_identical(unique(dt$a), c("c1", "OTHER", "c3", "c4"))
})

test_that("test non-data.table objects with update", {
  expect_s3_class(group_category(iris, "Species", 0.2, update = TRUE), "data.frame")
  expect_equal(class(group_category(diamonds, "cut", 0.2, update = TRUE)), class(diamonds))
  expect_equal(dim(group_category(iris, "Species", 0.2, update = TRUE)), dim(iris))
})

test_that("a dominant category is kept and only the bottom categories are grouped (#221)", {
  df <- data.frame(a = c(rep("A", 85), rep("B", 10), rep("C", 5)))
  expect_identical(group_category(df, "a", 0.2)[["a"]], "A")
  out <- group_category(df, "a", 0.2, update = TRUE)
  expect_identical(unique(out$a[1:85]), "A")
  expect_identical(unique(out$a[86:100]), "OTHER")
  dt <- data.table::data.table(df)
  group_category(dt, "a", 0.2, update = TRUE)
  expect_identical(sort(unique(dt$a)), c("A", "OTHER"))
})

test_that("update = FALSE leaves a data.table argument unchanged (#221)", {
  dt <- data.table::data.table(a = factor(c(rep("A", 85), rep("B", 10), rep("C", 5))), m = 1)
  before <- data.table::copy(dt)
  group_category(dt, "a", 0.2)
  group_category(dt, "a", 0.2, measure = "m")
  expect_identical(dt, before)
})

test_that("a missing value in measure does not empty the result (#221)", {
  df <- data.frame(a = c("A", "A", "B", "C"), m = c(8, NA, 1, 1))
  out <- group_category(df, "a", 0.2, measure = "m")
  expect_gt(nrow(out), 0L)
  expect_identical(out[["a"]], "A")
  expect_equal(out[["cnt"]], 8)
})

test_that("a feature or measure that is not a column stops (#251)", {
  dt <- data.table::data.table(a = c("x", "y", "x"), b = c(1, 2, 3))
  for (update in c(TRUE, FALSE)) {
    expect_error(group_category(data.table::copy(dt), "nope", 0.2, update = update), "Column(s) not found: nope", fixed = TRUE)
    expect_error(group_category(data.table::copy(dt), "a", 0.2, measure = "zzz", update = update),
                 "Column(s) not found: zzz", fixed = TRUE)
    expect_error(group_category(data.table::copy(dt), c("nope", "a", "q"), 0.2, update = update),
                 "Column(s) not found: nope, q", fixed = TRUE)
  }
  expect_error(group_category(c("x", "y", "x"), "nope", 0.2, update = TRUE), "Column(s) not found: nope", fixed = TRUE)
  ## The data is untouched
  expect_identical(names(dt), c("a", "b"))
})

test_that("an infinite value in measure stops before anything changes (#294)", {
  message <- "Infinite values in m. Replace them with NA to use it as the measure."
  for (values in list(c(1, 2, Inf, 4), c(1, 2, -Inf, 4), c(1, Inf, -Inf, 4))) {
    for (update in c(FALSE, TRUE)) {
      data <- data.table::data.table(g = factor(c("a", "b", "c", "d")), m = values)
      before <- data.table::copy(data)
      expect_error(group_category(data, "g", 0.2, measure = "m", update = update), message, fixed = TRUE)
      expect_identical(data, before)
      expect_error(group_category(as.data.frame(before), "g", 0.2, measure = "m", update = update), message, fixed = TRUE)
    }
  }
})

test_that("a missing value in measure is still left out of the sums (#294)", {
  data <- data.frame(g = c("a", "b", "c"), m = c(8, 2, NA))
  expect_identical(group_category(data, "g", 0.1, measure = "m")$cnt, c(8, 2))
  expect_identical(group_category(data, "g", 0.1, measure = "m", update = TRUE)$g, c("a", "b", "OTHER"))
})

test_that("columns may have any name (#304)", {
  base <- data.table(k = rep(c("a", "b", "c", "d"), c(10, 5, 2, 1)), m = 18:1, n = 1:18)
  run <- function(d, feature, measure = NULL, update = FALSE) {
    args <- list(data = d, feature = feature, threshold = 0.2, update = update, exclude = "d")
    if (!is.null(measure)) args$measure <- measure
    out <- do.call(group_category, args)
    if (update) d else out
  }
  names_try <- c("feature", "measure", "category_name", "exclude", "threshold", "top_cat", "cnt", "pct", "cum_pct",
                 ".measure", "keep", "data")
  for (measure in list(NULL, "m")) {
    for (update in c(FALSE, TRUE)) {
      expected <- run(copy(base), "k", measure, update)
      for (name in names_try) {
        info <- paste(name, deparse(measure), update)
        ## The feature, the measure and a column that is neither take the name in turn
        for (col in names(base)) {
          if (col == "m" && is.null(measure)) next
          d <- setnames(copy(base), col, name)
          actual <- run(d, if (col == "k") name else "k", if (col == "m") name else measure, update)
          want <- copy(expected)
          if (update || col == "k") setnames(want, col, name, skip_absent = TRUE)
          ## The counts make way for a feature of their name
          if (!update && col == "k" && name %in% c("cnt", "pct", "cum_pct")) {
            setnames(want, c(name, make.unique(c(name, c("cnt", "pct", "cum_pct")))[-1L]))
          }
          expect_identical(as.data.frame(actual), as.data.frame(want), info = paste(col, info))
        }
      }
    }
  }
})
