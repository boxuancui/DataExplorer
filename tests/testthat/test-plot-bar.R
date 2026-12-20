data(diamonds, package = "ggplot2")

test_that("test maximum categories", {
  expect_error(plot_bar(iris[, 1:4]))
  expect_message(plot_bar(diamonds, maxcat = 5L))
  expect_silent(plot_bar(diamonds))
  expect_silent(plot_bar(iris, with = "Sepal.Length"))
  expect_silent(plot_bar(diamonds, by = "cut"))
  expect_error(plot_bar(iris, maxcat = 1L))
})

test_that("test return object", {
  plot_list <- plot_bar(diamonds)
  expect_type(plot_list, "list")
  expect_equal(names(plot_list), "page_1")
  expect_true(is_ggplot(plot_list[[1]]))
  
  plot_list2 <- plot_bar(diamonds, nrow = 1L, ncol = 1L)
  expect_type(plot_list2, "list")
  expect_equal(names(plot_list2), c("page_1", "page_2", "page_3"))
  expect_true(all(vapply(plot_list2, is_ggplot, TRUE)))
})

test_that("test binary categories", {
  set.seed(1)
  df <- data.frame(
    "a" = sample.int(n = 2L, size = 26L, replace = TRUE),
    "b" = letters,
    "c" = rnorm(26L)
  )
  expect_silent(plot_bar(df, with = "a"))
  expect_error(suppressWarnings(plot_bar(df, with = "b")))
  expect_silent(plot_bar(df, with = "c"))
  expect_silent(plot_bar(df, with = "a", binary_as_factor = FALSE))
  expect_error(plot_bar(df, by = "c"))
})

test_that("features above `maxcat` categories are reported and left out", {
  dt <- data.frame(
    a = factor(rep(1, 10)),
    b = factor(rep(1:2, 5)),
    c = factor(rep(1:5, 2)),
    d = factor(1:10)
  )
  ignored_message <- function(maxcat) {
    msg <- NULL
    p <- withCallingHandlers(
      plot_bar(dt, maxcat = maxcat),
      message = function(m) {
        msg <<- conditionMessage(m)
        invokeRestart("muffleMessage")
      }
    )
    list(message = msg, facets = facet_names(p))
  }
  out <- ignored_message(1L)
  expect_identical(out$message, "3 columns ignored with more than 1 categories.\nb: 2 categories\nc: 5 categories\nd: 10 categories\n\n")
  expect_identical(out$facets, list(page_1 = "a"))
  out <- ignored_message(2L)
  expect_identical(out$message, "2 columns ignored with more than 2 categories.\nc: 5 categories\nd: 10 categories\n\n")
  expect_identical(out$facets, list(page_1 = c("a", "b")))
  out <- ignored_message(5L)
  expect_identical(out$message, "1 columns ignored with more than 5 categories.\nd: 10 categories\n\n")
  expect_identical(out$facets, list(page_1 = c("a", "b", "c")))
  ## Nothing to ignore
  expect_silent(p <- plot_bar(dt, maxcat = 10L))
  expect_identical(facet_names(p), list(page_1 = c("a", "b", "c", "d")))
  ## Everything ignored
  expect_error(suppressMessages(plot_bar(dt, maxcat = 0L)), "All discrete features ignored")
})

test_that("duplicated and colliding names keep only the first column (current behaviour, pending #227 and #222)", {
  bar_data <- function(p) {
    d <- as.data.frame(p[[1]]$data)
    d[, c("variable", "value", "frequency")]
  }
  ## Duplicate names: the second `a` is dropped, and each row is counted once
  dup <- data.table(a = c("x", "y", "x"), b = 1:3, a = c("p", "p", "q"), check.names = FALSE)
  expect_identical(
    bar_data(plot_bar(dup)),
    data.frame(variable = factor(c("a", "a")), value = c("x", "y"), frequency = c(2L, 1L))
  )
  ## Names that make.names turns into the same name behave the same way
  collide <- data.frame("a b" = c("x", "y", "x"), "a.b" = c("p", "p", "q"), check.names = FALSE)
  expect_identical(
    bar_data(plot_bar(collide)),
    data.frame(variable = factor(c("a.b", "a.b")), value = c("x", "y"), frequency = c(2L, 1L))
  )
})

test_that("`by` is kept even when it has more than `maxcat` categories (#223)", {
  dt <- data.frame(id = sprintf("id%02d", 1:12), g = rep(c("u", "v"), 6), h = sprintf("h%02d", 1:12))
  msg <- NULL
  p <- withCallingHandlers(
    plot_bar(dt, by = "id", maxcat = 5L),
    message = function(m) {
      msg <<- conditionMessage(m)
      invokeRestart("muffleMessage")
    }
  )
  ## Only the other features above `maxcat` are left out
  expect_identical(msg, "1 columns ignored with more than 5 categories.\nh: 12 categories\n\n")
  expect_identical(facet_names(p), list(page_1 = "g"))
  expect_setequal(as.character(p[[1]]$data$id), dt$id)
})
