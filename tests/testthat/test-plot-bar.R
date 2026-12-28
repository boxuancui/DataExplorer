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

test_that("duplicated names stop with an error (#227)", {
  dup <- data.table(a = c("x", "y", "x"), b = 1:3, a = c("p", "p", "q"), check.names = FALSE)
  expect_error(plot_bar(dup), "^Column names must be unique: a$")
  expect_error(plot_bar(as.data.frame(dup), by = "b"), "^Column names must be unique: a$")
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

test_that("`by` never fills a page by itself, and nothing left besides it gives a clear error (#226)", {
  p <- plot_bar(diamonds[1:200, ], by = "cut", nrow = 1L, ncol = 1L)
  expect_named(p, c("page_1", "page_2"))
  expect_identical(lapply(p, function(pg) unique(as.character(pg$data$variable))), list(page_1 = "color", page_2 = "clarity"))
  ## `by` used to take a facet slot with nothing drawn in it: two features by cut on 1 x 2 pages were 2 pages
  p2 <- plot_bar(diamonds[1:200, ], by = "cut", nrow = 1L, ncol = 2L)
  expect_named(p2, "page_1")
  expect_identical(unique(as.character(p2[[1]]$data$variable)), c("color", "clarity"))
  expect_error(plot_bar(iris, by = "Species"),
               "No features left to plot after removing `Species`", fixed = TRUE, class = "dataexplorer_skip")
})

test_that("a `by` or `with` that is not a column stops first, with a clear message (#251)", {
  d <- data.frame(g = c("a", "b", "a"), h = c("x", "x", "y"), n = c(1, 2, 3))
  expect_error(plot_bar(d, by = "misspelt"), "`by` is not a column: misspelt", fixed = TRUE)
  expect_error(plot_bar(d, with = "misspelt"), "`with` is not a column: misspelt", fixed = TRUE)
  err <- tryCatch(plot_bar(d, by = "misspelt"), error = identity)
  expect_false(inherits(err, "dataexplorer_skip"))
  expect_null(conditionCall(err))
  ## Before any note
  expect_no_message(try(plot_bar(data.frame(d, long = as.character(1:3)), by = "misspelt", maxcat = 2), silent = TRUE))
})

test_that("`by` and `with` must be one column name, in every function taking them (#251)", {
  d <- data.frame(g = c("a", "b", "a"), h = c("x", "x", "y"), n = c(1, 2, 3), m = c(2, 3, 5), long = as.character(1:3))
  funs <- list(
    bar_by = function(by) plot_bar(d, by = by, maxcat = 2), bar_with = function(by) plot_bar(d, with = by, maxcat = 2),
    boxplot = function(by) plot_boxplot(d, by = by), qq = function(by) plot_qq(d, by = by),
    histogram = function(by) plot_histogram(d, by = by), density = function(by) plot_density(d, by = by),
    scatterplot = function(by) plot_scatterplot(d, by = by)
  )
  for (fun in names(funs)) {
    arg <- if (fun == "bar_with") "with" else "by"
    one <- paste0("`", arg, "` must be one column name.")
    check <- function(value, expected) {
      expect_no_message(err <- tryCatch(funs[[fun]](value), error = identity))
      expect_identical(conditionMessage(err), expected, label = fun)
      expect_null(conditionCall(err), label = fun)
      expect_false(inherits(err, "dataexplorer_skip"), label = fun)
    }
    check("misspelt", paste0("`", arg, "` is not a column: misspelt"))
    check(factor("misspelt"), paste0("`", arg, "` is not a column: misspelt"))
    check(9, paste0("`", arg, "` is not a column: 9"))
    check(2.5, paste0("`", arg, "` is not a column: 2.5"))
    check(0, paste0("`", arg, "` is not a column: 0"))
    check(list("n"), one)
    check(character(0), one)
    check(NA_character_, one)
    check(c("n", "m"), one)
    ## A factor naming a column works
    ok <- if (fun %in% c("bar_by", "bar_with")) factor(if (fun == "bar_by") "g" else "n") else factor("n")
    expect_no_error(suppressWarnings(suppressMessages(funs[[fun]](ok))))
  }
})

test_that("a column position works as the column's name in every function taking `by` or `with` (#251)", {
  d <- data.frame(g = c("a", "b", "a", "b"), n = c(1, 2, 3, 5), m = c(2, 3, 5, 9), h = c("x", "x", "y", "y"))
  data_of <- function(p) lapply(p, function(page) page$data)
  quiet <- function(x) suppressWarnings(suppressMessages(x))
  for (pos in list(2, 2L)) {
    expect_identical(data_of(quiet(plot_histogram(d, by = pos))), data_of(quiet(plot_histogram(d, by = "n"))))
    expect_identical(data_of(quiet(plot_density(d, by = pos))), data_of(quiet(plot_density(d, by = "n"))))
    expect_identical(data_of(quiet(plot_qq(d, by = pos))), data_of(quiet(plot_qq(d, by = "n"))))
    expect_identical(data_of(quiet(plot_boxplot(d, by = pos))), data_of(quiet(plot_boxplot(d, by = "n"))))
    expect_identical(data_of(quiet(plot_scatterplot(d, by = pos))), data_of(quiet(plot_scatterplot(d, by = "n"))))
    expect_identical(data_of(quiet(plot_bar(d, with = pos))), data_of(quiet(plot_bar(d, with = "n"))))
  }
  expect_identical(data_of(quiet(plot_bar(d, by = 1))), data_of(quiet(plot_bar(d, by = "g"))))
})

test_that("plot_bar() with nothing left to draw besides `with` and `by` skips (#304)", {
  d <- data.frame(b01 = rep(0:1, 5), num = 1:10, g = rep(c("u", "v"), 5))
  expect_error(plot_bar(d[, c("b01", "num")], with = "b01"), "No features left to plot.", fixed = TRUE,
               class = "dataexplorer_skip")
  expect_error(plot_bar(d, with = "b01", by = "g"), "No features left to plot after removing `g`", fixed = TRUE,
               class = "dataexplorer_skip")
})

test_that("bars broken down by a feature are ordered by their whole length (#353)", {
  d <- data.frame(k = rep(c("A", "B"), c(10, 18)), by = c(rep("g1", 10), rep(c("g1", "g2"), 9)))
  ## The last is drawn on top
  expect_identical(axis_labels(plot_bar(d, by = "by", by_position = "stack")[[1]], "y"), c("A", "B"))
})

test_that("categories are labelled in full (#353)", {
  d <- data.frame(a = c("p___q", "p___q", "p___q", "p___r", "p___r", "p", NA, NA, NA, NA))
  for (order_bar in c(TRUE, FALSE)) {
    expect_setequal(axis_labels(plot_bar(d, order_bar = order_bar)[[1]], "y"), if (order_bar) c("p___q", "p___r", "p", "NA") else c("p___q", "p___r", "p", NA))
  }
  expect_identical(axis_labels(plot_bar(d)[[1]], "y"), c("p", "p___r", "p___q", "NA"))
})

test_that("`with` sums a factor or text of numbers where the decimal mark is a comma (#353)", {
  withr::local_options(OutDec = ",")
  ## R writes these labels with a comma there
  d <- data.frame(g = c("a", "b", "a"), f = factor(c(1.5, 2.5, 3)))
  expect_identical(levels(d$f), c("1,5", "2,5", "3"))
  d$s <- as.character(d$f)
  d$point <- c("1.5", "2.5", "3")
  for (with in c("f", "s", "point")) {
    p <- expect_no_warning(plot_bar(d[c("g", with)], with = with))
    expect_identical(p[[1]]$data$frequency, c(4.5, 2.5))
  }
})

test_that("a numeric or date `by` without any value is one group of missing values (#353)", {
  for (by in list(rep(NA_real_, 20), as.Date(rep(NA, 20)))) {
    d <- data.frame(n = by, x = as.numeric(1:20))
    expect_identical(axis_labels(plot_boxplot(d, by = "n")[[1]], "y"), NA_character_)
    expect_identical(as.character(unique(plot_qq(d, by = "n")[[1]]$data$group)), NA_character_)
  }
})
