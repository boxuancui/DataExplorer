## plotDataExplorer() and its methods are deprecated but still return what they always have
deprecated_plot <- function() {
  ggplot(data.frame(x = c("a", "b"), y = 1:2), aes(x, y)) + geom_col()
}
deprecated_pages <- function() {
  dt <- data.frame(variable = rep(c("p", "q", "r"), each = 4), value = 1:12)
  list(
    ggplot(dt[dt$variable %in% c("p", "q"), ], aes(value)) + geom_histogram(bins = 3),
    ggplot(dt[dt$variable == "r", ], aes(value)) + geom_histogram(bins = 3)
  )
}

test_that("plotDataExplorer() warns and returns the themed single plot", {
  pdf(NULL)
  on.exit(dev.off())
  p <- deprecated_plot()
  class(p) <- c("single", class(p))
  expect_warning(
    out <- withVisible(plotDataExplorer(p, title = "t", ggtheme = theme_light(), theme_config = list("legend.position" = "top"))),
    "deprecated"
  )
  expect_false(out$visible)
  expect_s3_class(out$value, "single")
  expect_identical(get_labs(out$value)$title, "t")
  expect_identical(fingerprint(out$value), fingerprint(p + ggtitle("t") + theme_light() + theme(legend.position = "top")))
})

test_that("plotDataExplorer() warns once per call", {
  pdf(NULL)
  on.exit(dev.off())
  p <- deprecated_plot()
  class(p) <- c("single", class(p))
  n <- 0L
  withCallingHandlers(
    plotDataExplorer(p, title = NULL, ggtheme = theme_gray(), theme_config = list()),
    warning = function(w) {
      n <<- n + 1L
      invokeRestart("muffleWarning")
    }
  )
  expect_identical(n, 1L)
})

test_that("plotDataExplorer() warns and returns the named pages for multiple plots", {
  pdf(NULL)
  on.exit(dev.off())
  pages <- deprecated_pages()
  class(pages) <- c("multiple", class(pages))
  expect_warning(
    out <- withVisible(plotDataExplorer(
      pages, title = "t", ggtheme = theme_gray(), theme_config = list(),
      page_layout = list("Page 1" = 1:2, "Page 2" = 3L),
      facet_wrap_args = list("facet" = ~ variable, "nrow" = 1L, "ncol" = 2L)
    )),
    "deprecated"
  )
  expect_false(out$visible)
  expect_named(out$value, c("page_1", "page_2"))
  expect_identical(get_labs(out$value$page_2)$caption, "Page 2")
  expect_identical(facet_names(out$value), list(page_1 = c("p", "q"), page_2 = "r"))
})

test_that("plotDataExplorer methods warn when called directly", {
  pdf(NULL)
  on.exit(dev.off())
  p <- deprecated_plot()
  expect_warning(
    out <- plotDataExplorer.single(p, title = "t", ggtheme = theme_gray(), theme_config = list()),
    "deprecated"
  )
  expect_identical(get_labs(out)$title, "t")
  expect_warning(
    out <- plotDataExplorer.multiple(
      deprecated_pages(), title = NULL, ggtheme = theme_gray(), theme_config = list(),
      page_layout = list("Page 1" = 1:2, "Page 2" = 3L),
      facet_wrap_args = list("facet" = ~ variable)
    ),
    "deprecated"
  )
  expect_named(out, c("page_1", "page_2"))
  expect_warning(
    out <- withVisible(plotDataExplorer.grid(
      list(p, p), title = NULL, ggtheme = theme_gray(), theme_config = list(),
      page_layout = list("Page 1" = 1:2), nrow = 1L, ncol = 2L
    )),
    "deprecated"
  )
  expect_false(out$visible)
  expect_length(out$value, 2L)
  expect_true(all(vapply(out$value, is_ggplot, TRUE)))
})

test_that("plotDataExplorer() warns and dispatches grid-classed plots", {
  pdf(NULL)
  on.exit(dev.off())
  p <- deprecated_plot()
  plots <- list(p, p)
  class(plots) <- c("grid", class(plots))
  n <- 0L
  out <- withVisible(withCallingHandlers(
    plotDataExplorer(
      plots, title = "t", ggtheme = theme_light(), theme_config = list(),
      page_layout = list("Page 1" = 1L, "Page 2" = 2L), nrow = 1L, ncol = 1L
    ),
    warning = function(w) {
      expect_match(conditionMessage(w), "deprecated")
      n <<- n + 1L
      invokeRestart("muffleWarning")
    }
  ))
  expect_identical(n, 1L)
  expect_false(out$visible)
  expect_length(out$value, 2L)
  expect_identical(fingerprint(out$value[[1]]), fingerprint(p + theme_light()))
})

test_that("parallel = TRUE warns once per session and is ignored", {
  pdf(NULL)
  on.exit(dev.off())
  reset <- function() rm(list = ls(.warned_once), envir = .warned_once)
  reset()
  withr::defer(reset())
  expect_warning(
    out <- plot_histogram(iris, parallel = TRUE),
    "`parallel` is deprecated and ignored; plots are built serially.",
    fixed = TRUE
  )
  expect_identical(lapply(out, fingerprint), lapply(plot_histogram(iris, parallel = FALSE), fingerprint))
  expect_no_warning(plot_bar(iris, parallel = TRUE))
  expect_no_warning(plot_histogram(iris))
})

test_that("parallel = FALSE never warns", {
  pdf(NULL)
  on.exit(dev.off())
  reset <- function() rm(list = ls(.warned_once), envir = .warned_once)
  reset()
  withr::defer(reset())
  expect_no_warning(plot_qq(iris, parallel = FALSE))
  expect_no_warning(plot_boxplot(iris, by = "Species"))
})
