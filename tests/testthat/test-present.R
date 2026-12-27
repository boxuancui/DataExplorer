test_that(".page_layout splits feature indices into named pages", {
  expect_identical(.page_layout(3L, 3L, 10L), list("Page 1" = 1:9, "Page 2" = 10L))
  expect_identical(.page_layout(2L, 2L, 4L), list("Page 1" = 1:4))
  expect_identical(.page_layout(1L, 2L, 5L), list("Page 1" = 1:2, "Page 2" = 3:4, "Page 3" = 5L))
  expect_identical(.page_layout(4L, 4L, 1L), list("Page 1" = 1L))
})

test_that(".page_layout returns no pages for no features", {
  expect_identical(.page_layout(3L, 3L, 0L), list())
})

test_that(".paginate builds one page per group of features", {
  seen <- list()
  out <- .paginate(letters[1:5], 2L, 2L, function(f) {
    seen[[length(seen) + 1L]] <<- f
    ggplot(data.frame(x = f), aes(x)) + geom_bar()
  })
  expect_identical(seen, list(letters[1:4], "e"))
  expect_identical(out$layout, list("Page 1" = 1:4, "Page 2" = 5L))
  expect_length(out$plots, 2L)
  expect_true(all(vapply(out$plots, is_ggplot, TRUE)))
})

test_that(".paginate refuses no features: callers say why nothing is left (#226)", {
  expect_error(.paginate(character(0), 3L, 3L, function(f) ggplot()), "No features left to plot.", fixed = TRUE, class = "dataexplorer_skip")
})

test_that(".present_single adds the title and theme and returns the plot invisibly", {
  local_device()
  p <- ggplot(data.frame(x = c("a", "b"), y = 1:2), aes(x, y)) + geom_col()
  out <- withVisible(.present_single(p, title = "t", ggtheme = theme_light(), theme_config = list("legend.position" = "top")))
  expect_false(out$visible)
  expect_identical(get_labs(out$value)$title, "t")
  expect_identical(fingerprint(out$value), fingerprint(p + ggtitle("t") + theme_light() + theme(legend.position = "top")))
})

test_that(".present_pages names the pages and captions them when there are several", {
  local_device()
  dt <- data.frame(variable = rep(c("p", "q", "r"), each = 4), value = 1:12)
  pages <- .paginate(c("p", "q", "r"), 1L, 2L, function(f) ggplot(dt[dt$variable %in% f, ], aes(value)) + geom_histogram(bins = 3))
  out <- withVisible(.present_pages(
    pages$plots, pages$layout,
    facet_wrap_args = list("facet" = ~ variable, "nrow" = 1L, "ncol" = 2L),
    title = "t", ggtheme = theme_gray(), theme_config = list()
  ))
  expect_false(out$visible)
  expect_named(out$value, c("page_1", "page_2"))
  expect_identical(lapply(out$value, function(p) get_labs(p)$caption), list(page_1 = "Page 1", page_2 = "Page 2"))
  expect_identical(get_labs(out$value$page_1)$title, "t")
  expect_identical(facet_names(out$value), list(page_1 = c("p", "q"), page_2 = "r"))
  one <- .present_pages(pages$plots[1], pages$layout[1], facet_wrap_args = list("facet" = ~ variable), title = NULL, ggtheme = theme_gray(), theme_config = list())
  expect_named(one, "page_1")
  expect_identical(get_labs(one$page_1)$caption, "")
})

test_that("plots no longer carry the internal single/multiple classes", {
  local_device()
  internal <- c("single", "multiple")
  expect_false(any(internal %in% class(plot_missing(airquality))))
  expect_false(any(internal %in% class(plot_intro(airquality))))
  expect_false(any(internal %in% class(plot_correlation(iris))))
  for (out in list(plot_histogram(iris), plot_bar(iris), plot_qq(iris), plot_boxplot(iris, by = "Species"))) {
    expect_false(any(internal %in% class(out)))
    expect_false(any(internal %in% unlist(lapply(out, class))))
  }
  pca <- plot_prcomp(iris)
  expect_named(pca, c("page_0", "page_1"))
  expect_false(any(internal %in% unlist(lapply(pca, class))))
})

test_that(".check_parallel warns once per session, for any value other than FALSE", {
  local_warned_once()
  msg <- "`parallel` is deprecated and ignored; plots are built serially."
  expect_no_warning(.check_parallel(FALSE))
  expect_warning(out <- .check_parallel(TRUE), msg, fixed = TRUE)
  expect_null(out)
  expect_no_warning(.check_parallel(TRUE))
  for (value in list(1, NA, "yes")) {
    local_warned_once()
    expect_warning(.check_parallel(value), msg, fixed = TRUE)
  }
})

test_that("pages keep their features when a column shares a name used in the page code", {
  local_device()
  ## The old code read a column named `x` instead of the page indices; a column named `features` must not break pages either
  for (by in c("x", "features", "rows")) {
    d <- data.frame(a = 1:6, b = 6:1, c = c(2, 4, 1, 5, 3, 6), by = c(1, 2, 3, 1, 2, 3))
    names(d)[4] <- by
    out <- plot_scatterplot(d, by = by, nrow = 1L, ncol = 2L)
    expect_identical(facet_names(out), list(page_1 = c("a", "b"), page_2 = "c"))
  }
  dt <- data.table::data.table(variable = c("p", "q", "r"), features = "zzz", rows = FALSE)
  expect_identical(.page_rows(dt, c("p", "r"))$variable, c("p", "r"))
})

test_that("distribution and QQ plots refuse a repeated name instead of paging it (#235, #227)", {
  ## A repeated `x` used to be melted into an id column that the old page code read as the page indices (#235);
  ## repeated names now stop at the input (#227)
  d <- data.table::data.table(x = c(1, 4, 2, 8), g = c("u", "v", "u", "v"), x = c(9, 3, 5, 1), y = c(2, 2, 3, 1), check.names = FALSE)
  expect_error(plot_histogram(d), "^Column names must be unique: x$")
  expect_error(plot_density(d), "^Column names must be unique: x$")
  expect_error(plot_qq(d), "^Column names must be unique: x$")
})

test_that("laying out no features is a skip, not an internal error (#251)", {
  err <- tryCatch(DataExplorer:::.paginate(character(), 3L, 3L, identity), error = identity)
  expect_s3_class(err, "dataexplorer_skip")
  expect_identical(conditionMessage(err), "No features left to plot.")
})

test_that("arguments of labels replace the plot functions' own (#353)", {
  local_device()
  label_layer <- function(p) p$layers[[which(vapply(p$layers, function(l) inherits(l$geom, c("GeomLabel", "GeomText")), TRUE))[1L]]]
  own <- ggplot2::aes(label = "own")
  for (draw in list(
    function(...) plot_missing(airquality, geom_label_args = list(...)),
    function(...) plot_intro(airquality, geom_label_args = list(...)),
    function(...) plot_prcomp(iris, geom_label_args = list(...))[[1L]],
    function(...) plot_correlation(iris, type = "c", geom_text_args = list(...))
  )) {
    p <- draw(show.legend = TRUE, mapping = own, size = 2)
    expect_true(label_layer(p)$show.legend)
    expect_identical(unique(ggplot2::layer_data(p, 2L)$label), "own")
    ## The other defaults stay
    expect_false("own" %in% ggplot2::layer_data(draw(size = 2), 2L)$label)
  }
  expect_false(label_layer(plot_missing(airquality, geom_label_args = list(size = 2)))$show.legend)
  expect_length(plot_prcomp(iris, prcomp_args = list(scale. = TRUE, retx = TRUE)), 2L)
})
