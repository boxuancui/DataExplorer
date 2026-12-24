## Statistics of each report section (.stats_*), computed without drawing

test_that("new_de_stats builds a valid de_stats object", {
  x <- new_de_stats("bar", tables = list(counts = data.table(a = 1:2)), notes = "a note")
  expect_s3_class(x, "de_stats")
  expect_named(x, c("section", "tables", "notes", "skipped"))
  expect_identical(x$section, "bar")
  expect_identical(x$notes, "a note")
  expect_null(x$skipped)
  expect_identical(validate_de_stats(x), x)
  expect_invisible(validate_de_stats(x))
  expect_identical(new_de_stats("missing")$tables, list())
  expect_identical(new_de_stats("missing")$notes, character())
})

test_that("validate_de_stats rejects malformed objects", {
  ## Built by hand: new_de_stats validates what it builds
  stats <- function(section = "a", tables = list(), notes = character(), skipped = NULL) {
    structure(list(section = section, tables = tables, notes = notes, skipped = skipped), class = "de_stats")
  }
  expect_error(validate_de_stats(list()), "de_stats")
  expect_error(validate_de_stats(stats(section = c("a", "b"))), "section")
  expect_error(validate_de_stats(stats(section = NA_character_)), "section")
  expect_error(validate_de_stats(stats(tables = list(data.table(a = 1)))), "named")
  expect_error(validate_de_stats(stats(tables = list(x = 1:3))), "tables")
  expect_error(validate_de_stats(stats(notes = 1)), "notes")
  expect_error(validate_de_stats(stats(skipped = c("x", "y"))), "skipped")
  expect_error(validate_de_stats(stats(tables = list(x = list(data.table(a = 1), 1:3)))), "tables")
  expect_silent(validate_de_stats(stats(tables = list(m = diag(2)), skipped = "why")))
  expect_silent(validate_de_stats(stats(tables = list(groups = list(a = data.table(a = 1), b = data.table(b = 2))))))
})

test_that("new_de_stats refuses to build malformed objects", {
  expect_error(new_de_stats(c("a", "b")), "`section` must be a single string.", fixed = TRUE)
  expect_error(new_de_stats(NA_character_), "`section` must be a single string.", fixed = TRUE)
  expect_error(new_de_stats("a", tables = list(data.table(a = 1))), "`tables` must be named.", fixed = TRUE)
  expect_error(new_de_stats("a", tables = list(x = 1:3)), "`tables` must contain", fixed = TRUE)
  expect_error(new_de_stats("a", notes = 1), "`notes` must be a character vector.", fixed = TRUE)
  expect_error(new_de_stats("a", skipped = c("x", "y")), "`skipped` must be NULL or a single string.", fixed = TRUE)
  expect_visible(new_de_stats("a", tables = list(m = diag(2)), skipped = "why"))
})

test_that("format and print show section, table dimensions and notes", {
  x <- new_de_stats(
    "bar",
    tables = list(counts = data.table(a = 1:3, b = 1:3), matrix = diag(2)),
    notes = "first line\nsecond line"
  )
  expect_identical(format(x), c(
    "<de_stats: bar>",
    "  counts: 3 x 2",
    "  matrix: 2 x 2",
    "  note: first line",
    "        second line"
  ))
  expect_identical(format(new_de_stats("prcomp", skipped = "no data")), c("<de_stats: prcomp>", "  skipped: no data"))
  expect_output(out <- print(x), "<de_stats: bar>\n  counts: 3 x 2", fixed = TRUE)
  expect_identical(out, x)
  capture.output(vis <- withVisible(print(x)))
  expect_false(vis$visible)
})

test_that(".stats_skip signals a dataexplorer_skip error with the given message and call", {
  cnd <- tryCatch(.stats_skip("Nothing to plot!", quote(plot_bar(x))), error = identity)
  expect_s3_class(cnd, "dataexplorer_skip")
  expect_s3_class(cnd, "error")
  expect_identical(conditionMessage(cnd), "Nothing to plot!")
  expect_identical(conditionCall(cnd), quote(plot_bar(x)))
})

test_that(".with_notes emits notes as today's messages and warnings, in order, and muffles them", {
  f <- function() {
    .with_notes({
      .stats_note("a message")
      .stats_note("a warning", "warning")
      "value"
    }, sys.call())
  }
  conds <- list()
  out <- withCallingHandlers(
    f(),
    condition = function(c) {
      conds[[length(conds) + 1L]] <<- c
      if (inherits(c, "message")) invokeRestart("muffleMessage")
      if (inherits(c, "warning")) invokeRestart("muffleWarning")
    }
  )
  expect_identical(out, "value")
  expect_length(conds, 2L)
  expect_identical(class(conds[[1]]), c("simpleMessage", "message", "condition"))
  expect_identical(conditionMessage(conds[[1]]), "a message\n")
  expect_identical(conditionCall(conds[[1]]), quote(f()))
  expect_identical(class(conds[[2]]), c("simpleWarning", "warning", "condition"))
  expect_identical(conditionMessage(conds[[2]]), "a warning")
  expect_identical(conditionCall(conds[[2]]), quote(f()))
})

test_that(".stats_note is silent without .with_notes and returns its text", {
  expect_silent(out <- .stats_note("quiet"))
  expect_identical(out, "quiet")
})

test_that(".stats_missing profiles missing values per column", {
  dt <- data.table(a = c(1, NA, 3), b = c(NA, NA, "x"), c = 1:3)
  s <- .stats_missing(dt, .col_meta(dt))
  expect_s3_class(s, "de_stats")
  expect_identical(s$section, "missing")
  expect_named(s$tables, "profile")
  p <- s$tables$profile
  expect_identical(as.character(p$feature), c("a", "b", "c"))
  expect_identical(levels(p$feature), c("b", "a", "c"))
  expect_identical(p$num_missing, c(1L, 2L, 0L))
  expect_equal(p$pct_missing, c(1 / 3, 2 / 3, 0))
  expect_identical(s$notes, character())
  expect_null(s$skipped)
})

test_that(".stats_missing keeps today's error for data without columns", {
  cnd <- tryCatch(profile_missing(data.frame()), error = identity)
  expect_identical(conditionMessage(cnd), "non-numeric argument to binary operator")
  expect_identical(conditionCall(cnd), quote(num_missing / nrow(data)))
  ## plot_missing stops the same way; introduce and plot_intro report an empty data set (#252)
  cnd <- tryCatch(plot_missing(data.frame()), error = identity)
  expect_identical(conditionMessage(cnd), "non-numeric argument to binary operator")
  expect_identical(conditionCall(cnd), quote(num_missing / nrow(data)))
  expect_identical(introduce(data.frame())$columns, 0L)
  expect_s3_class(suppressWarnings(plot_intro(data.frame())), "ggplot")
})

test_that("profile_missing is the missing statistics in the input's class", {
  s <- .stats_missing(data.table(airquality), .col_meta(data.table(airquality)))
  out <- profile_missing(airquality)
  expect_identical(class(out), "data.frame")
  expect_equal(data.table(out), s$tables$profile)
})

test_that(".stats_intro describes rows, columns and missing values in one row", {
  dt <- data.table(a = c(1, NA, 3), b = c("x", "y", "z"), d = as.Date("2020-01-01") + 0:2, e = NA)
  s <- .stats_intro(dt, .col_meta(dt))
  expect_s3_class(s, "de_stats")
  expect_identical(s$section, "intro")
  expect_named(s$tables, "intro")
  intro <- s$tables$intro
  expect_identical(nrow(intro), 1L)
  expect_identical(intro$rows, 3L)
  expect_identical(intro$columns, 4L)
  expect_identical(intro$discrete_columns, 2L)
  expect_identical(intro$continuous_columns, 1L)
  expect_identical(intro$all_missing_columns, 1L)
  expect_identical(intro$total_missing_values, 4L)
  expect_identical(intro$complete_rows, 0L)
  expect_identical(intro$total_observations, 12L)
  expect_identical(intro$memory_usage, as.numeric(object.size(dt)))
})

test_that("introduce is the intro statistics in the input's class", {
  s <- .stats_intro(data.table(iris), .col_meta(data.table(iris)))
  out <- introduce(iris)
  expect_identical(class(out), "data.frame")
  expect_equal(data.table(out), s$tables$intro)
})

test_that(".stats_bar counts each category", {
  dt <- data.table(g = c("a", "a", "b"))
  s <- .stats_bar(dt, .col_meta(dt, binary_as_factor = TRUE), with = NULL, by = NULL, maxcat = 50)
  expect_s3_class(s, "de_stats")
  expect_identical(s$section, "bar")
  expect_named(s$tables, c("counts", "ignored", "features"))
  counts <- s$tables$counts
  expect_named(counts, c("variable", "value", "frequency"))
  expect_identical(as.character(counts$variable), c("g", "g"))
  expect_identical(counts$value, c("a", "b"))
  expect_identical(counts$frequency, c(2L, 1L))
  expect_identical(nrow(s$tables$ignored), 0L)
  expect_identical(s$tables$features$feature, "g")
  expect_identical(s$notes, character())
})

test_that(".stats_bar sums `with` and breaks down by `by`", {
  dt <- data.table(g = c("a", "a", "b", "b"), h = c("x", "y", "x", "x"), v = c(1, 2, 5, NA))
  meta <- .col_meta(dt, binary_as_factor = TRUE)
  with_v <- .stats_bar(dt, meta, with = "v", by = NULL, maxcat = 50)$tables$counts
  expect_identical(with_v[variable == "g", frequency], c(3, 5))
  by_h <- .stats_bar(dt, meta, with = NULL, by = "h", maxcat = 50)
  expect_named(by_h$tables$counts, c("variable", "value", "h", "frequency"))
  expect_identical(by_h$tables$counts$frequency, c(1L, 1L, 2L))
  ## `by` keeps its page slot, as it always has
  expect_identical(by_h$tables$features$feature, c("g", "h"))
})

test_that(".stats_bar groups a date `by` into 5 time periods", {
  dt <- data.table(g = rep(c("a", "b"), 5), d = as.Date("2020-01-01") + 0:9)
  s <- .stats_bar(dt, .col_meta(dt, binary_as_factor = TRUE), with = NULL, by = "d", maxcat = 50)
  counts <- s$tables$counts
  expect_named(counts, c("variable", "value", "d", "frequency"))
  expect_s3_class(counts$d, "factor")
  expect_identical(levels(counts$d), levels(.groupBy(dt$d)))
  expect_identical(as.character(unique(counts$variable)), "g")
  expect_identical(sum(counts$frequency), 10L)
  expect_identical(s$tables$features$feature, c("g", "d"))
})

test_that(".stats_bar sums `with` broken down by `by`", {
  dt <- data.table(g = c("a", "a", "b", "b"), h = c("x", "y", "x", "x"), v = c(1, 2, 5, 7))
  counts <- .stats_bar(dt, .col_meta(dt, binary_as_factor = TRUE), with = "v", by = "h", maxcat = 50)$tables$counts
  expect_named(counts, c("variable", "value", "h", "frequency"))
  expect_identical(as.character(counts$variable), c("g", "g", "g"))
  expect_identical(counts$value, c("a", "a", "b"))
  expect_identical(counts$h, c("x", "y", "x"))
  expect_identical(counts$frequency, c(1, 2, 12))
})

test_that(".stats_bar ignores features above maxcat, with today's message as a note", {
  dt <- data.table(g = letters[1:3], h = c("x", "x", "y"))
  s <- .stats_bar(dt, .col_meta(dt, binary_as_factor = TRUE), with = NULL, by = NULL, maxcat = 2)
  expect_identical(s$tables$ignored, data.table(name = "g", categories = 3))
  expect_identical(s$tables$features$feature, "h")
  expect_identical(s$notes, "1 columns ignored with more than 2 categories.\ng: 3 categories\n")
  expect_message(
    .with_notes(.stats_bar(dt, .col_meta(dt), with = NULL, by = NULL, maxcat = 2), quote(plot_bar(dt))),
    "1 columns ignored with more than 2 categories.\ng: 3 categories\n\n", fixed = TRUE
  )
})

test_that(".stats_bar skips data without discrete features, with today's messages", {
  dt <- data.table(x = 1:3 + 0.5)
  cnd <- tryCatch(.stats_bar(dt, .col_meta(dt), NULL, NULL, 50), error = identity)
  expect_s3_class(cnd, "dataexplorer_skip")
  expect_identical(conditionMessage(cnd), "No discrete features found!")
  dt <- data.table(g = letters[1:3])
  cnd <- tryCatch(.stats_bar(dt, .col_meta(dt), NULL, NULL, 2), error = identity)
  expect_s3_class(cnd, "dataexplorer_skip")
  expect_identical(conditionMessage(cnd), "Note: All discrete features ignored! Nothing to plot!")
  ## The note comes before the error
  conds <- character()
  try(withCallingHandlers(
    .with_notes(.stats_bar(dt, .col_meta(dt), NULL, NULL, 2), quote(plot_bar(dt))),
    message = function(m) {conds <<- c(conds, "message"); invokeRestart("muffleMessage")},
    error = function(e) conds <<- c(conds, class(e)[1])
  ), silent = TRUE)
  expect_identical(conds, c("message", "dataexplorer_skip"))
})

test_that("plot_bar errors keep their call", {
  cnd <- tryCatch(plot_bar(data.frame(x = 1:3 + 0.5)), error = identity)
  expect_s3_class(cnd, "dataexplorer_skip")
  expect_identical(conditionCall(cnd), quote(plot_bar(data.frame(x = 1:3 + 0.5))))
  ## A `by` that is a column but not a discrete feature keeps the call; one that is no column has none (#251)
  cnd <- tryCatch(plot_bar(data.frame(g = c("a", "b", "a"), n = c(1.5, 2.5, 3)), by = "n"), error = identity)
  expect_false(inherits(cnd, "dataexplorer_skip"))
  expect_identical(conditionMessage(cnd), "n is not found as a discrete feature!")
  expect_identical(conditionCall(cnd), quote(plot_bar(data.frame(g = c("a", "b", "a"), n = c(1.5, 2.5, 3)), by = "n")))
})

test_that("plot_bar coercion warnings for `with` keep their call", {
  df <- data.frame(g = c("a", "b", "a"), v = c("1", "x", "2"))
  w <- tryCatch(plot_bar(df, with = "v"), warning = identity)
  expect_s3_class(w, "simpleWarning")
  expect_identical(conditionMessage(w), "NAs introduced by coercion")
  expect_identical(conditionCall(w), quote(plot_bar(df, with = "v")))
})

test_that(".stats_correlation computes the correlation matrix", {
  dt <- data.table(iris)
  s <- .stats_correlation(dt, .col_meta(dt), "continuous", 20L, list())
  expect_s3_class(s, "de_stats")
  expect_identical(s$section, "correlation")
  expect_named(s$tables, "matrix")
  m <- s$tables$matrix
  expect_identical(dim(m), c(4L, 4L))
  expect_equal(m["Sepal.Length", "Petal.Length"], 0.8717538, tolerance = 1e-6)
  ## Discrete features are dummified
  m_all <- .stats_correlation(dt, .col_meta(dt), "all", 20L, list())$tables$matrix
  expect_identical(colnames(m_all), c(names(iris)[1:4], paste0("Species_", levels(iris$Species))))
  m_disc <- .stats_correlation(dt, .col_meta(dt), "discrete", 20L, list())$tables$matrix
  expect_identical(dim(m_disc), c(3L, 3L))
  ## cor_args are passed to cor
  aq <- data.table(airquality)
  m_aq <- .stats_correlation(aq, .col_meta(aq), "all", 20L, list(use = "pairwise.complete.obs"))$tables$matrix
  expect_false(anyNA(m_aq))
})

test_that(".stats_correlation leaves dates out, also when given all columns", {
  dt <- data.table(a = c(1, 3, 2, 5), b = c(2, 1, 4, 3), d = as.Date("2020-01-01") + 0:3)
  m <- .stats_correlation(dt, .col_meta(dt), "all", 20L, list())$tables$matrix
  expect_identical(colnames(m), c("a", "b"))
})

test_that(".stats_correlation skips data it cannot correlate, with today's messages", {
  skip_msg <- function(dt, type) {
    cnd <- tryCatch(.stats_correlation(dt, .col_meta(dt), type, 20L, list()), error = identity)
    expect_s3_class(cnd, "dataexplorer_skip")
    conditionMessage(cnd)
  }
  expect_identical(skip_msg(data.table(d = as.Date("2020-01-01") + 0:2), "all"), "No continuous or discrete features found!")
  expect_identical(skip_msg(data.table(g = c("a", "b", "a")), "continuous"), "Not enough continuous features!")
  expect_identical(skip_msg(data.table(x = c(1, 2, 4)), "discrete"), "No discrete features found!")
  cnd <- tryCatch(plot_correlation(data.frame(x = c(1, 2, 4)), type = "d"), error = identity)
  expect_identical(conditionCall(cnd), quote(plot_correlation(data.frame(x = c(1, 2, 4)), type = "d")))
})

test_that("the signs of the loadings do not depend on the order of the rows (#340)", {
  largest <- function(r) apply(as.matrix(r[, -1L]), 2L, function(v) v[which(abs(v) >= max(abs(v)) * (1 - 1e-6))[1L]])
  rotation <- function(d, ...) .stats_prcomp(data.table::as.data.table(d), 50L, list(scale. = TRUE), 1, ...)$tables$rotation
  set.seed(1)
  for (d in list(iris[, 1:4], mtcars, stats::na.omit(airquality))) {
    r <- rotation(d)
    expect_true(all(largest(r) > 0))
    for (i in 1:5) expect_equal(rotation(d[sample(nrow(d)), ]), r)
    expect_equal(rotation(d[rev(seq_len(nrow(d))), ]), r)
    p <- unname(stats::prcomp(d, scale. = TRUE)$rotation)
    expect_equal(abs(unname(as.matrix(r[, -1L]))), abs(p))
  }
  ## Also with fewer components, by other arguments, and in the plot
  r <- .stats_prcomp(data.table(mtcars), 50L, list(scale. = TRUE, rank. = 3L), 0.8)$tables$rotation
  expect_true(all(largest(r) > 0))
  expect_true(all(largest(.stats_prcomp(data.table(mtcars), 50L, list(), 1)$tables$rotation) > 0))
  drawn <- function(d) {
    p <- plot_prcomp(d)$page_1$data
    p$value[order(p$variable, p$Feature)]
  }
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  expect_equal(drawn(mtcars[sample(32), ]), drawn(mtcars))
  ## Many columns take another way to the components
  x <- as.data.frame(matrix(stats::rnorm(700 * 230), 700))
  r <- rotation(x, wide = TRUE)
  expect_true(all(largest(r) > 0))
  expect_equal(rotation(x[sample(700), ], wide = TRUE), r, tolerance = 1e-6)
})

test_that(".stats_prcomp computes explained variance and rotation", {
  dt <- data.table(iris[, 1:4])
  s <- .stats_prcomp(dt, 50L, list(scale. = TRUE), 0.8)
  expect_s3_class(s, "de_stats")
  expect_identical(s$section, "prcomp")
  expect_named(s$tables, c("variance", "rotation", "dropped"))
  v <- s$tables$variance
  expect_named(v, c("pc", "var", "pct", "cum_pct", "kept"))
  expect_identical(v$kept, c(TRUE, FALSE, FALSE, FALSE))
  expect_identical(s$tables$dropped, data.table(name = character(0)))
  expect_identical(v$pc, paste0("PC", 1:4))
  expect_equal(v$pct[1], 0.7296, tolerance = 1e-4)
  expect_equal(v$cum_pct[4], 1)
  ## Rotation keeps the components up to variance_cap (at least the first)
  r <- s$tables$rotation
  expect_identical(names(r), c("Feature", "PC1"))
  expect_identical(r$Feature, names(iris)[1:4])
  expect_identical(names(.stats_prcomp(dt, 50L, list(scale. = TRUE), 1)$tables$rotation), c("Feature", paste0("PC", 1:4)))
  ## Discrete features are dummified and dates left out
  iris_d <- data.table(iris, d = as.Date("2020-01-01") + seq_len(150))
  s_all <- .stats_prcomp(iris_d, 50L, list(scale. = TRUE), 0.8)
  expect_equal(s_all$tables$variance$pct[1], 0.6220646, tolerance = 1e-6)
  expect_identical(s_all$tables$rotation$Feature, c(names(iris)[1:4], paste0("Species_", levels(iris$Species))))
  expect_identical(s_all$notes, character())
})

test_that(".stats_prcomp drops zero-variance features, with today's warning as a note", {
  dt <- data.table(k = rep(1, 10), r = c(5, 3, 8, 1, 9, 2, 7, 4, 6, 10), s = c(2, 4, 1, 3, 5, 7, 6, 9, 8, 10))
  text <- "The following features are dropped due to zero variance:\n\t* k\n"
  s <- .stats_prcomp(dt, 50L, list(scale. = TRUE), 0.8)
  expect_identical(s$notes, text)
  expect_identical(s$tables$dropped, data.table(name = "k"))
  expect_identical(s$tables$rotation$Feature, c("r", "s"))
  w <- tryCatch(.with_notes(.stats_prcomp(dt, 50L, list(scale. = TRUE), 0.8), quote(plot_prcomp(dt))), warning = identity)
  expect_s3_class(w, "simpleWarning")
  expect_identical(conditionMessage(w), text)
  expect_identical(conditionCall(w), quote(plot_prcomp(dt)))
})

test_that(".stats_prcomp skips data it cannot analyse, with today's messages in order", {
  dt <- data.table(d = as.Date("2020-01-01") + 0:2)
  cnd <- tryCatch(.stats_prcomp(dt, 50L, list(scale. = TRUE), 0.8), error = identity)
  expect_s3_class(cnd, "dataexplorer_skip")
  expect_identical(conditionMessage(cnd), "No continuous or discrete features found!")
  ## Missing values: prcomp's message, then the skip
  dt <- data.table(k = rep(1, 10), m = c(NA, 1:9), r = c(5, 3, 8, 1, 9, 2, 7, 4, 6, 10))
  conds <- list()
  cnd <- tryCatch(withCallingHandlers(
    .with_notes(.stats_prcomp(dt, 50L, list(scale. = TRUE), 0.8), quote(plot_prcomp(dt))),
    warning = function(w) {conds[[length(conds) + 1L]] <<- w; invokeRestart("muffleWarning")},
    message = function(m) {conds[[length(conds) + 1L]] <<- m; invokeRestart("muffleMessage")}
  ), error = identity)
  expect_identical(vapply(conds, function(c) class(c)[1], ""), c("simpleWarning", "simpleMessage"))
  expect_identical(conditionMessage(conds[[2]]), "infinite or missing values in 'x'\n")
  expect_s3_class(cnd, "dataexplorer_skip")
  expect_identical(conditionMessage(cnd), "\nConsider passing `na.omit(data)` as input.")
  expect_identical(cnd$section, "prcomp")
  expect_identical(cnd$notes, c("The following features are dropped due to zero variance:\n\t* k\n", "infinite or missing values in 'x'"))
})

test_that(".stats_distribution melts numbers, dates and date-times into separate groups", {
  dt <- data.table(
    x = c(1.5, 2.5, 3.5), b = c(0, 1, 0), g = c("u", "v", "u"),
    d = as.Date("2020-01-01") + 0:2, t = as.POSIXct("2020-01-01", tz = "UTC") + 3600 * 0:2, e = as.Date("2021-01-01") + 0:2
  )
  s <- .stats_distribution(dt, .col_meta(dt, binary_as_factor = TRUE), by = NULL)
  expect_s3_class(s, "de_stats")
  expect_identical(s$section, "distribution")
  expect_named(s$tables, "groups")
  groups <- s$tables$groups
  expect_named(groups, c("continuous", "date", "datetime"))
  expect_identical(levels(groups$continuous$variable), "x")
  expect_identical(groups$continuous$value, c(1.5, 2.5, 3.5))
  expect_identical(levels(groups$date$variable), c("d", "e"))
  expect_s3_class(groups$date$value, "Date")
  expect_s3_class(groups$datetime$value, "POSIXct")
  ## A binary number is continuous unless binary_as_factor
  groups2 <- .stats_distribution(dt, .col_meta(dt), by = NULL)$tables$groups
  expect_identical(levels(groups2$continuous$variable), c("x", "b"))
  expect_identical(format(s), c("<de_stats: distribution>", "  groups: 3 x 2, 6 x 2, 3 x 2"))
})

test_that(".stats_distribution breaks groups down by a grouped `by` feature", {
  dt <- data.table(x = c(1, 2, 3, 4, 5), y = c(5, 3, 1, 2, 4), g = c("u", "v", "u", "v", "u"))
  groups <- .stats_distribution(dt, .col_meta(dt, binary_as_factor = TRUE), by = "g")$tables$groups
  expect_named(groups$continuous, c("by_f", "variable", "value"))
  expect_identical(groups$continuous$by_f, rep(dt$g, 2))
  ## A numeric `by` is cut into 5 ranges and left out of the features
  groups <- .stats_distribution(dt, .col_meta(dt, binary_as_factor = TRUE), by = "x")$tables$groups
  expect_identical(as.character(unique(groups$continuous$variable)), "y")
  expect_s3_class(groups$continuous$by_f, "factor")
  expect_length(levels(groups$continuous$by_f), 5L)
})

test_that(".stats_distribution breaks groups down by a date `by` grouped into 5 time periods", {
  dt <- data.table(x = c(5, 3, 1, 2, 4, 6), d = as.Date("2020-01-01") + c(0, 10, 20, 30, 40, 50))
  groups <- .stats_distribution(dt, .col_meta(dt, binary_as_factor = TRUE), by = "d")$tables$groups
  ## The `by` date is left out of the date group, which is then empty
  expect_named(groups, "continuous")
  expect_named(groups$continuous, c("by_f", "variable", "value"))
  expect_identical(groups$continuous$by_f, .groupBy(dt$d))
  expect_length(levels(groups$continuous$by_f), 5L)
})

test_that(".stats_distribution skips data without continuous or date features, with today's messages", {
  skip_msg <- function(dt, by = NULL) {
    cnd <- tryCatch(.stats_distribution(dt, .col_meta(dt, binary_as_factor = TRUE), by), error = identity)
    expect_s3_class(cnd, "dataexplorer_skip")
    conditionMessage(cnd)
  }
  expect_identical(skip_msg(data.table(g = c("a", "b"), b = c(0, 1))), "No continuous or date features found!")
  expect_identical(skip_msg(data.table(x = c(1, 2, 3)), by = "x"), "No continuous or date features found!")
  ## An unknown `by` is an error, not a skip; plot_histogram stops on it before the statistics (#251)
  cnd <- tryCatch(plot_histogram(iris, by = "nope"), error = identity)
  expect_false(inherits(cnd, "dataexplorer_skip"))
  expect_identical(conditionMessage(cnd), "`by` is not a column: nope")
})

test_that("every section's statistics are valid de_stats objects", {
  dt <- data.table(iris, d = as.Date("2020-01-01") + seq_len(150))
  meta <- .col_meta(dt)
  for (s in list(
    .stats_missing(dt, meta),
    .stats_intro(dt, meta),
    .stats_bar(dt, .col_meta(dt, binary_as_factor = TRUE), NULL, NULL, 50),
    .stats_correlation(dt, meta, "all", 20L, list()),
    .stats_prcomp(dt, 50L, list(scale. = TRUE), 0.8),
    .stats_distribution(dt, .col_meta(dt, binary_as_factor = TRUE), NULL)
  )) expect_identical(validate_de_stats(s), s)
})

test_that("skip conditions carry their section and the notes recorded so far", {
  dt <- data.table(g = letters[1:3])
  cnd <- tryCatch(.stats_bar(dt, .col_meta(dt), NULL, NULL, 2), error = identity)
  expect_s3_class(cnd, "dataexplorer_skip")
  expect_identical(conditionMessage(cnd), "Note: All discrete features ignored! Nothing to plot!")
  expect_identical(cnd$section, "bar")
  expect_identical(cnd$notes, "1 columns ignored with more than 2 categories.\ng: 3 categories\n")
})

test_that(".stats_or_skip turns a skip into skipped statistics, keeping earlier notes", {
  dt <- data.table(g = letters[1:3])
  s <- .stats_or_skip(.stats_bar(dt, .col_meta(dt), NULL, NULL, 2), "bar")
  expect_s3_class(s, "de_stats")
  expect_identical(s$section, "bar")
  expect_identical(s$tables, list())
  expect_identical(s$skipped, "Note: All discrete features ignored! Nothing to plot!")
  expect_identical(s$notes, "1 columns ignored with more than 2 categories.\ng: 3 categories\n")
  expect_identical(validate_de_stats(s), s)
  ## Statistics that run are returned as they are
  ok <- .stats_bar(dt, .col_meta(dt), NULL, NULL, 50)
  expect_identical(.stats_or_skip(.stats_bar(dt, .col_meta(dt), NULL, NULL, 50), "bar"), ok)
  ## Other errors are not caught
  expect_error(.stats_or_skip(.stats_bar(dt, .col_meta(dt), NULL, "nope", 50), "bar"), "nope is not found")
})

test_that("statistics skips carry the call they are given", {
  call <- quote(plot_it(dt))
  skip_call <- function(expr) {
    cnd <- tryCatch(expr, error = identity)
    expect_s3_class(cnd, "dataexplorer_skip")
    conditionCall(cnd)
  }
  dt <- data.table(x = c(1, 2, 4))
  expect_identical(skip_call(.stats_bar(dt, .col_meta(dt), NULL, NULL, 50, call = call)), call)
  expect_identical(skip_call(.stats_correlation(dt, .col_meta(dt), "discrete", 20L, list(), call = call)), call)
  dt <- data.table(d = as.Date("2020-01-01") + 0:2)
  expect_identical(skip_call(.stats_prcomp(dt, 50L, list(scale. = TRUE), 0.8, call = call)), call)
  dt <- data.table(g = letters[1:3])
  expect_identical(skip_call(.stats_distribution(dt, .col_meta(dt, binary_as_factor = TRUE), NULL, call = call)), call)
  ## Plot functions pass their own call, wherever they are called from
  cnd <- tryCatch(lapply(list(data.frame(x = 1:3)), function(d) plot_correlation(d, type = "d")), error = identity)
  expect_identical(conditionCall(cnd), quote(plot_correlation(d, type = "d")))
})
