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
  expect_error(validate_de_stats(list()), "de_stats")
  expect_error(validate_de_stats(new_de_stats(c("a", "b"))), "section")
  expect_error(validate_de_stats(new_de_stats(NA_character_)), "section")
  expect_error(validate_de_stats(new_de_stats("a", tables = list(data.table(a = 1)))), "named")
  expect_error(validate_de_stats(new_de_stats("a", tables = list(x = 1:3))), "tables")
  expect_error(validate_de_stats(new_de_stats("a", notes = 1)), "notes")
  expect_error(validate_de_stats(new_de_stats("a", skipped = c("x", "y"))), "skipped")
  expect_silent(validate_de_stats(new_de_stats("a", tables = list(m = diag(2)), skipped = "why")))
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

test_that("profile_missing is the missing statistics in the input's class", {
  s <- .stats_missing(data.table(airquality), .col_meta(data.table(airquality)))
  out <- profile_missing(airquality)
  expect_identical(class(out), "data.frame")
  expect_equal(data.table(out), s$tables$profile)
})
