test_that("test basic functionality", {
  set.seed(1)
  dt <- data.table(sapply(setNames(letters, letters), function(x) {
    assign(x, rnorm(100))
  }))
  dt2 <- copy(dt)
  n <- nrow(dt)
  drop_columns(dt, letters[2:25])
  drop_columns(dt2, seq(2, 25))
  expect_equal(dim(dt), c(n, 2))
  expect_equal(names(dt), c("a", "z"))
  expect_equal(dim(dt2), c(n, 2))
  expect_equal(names(dt2), c("a", "z"))
})

test_that("test non-data.table objects", {
  set.seed(1)
  df <- data.frame(sapply(setNames(letters, letters), function(x) {
    assign(x, rnorm(10))
  }))
  expect_equal(class(drop_columns(df, 2:25)), class(df))
  expect_equal(names(drop_columns(df, 2:25)), c("a", "z"))
  expect_equal(dim(drop_columns(df, 2:25)), c(nrow(df), 2))
})

test_that("duplicated column names can be dropped by position (#227)", {
  df <- setNames(data.frame(1:2, 3:4), c("a", "a"))
  out <- drop_columns(df, 2L)
  expect_identical(class(out), "data.frame")
  expect_identical(names(out), "a")
  expect_identical(out$a, 1:2)
  dt <- data.table::as.data.table(df)
  drop_columns(dt, 1L)
  expect_identical(names(dt), "a")
  expect_identical(dt$a, 3:4)
})

## data.tables whose internal pointer R has lost: data.table cannot drop their columns in place
unlinked_tables <- function(dt) {
  file <- withr::local_tempfile()
  saveRDS(dt, file)
  rda <- withr::local_tempfile()
  save(dt, file = rda)
  loaded <- new.env()
  load(rda, envir = loaded)
  list(readRDS(file), loaded$dt, structure(as.list(dt), row.names = seq_len(nrow(dt)), class = c("data.table", "data.frame")))
}

test_that("a data.table that cannot lose its columns in place stops, and says what to do (#353)", {
  for (e in unlinked_tables(data.table(id = 1:3, ssn = letters[1:3], z = 3:1))) {
    expect_error(drop_columns(e, "ssn"), "The columns are still in `e`: .* Run data.table::setDT\\(e\\) first, then try again.")
    expect_identical(names(e), c("id", "ssn", "z"))
    data.table::setDT(e)
    drop_columns(e, "ssn")
    expect_identical(names(e), c("id", "z"))
  }
  ## A name that is no column changes nothing, as before
  e <- unlinked_tables(data.table(id = 1:3))[[1L]]
  expect_warning(drop_columns(e, "nope"), "does not exist")
  ## setDT() works on an element of a list, but not deeper
  l <- list(d = unlinked_tables(data.table(a = 1, b = 2))[[1L]])
  expect_error(drop_columns(l$d, "a"), "The columns are still in `l\\$d`: .* Run data.table::setDT\\(l\\$d\\) first")
  data.table::setDT(l$d)
  drop_columns(l$d, "a")
  expect_identical(names(l$d), "b")
  ## Data without a name that setDT() could take: a pipe's `.`, a call, an element of an element
  nested <- list(l = list(d = e))
  . <- e
  for (call in list(quote(drop_columns(., 1L)), quote(drop_columns(identity(e), 1L)), quote(drop_columns(nested$l$d, 1L)),
                    quote(lapply(nested$l, drop_columns, 1L)))) {
    expect_error(eval(call), "The columns are still in the data: .* Give the data a name of its own, run data.table::setDT\\(\\) on that name, then try again.")
  }
})

test_that("the other functions that change a data.table do change one read from a file (#353)", {
  for (e in unlinked_tables(data.table(g = c("a", "a", "a", "b"), x = c(1, NA, 3, 4)))) {
    suppressMessages(set_missing(e, 0))
    expect_identical(e$x, c(1, 0, 3, 4))
    update_columns(e, "x", as.character)
    expect_identical(e$x, c("1", "0", "3", "4"))
    group_category(e, "g", 0.3, update = TRUE)
    expect_identical(e$g, c("a", "a", "a", "OTHER"))
    ## A function that gives NULL drops the column
    expect_error(update_columns(e, "x", function(x) NULL), "The columns are still in `e`")
  }
})
