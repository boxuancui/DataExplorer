## Column classification (.col_meta, .cols) and input normalisation (.as_dt)

columns_fixture <- function() {
  data.frame(
    lgl = c(TRUE, FALSE, NA, TRUE),
    int = c(1L, 2L, 3L, NA),
    dbl = c(1.5, 2.5, NA, 4.5),
    chr = c("a", "b", "c", NA),
    fct = factor(c("x", "y", "x", "z")),
    date = as.Date("2020-01-01") + 0:3,
    dttm = as.POSIXct("2020-01-01", tz = "UTC") + 3600 * 0:3,
    all_na = NA,
    na_date = as.Date(NA),
    const = 7,
    bin = c(0, 1, 0, 1),
    "a b" = c(1, 2, 3, 4),
    "1x" = c("p", "q", "p", "q"),
    check.names = FALSE
  )
}

test_that(".col_meta classifies every column type, keeping original names", {
  expected <- data.table::fread(text = "
name    | kind        | kind_baf    | binary | n_missing | n_unique | constant
lgl     | discrete    | discrete    | TRUE   | 1         | 2        | FALSE
int     | continuous  | continuous  | FALSE  | 1         | 3        | FALSE
dbl     | continuous  | continuous  | FALSE  | 1         | 3        | FALSE
chr     | discrete    | discrete    | FALSE  | 1         | 3        | FALSE
fct     | discrete    | discrete    | FALSE  | 0         | 3        | FALSE
date    | date        | date        | FALSE  | 0         | 4        | FALSE
dttm    | datetime    | datetime    | FALSE  | 0         | 4        | FALSE
all_na  | all_missing | all_missing | FALSE  | 4         | 0        | FALSE
na_date | all_missing | all_missing | FALSE  | 4         | 0        | FALSE
const   | continuous  | discrete    | FALSE  | 0         | 1        | TRUE
bin     | continuous  | discrete    | TRUE   | 0         | 2        | FALSE
a b     | continuous  | continuous  | FALSE  | 0         | 4        | FALSE
1x      | discrete    | discrete    | TRUE   | 0         | 2        | FALSE
", sep = "|", strip.white = TRUE, colClasses = list(character = c("name", "kind", "kind_baf"), integer = c("n_missing", "n_unique")))
  dt <- data.table::as.data.table(columns_fixture())
  for (baf in c(FALSE, TRUE)) {
    meta <- .col_meta(dt, binary_as_factor = baf)
    expect_s3_class(meta, "data.table")
    expect_identical(names(meta), c("name", "kind", "binary", "n_missing", "n_unique", "constant"))
    expect_identical(meta$name, names(columns_fixture()))
    expect_identical(meta$kind, if (baf) expected$kind_baf else expected$kind)
    expect_identical(meta$binary, expected$binary)
    expect_identical(meta$n_missing, expected$n_missing)
    expect_identical(meta$n_unique, expected$n_unique)
    expect_identical(meta$constant, expected$constant)
  }
})

test_that(".col_meta handles no columns and no rows", {
  meta <- .col_meta(data.table::data.table())
  expect_identical(nrow(meta), 0L)
  expect_identical(names(meta), c("name", "kind", "binary", "n_missing", "n_unique", "constant"))
  ## With no rows every column has only missing values (as split_columns always counted them)
  meta <- .col_meta(data.table::data.table(a = numeric(0), b = character(0)))
  expect_identical(meta$kind, c("all_missing", "all_missing"))
})

test_that(".col_meta counts NaN as a value, and NA as missing (as split_columns always did)", {
  meta <- .col_meta(data.table::data.table(x = c(1, NaN, NA, 1)), binary_as_factor = TRUE)
  expect_identical(meta$n_missing, 2L)
  expect_identical(meta$n_unique, 2L)
  expect_identical(meta$kind, "discrete")
})

test_that(".cols returns the names of columns of the given kinds, in input order", {
  meta <- .col_meta(data.table::as.data.table(columns_fixture()))
  expect_identical(.cols(meta, "continuous"), c("int", "dbl", "const", "bin", "a b"))
  expect_identical(.cols(meta, c("date", "datetime")), c("date", "dttm"))
  expect_identical(.cols(meta, c("discrete", "all_missing")), c("lgl", "chr", "fct", "all_na", "na_date", "1x"))
  expect_identical(.cols(meta, "nothing"), character(0))
})

test_that(".as_dt converts a data.frame to a copy and restores its class", {
  df <- columns_fixture()
  input <- .as_dt(df)
  expect_true(data.table::is.data.table(input$dt))
  expect_identical(names(input$dt), names(df))
  data.table::set(input$dt, i = 1L, j = "int", value = 0L)
  expect_identical(df$int, c(1L, 2L, 3L, NA))
  restored <- input$restore(input$dt)
  expect_identical(class(restored), "data.frame")
})

test_that(".as_dt restores a tibble", {
  skip_if_not_installed("tibble")
  tb <- tibble::as_tibble(columns_fixture())
  input <- .as_dt(tb)
  expect_true(data.table::is.data.table(input$dt))
  expect_identical(class(input$restore(input$dt)), class(tb))
})

test_that(".as_dt leaves a data.table as it is", {
  dt <- data.table::as.data.table(columns_fixture())
  input <- .as_dt(dt)
  expect_identical(data.table::address(input$dt), data.table::address(dt))
  out <- data.table::data.table(x = 1)
  expect_identical(input$restore(out), out)
})

test_that(".as_dt turns a vector into one column, as the exported functions always have", {
  ## The column is named "data", which is what plot_histogram(x) etc. have always shown
  ## (data.table() names it after the argument); see the Task 6 report.
  input <- .as_dt(c(1, NA, 3))
  expect_true(data.table::is.data.table(input$dt))
  expect_identical(names(input$dt), "data")
  expect_identical(input$dt[[1]], c(1, NA, 3))
  ## restore sets the input's class, exactly as the exported functions always did (for a numeric vector, an error)
  x <- data.table::data.table(a = 1)
  legacy <- function(x) {
    class(x) <- "numeric"
    x
  }
  expect_identical(
    tryCatch(input$restore(x), error = conditionMessage),
    tryCatch(legacy(x), error = conditionMessage)
  )
})

## Inputs and calls for the no-mutation test: every exported function that takes `data`
## and does not document modifying a data.table in place.
mutation_fixture <- function() {
  data.table::data.table(
    num = c(1.5, 2, NA, 4, 5, 6),
    int = c(3L, 1L, 2L, 5L, 4L, 6L),
    bin = c(0, 1, 0, 1, 0, 1),
    chr = c("a", "b", "a", NA, "c", "b"),
    fct = factor(c("x", "y", "x", "y", "x", "y")),
    day = as.Date("2020-01-01") + c(0, 3, 1, 5, 2, 4),
    "a b" = c(6, 5, 4, 3, 2, 1),
    check.names = FALSE
  )
}

no_mutation_calls <- list(
  introduce = function(dt) introduce(dt),
  profile_missing = function(dt) profile_missing(dt),
  split_columns = function(dt) split_columns(dt),
  split_columns_binary = function(dt) split_columns(dt, binary_as_factor = TRUE),
  dummify = function(dt) dummify(dt),
  dummify_select = function(dt) dummify(dt, maxcat = 2L, select = c("chr", "num")),
  plot_intro = function(dt) plot_intro(dt),
  plot_missing = function(dt) plot_missing(dt),
  plot_str = function(dt) plot_str(dt),
  plot_bar = function(dt) plot_bar(dt),
  plot_bar_by = function(dt) plot_bar(dt, by = "fct"),
  plot_bar_by_date = function(dt) plot_bar(dt, by = "day"),
  plot_bar_with = function(dt) plot_bar(dt, with = "num"),
  plot_bar_maxcat = function(dt) plot_bar(dt, maxcat = 2L),
  plot_histogram = function(dt) plot_histogram(dt),
  plot_histogram_by = function(dt) plot_histogram(dt, by = "fct"),
  plot_density = function(dt) plot_density(dt),
  plot_qq = function(dt) plot_qq(dt),
  plot_qq_by = function(dt) plot_qq(dt, by = "fct", sampled_rows = 4L),
  plot_boxplot = function(dt) plot_boxplot(dt, by = "fct"),
  plot_scatterplot = function(dt) plot_scatterplot(dt, by = "num", sampled_rows = 4L),
  plot_correlation = function(dt) plot_correlation(dt),
  plot_correlation_discrete = function(dt) plot_correlation(dt, type = "discrete"),
  plot_prcomp = function(dt) plot_prcomp(stats::na.omit(dt)),
  create_report = function(dt) render_manifest(dt, config = list("introduce" = list(), "plot_bar" = list()))
)

test_that("no exported function modifies a data.table argument unless documented", {
  for (fun in names(no_mutation_calls)) {
    dt <- mutation_fixture()
    before <- data.table::copy(dt)
    suppressWarnings(suppressMessages(no_mutation_calls[[fun]](dt)))
    expect_identical(dt, before, label = fun)
  }
})

test_that("group_category with update = FALSE does not modify a data.table argument", {
  skip("bug #221")
  dt <- mutation_fixture()
  before <- data.table::copy(dt)
  group_category(dt, "fct", 0.2)
  expect_identical(dt, before)
})

test_that(".drop_dates_meta drops dates by name and keeps metadata in step", {
  dt <- data.table::data.table(a = c(1, 2), d = as.Date("2020-01-01") + 0:1, g = c("x", "y"))
  meta <- .col_meta(dt)
  out <- .drop_dates_meta(dt, meta)
  expect_identical(names(out$dt), c("a", "g"))
  expect_identical(out$meta, .col_meta(out$dt))
  ## Nothing to drop: the same data and metadata
  no_dates <- dt[, c("a", "g")]
  out <- .drop_dates_meta(no_dates, .col_meta(no_dates))
  expect_identical(out$dt, no_dates)
  expect_identical(out$meta, .col_meta(no_dates))
  ## A duplicated name keeps its first column, as .drop_dates does (#227)
  dup <- data.table::data.table(a = c(1, 2), a = c("x", "y"), check.names = FALSE)
  out <- .drop_dates_meta(dup, .col_meta(dup))
  expect_identical(names(out$dt), "a")
  expect_identical(out$meta$kind, "continuous")
})

test_that(".binary_as_discrete gives the kinds .col_meta gives with binary_as_factor", {
  dt <- data.table::as.data.table(columns_fixture())
  meta <- .col_meta(dt)
  expect_identical(.binary_as_discrete(meta), .col_meta(dt, binary_as_factor = TRUE))
  ## The input is not modified, and applying it twice changes nothing
  expect_identical(meta, .col_meta(dt))
  expect_identical(.binary_as_discrete(.binary_as_discrete(meta)), .binary_as_discrete(meta))
})

test_that(".col_meta(unique = FALSE) skips distinct values and keeps kinds and missing counts", {
  dt <- data.table::as.data.table(columns_fixture())
  full <- .col_meta(dt)
  fast <- .col_meta(dt, unique = FALSE)
  expect_identical(names(fast), names(full))
  expect_identical(fast[, c("name", "kind", "n_missing")], full[, c("name", "kind", "n_missing")])
  expect_identical(fast$n_unique, rep(NA_integer_, ncol(dt)))
  expect_identical(fast$binary, rep(NA, ncol(dt)))
  expect_identical(fast$constant, rep(NA, ncol(dt)))
  ## binary_as_factor needs distinct values
  expect_error(.col_meta(dt, binary_as_factor = TRUE, unique = FALSE), "binary_as_factor")
})

test_that(".has_dates sees dates, all-missing dates and duplicated names", {
  expect_false(.has_dates(data.table::data.table(a = 1, b = "x")))
  expect_true(.has_dates(data.table::data.table(a = 1, d = as.Date("2020-01-01"))))
  expect_true(.has_dates(data.table::data.table(a = 1, d = as.Date(NA))))
  expect_true(.has_dates(data.table::data.table(a = 1, a = 2, check.names = FALSE)))
})
