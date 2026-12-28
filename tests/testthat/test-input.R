## Input handling: column types and names every exported function must cope with

test_that("integer64 columns do not corrupt other numeric columns (#219)", {
  skip_if_not_installed("bit64")
  local_device()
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

test_that("missing integer64 values are counted (#219)", {
  skip_if_not_installed("bit64")
  local_device()
  d <- data.frame(a = bit64::as.integer64(c(1, NA, 3, 4)), b = c(1, 2, NA, 4))
  intro <- introduce(d)
  expect_identical(intro$total_missing_values, 2L)
  expect_identical(intro$complete_rows, 2L)
  expect_identical(profile_missing(d)$num_missing, c(1L, 1L))
  expect_identical(plot_missing(d)$data$num_missing, c(1L, 1L))
  ## Share of complete rows
  expect_identical(plot_intro(d)$data$value[4], 0.5)
})

test_that("missing integer64 values are counted when bit64 is installed but not loaded (#219)", {
  skip_on_cran()
  skip_if_not_installed("bit64")
  ## bit64's is.na method is only registered once bit64 is loaded, which reading data with readRDS() does not do.
  ## A fresh R process loads the package under test from where this session loaded it: the source tree under
  ## devtools::test() (with pkgload), the installed copy under R CMD check.
  pkg_path <- getNamespaceInfo(asNamespace("DataExplorer"), "path")
  ## An installed package has a Meta folder (and an R folder too, so that cannot tell them apart)
  from_source <- !dir.exists(file.path(pkg_path, "Meta"))
  if (from_source) skip_if_not_installed("pkgload")
  dir <- withr::local_tempdir()
  data_file <- file.path(dir, "data.rds")
  out_file <- file.path(dir, "out.rds")
  script <- file.path(dir, "child.R")
  saveRDS(data.frame(a = bit64::as.integer64(c(1, NA, 3, 4)), b = c(1, 2, NA, 4)), data_file)
  writeLines(c(
    "args <- commandArgs(TRUE)",
    "if (args[4] == 'source') {",
    "  pkgload::load_all(args[3], quiet = TRUE, helpers = FALSE, export_all = FALSE)",
    "} else {",
    "  library(DataExplorer, lib.loc = dirname(args[3]))",
    "}",
    "d <- readRDS(args[1])",
    "bit64_loaded <- 'bit64' %in% loadedNamespaces()",
    "intro <- introduce(d)",
    "saveRDS(list(bit64_loaded = bit64_loaded, total = intro$total_missing_values, complete = intro$complete_rows,",
    "             num_missing = profile_missing(d)$num_missing), args[2])"
  ), script)
  ## The child sees this session's libraries; R CMD check's R_TESTS startup file must not be sourced again
  withr::local_envvar(c(R_TESTS = NA, R_LIBS = paste(.libPaths(), collapse = .Platform$path.sep)))
  output <- suppressWarnings(system2(
    file.path(R.home("bin"), "Rscript"),
    shQuote(c(script, data_file, out_file, pkg_path, if (from_source) "source" else "installed")),
    stdout = TRUE, stderr = TRUE
  ))
  expect(file.exists(out_file), paste(c("The R subprocess failed:", output), collapse = "\n"))
  out <- readRDS(out_file)
  expect_false(out$bit64_loaded)
  expect_identical(out$total, 2L)
  expect_identical(out$complete, 2L)
  expect_identical(out$num_missing, c(1L, 1L))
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

test_that("list columns count as discrete (#227)", {
  local_device()
  d <- data.frame(x = c(1.5, 2, 3.5, 4), g = c("a", "b", "a", "b"))
  d$l <- list(1:3, "a", NULL, NA)
  intro <- introduce(d)
  expect_identical(intro$discrete_columns, 2L)
  expect_identical(intro$continuous_columns, 1L)
  expect_identical(intro$total_missing_values, 1L)
  expect_identical(intro$complete_rows, 3L)
  expect_true(is_ggplot(plot_intro(d)))
  expect_identical(profile_missing(d)$num_missing, c(0L, 0L, 1L))
  expect_identical(split_columns(d)$num_discrete, 2L)
  ## Bars count the values of a list column
  bar <- plot_bar(d)
  expect_identical(facet_names(bar), list(page_1 = c("g", "l")))
  expect_identical(sum(bar[[1]]$data$frequency[bar[[1]]$data$variable == "l"]), 4L)
  expect_identical(facet_names(plot_boxplot(d, by = "l")), list(page_1 = "x"))
  ## Nested tibbles are list columns too
  skip_if_not_installed("tibble")
  nested <- tibble::tibble(x = c(1.5, 2, 3.5), nest = list(tibble::tibble(a = 1), tibble::tibble(a = 2:3), NULL))
  expect_identical(introduce(nested)$discrete_columns, 1L)
  expect_identical(facet_names(plot_bar(nested)), list(page_1 = "nest"))
})

test_that("reports on data with a list column render (#227)", {
  skip_on_cran()
  skip_if_not(rmarkdown::pandoc_available(), "Pandoc is required to render a report")
  d <- data.frame(x = c(1.5, 2, 3.5, 4, 2.5, 1), g = c("a", "b", "a", "b", "a", "b"))
  d$l <- list(1:3, "a", NULL, NA, "a", 2)
  manifest <- render_manifest(d, y = "g")
  expect_identical(manifest$errors, character(0))
  expect_true(all(c("figure: plot_intro-1.png", "figure: plot_frequency_bar-1.png") %in% manifest$sections))
})

test_that("matrices are treated as data.tables (#227)", {
  m <- matrix(c(1, 2, NA, 4, 5, 6), 3, dimnames = list(NULL, c("a", "b")))
  intro <- introduce(m)
  expect_s3_class(intro, "data.table")
  expect_identical(intro$continuous_columns, 2L)
  expect_identical(intro$total_missing_values, 1L)
  missing <- profile_missing(m)
  expect_s3_class(missing, "data.table")
  expect_identical(missing$num_missing, c(1L, 0L))
  split <- split_columns(m)
  expect_s3_class(split$continuous, "data.table")
  expect_identical(names(split$continuous), c("a", "b"))
  expect_warning(dummied <- dummify(m), "No discrete features found!")
  expect_s3_class(dummied, "data.table")
  chr <- matrix(c("x", "y", "x", "y"), 2, dimnames = list(NULL, c("p", "q")))
  expect_identical(names(dummify(chr)), c("p_x", "p_y", "q_x", "q_y"))
})

test_that("duplicated column names stop every function that selects columns by name (#227)", {
  dup <- data.frame(a = 1:4, b = c("x", "y", "x", "y"), a = c(2, 3, 5, 4), check.names = FALSE)
  calls <- list(
    introduce = function(d) introduce(d),
    profile_missing = function(d) profile_missing(d),
    split_columns = function(d) split_columns(d),
    dummify = function(d) dummify(d),
    group_category = function(d) group_category(d, "b", 0.2),
    plot_intro = function(d) plot_intro(d),
    plot_missing = function(d) plot_missing(d),
    plot_bar = function(d) plot_bar(d),
    plot_histogram = function(d) plot_histogram(d),
    plot_density = function(d) plot_density(d),
    plot_qq = function(d) plot_qq(d),
    plot_boxplot = function(d) plot_boxplot(d, by = "b"),
    plot_scatterplot = function(d) plot_scatterplot(d, by = "b"),
    plot_correlation = function(d) plot_correlation(d),
    plot_prcomp = function(d) plot_prcomp(d),
    create_report = function(d) create_report(d, output_dir = withr::local_tempdir(), quiet = TRUE)
  )
  message_of <- function(expr) tryCatch({expr; NA_character_}, error = conditionMessage)
  for (fun in names(calls)) {
    expect_identical(message_of(calls[[fun]](dup)), "Column names must be unique: a", label = fun)
    expect_identical(message_of(calls[[fun]](data.table::as.data.table(dup))), "Column names must be unique: a", label = fun)
  }
  ## drop_columns, update_columns and set_missing work by position or in place, so they repair such data
  expect_identical(names(drop_columns(dup, 3L)), c("a", "b"))
  expect_identical(names(update_columns(dup, 2L, as.factor)), c("a", "b", "a"))
  expect_identical(names(suppressMessages(set_missing(dup, 0L))), c("a", "b", "a"))
  ## Every duplicated name is listed once
  dup2 <- data.frame(a = 1, b = 2, a = 3, b = 4, c = 5, b = 6, check.names = FALSE)
  expect_identical(message_of(introduce(dup2)), "Column names must be unique: a, b")
})

test_that("converting list and integer64 columns leaves a data.table argument as it is (#219, #227)", {
  skip_if_not_installed("bit64")
  local_device()
  dt <- data.table::data.table(a = bit64::as.integer64(c(1, 5, 10, 20)), b = c(2, 1, 4, 3), g = c("x", "y", "x", "y"))
  dt$l <- list(1:3, "a", NULL, NA)
  before <- data.table::copy(dt)
  plot_bar(dt)
  plot_histogram(dt, by = "l")
  plot_correlation(dt)
  expect_identical(dt, before)
  ## Nothing to convert: the same table
  plain <- data.table::data.table(b = c(2, 1), g = c("x", "y"))
  expect_identical(.as_dt(plain, plottable = TRUE)$dt, plain)
})

## Column names that make.names would change
odd_names <- function() {
  data.frame(
    "a b" = c(1.5, 2.5, 3, 4.5, 5, 6.5, 2, 3.5),
    "c-d" = c("p", "q", "p", "q", "p", "q", "p", "p"),
    "1x" = c(3, 1, 4, 1, 5, 9, 2, 6),
    "e f" = c("u", "v", "w", "u", "v", "w", "u", "v"),
    check.names = FALSE
  )
}

test_that("plot_bar uses original column names in `by`, `with` and labels (#222)", {
  local_device()
  d <- odd_names()
  expect_identical(facet_names(plot_bar(d)), list(page_1 = c("c-d", "e f")))
  by <- plot_bar(d, by = "c-d")
  expect_identical(facet_names(by), list(page_1 = "e f"))
  expect_identical(legend_levels(by[[1]]), c("p", "q"))
  with <- plot_bar(d, with = "a b")
  expect_identical(with[[1]]$labels$y, tools::toTitleCase("a b"))
  expect_equal(sum(with[[1]]$data$frequency[with[[1]]$data$variable == "c-d"]), sum(d[["a b"]]))
  ## Names make.names turns into the same name are different features
  collide <- data.frame("a b" = c("x", "y", "x"), "a.b" = c("p", "p", "q"), check.names = FALSE)
  bar_data <- as.data.frame(plot_bar(collide)[[1]]$data)[, c("variable", "value", "frequency")]
  expect_identical(
    bar_data,
    data.frame(variable = factor(c("a b", "a b", "a.b", "a.b"), levels = c("a b", "a.b")), value = c("x", "y", "p", "q"), frequency = c(2L, 1L, 2L, 1L))
  )
})

test_that("distribution plots use original column names (#222)", {
  local_device()
  d <- odd_names()
  expect_identical(facet_names(plot_histogram(d)), list(page_1 = c("a b", "1x")))
  expect_identical(facet_names(plot_histogram(d, by = "a b")), list(page_1 = "1x"))
  hist_by <- plot_histogram(d, by = "c-d")
  expect_identical(facet_names(hist_by), list(page_1 = c("a b", "1x")))
  expect_identical(legend_levels(hist_by[[1]]), c("p", "q"))
  expect_identical(facet_names(plot_density(d, by = "c-d")), list(page_1 = c("a b", "1x")))
  expect_identical(facet_names(plot_qq(d, by = "a b")), list(page_1 = "1x"))
})

test_that("plot_boxplot and plot_scatterplot use original column names in `by` (#222)", {
  local_device()
  d <- odd_names()
  ## `by` is not plotted against itself
  expect_identical(facet_names(plot_boxplot(d, by = "a b")), list(page_1 = "1x"))
  box <- plot_boxplot(d, by = "c-d")
  expect_identical(facet_names(box), list(page_1 = c("a b", "1x")))
  expect_identical(box[[1]]$labels$x, "c-d")
  numbers <- d[, c("a b", "1x")]
  scatter <- plot_scatterplot(numbers, by = "1x")
  expect_identical(facet_names(scatter), list(page_1 = "a b"))
  expect_identical(scatter[[1]]$labels$x, "1x")
})

test_that("dummify selects and keeps original column names (#222)", {
  d <- odd_names()
  dummies <- dummify(d, select = "c-d")
  expect_identical(names(dummies), c("a b", "1x", "e f", "c.d_p", "c.d_q"))
  expect_identical(dummies[["c.d_p"]], as.integer(d[["c-d"]] == "p"))
  expect_warning(dummify(d, select = c("c-d", "1x")), "\t\\* 1x")
  expect_identical(names(dummify(d, maxcat = 2L)), c("a b", "1x", "e f", "c.d_p", "c.d_q"))
  ## split_columns keeps renaming its columns with make.names
  split <- split_columns(d)
  expect_identical(names(split$continuous), c("a.b", "X1x"))
  expect_identical(names(split$discrete), c("c.d", "e.f"))
})

test_that("correlation and principal components label features with original names (#222)", {
  local_device()
  d <- odd_names()
  expect_identical(axis_labels(plot_correlation(d, type = "continuous"), "x"), c("a b", "1x"))
  expect_true(all(c("a b", "1x", "c.d_p") %in% plot_prcomp(d)[[2]]$data$Feature))
})

test_that("reports render with column names that make.names would change (#222)", {
  skip_on_cran()
  skip_if_not(rmarkdown::pandoc_available(), "Pandoc is required to render a report")
  d <- odd_names()
  manifest <- render_manifest(d, y = "c-d", config = configure_report(
    add_plot_prcomp = TRUE,
    plot_bar_args = list(with = "a b"),
    plot_boxplot_args = list(by = "1x"),
    plot_scatterplot_args = list(by = "a b")
  ))
  expect_identical(manifest$errors, character(0))
  expect_true(all(c(
    "#### Histogram (by c-d)", "#### Bar Chart (by c-d)", "#### Bar Chart (with a b)", "#### Boxplot (by c-d)",
    "#### Boxplot (by 1x)", "#### Scatterplot (by c-d)", "#### Scatterplot (by a b)"
  ) %in% manifest$sections))
  numeric_y <- render_manifest(d, y = "a b")
  expect_identical(numeric_y$errors, character(0))
  expect_true("#### Boxplot (by a b)" %in% numeric_y$sections)
})

test_that("functions returning data give a vector back for a vector (#244)", {
  v <- c(1, NA, 3)
  expect_identical(suppressMessages(set_missing(v, 0)), c(1, 0, 3))
  expect_identical(suppressMessages(set_missing(c(x = 1, y = NA), 0)), c(x = 1, y = 0))
  expect_identical(update_columns(v, "data", as.character), c("1", NA, "3"))
  expect_identical(update_columns(v, 1L, as.character), c("1", NA, "3"))
  expect_identical(drop_columns(v, "data"), numeric(0))
  expect_identical(suppressWarnings(drop_columns(v, "other")), v)
  ch <- c("a", "a", "b", NA)
  expect_identical(group_category(ch, "data", 0.5, update = TRUE), c("a", "a", "OTHER", "OTHER"))
  ## A factor is collapsed into text, as a factor column is
  expect_identical(group_category(factor(ch), "data", 0.5, update = TRUE), c("a", "a", "OTHER", "OTHER"))
  expect_identical(
    split_columns(v),
    list(discrete = numeric(0), continuous = v, num_discrete = 0L, num_continuous = 1L, num_all_missing = 0L)
  )
  f <- factor(c("a", "b", "a"))
  expect_identical(split_columns(f)[c("discrete", "continuous")], list(discrete = f, continuous = f[0L]))
  ## One vector dummified gives several columns: a matrix, as model.matrix() gives
  expect_identical(dummify(f), matrix(c(1L, 0L, 1L, 0L, 1L, 0L), ncol = 2L, dimnames = list(NULL, c("data_a", "data_b"))))
  expect_identical(dummify(factor("a")), matrix(1L, dimnames = list(NULL, "data_a")))
  ## Names are row names
  expect_identical(rownames(dummify(c(x = "a", y = "b"))), c("x", "y"))
  expect_warning(out <- dummify(v), "No discrete features found")
  expect_identical(out, v)
  ## Dates and date-times keep their class
  d <- as.Date(c("2020-01-01", NA))
  expect_identical(update_columns(d, "data", identity), d)
  lt <- as.POSIXlt(c("2020-01-01 10:00:00", NA), tz = "UTC")
  out <- expect_no_warning(update_columns(lt, "data", identity))
  expect_s3_class(out, "POSIXlt")
  expect_equal(as.POSIXct(out), as.POSIXct(lt))
  ct <- as.POSIXct(c("2020-01-01 10:00:00", NA), tz = "America/Chicago")
  expect_identical(update_columns(ct, "data", identity), ct)
  ## Empty vectors and one-dimensional arrays
  expect_identical(update_columns(numeric(0), "data", as.character), character(0))
  expect_identical(split_columns(character(0))$discrete, character(0))
  a <- array(c(1, NA, 3), 3L, dimnames = list(c("x", "y", "z")))
  expect_identical(suppressMessages(set_missing(a, 0)), c(x = 1, y = 0, z = 3))
  expect_identical(class(introduce(a)), "data.frame")
})

test_that("summaries keep the class of data frames, tibbles, data.tables and matrices (#244)", {
  df <- data.frame(a = c(1, NA), b = c("u", "v"))
  expect_identical(class(introduce(df)), "data.frame")
  expect_identical(class(profile_missing(df)), "data.frame")
  expect_s3_class(introduce(data.table::as.data.table(df)), "data.table")
  expect_s3_class(introduce(as.matrix(df)), "data.table")
  skip_if_not_installed("tibble")
  expect_s3_class(introduce(tibble::as_tibble(df)), "tbl_df")
  expect_s3_class(group_category(tibble::as_tibble(df), "b", 0.5), "tbl_df")
})

test_that("summaries of a vector are data frames (#244)", {
  v <- c(1, NA, 3)
  ## As for a data.frame of one column (which keeps data.table's internal pointer)
  same <- function(x, y) expect_equal(x, y, ignore_attr = ".internal.selfref")
  expect_identical(class(introduce(v)), "data.frame")
  same(introduce(v), introduce(data.frame(data = v)))
  same(profile_missing(v), profile_missing(data.frame(data = v)))
  ch <- c("a", "a", "b", NA)
  same(group_category(ch, "data", 0.5), group_category(data.frame(data = ch), "data", 0.5))
  ## A POSIXlt vector is a list, but still one column (it used to give a broken POSIXlt)
  lt <- as.POSIXlt(c("2020-01-01 10:00:00", NA), tz = "UTC")
  same(expect_no_warning(profile_missing(lt)), profile_missing(data.frame(data = as.POSIXct(lt))))
  same(expect_no_warning(introduce(lt)), introduce(data.frame(data = as.POSIXct(lt))))
  expect_s3_class(expect_no_warning(plot_missing(lt)), "ggplot")
})

test_that("a list is a vector too: one list column, given back as a list (#244)", {
  l <- list(a = 1, b = "x", c = NA)
  expect_identical(update_columns(l, "data", identity), l)
  expect_identical(drop_columns(l, "data"), l[0L])
  expect_identical(profile_missing(l), as.data.frame(profile_missing(data.table::data.table(data = unname(l)))))
  expect_identical(profile_missing(l)$num_missing, 1L)
})

test_that("NULL data stops with a clear message in every function that takes data (#251)", {
  msg <- "`data` is NULL: there is nothing to explore."
  ns <- asNamespace("DataExplorer")
  funs <- Filter(function(f) "data" %in% names(formals(get(f, ns))), getNamespaceExports("DataExplorer"))
  expect_true(all(c("introduce", "create_report", "plot_str", "plot_bar", "group_category") %in% funs))
  for (fun in funs) {
    f <- get(fun, ns)
    ## Other required arguments are filled with anything: NULL data stops first
    required <- names(Filter(function(a) is.name(a) && !nzchar(as.character(a)), formals(f)))
    args <- c(list(NULL), rep(list(1L), length(setdiff(required, "data"))))
    err <- tryCatch(do.call(f, args), error = identity)
    expect_identical(conditionMessage(err), msg, label = fun)
    expect_null(conditionCall(err), label = fun)
  }
})

test_that("columns of raw bytes work in the data functions and the agent report (#357)", {
  d <- data.frame(a = 1:4, r = as.raw(c(1, 255, 1, 2)))
  intro <- introduce(d)
  expect_identical(intro$discrete_columns, 1L)
  expect_identical(intro$complete_rows, 4L)
  expect_identical(profile_missing(d)$num_missing, c(0L, 0L))
  p <- plot_bar(d)
  expect_setequal(as.character(p[[1L]]$data[[1L]]), "r")
  expect_true("r_ff" %in% names(dummify(d)))
  expect_type(set_missing(d, "x")$r, "raw")
  expect_identical(agent_section(d, "categories")$top_level, "01")
  local_device()
  for (call in stats::na.omit(agent_report(d)$findings$call)) expect_no_error(suppressWarnings(eval(parse(text = call))))
  expect_s3_class(agent_baseline(data.frame(y = rnorm(80), r = as.raw(1:2)), "y"), "de_agent_baseline")
})

test_that("a one-dimensional table is read like a matrix, giving data.tables (#251)", {
  x <- table(c("a", "b", "a", "c"))
  intro <- introduce(x)
  expect_s3_class(intro, "data.table")
  expect_false(inherits(intro, "table"))
  expect_identical(intro$rows, 3L)
  expect_identical(intro$columns, 2L)
  expect_s3_class(profile_missing(x), "data.table")
  expect_s3_class(split_columns(x)$continuous, "data.table")
  expect_identical(names(split_columns(x)$continuous), "N")
  ## As a two-dimensional table has always been
  expect_s3_class(introduce(table(mtcars$cyl, mtcars$am)), "data.table")
})

test_that("the make.names() form of a column's name still selects it (#353)", {
  local_device()
  d <- odd_names()
  expect_identical(dummify(d, select = c("c.d", "e f")), dummify(d, select = c("c-d", "e f")))
  ## The names split_columns() gives select in dummify()
  expect_identical(dummify(d, select = names(split_columns(d)$discrete)), dummify(d))
  expect_identical(facet_names(plot_bar(d, by = "c.d")), list(page_1 = "e f"))
  expect_identical(plot_boxplot(d, by = "X1x")[[1]]$labels$x, "1x")
  expect_identical(group_category(d, "c.d", 0.2), group_category(d, "c-d", 0.2))
  plan <- .plan_sections(d, "c.d", configure_report())
  expect_true("Bar Chart (by c-d)" %in% vapply(plan, "[[", "", "heading"))
  ## A column of exactly that name comes first, and a form that several names share selects none
  exact <- data.frame("a b" = c("x", "y"), "a.b" = c("p", "q"), check.names = FALSE)
  expect_named(dummify(exact, select = "a.b"), c("a b", "a.b_p", "a.b_q"))
  shared <- data.frame("a b" = c("x", "y"), "a-b" = c("p", "q"), n = 1:2, check.names = FALSE)
  expect_error(plot_boxplot(shared, by = "a.b"), "`by` is not a column: a.b", fixed = TRUE)
  expect_error(dummify(shared, select = "a.b"), "object 'a.b' not found", fixed = TRUE)
  ## Also when a name is not valid UTF-8
  bad <- data.frame(1:3, c("x", "y", "x"))
  names(bad) <- c("a\xe9", "my g")
  expect_identical(names(dummify(bad, select = "my.g"))[2:3], c("my.g_x", "my.g_y"))
  expect_identical(legend_levels(plot_boxplot(bad, by = "my.g")[[1]]), c("x", "y"))
})

test_that("a data.table with a column called \"\" is plotted and dummified, as V and its position (#353)", {
  local_device()
  d <- data.table::data.table(c(1.5, 2, 3, 4), g = c("a", "b", "a", "b"), h = c("u", "u", "v", "v"))
  data.table::setnames(d, c("", "g", "h"))
  expect_identical(facet_names(plot_histogram(d)), list(page_1 = "V1"))
  expect_identical(plot_bar(d, with = "")[[1]]$labels$y, "V1")
  expect_identical(names(d), c("", "g", "h"))
  data.table::setnames(d, c("x", "", "h"))
  for (by in list("", "V2", 2L)) expect_identical(plot_boxplot(d, by = by)[[1]]$labels$x, "V2")
  expect_named(dummify(d), c("x", "V2_a", "V2_b", "h_u", "h_v"))
  expect_true("V2_a" %in% axis_labels(plot_correlation(d), "x"))
})

test_that("a grouped tibble comes back as a plain one (#353)", {
  g <- structure(
    data.frame(g = c("a", "b", "a"), x = c(1, NA, 3)), class = c("grouped_df", "tbl_df", "tbl", "data.frame"),
    groups = data.frame(g = c("a", "b"))
  )
  plain <- c("tbl_df", "tbl", "data.frame")
  results <- suppressMessages(list(
    introduce(g), profile_missing(g), set_missing(g, 0), update_columns(g, "x", as.character), drop_columns(g, "x"), dummify(g),
    split_columns(g)$discrete, group_category(g, "g", 0.2), group_category(g, "g", 0.2, update = TRUE)
  ))
  for (result in results) expect_identical(class(result), plain)
  class(g)[1L] <- "rowwise_df"
  expect_identical(class(drop_columns(g, "x")), plain)
})

test_that("an array of more than two dimensions stops with a clear message (#353)", {
  for (f in list(introduce, plot_bar, profile_missing, dummify, create_report, agent_report)) {
    expect_error(f(iris3), "`data` has 3 dimensions: give a data frame, a matrix or a vector.", fixed = TRUE)
  }
  ## Tables of any dimension are read, one row per cell
  expect_identical(introduce(HairEyeColor)$rows, 32L)
})

test_that("complex and raw columns count as discrete (#353)", {
  local_device()
  d <- data.frame(x = c(1.5, 2, 3, NA), z = c(1i, 1i, 2i, NA), r = as.raw(c(1, 2, 2, 3)))
  expect_identical(introduce(d)[c("discrete_columns", "continuous_columns", "complete_rows")],
                   introduce(data.frame(x = d$x, z = as.character(d$z), r = "a"))[c("discrete_columns", "continuous_columns", "complete_rows")])
  bars <- plot_bar(d, by = "r")[[1]]
  expect_identical(facet_names(list(bars)), list("z"))
  expect_identical(legend_levels(bars), c("01", "02", "03"))
  expect_identical(axis_labels(plot_boxplot(d[1:3, ], by = "z")[[1]], "y"), c("0+1i", "0+2i"))
  skip_on_cran()
  skip_if_not(rmarkdown::pandoc_available(), "Pandoc is required to render a report")
  d <- data.frame(x = as.numeric(1:40), v = (1:40)^2, z = rep(c(1i, 2i), 20), r = as.raw(rep(1:4, 10)))
  m <- render_manifest(d, y = "z")
  expect_length(m$errors, 0)
  expect_true("#### Bar Chart (by z)" %in% m$sections)
})
