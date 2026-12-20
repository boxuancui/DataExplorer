## Input handling: column types and names every exported function must cope with

test_that("integer64 columns do not corrupt other numeric columns (#219)", {
  skip_if_not_installed("bit64")
  pdf(NULL)
  on.exit(dev.off())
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
  pdf(NULL)
  on.exit(dev.off())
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

test_that("duplicated column names stop every function that takes data (#227)", {
  dup <- data.frame(a = 1:4, b = c("x", "y", "x", "y"), a = c(2, 3, 5, 4), check.names = FALSE)
  calls <- list(
    introduce = function(d) introduce(d),
    profile_missing = function(d) profile_missing(d),
    split_columns = function(d) split_columns(d),
    dummify = function(d) dummify(d),
    drop_columns = function(d) drop_columns(d, "b"),
    set_missing = function(d) set_missing(d, 0L),
    update_columns = function(d) update_columns(d, "b", as.factor),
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
  ## Every duplicated name is listed once
  dup2 <- data.frame(a = 1, b = 2, a = 3, b = 4, c = 5, b = 6, check.names = FALSE)
  expect_identical(message_of(introduce(dup2)), "Column names must be unique: a, b")
})

test_that("converting list and integer64 columns leaves a data.table argument as it is (#219, #227)", {
  skip_if_not_installed("bit64")
  pdf(NULL)
  on.exit(dev.off())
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
