## The report's sections, in order: chunk label and heading of each
plan_headings <- function(...) lapply(.plan_sections(...), "[", c("id", "heading"))
plan_ids <- function(...) vapply(.plan_sections(...), "[[", "", "id")

with_by_config <- configure_report(
  plot_bar_args = list(with = "Sepal.Length"),
  plot_qq_args = list(by = "Species"),
  plot_boxplot_args = list(by = "Species"),
  plot_scatterplot_args = list(by = "Species")
)

test_that("plan: iris without y", {
  expect_snapshot_value(plan_headings(iris, NULL, configure_report()))
})

test_that("plan: iris with y = Species", {
  expect_snapshot_value(plan_headings(iris, "Species", configure_report()))
})

test_that("plan: iris with y = Sepal.Length", {
  expect_snapshot_value(plan_headings(iris, "Sepal.Length", configure_report()))
})

test_that("plan: airquality with y = Ozone", {
  expect_snapshot_value(plan_headings(airquality, "Ozone", configure_report()))
})

test_that("plan: `with` and `by` without y", {
  expect_snapshot_value(plan_headings(iris, NULL, with_by_config))
})

test_that("plan: `with` and `by` with y = Species", {
  expect_snapshot_value(plan_headings(iris, "Species", with_by_config))
})

test_that("sections carry a heading level and the call drawing them", {
  plan <- .plan_sections(iris, "Species", configure_report())
  for (section in plan) {
    expect_named(section, c("id", "heading", "level", "fun", "args", "reason", "html_only"))
    expect_null(section$reason)
    expect_true(section$level %in% c(3L, 4L))
    expect_true(is.null(section$fun) || exists(section$fun, mode = "function"))
    expect_true(is.list(section$args))
  }
  ids <- vapply(plan, "[[", "", "id")
  expect_false(anyDuplicated(ids) > 0)
  ## Arguments are what the report passes: the data, y as `by`, and the configured arguments
  histogram <- plan[[which(ids == "plot_response_histogram")]]
  expect_identical(histogram$fun, "plot_histogram")
  expect_identical(histogram$args$by, "Species")
  expect_identical(histogram$args$ggtheme, quote(theme_gray()))
  expect_equal(as.data.frame(histogram$args$data), iris)
  ## Principal components leave y out and use complete rows only
  prcomp <- plan[[which(ids == "principal_component_analysis")]]
  expect_identical(names(prcomp$args$data), setdiff(names(iris), "Species"))
})

test_that("sections broken down by a feature drop that feature's own `by` or `with`", {
  plan <- .plan_sections(iris, NULL, with_by_config)
  ids <- vapply(plan, "[[", "", "id")
  args <- function(id) plan[[which(ids == id)]]$args
  expect_identical(args("plot_with_bar")$with, "Sepal.Length")
  expect_null(args("plot_frequency_bar")$with)
  expect_identical(args("plot_by_qq")$by, "Species")
  expect_null(args("plot_normal_qq")$by)
  expect_identical(args("plot_by_boxplot")$by, "Species")
})

test_that("skipped analyses say why", {
  plan <- .plan_sections(data.frame(a = seq.int(5L), b = rep(NA, 5L)), NULL,
                         list(plot_correlation = list(), plot_prcomp = list()))
  expect_identical(vapply(plan, "[[", "", "fun"), c("plot_correlation", "plot_prcomp"))
  expect_identical(plan[[1]]$args, list())
  expect_identical(plan[[1]]$reason, "Insufficient complete rows! Skipping correlation analysis.")
  expect_identical(plan[[2]]$reason, "Insufficient complete rows! Skipping principal component analysis.")
})

test_that("a configuration missing sections or with unknown names plans only the known sections it has", {
  expect_identical(
    plan_headings(iris, NULL, list(plot_histogram = list(), not_a_section = list(1))),
    list(
      list(id = "univariate_distribution_header", heading = "Univariate Distribution"),
      list(id = "plot_histogram", heading = "Histogram")
    )
  )
  expect_identical(.plan_sections(iris, "Species", list()), list())
})

test_that("binary numbers do not count as continuous where the plot treats them as discrete (#223)", {
  set.seed(1)
  binary <- data.frame(y = rnorm(20), a = rep(0:1, 10), b = rep(c(1, 0), 10), g = rep(c("u", "v"), 10))
  ids <- plan_ids(binary, "y", configure_report(add_plot_density = TRUE))
  ## Histograms, densities and boxplots treat a and b as discrete, so nothing else is left to break down by y
  expect_false(any(c("plot_response_histogram", "plot_response_density", "plot_response_boxplot") %in% ids))
  ## QQ plots treat them as continuous
  expect_true("plot_response_qq" %in% ids)
  ## Unless the configuration says otherwise
  config <- configure_report(plot_histogram_args = list(binary_as_factor = FALSE))
  expect_true("plot_response_histogram" %in% plan_ids(binary, "y", config))
  ## With only binary numbers, there is no histogram at all
  ids <- plan_ids(binary[c("a", "b", "g")], NULL, configure_report())
  expect_false("plot_histogram" %in% ids)
  expect_true("plot_normal_qq" %in% ids)
})

test_that("nothing is broken down by, or plotted against, a number or date without values", {
  set.seed(1)
  data <- data.frame(a = rnorm(10), b = rnorm(10), g = rep(c("u", "v"), 5), y = NA_real_, d = as.Date(NA),
                     t = as.POSIXct(NA))
  for (y in c("y", "d", "t")) {
    ids <- plan_ids(data, y, configure_report())
    expect_false(any(c("plot_response_histogram", "plot_response_qq", "plot_response_boxplot", "plot_response_bar",
                       "plot_response_scatterplot") %in% ids))
    ## The same goes for a configured `by`: a scatterplot against a date without values cannot set its axis
    config <- configure_report(plot_scatterplot_args = list(by = y), plot_boxplot_args = list(by = y),
                               plot_qq_args = list(by = y))
    ids <- plan_ids(data, NULL, config)
    expect_false(any(c("plot_by_scatterplot", "plot_by_boxplot", "plot_by_qq") %in% ids))
  }
  ## A discrete y without values is one group, and still plotted against
  data$s <- NA_character_
  ids <- plan_ids(data, "s", configure_report())
  expect_true(all(c("plot_response_boxplot", "plot_response_scatterplot") %in% ids))
})

test_that("bar charts draw binary and constant numbers, as plot_bar does (#246)", {
  set.seed(1)
  x <- rnorm(30)
  ## No discrete feature but a binary number: plot_bar draws it
  data <- data.frame(b = rep(0:1, 15), x = x)
  expect_true("plot_frequency_bar" %in% plan_ids(data, NULL, configure_report()))
  expect_true("plot_frequency_bar" %in% plan_ids(data.frame(k = rep(1, 30), x = x), NULL, configure_report()))
  ## Unless plot_bar is told not to treat them as discrete
  expect_false("plot_frequency_bar" %in% plan_ids(data, NULL, configure_report(plot_bar_args = list(binary_as_factor = FALSE))))
  ## A binary or constant number as y breaks the bars down, when there is another discrete feature
  data <- data.frame(b = rep(0:1, 15), g = rep(c("u", "v", "w"), 10), x = x)
  expect_true("plot_response_bar" %in% plan_ids(data, "b", configure_report()))
  expect_true("plot_response_bar" %in% plan_ids(transform(data, b = 1), "b", configure_report()))
  expect_false("plot_response_bar" %in% plan_ids(data, "b", configure_report(plot_bar_args = list(binary_as_factor = FALSE))))
  ## Every planned bar chart draws
  for (y in list(NULL, "b")) {
    for (s in Filter(function(s) identical(s$fun, "plot_bar"), .plan_sections(data, y, configure_report()))) {
      expect_s3_class(do.call(plot_bar, s$args)[[1]], "ggplot")
    }
  }
})

test_that("bar charts and principal components need a feature within `maxcat` (#223)", {
  set.seed(1)
  id <- as.character(1:200)
  x <- rnorm(200)
  ## Only discrete feature above `maxcat`: no bar chart, as plot_bar would have nothing to draw
  expect_false("plot_frequency_bar" %in% plan_ids(data.frame(id = id, x = x), NULL, configure_report()))
  ## Unless `maxcat` allows it
  config <- configure_report(plot_bar_args = list(maxcat = 200L))
  expect_true("plot_frequency_bar" %in% plan_ids(data.frame(id = id, x = x), NULL, config))
  ## Binary numbers are bars too, as plot_bar draws them
  expect_true("plot_frequency_bar" %in% plan_ids(data.frame(id = id, b = rep(0:1, 100), x = x), NULL, configure_report()))
  ## Nothing besides y, or besides `with`, within `maxcat`
  data <- data.frame(id = id, g = rep(c("u", "v"), 100), x = x)
  expect_false("plot_response_bar" %in% plan_ids(data, "g", configure_report()))
  expect_true("plot_response_bar" %in% plan_ids(data, "id", configure_report()))
  expect_false("plot_with_bar" %in% plan_ids(data.frame(id = id, x = x, w = x), NULL,
                                             configure_report(plot_bar_args = list(with = "w"))))
  ## No continuous feature and every discrete one above `maxcat`: principal components are skipped
  plan <- .plan_sections(data.frame(id = id), NULL, configure_report())
  pca <- plan[[which(plan_ids(data.frame(id = id), NULL, configure_report()) == "principal_component_analysis")]]
  expect_identical(
    pca$reason,
    "No continuous features, and every discrete feature has more than 50 categories! Skipping principal component analysis."
  )
  ## With y left out too
  pca <- Filter(function(s) s$id == "principal_component_analysis", .plan_sections(data, "x", configure_report()))[[1]]
  expect_null(pca$reason)
  pca <- Filter(function(s) s$id == "principal_component_analysis", .plan_sections(data[c("id", "x")], "x", configure_report()))[[1]]
  expect_false(is.null(pca$reason))
})

test_that("correlation needs features within `maxcat` of the configured type (#223)", {
  set.seed(1)
  section <- function(data, config) Filter(function(s) s$id == "correlation_analysis", .plan_sections(data, NULL, config))[[1]]
  id <- as.character(1:200)
  expect_identical(
    section(data.frame(id = id), configure_report())$reason,
    "No continuous features, and every discrete feature has more than 20 categories! Skipping correlation analysis."
  )
  expect_null(section(data.frame(id = id, x = rnorm(200)), configure_report())$reason)
  config <- function(type) configure_report(plot_correlation_args = list(type = type))
  expect_identical(section(data.frame(id = id, x = rnorm(200)), config("discrete"))$reason,
                   "Every discrete feature has more than 20 categories! Skipping correlation analysis.")
  expect_identical(section(data.frame(x = rnorm(200)), config("discrete"))$reason,
                   "No discrete features found! Skipping correlation analysis.")
  expect_identical(section(data.frame(g = rep(c("u", "v"), 100)), config("continuous"))$reason,
                   "Not enough continuous features! Skipping correlation analysis.")
  expect_null(section(data.frame(g = rep(c("u", "v"), 100)), config("discrete"))$reason)
  ## `type` is matched as plot_correlation matches it, so abbreviations work
  expect_identical(section(data.frame(g = rep(c("u", "v"), 100)), config("c"))$reason,
                   "Not enough continuous features! Skipping correlation analysis.")
  expect_null(section(data.frame(g = rep(c("u", "v"), 100)), config("d"))$reason)
  expect_error(.plan_sections(data.frame(x = 1:3), NULL, config("nope")), "should be one of")
})

test_that("only the data structure is HTML only", {
  plan <- .plan_sections(iris, "Species", configure_report())
  html_only <- vapply(plan, "[[", TRUE, "html_only")
  expect_identical(vapply(plan, "[[", "", "id")[html_only], "data_structure")
})

test_that(".bar_draws follows plot_bar's rule", {
  check <- function(data, ...) .bar_draws(data.table::as.data.table(data), .col_meta(data.table::as.data.table(data)), ...)
  ## Discrete features within maxcat; a missing value counts as a category
  expect_true(check(data.frame(g = c("a", "b", "c")), maxcat = 3))
  expect_false(check(data.frame(g = c("a", "b", NA)), maxcat = 2))
  expect_true(check(data.frame(g = c("a", "b", NA)), maxcat = 3))
  ## Excluded features do not count
  expect_false(check(data.frame(g = c("a", "b"), h = letters[1:2]), exclude = c("g", "h"), maxcat = 5))
  expect_true(check(data.frame(g = c("a", "b"), h = letters[1:2]), exclude = "g", maxcat = 5))
  ## Binary numbers count only as factors
  expect_true(check(data.frame(b = c(0, 1, 0)), binary_as_factor = TRUE))
  expect_false(check(data.frame(b = c(0, 1, 0)), binary_as_factor = FALSE))
  ## Dates, continuous and all-missing features never count
  expect_false(check(data.frame(d = as.Date("2025-01-01") + 0:2, x = c(1.5, 2, 3), m = NA)))
  ## Agrees with plot_bar
  data <- data.frame(id = as.character(1:60), b = rep(0:1, 30))
  expect_true(check(data))
  expect_message(plot_bar(data), "1 columns ignored")
  expect_false(check(data["id"]))
  expect_error(suppressMessages(plot_bar(data["id"])), "All discrete features ignored")
})

test_that(".nothing_to_analyse follows the rules of plot_correlation and plot_prcomp", {
  id <- as.character(1:30)
  expect_null(.nothing_to_analyse(data.frame(x = 1:3), 20))
  expect_null(.nothing_to_analyse(data.frame(g = c("a", "b", "a")), 20))
  expect_identical(.nothing_to_analyse(data.frame(id = id), 20),
                   "No continuous features, and every discrete feature has more than 20 categories!")
  expect_null(.nothing_to_analyse(data.frame(id = id), 30))
  ## Dates are left out
  expect_identical(.nothing_to_analyse(data.frame(id = id, d = as.Date("2025-01-01") + 1:30), 20),
                   "No continuous features, and every discrete feature has more than 20 categories!")
  ## By type
  expect_identical(.nothing_to_analyse(data.frame(g = c("a", "b")), 20, "continuous"), "Not enough continuous features!")
  expect_identical(.nothing_to_analyse(data.frame(x = 1:2), 20, "discrete"), "No discrete features found!")
  expect_identical(.nothing_to_analyse(data.frame(id = id, x = 1:30), 20, "discrete"),
                   "Every discrete feature has more than 20 categories!")
  expect_null(.nothing_to_analyse(data.frame(id = id, x = 1:30), 20, "all"))
  ## Agrees with the plot functions
  expect_false(is.null(.nothing_to_analyse(data.frame(id = as.character(1:60)), 50)))
  expect_error(suppressWarnings(plot_prcomp(data.frame(id = as.character(1:60)))))
  expect_error(suppressWarnings(plot_correlation(data.frame(id = id), cor_args = list(use = "pairwise.complete.obs"))))
})


test_that("scatterplots need a continuous feature other than `by` (#220)", {
  plan <- .plan_sections(data.frame(y = 1:5, g = letters[1:5]), "y", configure_report())
  expect_false("plot_response_scatterplot" %in% vapply(plan, `[[`, "", "id"))
  plan2 <- .plan_sections(iris, "Species", configure_report())
  expect_true("plot_response_scatterplot" %in% vapply(plan2, `[[`, "", "id"))
})

test_that("principal component analysis needs a feature with variance (#226)", {
  pca <- function(data) Filter(function(s) s$id == "principal_component_analysis", .plan_sections(data, NULL, configure_report()))[[1]]
  expect_identical(pca(data.frame(a = rep(1, 5), b = rep("u", 5)))$reason,
                   "No features with variance left for PCA. Skipping principal component analysis.")
  expect_identical(pca(data.frame(a = 1, b = 2))$reason,
                   "No features with variance left for PCA. Skipping principal component analysis.")
  expect_null(pca(data.frame(a = rep(1, 5), b = c("u", "v", "u", "v", "u")))$reason)
  expect_null(pca(data.frame(a = c(1, 2, 1, 2, 1), b = rep("u", 5)))$reason)
})

test_that("a configured `by` gives every plot that takes one a section of its own (#353)", {
  config <- configure_report(add_plot_density = TRUE, plot_histogram_args = list(by = "cut"), plot_density_args = list(by = 2L),
                             plot_bar_args = list(by = "cut", with = "x"))
  data <- data.frame(x = c(1.5, 2, 3, 4), cut = c("a", "b", "a", "b"), color = c("u", "u", "v", "v"))
  shown <- function(...) {
    plan <- .plan_sections(data, ..., config)
    by <- lapply(plan, function(section) section$args$by)
    names(by) <- vapply(plan, "[[", "", "heading")
    by[grepl("^(Hist|Dens|Bar)", names(by))]
  }
  expect_identical(shown(NULL), list(
    "Histogram" = NULL, "Histogram (by cut)" = "cut", "Density Estimates" = NULL, "Density Estimates (by cut)" = "cut",
    "Bar Chart (with frequency)" = NULL, "Bar Chart (by cut)" = "cut", "Bar Chart (with x)" = "cut"
  ))
  ## y does not get the configured `by` too
  expect_identical(shown("color")[c("Histogram (by color)", "Bar Chart (by color)")],
                   list("Histogram (by color)" = "color", "Bar Chart (by color)" = "color"))
  expect_identical(sum(names(shown("cut")) == "Bar Chart (by cut)"), 1L)
  ## The only discrete feature still gets its bars
  data$color <- NULL
  expect_identical(shown(NULL)[5L], list("Bar Chart (with frequency)" = NULL))
  expect_length(shown(NULL), 5L)
})

test_that("a configured `by` that has no bars says why (#353)", {
  config <- configure_report(plot_bar_args = list(by = "price", with = "price"))
  data <- data.frame(price = c(1.5, 2, 3, 4), g = c("a", "b", "a", "b"))
  for (y in list(NULL, "g", "price")) {
    plan <- .plan_sections(data, y, config)
    names(plan) <- vapply(plan, "[[", "", "heading")
    expect_identical(plan[["Bar Chart (by price)"]]$reason, "`price` is not a discrete or date feature. Skipping bar chart (by price).")
    expect_null(plan[["Bar Chart (with frequency)"]]$reason)
    if (identical(y, "price")) next
    ## The bars of `with` are drawn without it
    expect_null(plan[["Bar Chart (with price)"]]$args$by)
    expect_identical(plan[["Bar Chart (with price)"]]$args$with, "price")
  }
  ## A name that is no column is still for the plot to refuse
  plan <- .plan_sections(data, NULL, configure_report(plot_bar_args = list(by = "nope")))
  expect_null(plan[[which(vapply(plan, "[[", "", "heading") == "Bar Chart (by nope)")]]$reason)
})
