library(ggplot2)

test_that("test switches", {
  config <- configure_report(
    add_introduce = TRUE,
    add_plot_intro = FALSE,
    add_plot_str = TRUE,
    add_plot_missing = F,
    add_plot_histogram = TRUE,
    add_plot_density = FALSE,
    add_plot_qq = T,
    add_plot_bar = FALSE,
    add_plot_correlation = TRUE,
    add_plot_prcomp = FALSE,
    add_plot_boxplot = TRUE,
    add_plot_scatterplot = FALSE
  )
  expect_setequal(names(config), c("introduce", "plot_str", "plot_histogram", "plot_qq", "plot_correlation", "plot_boxplot"))
})

test_that("test args", {
  config <- configure_report(
    plot_str_args = list(),
    plot_bar_args = list(with = "y"),
    plot_correlation_args = list("a" = list("b" = "c"))
  )
  ## Arguments are added to the defaults (#224), so an empty list keeps them
  expect_identical(config$plot_str, eval(formals(configure_report)$plot_str_args))
  expect_true("with" %in% names(config$plot_bar))
  expect_identical(config$plot_bar$with, "y")
  expect_true("a" %in% names(config$plot_correlation))
  expect_true("b" %in% names(config$plot_correlation$a))
  expect_identical(config$plot_correlation$a$b, "c")
})

test_that("test global settings", {
  config <- configure_report(
    add_plot_density = TRUE,
    plot_str_args = list(),
    global_ggtheme = quote(theme_light(base_size = 10)),
    global_theme_config = list("legend.position" = "bottom", "axis.text.x" = element_text(angle = 90))
  )
  for (x in c("plot_intro", "plot_missing", "plot_histogram", "plot_density", "plot_qq", "plot_bar", "plot_correlation", "plot_prcomp", "plot_boxplot", "plot_scatterplot")) {
    expect_identical(config[[x]]$ggtheme, quote(theme_light(base_size = 10)))
    expect_identical(config[[x]]$theme_config, list(legend.position = "bottom", axis.text.x = element_text(angle = 90)))
  }
  ## Global settings do not apply to introduce and plot_str, which have no theme
  expect_identical(config$introduce, list())
  expect_identical(config$plot_str, eval(formals(configure_report)$plot_str_args))
})

test_that("test local theme overwrite", {
  config <- configure_report(
    plot_intro_args = list(ggtheme = quote(theme_minimal())),
    plot_missing_args = list(ggtheme = quote(theme_minimal())),
    global_ggtheme = quote(theme_light())
  )
  expect_identical(config$plot_intro$ggtheme, quote(theme_minimal()))
  expect_identical(config$plot_missing$ggtheme, quote(theme_minimal()))
  for (x in c("plot_histogram", "plot_qq", "plot_bar", "plot_correlation", "plot_prcomp", "plot_boxplot", "plot_scatterplot")) {
    expect_identical(config[[x]]$ggtheme, quote(theme_light()))
  }
})

test_that("the default configuration is unchanged", {
  ## Recorded from configure_report() before its rewrite (#224): the value, and its text, which also tells
  ## integers from doubles
  expect_snapshot_value(configure_report(), style = "serialize")
  expect_snapshot(dput(configure_report()))
})

test_that("configure_report works namespaced (#224)", {
  config <- DataExplorer::configure_report(add_plot_qq = FALSE, plot_bar_args = list(with = "x"))
  expect_false("plot_qq" %in% names(config))
  expect_identical(config$plot_bar$with, "x")
  expect_identical(config, configure_report(add_plot_qq = FALSE, plot_bar_args = list(with = "x")))
  expect_identical(do.call(DataExplorer::configure_report, list(add_plot_qq = FALSE)), configure_report(add_plot_qq = FALSE))
})

test_that("configure_report evaluates arguments where it is called (#224)", {
  f <- function() {
    flag <- FALSE
    by <- "Species"
    theme <- quote(theme_light())
    configure_report(add_plot_qq = flag, plot_boxplot_args = list(by = by), global_ggtheme = theme)
  }
  config <- f()
  expect_false("plot_qq" %in% names(config))
  expect_identical(config$plot_boxplot$by, "Species")
  expect_identical(config$plot_bar$ggtheme, quote(theme_light()))
})

test_that("`*_args` are added to the defaults instead of replacing them (#224)", {
  config <- configure_report(plot_str_args = list(fontSize = 20))
  expect_identical(config$plot_str$type, "diagonal")
  expect_identical(config$plot_str$fontSize, 20)
  expect_identical(config$plot_str$margin, list(left = 350, right = 250))
  config <- configure_report(plot_qq_args = list(by = "Species"), plot_correlation_args = list(maxcat = 5L))
  expect_identical(config$plot_qq$sampled_rows, 1000L)
  expect_identical(config$plot_qq$by, "Species")
  expect_identical(config$plot_correlation$cor_args, list(use = "pairwise.complete.obs"))
  expect_identical(config$plot_correlation$maxcat, 5L)
  ## A default can still be changed
  expect_identical(configure_report(plot_qq_args = list(sampled_rows = 50L))$plot_qq$sampled_rows, 50L)
})

test_that("nested `*_args` lists are merged too (#224)", {
  config <- configure_report(plot_str_args = list(margin = list(left = 100)),
                             plot_correlation_args = list(cor_args = list(method = "spearman")))
  expect_identical(config$plot_str$margin, list(left = 100, right = 250))
  expect_identical(config$plot_correlation$cor_args, list(use = "pairwise.complete.obs", method = "spearman"))
})
