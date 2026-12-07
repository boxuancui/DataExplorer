context("create report")
dir_name <- getwd()
file_name <- "testthat-report.html"
file_dir <- file.path(dir_name, file_name)

test_that("test overall functionalities", {
  skip_on_cran()
  create_report(iris, output_file = file_name, output_dir = dir_name, y = "Species",
                report_title = "1/6: Set y as Species", quiet = TRUE)
  create_report(iris, output_file = file_name, output_dir = dir_name, y = "Sepal.Length",
                report_title = "2/6: Set y as Sepal.Length", quiet = TRUE)
  create_report(iris, output_file = file_name, output_dir = dir_name,
                config = list("introduce" = list(), "plot_prcomp" = list()),
                report_title = "3/6: `introduce` & `plot_prcomp`", quiet = TRUE)
  create_report(iris, output_file = file_name, output_dir = dir_name, y = "Species",
                config = list("plot_bar" = list("with" = "Sepal.Length"), "plot_prcomp" = list()),
                report_title = "4/6: Set y as Species; `plot_bar` with Sepal.Length; `plot_prcomp`",
                quiet = TRUE)
  create_report(data.frame("a" = seq.int(5L), "b" = rep(NA, 5L)),
                output_file = file_name, output_dir = dir_name,
                config = list("plot_correlation" = list(), "plot_prcomp" = list()),
                report_title = "5/6: Detect 0 complete rows", quiet = TRUE)
  create_report(airquality, y = "Ozone", plotly = TRUE,
                config = list(
                    "introduce" = list(),
                    "plot_intro" = list(),
                    "plot_missing" = list(),
                    "plot_histogram" = list(nrow = 1L, ncol = 2L)
                ),
                output_file = file_name, output_dir = dir_name,
                report_title = "6/6: Test plotly", quiet = TRUE)
  create_report(iris, output_file = file_name, output_dir = dir_name, quiet = TRUE)
  Sys.sleep(5)
  expect_true(file.exists(file_dir))
  expect_gte(file.info(file_dir)$size, 100000)
  if (file.exists(file_dir)) expect_true(file.remove(file_dir))
})

test_that("test if non-existing y throws an error", {
  skip_on_cran()
  expect_error(create_report(iris, y = "abc"))
  if (file.exists(file_dir)) file.remove(file_dir)
})

if (file.exists(file_dir)) file.remove(file_dir)

test_that("GitHub Markdown reports use relative figure paths", {
  skip_on_cran()
  skip_if(!rmarkdown::pandoc_available(), "Pandoc is required to render a report")

  check_report <- function(format) {
    output <- tempfile("dataexplorer-report-")
    on.exit(unlink(output, recursive = TRUE), add = TRUE)
    old_options <- options(browser = function(url) invisible(NULL))
    on.exit(options(old_options), add = TRUE)

    create_report(
      mtcars, output_format = format, output_file = "report.md", output_dir = output,
      config = list(introduce = list(), plot_histogram = list()), quiet = TRUE
    )

    markdown <- readLines(file.path(output, "report.md"))
    images <- grep("^!\\[\\]\\(", markdown, value = TRUE)
    expect_length(images, 1L)
    figure <- sub("^!\\[\\]\\(([^)]+)\\).*", "\\1", images)
    expect_match(figure, "^report_files/figure-(gfm|markdown_github)/plot_histogram-1[.]png$")
    expect_true(file.exists(file.path(output, figure)))
  }

  check_report("github_document")
  check_report(rmarkdown::github_document())
})
