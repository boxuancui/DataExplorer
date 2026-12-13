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

test_that("reports skip sections broken down by y when there is nothing else continuous to plot", {
  skip_on_cran()
  skip_if(!rmarkdown::pandoc_available(), "Pandoc is required to render a report")
  output <- tempfile("dataexplorer-boxplot-")
  on.exit(unlink(output, recursive = TRUE), add = TRUE)
  old_options <- options(browser = function(url) invisible(NULL))
  on.exit(options(old_options), add = TRUE)
  render <- function(data, y) {
    create_report(data, y = y, output_file = "report.html", output_dir = output, quiet = TRUE)
    readLines(file.path(output, "report.html"), warn = FALSE)
  }
  ## No continuous features
  html <- render(data.frame(plan = rep(c("a", "b"), 50), tier = rep(c("w", "x", "y", "z"), 25)), y = "tier")
  expect_false(any(grepl('id="boxplot-by-tier"', html, fixed = TRUE)))
  ## The response is the only continuous feature
  html <- render(data.frame(amount = seq_len(100) %% 13, plan = rep(c("a", "b"), 50)), y = "amount")
  for (section in c("histogram-by-amount", "qq-plot-by-amount", "boxplot-by-amount")) {
    expect_false(any(grepl(paste0('id="', section, '"'), html, fixed = TRUE)))
  }
  ## Boxplots still appear when there is something to plot
  html <- render(iris, y = "Species")
  expect_true(any(grepl('id="boxplot-by-species"', html, fixed = TRUE)))
})

test_that("PDF reports keep headings above their charts and charts on the page", {
  skip_on_cran()
  skip_if(!rmarkdown::pandoc_available(), "Pandoc is required to render a report")
  output <- tempfile("dataexplorer-latex-")
  on.exit(unlink(output, recursive = TRUE), add = TRUE)
  old_options <- options(browser = function(url) invisible(NULL))
  on.exit(options(old_options), add = TRUE)
  data <- data.frame(
    amount = seq_len(100) %% 13,
    plan = rep(c("a", "b"), 50),
    day = as.Date("2025-01-01") + seq_len(100)
  )
  ## Render the template to LaTeX source, which needs only pandoc
  ## (create_report always builds a PDF from LaTeX output, which needs LaTeX)
  rmarkdown::render(
    system.file("rmd_template/report.rmd", package = "DataExplorer"),
    output_format = rmarkdown::latex_document(),
    output_file = "report.tex",
    output_dir = output,
    intermediates_dir = output,
    params = list(data = data.table::data.table(data), report_config = configure_report(), response = NULL,
                  set_title = "Data Profiling Report", plotly = FALSE),
    envir = new.env(parent = asNamespace("DataExplorer")),
    quiet = TRUE
  )
  latex <- readLines(file.path(output, "report.tex"), warn = FALSE)
  ## "####" headings stand on their own line instead of running into the chart
  expect_true(any(grepl("\\renewcommand{\\paragraph}[1]{", latex, fixed = TRUE)))
  ## Each chart is its own paragraph and is scaled to fit the page
  charts <- grep("\\includegraphics", latex, fixed = TRUE)
  expect_gte(length(charts), 3L)
  expect_true(all(latex[charts + 1L] == ""))
  expect_true(all(grepl("height=0.65\\textheight,keepaspectratio", latex[charts], fixed = TRUE)))
  ## The structure diagram only renders in HTML, so its section is left out
  expect_false(any(grepl("Data Structure", latex, fixed = TRUE)))
  ## The PDF builds
  skip_if(!nzchar(Sys.which("pdflatex")), "LaTeX is required to build a PDF")
  create_report(data, output_format = rmarkdown::pdf_document(), output_file = "report.pdf",
                output_dir = output, quiet = TRUE)
  expect_true(file.exists(file.path(output, "report.pdf")))
})
