## Reports are rendered into temporary directories; create_report() opens a browser in interactive sessions,
## which render_manifest() replaces with a no-op. See helper-report.R.
airquality_config <- list(
  introduce = list(), plot_intro = list(), plot_missing = list(), plot_histogram = list(nrow = 1L, ncol = 2L)
)

test_that("report 1: y = Species", {
  skip_on_cran()
  skip_if_not(rmarkdown::pandoc_available(), "Pandoc is required to render a report")
  m <- render_manifest(iris, y = "Species", report_title = "1/7: Set y as Species")
  expect_length(m$errors, 0)
  expect_snapshot_value(m$sections, style = "json2")
})

test_that("report 2: y = Sepal.Length", {
  skip_on_cran()
  skip_if_not(rmarkdown::pandoc_available(), "Pandoc is required to render a report")
  m <- render_manifest(iris, y = "Sepal.Length", report_title = "2/7: Set y as Sepal.Length")
  expect_length(m$errors, 0)
  expect_snapshot_value(m$sections, style = "json2")
})

test_that("report 3: introduce and plot_prcomp only", {
  skip_on_cran()
  skip_if_not(rmarkdown::pandoc_available(), "Pandoc is required to render a report")
  m <- render_manifest(iris, config = list(introduce = list(), plot_prcomp = list()),
                       report_title = "3/7: `introduce` & `plot_prcomp`")
  expect_length(m$errors, 0)
  expect_snapshot_value(m$sections, style = "json2")
})

test_that("report 4: y = Species, plot_bar with Sepal.Length, plot_prcomp", {
  skip_on_cran()
  skip_if_not(rmarkdown::pandoc_available(), "Pandoc is required to render a report")
  m <- render_manifest(iris, y = "Species",
                       config = list(plot_bar = list(with = "Sepal.Length"), plot_prcomp = list()),
                       report_title = "4/7: Set y as Species; `plot_bar` with Sepal.Length; `plot_prcomp`")
  expect_length(m$errors, 0)
  expect_snapshot_value(m$sections, style = "json2")
})

test_that("report 5: 0 complete rows", {
  skip_on_cran()
  skip_if_not(rmarkdown::pandoc_available(), "Pandoc is required to render a report")
  m <- render_manifest(data.frame(a = seq.int(5L), b = rep(NA, 5L)),
                       config = list(plot_correlation = list(), plot_prcomp = list()),
                       report_title = "5/7: Detect 0 complete rows")
  expect_length(m$errors, 0)
  expect_match(m$notes, "Insufficient complete rows", all = FALSE)
  expect_snapshot_value(m$sections, style = "json2")
})

test_that("report 6: airquality with plotly", {
  skip_on_cran()
  skip_if_not(rmarkdown::pandoc_available(), "Pandoc is required to render a report")
  m <- render_manifest(airquality, y = "Ozone", plotly = TRUE, config = airquality_config,
                       report_title = "6/7: Test plotly")
  expect_length(m$errors, 0)
  expect_identical(m$plotly, 8L)
  expect_snapshot_value(m$sections, style = "json2")
})

test_that("a plotly report with QQ plots renders (#239)", {
  skip_on_cran()
  skip_if_not(rmarkdown::pandoc_available(), "Pandoc is required to render a report")
  skip_if_not_installed("plotly")
  m <- render_manifest(airquality, y = "Ozone", plotly = TRUE, config = list(plot_qq = list()),
                       report_title = "Test plotly QQ plots")
  expect_length(m$errors, 0)
  expect_true(all(c("#### QQ Plot", "#### QQ Plot (by Ozone)") %in% m$sections))
  expect_identical(m$plotly, 2L)
})

test_that("report 7: default iris", {
  skip_on_cran()
  skip_if_not(rmarkdown::pandoc_available(), "Pandoc is required to render a report")
  m <- render_manifest(iris)
  expect_length(m$errors, 0)
  expect_snapshot_value(m$sections, style = "json2")
})

test_that("test if non-existing y throws an error", {
  skip_on_cran()
  withr::local_options(browser = function(url) invisible(url))
  withr::local_dir(withr::local_tempdir())
  expect_error(create_report(iris, y = "abc"))
})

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
    params = list(set_title = "Data Profiling Report", plotly = FALSE,
                  sections = .plan_sections(data.table::data.table(data), NULL, configure_report())),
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

test_that("report with `with` and `by` but no y renders (#223)", {
  skip_on_cran()
  skip_if_not(rmarkdown::pandoc_available(), "Pandoc is required to render a report")
  config <- configure_report(
    plot_bar_args = list(with = "Sepal.Length"),
    plot_qq_args = list(by = "Species"),
    plot_boxplot_args = list(by = "Species"),
    plot_scatterplot_args = list(by = "Species")
  )
  m <- render_manifest(iris, config = config)
  expect_length(m$errors, 0)
  expect_snapshot_value(m$sections, style = "json2")
})

test_that("report with a numeric y whose other numbers are binary renders (#223)", {
  skip_on_cran()
  skip_if_not(rmarkdown::pandoc_available(), "Pandoc is required to render a report")
  set.seed(1)
  data <- data.frame(y = rnorm(40), a = rep(0:1, 20), b = rep(c(1, 0), 20), g = rep(c("u", "v"), 20))
  m <- render_manifest(data, y = "y")
  expect_length(m$errors, 0)
  expect_snapshot_value(m$sections, style = "json2")
})

test_that("report with a categorical y above `maxcat` renders (#223)", {
  skip_on_cran()
  skip_if_not(rmarkdown::pandoc_available(), "Pandoc is required to render a report")
  set.seed(1)
  data <- data.frame(id = sprintf("id%02d", seq_len(60)), g = rep(c("u", "v"), 30), x = rnorm(60))
  m <- render_manifest(data, y = "id")
  expect_length(m$errors, 0)
  expect_snapshot_value(m$sections, style = "json2")
})

test_that("reports with discrete features above `maxcat` render (#223)", {
  skip_on_cran()
  skip_if_not(rmarkdown::pandoc_available(), "Pandoc is required to render a report")
  set.seed(1)
  id <- as.character(1:200)
  ## The only discrete feature is above `maxcat`
  m <- render_manifest(data.frame(id = id, x = rnorm(200)))
  ## plot_correlation warns that it ignored id, as it always has
  expect_match(m$errors, "^## Warning in dummify\\(data, maxcat = maxcat\\): Ignored all discrete features")
  expect_snapshot_value(m$sections, style = "json2")
  ## Nothing else either, so principal components are skipped
  m <- render_manifest(data.frame(id = id))
  expect_length(m$errors, 0)
  expect_match(m$notes, "every discrete feature has more than 50 categories", all = FALSE)
  expect_snapshot_value(m$sections, style = "json2")
  ## Nothing besides y within `maxcat`
  m <- render_manifest(data.frame(id = id, g = rep(c("u", "v"), 100), x = rnorm(200)), y = "g")
  expect_length(m$errors, 0)
  expect_snapshot_value(m$sections, style = "json2")
})

test_that("reports render in an environment that does not see DataExplorer's internals", {
  skip_on_cran()
  skip_if_not(rmarkdown::pandoc_available(), "Pandoc is required to render a report")
  for (envir in list(new.env(), new.env(parent = baseenv()))) {
    m <- render_manifest(iris, y = "Species", envir = envir)
    expect_length(m$errors, 0)
    headings <- sub("^#+ ", "", grep("^#", m$sections, value = TRUE))
    expect_identical(headings, vapply(.plan_sections(iris, "Species", configure_report()), "[[", "", "heading"))
  }
})

test_that("the report template calls no internal function", {
  template <- readLines(system.file("rmd_template/report.rmd", package = "DataExplorer"), warn = FALSE)
  expect_false(any(grepl("(^|[^[:alnum:]_.])\\.[[:alpha:]_][[:alnum:]_.]*\\(", template)))
})

test_that("the report template attaches no packages (#223)", {
  template <- readLines(system.file("rmd_template/report.rmd", package = "DataExplorer"), warn = FALSE)
  expect_false(any(grepl("\\b(library|require)\\(", template)))
})

test_that("create_report returns the report's path and needs no browser (#225)", {
  skip_on_cran()
  skip_if_not(rmarkdown::pandoc_available(), "Pandoc is required to render a report")
  withr::local_options(browser = "")
  dir <- withr::local_tempdir()
  expect_invisible(
    path <- create_report(iris, output_file = "report.html", output_dir = dir, quiet = TRUE,
                          config = list(introduce = list()))
  )
  expect_identical(normalizePath(path), normalizePath(file.path(dir, "report.html")))
})

test_that("a date y without values does not stop the report", {
  skip_on_cran()
  skip_if_not(rmarkdown::pandoc_available(), "Pandoc is required to render a report")
  set.seed(1)
  data <- data.frame(a = rnorm(10), b = rnorm(10), g = rep(c("u", "v"), 5), y = as.Date(NA))
  m <- render_manifest(data, y = "y", config = list(plot_histogram = list(), plot_scatterplot = list()))
  expect_length(m$errors, 0)
  expect_false(any(grepl("plot_response_scatterplot", m$sections)))
})

test_that("only HTML reports have interactive charts (#353)", {
  skip_on_cran()
  skip_if_not(rmarkdown::pandoc_available(), "Pandoc is required to render a report")
  skip_if_not_installed("plotly")
  dir <- withr::local_tempdir()
  render <- function(format, file, config = list(plot_str = list(), plot_histogram = list(), plot_bar = list())) {
    create_report(iris, output_format = format, output_file = file, output_dir = dir, plotly = TRUE, config = config, quiet = TRUE)
  }
  markdown <- readLines(render("github_document", "report.md"))
  expect_length(grep("^!\\[\\]\\(", markdown), 2L)
  expect_false(any(grepl("<script|html-widget|Data Structure", markdown)))
  files <- utils::unzip(render("word_document", "report.docx"), list = TRUE)$Name
  expect_length(grep("media/.*png$", files), 2L)
  ## A setting of one plot wins over `plotly`, but not over the format
  html <- function(...) sum(grepl('class="plotly html-widget', readLines(render(rmarkdown::html_document(), "report.html", list(...)), warn = FALSE)))
  expect_identical(html(plot_histogram = list(), plot_bar = list(plotly = FALSE)), 1L)
  expect_length(grep("html-widget", readLines(render("github_document", "report.md", list(plot_bar = list(plotly = TRUE))))), 0L)
})

test_that("a PDF report with `plotly` has static charts (#353)", {
  skip_on_cran()
  skip_if_not(rmarkdown::pandoc_available(), "Pandoc is required to render a report")
  skip_if_not_installed("plotly")
  skip_if(!nzchar(Sys.which("pdflatex")), "LaTeX is required to render a PDF report")
  dir <- withr::local_tempdir()
  path <- create_report(iris, output_format = "pdf_document", output_dir = dir, plotly = TRUE, config = list(plot_intro = list()), quiet = TRUE)
  expect_identical(basename(path), "report.pdf")
  expect_gt(file.size(path), 1000)
})

test_that("a report title may hold quotes and backslashes (#353)", {
  skip_on_cran()
  skip_if_not(rmarkdown::pandoc_available(), "Pandoc is required to render a report")
  title <- function(text) {
    m <- render_manifest(data.frame(a = 1:3), report_title = text, config = list(introduce = list()))
    grep("^title:", m$text, value = TRUE)
  }
  expect_identical(title('Sales "2024"'), 'title: "Sales \\"2024\\""')
  expect_identical(title("Sales\n\n2024\r\nNorth"), 'title: "Sales 2024 North"')
  dir <- withr::local_tempdir()
  html <- readLines(create_report(data.frame(a = 1:3), report_title = 'C:\\data "new"', config = list(introduce = list()), output_dir = dir, quiet = TRUE), warn = FALSE)
  expect_match(html, "<title>C:\\data \u201cnew\u201d</title>", fixed = TRUE, all = FALSE)
})

test_that("warnings in reports show a short call, not the data (#353)", {
  skip_on_cran()
  skip_if_not(rmarkdown::pandoc_available(), "Pandoc is required to render a report")
  config <- list(plot_correlation = list(), plot_prcomp = list(ggtheme = quote(theme_light()), title = NULL))
  m <- render_manifest(cbind(iris[1:4], k = 1), config = config)
  expect_identical(m$errors[1L], "## Warning in cor(x = final_data): the standard deviation is zero")
  expect_match(m$text, "^## Warning in plot_prcomp\\(data = data", all = FALSE)
  expect_false(any(grepl("structure(", m$text, fixed = TRUE)))
})

test_that("a report with `by` in every plot's arguments renders (#353)", {
  skip_on_cran()
  skip_if_not(rmarkdown::pandoc_available(), "Pandoc is required to render a report")
  by <- list(by = "Species")
  config <- list(plot_bar = by, plot_histogram = by, plot_density = by)
  for (y in list(NULL, "Species")) {
    m <- render_manifest(iris, y = y, config = config)
    expect_length(m$errors, 0)
    expect_true(all(c("#### Bar Chart (with frequency)", "#### Histogram (by Species)", "#### Density Estimates (by Species)") %in% m$sections))
  }
})

test_that("a report with a numeric `by` for bars renders (#353)", {
  skip_on_cran()
  skip_if_not(rmarkdown::pandoc_available(), "Pandoc is required to render a report")
  m <- render_manifest(iris, config = list(plot_bar = list(by = "Sepal.Length")))
  expect_length(m$errors, 0)
  expect_match(m$notes, "`Sepal.Length` is not a discrete or date feature. Skipping bar chart (by Sepal.Length).", fixed = TRUE, all = FALSE)
})
