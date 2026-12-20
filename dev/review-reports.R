## Render the seven reference reports and open them for a person to look over before a release.
## Run from the package root: Rscript dev/review-reports.R  (or source it in an R session)
if (requireNamespace("devtools", quietly = TRUE)) devtools::load_all(".", quiet = TRUE) else library(DataExplorer)

out <- file.path(tempdir(), "dataexplorer-review")
dir.create(out, showWarnings = FALSE, recursive = TRUE)
## Do not let create_report() open each report itself, as it does in interactive sessions; they are opened together below
old <- options(browser = function(url) invisible(url))
on.exit(options(old), add = TRUE)

aq_config <- list(introduce = list(), plot_intro = list(), plot_missing = list(),
                  plot_histogram = list(nrow = 1L, ncol = 2L))
cases <- list(
  list(data = iris, args = list(y = "Species", report_title = "1/7: Set y as Species")),
  list(data = iris, args = list(y = "Sepal.Length", report_title = "2/7: Set y as Sepal.Length")),
  list(data = iris, args = list(config = list(introduce = list(), plot_prcomp = list()),
                                report_title = "3/7: `introduce` & `plot_prcomp`")),
  list(data = iris, args = list(y = "Species",
                                config = list(plot_bar = list(with = "Sepal.Length"), plot_prcomp = list()),
                                report_title = "4/7: Set y as Species; `plot_bar` with Sepal.Length; `plot_prcomp`")),
  list(data = data.frame(a = seq.int(5L), b = rep(NA, 5L)),
       args = list(config = list(plot_correlation = list(), plot_prcomp = list()),
                   report_title = "5/7: Detect 0 complete rows")),
  list(data = airquality, args = list(y = "Ozone", plotly = TRUE, config = aq_config,
                                      report_title = "6/7: Test plotly")),
  list(data = iris, args = list(report_title = "7/7: Default iris"))
)

files <- vapply(seq_along(cases), function(i) {
  file <- sprintf("report-%d.html", i)
  do.call(create_report, c(list(cases[[i]]$data, output_file = file, output_dir = out, quiet = TRUE), cases[[i]]$args))
  file.path(out, file)
}, character(1))

options(old)
for (f in files) utils::browseURL(f)
message("Reports are in ", out)
