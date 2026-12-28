## Render a report into a temporary directory and summarise it, so reports can be checked without a person.
## create_report() opens the result in a browser in interactive sessions, so the browser option is replaced by a no-op.
render_manifest <- function(data, ..., env = parent.frame()) {
  withr::local_options(browser = function(url) invisible(url), .local_envir = env)
  dir <- withr::local_tempdir(.local_envir = env)
  create_report(data, output_file = "report.html", output_dir = dir, quiet = TRUE,
                output_format = rmarkdown::html_document(keep_md = TRUE), ...)
  md <- readLines(file.path(dir, "report.md"), warn = FALSE)
  html <- readLines(file.path(dir, "report.html"), warn = FALSE)
  keep <- grepl("^#{3,4} ", md) | grepl("!\\[", md)
  sections <- vapply(md[keep], function(line) {
    if (grepl("^#", line)) sub("\\s*\\{[^}]*\\}\\s*$", "", trimws(line)) else paste("figure:", basename(sub(".*\\(([^)]+)\\).*", "\\1", line)))
  }, character(1), USE.NAMES = FALSE)
  list(
    sections = sections,
    text = md,
    notes = grep("^## ", md, value = TRUE),
    errors = grep("^## (Warning|Error)( in |:)", md, value = TRUE),
    plotly = sum(lengths(regmatches(html, gregexpr('class="plotly html-widget', html, fixed = TRUE))))
  )
}
