## Numbers are rounded to 6 significant digits and stored as text, since JSON snapshots do not
## round-trip doubles exactly; everything else is stored as text too.
snap_value <- function(v) as.character(if (is.numeric(v)) signif(as.numeric(v), 6) else v)
snap_df <- function(df) lapply(as.data.frame(df), snap_value)

## Fingerprints of ggplot objects, used by the snapshot tests to detect any change in a chart.
fingerprint <- function(p) {
  b <- ggplot2::ggplot_build(p)
  cols <- c("x", "y", "xmin", "xmax", "ymin", "ymax", "PANEL", "group", "fill", "colour", "label", "count")
  norm <- snap_value
  layers <- lapply(seq_along(b$data), function(i) {
    ld <- as.data.frame(b$data[[i]])
    out <- lapply(ld[intersect(cols, names(ld))], norm)
    c(list(geom = class(p$layers[[i]]$geom)[1L]), out)
  })
  layout <- as.data.frame(b$layout$layout)
  panels <- lapply(layout, as.character)
  facet_vars <- setdiff(names(layout), c("PANEL", "ROW", "COL", "SCALE_X", "SCALE_Y"))
  strips <- lapply(layout[facet_vars], as.character)
  list(
    layers = layers,
    panels = panels,
    strips = strips,
    x_scale = class(b$layout$panel_scales_x[[1L]])[1L],
    labels = lapply(ggplot2::get_labs(p), function(l) if (is.language(l) || is.function(l)) deparse(l) else as.character(l))
  )
}

## Evaluate `expr` with a null graphics device open (so nothing is written to Rplots.pdf), with a fixed seed,
## and fingerprint the resulting plot or list of plots.
snap_plots <- function(expr) {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  suppressMessages(suppressWarnings(withr::with_seed(1, {
    res <- expr
    if (inherits(res, "ggplot")) fingerprint(res) else lapply(res, fingerprint)
  })))
}

## Datasets shared by the snapshot tests
snap_n <- 300
snap_d <- data.table::data.table(
  amount = seq_len(snap_n) %% 17,
  plan = rep(c("free", "pro", "team"), snap_n / 3),
  signup = as.Date("2025-01-01") + seq_len(snap_n) - 1,
  month = as.Date(sprintf("2025-%02d-01", rep(1:12, 25))),
  ts = as.POSIXct("2025-01-01", tz = "UTC") + (seq_len(snap_n) - 1) * 3600,
  ts_ny = as.POSIXct("2025-01-01", tz = "America/New_York") + (seq_len(snap_n) - 1) * 3600,
  empty_date = as.Date(NA)
)
snap_data <- function() {
  sp <- withr::with_seed(1, data.frame(`a b` = rnorm(10), g = rep(c("p", "q"), 5), check.names = FALSE))
  list(
    iris = iris,
    airquality = airquality,
    diamonds = ggplot2::diamonds[1:2000, ],
    mtcars = mtcars,
    dates = snap_d,
    allna = data.frame(a = 1:10, na = NA),
    binary = data.frame(b = rep(0:1, 5), x = 1:10),
    spaces = sp,
    single = data.frame(x = 1:10)
  )
}
