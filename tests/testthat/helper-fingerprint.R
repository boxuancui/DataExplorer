## Numbers are rounded to 6 significant digits and stored as text, since JSON snapshots do not
## round-trip doubles exactly; everything else is stored as text too. A vector becomes one string,
## which keeps the snapshot files small.
snap_value <- function(v) paste(as.character(if (is.numeric(v)) signif(snap_zero(v), 6) else v), collapse = " ")
## Floating-point noise around zero differs between platforms: values below 1e-9 of the column's
## largest magnitude are set to zero before any rounding
snap_zero <- function(v) {
  v <- as.numeric(v)
  m <- suppressWarnings(max(abs(v[is.finite(v)])))
  if (is.finite(m)) v[!is.na(v) & is.finite(v) & abs(v) < 1e-9 * m] <- 0
  v
}
## Plot snapshots are recorded on macOS and only compared there
skip_unless_snapshot_platform <- function() {
  testthat::skip_on_cran()
  testthat::skip_if_not(Sys.info()[["sysname"]] == "Darwin", "plot snapshots are recorded on macOS")
}
snap_df <- function(df) vapply(as.data.frame(df), snap_value, character(1))

## A layer of at most 100 rows keeps all its rounded rows. A larger one is reduced to its row count,
## a summary of each column, and the md5 of its rounded content, so any change still fails the snapshot.
md5_of <- function(df) {
  ## Hash explicit text (not the doubles or their serialized form), so only the rounded values matter
  txt <- vapply(df, function(v) paste(if (is.numeric(v)) sprintf("%.6g", snap_zero(v)) else as.character(v), collapse = "\r"), character(1))
  f <- tempfile()
  on.exit(unlink(f))
  writeBin(charToRaw(paste(names(df), txt, sep = "\n", collapse = "\n\n")), f)
  unname(tools::md5sum(f))
}
layer_summary <- function(df, max_rows = 100L) {
  if (nrow(df) <= max_rows) return(snap_df(df))
  out <- list(nrow = as.character(nrow(df)))
  for (nm in names(df)) {
    v <- df[[nm]]
    out[[nm]] <- if (is.numeric(v)) {
      v <- v[is.finite(v)]
      snap_value(if (length(v)) c(min(v), unname(stats::quantile(v, c(.25, .5, .75))), max(v), mean(v)))
    } else {
      as.character(length(unique(as.character(v))))
    }
  }
  out$md5 <- md5_of(df)
  unlist(out)
}

## Fingerprints of ggplot objects, used by the snapshot tests to detect any change in a chart.
fingerprint <- function(p) {
  b <- ggplot2::ggplot_build(p)
  cols <- c("x", "y", "xmin", "xmax", "ymin", "ymax", "PANEL", "group", "fill", "colour", "label", "count")
  layers <- lapply(seq_along(b$data), function(i) {
    ld <- as.data.frame(b$data[[i]])
    ld <- ld[intersect(cols, names(ld))]
    c(geom = class(p$layers[[i]]$geom)[1L], layer_summary(ld))
  })
  layout <- as.data.frame(b$layout$layout)
  panels <- snap_df(layout)
  facet_vars <- setdiff(names(layout), c("PANEL", "ROW", "COL", "SCALE_X", "SCALE_Y"))
  strips <- snap_df(layout[facet_vars])
  theme <- ggplot2::complete_theme(p$theme)
  bg <- ggplot2::calc_element("panel.background", theme)
  border <- ggplot2::calc_element("panel.border", theme)
  legend_pos <- ggplot2::calc_element("legend.position", theme)
  list(
    ## One named vector for coord, theme and legend (keeps the snapshot compact)
    style = c(
      coord = class(b$layout$coord)[1L],
      theme_complete = as.character(isTRUE(attr(p$theme, "complete"))),
      legend_position = snap_value(legend_pos),
      panel_background_fill = snap_value(bg$fill),
      panel_border_class = class(border)[1L]
    ),
    layers = layers,
    panels = panels,
    strips = strips,
    x_scale = class(b$layout$panel_scales_x[[1L]])[1L],
    labels = vapply(ggplot2::get_labs(p), function(l) snap_value(if (is.language(l) || is.function(l)) deparse(l) else l), character(1))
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
