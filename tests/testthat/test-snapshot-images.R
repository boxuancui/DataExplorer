## Safety net: rendered images of the main charts, recorded on the code as it stands (SVG via vdiffr).
## Snapshots are skipped on CRAN by testthat.
skip_if_not_installed("vdiffr")

## Build a plot under a null graphics device with a fixed seed, so nothing is written to Rplots.pdf
quiet_plot <- function(expr) {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  suppressMessages(suppressWarnings(withr::with_seed(1, expr)))
}
diamonds2000 <- ggplot2::diamonds[1:2000, ]

test_that("plot_intro image is unchanged", {
  skip_unless_snapshot_platform()
  p <- quiet_plot(plot_intro(airquality))
  vdiffr::expect_doppelganger("plot_intro airquality", p)
})
test_that("plot_missing image is unchanged", {
  skip_unless_snapshot_platform()
  p <- quiet_plot(plot_missing(airquality))
  vdiffr::expect_doppelganger("plot_missing airquality", p)
})
test_that("plot_bar image is unchanged", {
  skip_unless_snapshot_platform()
  p <- quiet_plot(plot_bar(diamonds2000, by = "cut"))$page_1
  vdiffr::expect_doppelganger("plot_bar diamonds by cut", p)
})
test_that("plot_histogram image is unchanged", {
  skip_unless_snapshot_platform()
  p <- quiet_plot(plot_histogram(iris))$page_1
  vdiffr::expect_doppelganger("plot_histogram iris", p)
})
test_that("plot_density image is unchanged", {
  skip_unless_snapshot_platform()
  p <- quiet_plot(plot_density(iris))$page_1
  vdiffr::expect_doppelganger("plot_density iris", p)
})
test_that("plot_qq image is unchanged", {
  skip_unless_snapshot_platform()
  p <- quiet_plot(plot_qq(iris, by = "Species"))$page_1
  vdiffr::expect_doppelganger("plot_qq iris by Species", p)
})
test_that("plot_correlation image is unchanged", {
  skip_unless_snapshot_platform()
  p <- quiet_plot(plot_correlation(iris))
  vdiffr::expect_doppelganger("plot_correlation iris", p)
})
test_that("plot_prcomp images are unchanged", {
  skip_unless_snapshot_platform()
  pc <- quiet_plot(plot_prcomp(iris))
  vdiffr::expect_doppelganger("plot_prcomp iris page 0", pc$page_0)
  vdiffr::expect_doppelganger("plot_prcomp iris page 1", pc$page_1)
})
test_that("plot_boxplot image is unchanged", {
  skip_unless_snapshot_platform()
  p <- quiet_plot(plot_boxplot(iris, by = "Species"))$page_1
  vdiffr::expect_doppelganger("plot_boxplot iris by Species", p)
})
test_that("plot_scatterplot image is unchanged", {
  skip_unless_snapshot_platform()
  p <- quiet_plot(plot_scatterplot(mtcars, by = "mpg"))$page_1
  vdiffr::expect_doppelganger("plot_scatterplot mtcars by mpg", p)
})
test_that("plot_histogram of dates image is unchanged", {
  skip_unless_snapshot_platform()
  p <- quiet_plot(plot_histogram(snap_d))$page_2
  vdiffr::expect_doppelganger("plot_histogram dates", p)
})
