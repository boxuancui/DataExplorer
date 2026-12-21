# Draws man/figures/card.png, the 1200 x 630 social card used as og:image in
# _pkgdown.yml: the logo, the package name and the home page description.
# Needs the png and ragg packages. Run from the repository root:
#   Rscript dev/make-card.R
library(grid)

navy <- "#1D3B5E"
gray <- "#3E4C5A"
logo <- png::readPNG("man/figures/logo.png")
name <- "DataExplorer"
lines <- c(
	"Profile a dataset in one line of R: a full report,",
	"or individual charts of distributions, missing values,",
	"correlations and principal components."
)

ragg::agg_png("man/figures/card.png", width = 1200, height = 630, res = 72, background = "white")
grid.newpage()
# The logo is 240 x 278 pixels: draw it at 1.1 times that size, centred on the left third.
logo_h <- unit(278 * 1.1, "points")
logo_w <- unit(240 * 1.1, "points")
grid.raster(logo, x = unit(60, "points") + logo_w / 2, y = unit(0.5, "npc"), width = logo_w, height = logo_h)
x0 <- unit(390, "points")
grid.text(name, x = x0, y = unit(430, "points"), just = "left",
	gp = gpar(fontsize = 76, fontface = "bold", col = navy, fontfamily = "Helvetica"))
for (i in seq_along(lines)) {
	grid.text(lines[i], x = x0, y = unit(330 - (i - 1) * 46, "points"), just = "left",
		gp = gpar(fontsize = 30, col = gray, fontfamily = "Helvetica"))
}
grid.text("boxuancui.github.io/DataExplorer", x = x0, y = unit(80, "points"), just = "left",
	gp = gpar(fontsize = 24, col = navy, fontfamily = "Helvetica"))
invisible(dev.off())
