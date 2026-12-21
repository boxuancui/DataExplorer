# Draws man/figures/card.png, the 1200 x 630 social card used as og:image in
# _pkgdown.yml: the logo, the package name, "Agentic EDA" and two short pairs of lines.
# Needs the png and ragg packages. Run from the repository root:
#   Rscript dev/make-card.R
library(grid)

navy <- "#1D3B5E"
gray <- "#3E4C5A"
logo <- png::readPNG("man/figures/logo.png")
name <- "DataExplorer"
tagline <- "Agentic EDA"
lines <- list(
	c("Give your data to an AI assistant.", "Get insights, not code."),
	c("No R knowledge needed.", "Or one line of R, if you like.")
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
grid.text(tagline, x = x0, y = unit(362, "points"), just = "left",
	gp = gpar(fontsize = 44, fontface = "bold", col = navy, fontfamily = "Helvetica"))
# Two short pairs of lines, with a gap between the pairs.
y <- 292
for (pair in lines) {
	for (line in pair) {
		grid.text(line, x = x0, y = unit(y, "points"), just = "left",
			gp = gpar(fontsize = 28, col = gray, fontfamily = "Helvetica"))
		y <- y - 38
	}
	y <- y - 16
}
grid.text("boxuancui.github.io/DataExplorer", x = x0, y = unit(80, "points"), just = "left",
	gp = gpar(fontsize = 24, col = navy, fontfamily = "Helvetica"))
invisible(dev.off())
