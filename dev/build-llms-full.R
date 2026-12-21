# Concatenates the .md copy of every page of the built pkgdown site into one file,
# <site>/llms-full.txt, for AI assistants that want the whole documentation in one
# read: the home page (the README) first, then the articles, then the reference,
# then the news. pkgdown itself writes the short llms.txt index.
#
# In development mode (a version ending in .9000) pkgdown builds into <site>/dev,
# so the file is written there too, for each of <site> and <site>/dev that holds a
# built site.
#
#   Rscript dev/build-llms-full.R [site folder]     # default: docs
args <- commandArgs(trailingOnly = TRUE)
site <- if (length(args)) args[[1L]] else "docs"
roots <- c(site, file.path(site, "dev"))
roots <- roots[file.exists(file.path(roots, "index.md"))]
if (!length(roots)) {
	stop("No index.md in '", site, "' or '", file.path(site, "dev"), "': build the site first (pkgdown::build_site()).", call. = FALSE)
}

build <- function(root) {
	pages <- function(dir) {
		f <- list.files(file.path(root, dir), pattern = "\\.md$", full.names = TRUE)
		sort(f[basename(f) != "index.md"])
	}
	files <- c(
		file.path(root, "index.md"),
		pages("articles"),
		pages("reference"),
		file.path(root, "news", "index.md")
	)
	files <- files[file.exists(files)]
	out <- character()
	for (f in files) {
		rel <- substring(f, nchar(root) + 2L)
		url <- sub("\\.md$", ".html", rel)
		url <- sub("(^|/)index\\.html$", "\\1", url)
		if (!nzchar(url)) url <- "(home page)"
		out <- c(out, paste0("<!-- Source: ", url, " -->"), "",
			readLines(f, warn = FALSE, encoding = "UTF-8"), "", "---", "")
	}
	target <- file.path(root, "llms-full.txt")
	writeLines(out, target, useBytes = TRUE)
	message("Wrote ", target, " from ", length(files), " pages (", format(file.size(target), big.mark = ","), " bytes)")
}
for (root in roots) build(root)
