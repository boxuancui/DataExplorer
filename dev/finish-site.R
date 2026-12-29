# Finishes the built pkgdown site for search engines, which pkgdown 2.2.1 has no setting for:
#
# - adds a canonical link, the page's preferred address, to every page. A folder's index.html
#   gets the folder's address, so that ".../" and ".../index.html" count as one page.
# - takes the error and licence pages out of sitemap.xml, and lists the same preferred addresses.
#
# Redirect pages keep the canonical link that pkgdown gives them, and the error page gets none.
# Only the release site is changed: pkgdown keeps the development site (<site>/dev) out of search.
# Running it twice changes nothing more.
#
#   Rscript dev/finish-site.R [site folder]     # default: docs
args <- commandArgs(trailingOnly = TRUE)
site <- if (length(args)) args[[1L]] else "docs"
if (!file.exists(file.path(site, "sitemap.xml"))) {
	if (file.exists(file.path(site, "dev", "sitemap.xml"))) {
		message("Only a development site in '", site, "': nothing to do.")
		quit(status = 0)
	}
	stop("No sitemap.xml in '", site, "': build the site first (pkgdown::build_site()).", call. = FALSE)
}

base <- sub("/*$", "/", sub("^url:[[:space:]]*", "", grep("^url:", readLines("_pkgdown.yml"), value = TRUE)[1L]))
if (!grepl("^https://", base)) stop("No https url in _pkgdown.yml.", call. = FALSE)

read_text <- function(path) readLines(path, warn = FALSE, encoding = "UTF-8")
prefer <- function(url) sub("(^|/)index\\.html$", "\\1", url)

# Canonical links
pages <- list.files(site, pattern = "\\.html$", recursive = TRUE)
pages <- setdiff(pages[!grepl("^(dev|deps)/", pages)], "404.html")
added <- 0L
for (page in pages) {
	path <- file.path(site, page)
	html <- read_text(path)
	if (any(grepl("rel=\"canonical\"", html, fixed = TRUE))) next
	end <- grep("</head>", html, fixed = TRUE)[1L]
	if (is.na(end)) next
	link <- paste0("<link rel=\"canonical\" href=\"", base, prefer(page), "\">")
	html[end] <- sub("</head>", paste0(link, "</head>"), html[end], fixed = TRUE)
	writeLines(html, path, useBytes = TRUE)
	added <- added + 1L
}

# Sitemap: one <url><loc>...</loc></url> per line
path <- file.path(site, "sitemap.xml")
map <- read_text(path)
drop <- grepl("/(404|LICENSE|LICENSE-text)\\.html</loc>", map)
map <- sub("/index\\.html</loc>", "/</loc>", map[!drop])
writeLines(map, path, useBytes = TRUE)
message("Added ", added, " canonical links and took ", sum(drop), " pages out of the sitemap.")
