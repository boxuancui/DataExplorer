# Usage: Rscript make-repo.R <package-source-dir> <out-dir>
# Builds a release-candidate tarball (DESCRIPTION Version set to 1.0.0) from a
# temporary copy of the source, and writes a CRAN-like source repo to
# <out-dir>/repo/src/contrib.
args <- commandArgs(TRUE)
src <- normalizePath(args[1], mustWork = TRUE)
out <- normalizePath(args[2], mustWork = FALSE)
contrib <- file.path(out, "repo", "src", "contrib")
dir.create(contrib, recursive = TRUE, showWarnings = FALSE)

tmp <- tempfile("de-src-")
dir.create(tmp)
on.exit(unlink(tmp, recursive = TRUE), add = TRUE)
invisible(file.copy(src, tmp, recursive = TRUE))
pkg <- file.path(tmp, basename(src))
unlink(file.path(pkg, c(".git", "dev", "docs", "dev/agent-eval/out")), recursive = TRUE)

desc <- file.path(pkg, "DESCRIPTION")
lines <- readLines(desc)
lines <- sub("^Version:.*$", "Version: 1.0.0", lines)
writeLines(lines, desc)

old <- setwd(tmp)
on.exit(setwd(old), add = TRUE)
res <- system2(file.path(R.home("bin"), "R"),
	c("CMD", "build", "--no-build-vignettes", "--no-manual", shQuote(pkg)),
	stdout = TRUE, stderr = TRUE)
tarball <- list.files(tmp, "^DataExplorer_.*\\.tar\\.gz$", full.names = TRUE)
if (length(tarball) != 1L) stop("R CMD build failed:\n", paste(res, collapse = "\n"))
invisible(file.copy(tarball, contrib, overwrite = TRUE))
tools::write_PACKAGES(contrib, type = "source")
cat("Built", basename(tarball), "into", contrib, "\n")

# On macOS/Windows R prefers binaries, and picks CRAN's older DataExplorer binary
# over a newer local source. So also serve a binary of the release candidate from
# the local repo; the highest version then wins.
if (.Platform$pkgType != "source") {
	bcontrib <- sub("^file://", "", contrib.url(paste0("file://", file.path(out, "repo")), .Platform$pkgType))
	dir.create(bcontrib, recursive = TRUE, showWarnings = FALSE)
	bdir <- tempfile("de-bin-")
	dir.create(bdir)
	on.exit(unlink(bdir, recursive = TRUE), add = TRUE)
	setwd(bdir)
	blib <- file.path(bdir, "lib")
	dir.create(blib)
	res <- system2(file.path(R.home("bin"), "R"),
		c("CMD", "INSTALL", "--build", "--no-test-load", paste0("--library=", shQuote(blib)),
			shQuote(file.path(contrib, basename(tarball)))),
		stdout = TRUE, stderr = TRUE)
	bin <- list.files(bdir, "^DataExplorer_.*\\.(tgz|zip)$", full.names = TRUE)
	if (length(bin) != 1L) stop("Binary build failed:\n", paste(res, collapse = "\n"))
	invisible(file.copy(bin, bcontrib, overwrite = TRUE))
	tools::write_PACKAGES(bcontrib, type = .Platform$pkgType)
}
