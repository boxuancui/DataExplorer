#' Text as valid UTF-8
#'
#' A file saved in Latin-1 or Windows-1252 and read without naming its encoding gives strings that are not valid UTF-8,
#' which stop pandoc and many functions of R (#307). Each such string is read as Windows-1252, whose printable
#' characters include those of Latin-1. Strings marked as latin1 are fine, and are only translated. Valid strings stay
#' as they are.
#' @param x a character vector or a factor.
#' @return \code{x} with every string valid UTF-8; two levels of a factor that become equal are one.
#' @noRd
.valid_text <- function(x) {
	if (is.factor(x)) {
		if (!all(validUTF8(levels(x)))) levels(x) <- .valid_text(levels(x))
		return(x)
	}
	bad <- which(!validUTF8(x))
	if (!length(bad)) return(x)
	given <- unique(x[bad])
	marked <- Encoding(given) == "latin1"
	valid <- given
	valid[marked] <- enc2utf8(given[marked])
	valid[!marked] <- .from_windows_1252(given[!marked])
	x[bad] <- valid[match(x[bad], given)]
	x
}

#' Read bytes as Windows-1252
#' @param x a character vector of strings that are not valid UTF-8.
#' @return the strings in UTF-8. In one with a byte that Windows-1252 does not have, the bytes that are not valid UTF-8
#' are written as, for example, "<81>", so that different strings stay different.
#' @noRd
.from_windows_1252 <- function(x) {
	out <- iconv(x, "CP1252", "UTF-8")
	## Some versions of iconv take these five bytes for control characters
	bad <- is.na(out) | grepl("[\\x81\\x8d\\x8f\\x90\\x9d]", x, perl = TRUE, useBytes = TRUE)
	out[bad] <- iconv(x[bad], "UTF-8", "UTF-8", sub = "byte")
	bad <- is.na(out) | !validUTF8(out)
	out[bad] <- iconv(x[bad], "ASCII", "UTF-8", sub = "byte")
	out
}

#' Count the rows whose text is not valid UTF-8
#' @param x a character vector or a factor.
#' @return the number of rows; strings marked as latin1 are valid.
#' @noRd
.invalid_rows <- function(x) {
	text <- if (is.factor(x)) levels(x) else x
	bad <- which(!validUTF8(text))
	bad <- bad[Encoding(text[bad]) != "latin1"]
	if (is.factor(x)) sum(tabulate(x, length(text))[bad]) else length(bad)
}

#' Column names as valid UTF-8
#' @param x unique column names.
#' @return \code{x} with the names that are not valid UTF-8 read as \code{.valid_text} reads them, and still unique: the
#' other names stay as they are.
#' @noRd
.valid_names <- function(x) {
	for (i in which(!validUTF8(x))) x[i] <- .unused_names(x[-i], .valid_text(x[i]))[[1L]]
	x
}

#' Give the data's columns valid names
#' @param dt input data.table, which is not changed.
#' @return \code{dt} when its names are valid; otherwise a new data.table sharing the columns.
#' @noRd
#' @import data.table
.with_valid_names <- function(dt) {
	if (all(validUTF8(names(dt)))) return(dt)
	cols <- lapply(dt, identity)
	names(cols) <- .valid_names(names(dt))
	setDT(cols)
	cols
}
