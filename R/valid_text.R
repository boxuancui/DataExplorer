#' Can every function read these strings?
#' @param x a character vector.
#' @return \code{FALSE} for a string that is not valid UTF-8 or that \code{.lacks_mark}.
#' @noRd
.is_valid_text <- function(x) validUTF8(x) & !.lacks_mark(x)

#' Which strings can R not translate for want of a mark?
#' @param x a character vector.
#' @return \code{TRUE} for a string marked as "bytes" and, in a session that is not UTF-8 (such as one with the locale "C"),
#' for one with characters outside ASCII and no mark, as \code{fread} and \code{read.csv} give it there (#357).
#' @noRd
.lacks_mark <- function(x) {
	marks <- Encoding(x)
	if (l10n_info()[["UTF-8"]]) return(marks == "bytes")
	marks == "bytes" | (marks == "unknown" & grepl("[^\\x01-\\x7f]", x, perl = TRUE, useBytes = TRUE))
}

#' Text as valid UTF-8
#'
#' A file saved in Latin-1 or Windows-1252 and read without naming its encoding gives strings that are not valid UTF-8,
#' which stop pandoc and many functions of R (#307). Each such string is read as Windows-1252, whose printable
#' characters include those of Latin-1. Strings marked as latin1 are fine, and are only translated. Those that
#' \code{.lacks_mark} finds are read like the others. Valid strings stay as they are.
#' @param x a character vector or a factor.
#' @return \code{x} with every string valid UTF-8; two levels of a factor that become equal are one.
#' @noRd
.valid_text <- function(x) {
	if (is.factor(x)) {
		if (!all(.is_valid_text(levels(x)))) levels(x) <- .valid_text(levels(x))
		return(x)
	}
	unmarked <- which(.lacks_mark(x))
	if (length(unmarked)) {
		text <- x[unmarked]
		Encoding(text) <- "unknown"
		## Bytes that are valid UTF-8 only lacked the mark
		valid <- validUTF8(text)
		Encoding(text[valid]) <- "UTF-8"
		x[unmarked] <- text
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

#' Can columns be selected and shown by these names?
#' @param x column names.
#' @return \code{FALSE} for a name that is not valid UTF-8 (see \code{.is_valid_text}) or is \code{""}, which selects nothing.
#' @noRd
.is_valid_name <- function(x) .is_valid_text(x) & nzchar(x)

#' Column names as valid UTF-8
#' @param x unique column names.
#' @return \code{x} with the names that are not valid UTF-8 read as \code{.valid_text} reads them, and \code{""} as "V" and its
#' position, as data.table names it in a data frame (#353). They are still unique: the other names stay as they are.
#' @noRd
.valid_names <- function(x) {
	for (i in which(!.is_valid_name(x))) {
		x[i] <- .unused_names(x[-i], if (nzchar(x[i])) .valid_text(x[i]) else paste0("V", i))[[1L]]
	}
	x
}

#' Find columns by the \code{make.names} form of their names
#'
#' Scripts written for 0.10.0 or earlier had to give that form, and \code{split_columns} returns it (#353).
#' @param x names that are no column.
#' @param names valid column names.
#' @return for each of \code{x}, the position of the only column whose name has that form, or \code{NA}.
#' @noRd
.match_syntactic <- function(x, names) {
	forms <- make.names(names)
	i <- match(x, forms)
	i[x %in% forms[duplicated(forms)]] <- NA
	i
}

#' Find columns by the readable form of their names
#' @param dt input data.table.
#' @param columns names of columns, or anything else.
#' @return \code{columns}, where a name that is no column but the valid form of one (see \code{.valid_names}), or the
#' \code{make.names} form of exactly one, is the name that column has in \code{dt}.
#' @noRd
.given_names <- function(dt, columns) {
	given <- names(dt)
	if (!is.character(columns) || all(columns %in% given)) return(columns)
	valid <- .valid_names(given)
	i <- match(columns, valid)
	i[is.na(i)] <- .match_syntactic(columns[is.na(i)], valid)
	readable <- !(columns %in% given) & !is.na(i)
	columns[readable] <- given[i[readable]]
	columns
}

#' Give the data's columns valid names
#' @param dt input data.table, which is not changed.
#' @return \code{dt} when its names are valid; otherwise a new data.table sharing the columns.
#' @noRd
.with_valid_names <- function(dt) {
	if (all(.is_valid_name(names(dt)))) return(dt)
	cols <- lapply(dt, identity)
	names(cols) <- .valid_names(names(dt))
	setDT(cols)
	cols
}
