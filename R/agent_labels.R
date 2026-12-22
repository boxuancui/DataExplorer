#' Column labels
#'
#' The \code{label} attribute that haven, ggplot2, Hmisc and others keep a column's description in. A label counts when it is
#' one non-empty string (see \code{.clean_text}) that says something else than the column's name. Value labels, the
#' \code{labels} attribute, are values of the data and are never read.
#' @param data input data, as the user gave it: conversions and samples drop attributes. It is not changed.
#' @return a character vector of the cleaned labels, named by column, in column order; empty when there is none.
#' @noRd
.col_labels <- function(data) {
	columns <- if (is.data.frame(data)) {
		data
	} else if (is.null(dim(data))) {
		## A vector is the column .as_dt names "data"
		list(data = data)
	}
	labels <- vapply(seq_along(columns), function(i) {
		## exact: "label" would also match an attribute named "labels"
		label <- attr(.subset2(columns, i), "label", exact = TRUE)
		if (!is.character(label) || length(label) != 1L) return(NA_character_)
		label <- as.vector(unclass(label))
		if (is.na(label)) return(NA_character_)
		label <- .clean_text(label)
		if (nzchar(label) && label != .clean_text(names(columns)[i])) label else NA_character_
	}, "")
	names(labels) <- names(columns)
	out <- labels[!is.na(labels)]
	if (length(out)) out else character()
}

#' Code points of white space that ends a line or is not the plain space
#' @noRd
.space_points <- c(9:13, 0x85, 0xA0, 0x1680, 0x2000:0x200A, 0x2028, 0x2029, 0x202F, 0x205F, 0x3000)

#' Code points that cannot be seen
#'
#' Control characters, zero-width and direction-changing ones, fillers and variation selectors. Everything from
#' 0xE0000 on, such as the tag characters that spell hidden text, counts too (see \code{.clean_text}).
#' @noRd
.hidden_points <- c(
	0:31, 127:159, 0xAD, 0x34F, 0x61C, 0x115F, 0x1160, 0x17B4, 0x17B5, 0x180B:0x180F, 0x200B:0x200F, 0x202A:0x202E,
	0x2060:0x206F, 0x2800, 0x3164, 0xFE00:0xFE0F, 0xFEFF, 0xFFA0, 0xFFF0:0xFFFB, 0xFFFE, 0xFFFF, 0x1BCA0:0x1BCA3,
	0x1D173:0x1D17A
)

#' Clean a text from an unknown source
#'
#' An agent reads it as part of the report, so it must not look like another line of it or hold what a person cannot see.
#' @param x a string, in any encoding.
#' @return \code{x} in UTF-8, on one line: without invisible characters or outer spaces, and with one space for each run
#' of white space. Bytes that are not valid text are written as, for example, "<e9>".
#' @noRd
.clean_text <- function(x) {
	if (Encoding(x) == "bytes") Encoding(x) <- "unknown"
	x <- enc2utf8(x)
	if (!validUTF8(x)) x <- iconv(x, "UTF-8", "UTF-8", sub = "byte")
	## By code point: a regular expression with these ranges depends on the locale and on how PCRE was built
	points <- utf8ToInt(x)
	points[points %in% .space_points] <- 32L
	points <- points[!(points %in% .hidden_points) & points < 0xE0000]
	trimws(gsub(" +", " ", intToUtf8(points)))
}

#' Where a text names a column
#' @param name a column name.
#' @param text a string.
#' @return the position of \code{name} in \code{text} as a whole word (not "q1" in "q10", "x.q1" or "q1_b"), or
#' \code{NA}.
#' @noRd
.named_at <- function(name, text) {
	at <- gregexpr(name, text, fixed = TRUE)[[1L]]
	if (at[1L] < 0L) return(NA_integer_)
	end <- at + nchar(name)
	## A dot ends a sentence unless a name goes on after it
	inside <- grepl("[[:alnum:]_.]", substring(text, at - 1L, at - 1L)) |
		grepl("^([[:alnum:]_]|[.][[:alnum:]_])", substring(text, end, end + 1L))
	at[!inside][1L]
}

#' Labelled columns that findings name
#' @param labels the report's labels (see \code{.col_labels}).
#' @param findings the findings, a data.table of \code{.finding}'s columns.
#' @param lines a list with the printed lines of each.
#' @param max most columns to give.
#' @return the names of the first \code{max} columns with a label that a finding is about and its lines name, in the order
#' they first appear.
#' @noRd
.labelled_columns <- function(labels, findings, lines, max) {
	out <- character()
	for (i in seq_along(lines)) {
		if (length(out) >= max) break
		## Only the finding's own columns, and those cluster_tendency names as left out: a column named "share" or "a" is a
		## word of many findings
		columns <- c(findings$columns[[i]], findings$evidence[[i]]$left_out)
		columns <- setdiff(intersect(columns, names(labels)), c(out, ""))
		if (!length(columns)) next
		text <- paste(lines[[i]], collapse = "\n")
		at <- vapply(columns, .named_at, 0L, text)
		if (findings$rule[i] == "pca_drivers") {
			## A dummy names its column and a level, as Species_setosa
			dummy <- is.na(at)
			at[dummy] <- vapply(columns[dummy], function(name) as.integer(regexpr(name, text, fixed = TRUE)), 0L)
		}
		out <- c(out, columns[order(at, na.last = NA)])
	}
	utils::head(out, max)
}

#' Lines of the Labels block
#' @param labels the labels to print, named by column.
#' @return for each, "- <name>: <label>", the label cut to \code{.agent_thresholds$label_chars} characters. A name with a
#' colon is quoted, to tell where it ends.
#' @noRd
.label_lines <- function(labels) {
	if (!length(labels)) return(character())
	name <- vapply(names(labels), .clean_text, "")
	colon <- grepl(":", name, fixed = TRUE)
	name[colon] <- encodeString(name[colon], quote = "\"")
	most <- .agent_thresholds$label_chars
	long <- nchar(labels) > most
	labels[long] <- paste0(substr(labels[long], 1L, most), "...")
	unname(paste0("- ", name, ": ", labels))
}
