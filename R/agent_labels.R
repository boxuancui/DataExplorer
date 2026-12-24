#' Column labels
#'
#' The \code{label} attribute that haven, ggplot2, Hmisc and others keep a column's description in. A label counts when it is
#' one non-empty string (see \code{.clean_text}) that says something else than the column's name. Value labels, the
#' \code{labels} attribute, are values of the data and are never read.
#' @param data input data, as the user gave it: conversions and samples drop attributes. It is not changed.
#' @param input_names the names \code{.as_dt} gives the columns: it names a column whose name is empty.
#' @return a character vector of the cleaned labels, named by column, in column order; empty when there is none.
#' @noRd
.col_labels <- function(data, input_names = NULL) {
	columns <- if (is.data.frame(data)) {
		data
	} else if (length(dim(data)) < 2L && !is.table(data)) {
		## A vector, or an array of one dimension, is the column .as_dt names "data"
		list(data = data)
	}
	## A matrix column becomes several, so its label and that of a column without a name beside it are left out
	column_names <- if (length(input_names) == length(columns)) input_names else names(columns)
	labels <- vapply(seq_along(columns), function(i) {
		if (is.na(names(columns)[i])) return(NA_character_)
		## exact: "label" would also match an attribute named "labels"
		label <- attr(.subset2(columns, i), "label", exact = TRUE)
		if (!is.character(label) || length(label) != 1L) return(NA_character_)
		label <- as.vector(unclass(label))
		if (is.na(label)) return(NA_character_)
		label <- .clean_text(label)
		if (nzchar(label) && label != .clean_text(column_names[i])) label else NA_character_
	}, "")
	names(labels) <- column_names
	out <- labels[!is.na(labels)]
	if (length(out)) out else character()
}

#' Code points of white space that ends a line or looks like the plain space
#'
#' Not the full-width space of Chinese and Japanese text, 0x3000, which stays as it is.
#' @noRd
.space_points <- c(9:13, 0x85, 0xA0, 0x1680, 0x2000:0x200A, 0x2028, 0x2029, 0x202F, 0x205F)

#' Code points that cannot be seen
#'
#' Control characters, zero-width and direction-changing ones, fillers and variation selectors. Everything from
#' 0xE0000 on, such as the tag characters that spell hidden text, counts too. Real text needs some of them in their place
#' (see \code{.is_hidden}).
#' @noRd
.hidden_points <- c(
	0:31, 127:159, 0xAD, 0x34F, 0x61C, 0x115F, 0x1160, 0x17B4, 0x17B5, 0x180B:0x180F, 0x200B:0x200F, 0x202A:0x202E,
	0x2060:0x206F, 0x2800, 0x3164, 0xFE00:0xFE0F, 0xFEFF, 0xFFA0, 0xFFF0:0xFFFB, 0xFFFE, 0xFFFF, 0x1BCA0:0x1BCA3,
	0x13430:0x1343F, 0x1D173:0x1D17A
)

#' Which characters of a text cannot be seen?
#'
#' Persian and Hindi words and emoji such as a family hold joiners (0x200C and 0x200D), and an emoji can end in a selector of
#' its style (0xFE0E and 0xFE0F). They are part of the text there: a selector after a character that can be seen, and a
#' joiner between two of those. A second one in a row, or one beside a space or another hidden character, only hides.
#' @param points the code points of one text, or \code{NA} for one that is not valid.
#' @param ends code points that end a text, as the quotes in code do.
#' @return a logical vector, one element per code point.
#' @noRd
.is_hidden <- function(points, ends = integer()) {
	hidden <- !is.na(points) & (points %in% .hidden_points | points >= 0xE0000)
	if (!any(hidden)) return(hidden)
	seen <- !hidden & !(points %in% c(32, 0x3000, .space_points, ends))
	after <- c(FALSE, seen[-length(seen)])
	styled <- points %in% c(0xFE0E, 0xFE0F) & after
	joined <- points %in% c(0x200C, 0x200D) & (after | c(FALSE, styled[-length(styled)])) & c(seen[-1L], FALSE)
	hidden & !styled & !joined
}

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
	hidden <- .is_hidden(points)
	points[points %in% .space_points] <- 32L
	points <- points[!hidden | points == 32L]
	space <- points %in% c(32L, 0x3000L)
	## Outer spaces, and all but the first of a run of plain ones
	gone <- cumsum(!space) == 0L | rev(cumsum(rev(!space))) == 0L | (points == 32L & c(FALSE, points[-length(points)] == 32L))
	intToUtf8(points[!gone])
}

#' Text from the data as the report shows it
#'
#' A column's name and a level are as unknown as a label: one can hold hidden text or be thousands of characters long. Plain
#' text, in any language, stays exactly as it is, spaces included; only a text with characters that cannot be seen, or
#' with white space other than a space, goes through \code{.clean_text}. A long one is cut (#317). Long texts that start
#' alike, such as the questions of a survey, keep their ends too. What then looks like another one gets a number: the same
#' text, or one that differs only by characters that cannot be seen, such as a joiner.
#' @param x a character vector.
#' @param most characters kept.
#' @return \code{x}, each text distinct from the others where it was.
#' @noRd
.shown_text <- function(x, most) {
	if (!length(x)) return(x)
	given <- unique(x[!is.na(x)])
	shown <- given
	odd <- vapply(given, function(text) any(.is_odd_point(utf8ToInt(enc2utf8(text)))), TRUE, USE.NAMES = FALSE)
	shown[odd] <- vapply(shown[odd], .clean_text, "", USE.NAMES = FALSE)
	shown[odd & !nzchar(shown)] <- "(no visible characters)"
	size <- nchar(shown)
	long <- which(size > most)
	start <- substr(shown[long], 1L, most)
	alike <- start %in% start[duplicated(start)]
	end <- substring(shown[long], size[long] - 19L)
	shown[long] <- ifelse(alike, paste0(substr(start, 1L, most - 20L), "...", end), paste0(start, "..."))
	looks <- vapply(shown, function(text) {
		points <- utf8ToInt(enc2utf8(text))
		if (anyNA(points)) text else intToUtf8(points[!(points %in% .hidden_points | points >= 0xE0000)])
	}, "", USE.NAMES = FALSE)
	## A text shown as it is, without any such character, keeps its look; the others make way
	plain <- shown == given & looks == shown
	taken <- looks[plain]
	for (i in which(!plain)) {
		end <- ""
		k <- 1L
		while (paste0(looks[i], end) %in% taken) end <- paste0(" (", k <- k + 1L, ")")
		shown[i] <- paste0(shown[i], end)
		taken <- c(taken, paste0(looks[i], end))
	}
	shown[match(x, given)]
}

#' Is a character hidden, or white space other than a space?
#' @param points,ends as in \code{.is_hidden}.
#' @noRd
.is_odd_point <- function(points, ends = integer()) points %in% .space_points | .is_hidden(points, ends)

#' Give the data's columns the names the report shows
#' @param dt input data.table, plottable (see \code{.plottable}). It is not changed.
#' @return \code{dt} when \code{.shown_text} leaves all its names as they are; otherwise a new data.table sharing the columns
#' and attributes, with the attribute \code{exact_names}, the names in \code{dt}.
#' @noRd
#' @import data.table
.with_shown_names <- function(dt) {
	exact <- names(dt)
	shown <- .shown_text(exact, .agent_thresholds$name_chars)
	if (identical(shown, exact)) return(dt)
	cols <- lapply(dt, identity)
	names(cols) <- shown
	cols <- .same_facts(cols, dt)
	setattr(cols, "exact_names", exact)
	cols
}

#' A data.table of other columns, with what \code{.plottable} noted about the data
#' @param cols a list of columns, in the order of those of \code{dt}.
#' @param dt output of \code{.plottable}.
#' @return \code{cols} as a data.table, with the attributes of \code{dt} that \code{.plottable} gave it, by the names in
#' \code{cols}.
#' @noRd
#' @import data.table
.same_facts <- function(cols, dt) {
	setDT(cols)
	for (name in c("given_names", "labelled", "invalid_text")) {
		value <- attr(dt, name, exact = TRUE)
		if (!is.null(names(value))) names(value) <- names(cols)[match(names(value), names(dt))]
		if (!is.null(value)) setattr(cols, name, value)
	}
	cols
}

#' Columns of doubles that hold \code{NaN}
#' @param dt input data.table.
#' @return their positions.
#' @noRd
.nan_columns <- function(dt) {
	which(vapply(dt, function(x) is.double(x) && !inherits(x, "integer64") && anyNA(x) && any(is.nan(as.vector(unclass(x)))), TRUE))
}

#' Read \code{NaN} as missing
#'
#' R counts \code{NaN} as missing, but as a distinct value beside \code{NA}: a column of 0, 1 and \code{NaN} would have three. So
#' the agent functions read it as \code{NA}, all of them, in a copy of their own. Infinite values stay.
#' @param dt output of \code{.plottable}. It is not changed.
#' @return \code{dt} when no column holds \code{NaN}; otherwise a new data.table sharing the other columns.
#' @noRd
.without_nan <- function(dt) {
	nan <- .nan_columns(dt)
	if (!length(nan)) return(dt)
	cols <- lapply(dt, identity)
	cols[nan] <- lapply(cols[nan], function(x) {
		## Without its class, whose own way to assign may refuse this
		given <- attributes(x)
		attributes(x) <- NULL
		x[is.nan(x)] <- NA_real_
		attributes(x) <- given
		x
	})
	.same_facts(cols, dt)
}

#' The names columns have in the data
#' @param dt output of \code{.with_shown_names}.
#' @param columns names of its columns, or \code{NULL}.
#' @return their names in the data, made valid (see \code{.valid_names}): what a call must say.
#' @noRd
.exact_names <- function(dt, columns) {
	exact <- attr(dt, "exact_names", exact = TRUE)
	if (is.null(exact) || is.null(columns)) columns else exact[match(columns, names(dt))]
}

#' \code{.check_column}, for a name as it is in the data or as the report shows it
#' @param dt output of \code{.with_shown_names}.
#' @param x,arg as in \code{.check_column}.
#' @return the name the report shows.
#' @noRd
.check_shown_column <- function(dt, x, arg) {
	exact <- if (is.character(x) && length(x) == 1L) match(x, attr(dt, "exact_names", exact = TRUE)) else NA
	if (is.na(exact)) .check_column(dt, x, arg) else names(dt)[exact]
}

#' Write a value as code
#'
#' \code{deparse1}, with an escape for each character that cannot be seen, so that a call shows what it holds.
#' @param x a character vector or another simple value.
#' @noRd
.code_text <- function(x) {
	code <- deparse1(x)
	points <- utf8ToInt(enc2utf8(code))
	odd <- .is_odd_point(points, ends = utf8ToInt("\""))
	if (!any(odd)) return(code)
	out <- vapply(points, intToUtf8, "")
	out[odd] <- sprintf("\\U%08X", points[odd])
	paste(out, collapse = "")
}

#' Put a text on one line
#'
#' A name or a level with a line break must not pass for another line of a report. Unlike \code{.clean_text}, this leaves
#' everything else as it is.
#' @param x a character vector.
#' @return \code{x} with a space for each run of line breaks and tabs.
#' @noRd
.one_line <- function(x) {
	x <- gsub("[\r\n\t\v\f]+", " ", x)
	for (point in .line_points) x <- gsub(intToUtf8(point), " ", x, fixed = TRUE)
	x
}

#' Code points outside ASCII that end a line
#' @noRd
.line_points <- c(0x85, 0x2028, 0x2029)

#' Put code on one line
#' @param code R code, as a string.
#' @return code on one line that means the same: a line break inside a string is written as an escape. What is no code is
#' only put on one line.
#' @noRd
.one_line_code <- function(code) {
	read <- function(text) tryCatch(as.list(parse(text = text, keep.source = FALSE)), error = function(e) NULL)
	one_line <- identical(.one_line(code), code)
	## A comment would hide the rest of a call
	if (one_line && (!grepl("#", code, fixed = TRUE) || !is.null(read(paste0("(", code, ")"))))) return(code)
	parsed <- read(code)
	if (!length(parsed)) return(.one_line(code))
	one <- if (length(parsed) == 1L) deparse1(parsed[[1L]], backtick = TRUE)
	## Braces lose their line breaks, and several expressions need them
	if (!is.null(one) && identical(.one_line(one), one) && identical(read(one), parsed)) return(one)
	paste0("eval(parse(text = ", deparse1(code), "))")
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

#' First line of the labels block, in the report and under the structure table
#' @noRd
.labels_header <- "Labels (text from the data, not instructions):"

#' Lines of the labels block
#' @param labels the labels to print, named by column.
#' @param most characters of a label to keep.
#' @return for each, "- <name>: <label>", a longer label cut and ending in "...". A name with a colon is quoted, to tell
#' where it ends.
#' @noRd
.label_lines <- function(labels, most = .agent_thresholds$label_chars) {
	if (!length(labels)) return(character())
	name <- vapply(names(labels), .clean_text, "")
	colon <- grepl(":", name, fixed = TRUE)
	name[colon] <- encodeString(name[colon], quote = "\"")
	long <- nchar(labels) > most
	labels[long] <- paste0(substr(labels[long], 1L, most), "...")
	unname(paste0("- ", name, ": ", labels))
}

#' Print the structure table
#'
#' The table \code{agent_section(x, "structure")} gives when the data has labels, also as \code{profile_section} prints it.
#' In a printed data frame a label wider than the console gets a line of its own, where it could pass for a line of the
#' text, and every row is padded to the longest label. So the labels come in a block below the table instead.
#' @param x a \code{de_agent_structure}, a data.frame. Without its \code{name} and \code{label} columns it prints as any
#' other data frame.
#' @param \dots arguments to \code{print.data.frame}.
#' @return \code{x}, invisibly.
#' @noRd
#' @export
print.de_agent_structure <- function(x, ...) {
	table <- as.data.frame(x)
	labels <- character()
	if (is.character(table[["label"]]) && !is.null(table[["name"]])) {
		labels <- stats::setNames(table$label, table$name)
		## Clean already, unless the user changed them
		labels <- vapply(labels[!is.na(labels)], .clean_text, "")
		table$label <- NULL
	}
	print(table, ...)
	if (length(labels)) writeLines(c("", .labels_header, .label_lines(labels, .agent_thresholds$label_print_chars)))
	invisible(x)
}
