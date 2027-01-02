## How the agent report writes numbers, lists and code, and how it shows text from the data: names, levels and labels are as
## unknown as any text, so none may look like a line of the report or hold what a person cannot see.

## Numbers and lists

#' Write numbers with a decimal point
#'
#' With \code{options(OutDec = ",")} R writes 0,5, which is no number in code and reads as two in a list. The exported agent
#' functions and their print methods run in here, so that their text is the same in every session (#325). What the user
#' gives them is evaluated before, with the session's own setting.
#' @param expr what to run.
#' @return its value.
#' @noRd
.with_point <- function(expr) {
	op <- options(OutDec = ".")
	on.exit(options(op))
	expr
}

#' Round a number for a statement
#' @param x a number.
#' @param digits the significant digits, 3 when \code{NULL}.
#' @return the number to those digits, in full (see \code{.in_digits}).
#' @noRd
.num <- function(x, digits = NULL) .in_digits(signif(as.numeric(x), if (is.null(digits)) 3 else digits), digits)

#' Write numbers in full
#' @param x numbers.
#' @param digits the significant digits, or \code{NULL} for the default.
#' @return strings without an exponent, unless a number is over 20 digits long: 160 zeros cannot be read.
#' @noRd
.in_digits <- function(x, digits = NULL) {
	format(x, digits = digits, scientific = any(is.finite(x) & abs(x) >= 1e20), trim = TRUE, drop0trailing = TRUE)
}

#' A number for the evidence, in full
#'
#' Evidence is rounded to 3 digits, which would make 9999 into 10000. Integers and strings are not.
#' @param x a number.
#' @param digits the significant digits of a number that is not whole, or too large to be exact.
#' @return an integer, or for other numbers a string.
#' @noRd
.in_full <- function(x, digits = 7L) {
	whole <- x == round(x) && abs(x) < 1e15
	if (whole && abs(x) <= .Machine$integer.max) return(as.integer(x))
	## Tiny and huge numbers would be hundreds of zeros; the 5 keeps 0.0001 as it is, whatever the session's scipen
	format(x, digits = if (whole) 15L else digits, scientific = if (whole) FALSE else 5L)
}

#' A number to read by itself
#' @param v a number.
#' @return whole numbers in full; others to 4 significant digits, with an exponent only when they are tiny or huge.
#' @noRd
.value_text <- function(v) {
	if (is.na(v)) return("NA")
	if (v == round(v) && abs(v) < 1e15) return(.count(v))
	format(signif(v, 4), digits = 4L, scientific = if (abs(v) >= 1e-4 && abs(v) < 1e15) FALSE else TRUE)
}

#' Digits that tell numbers apart
#' @param v different numbers.
#' @param write a function of one of them and how many digits more than usual to write it with, giving a string.
#' @return the fewest more, at most 14, with which all the strings differ and are in the numbers' order.
#' @noRd
.digits_apart <- function(v, write) {
	v <- sort(v)
	for (more in 0:14) if (all(diff(as.numeric(vapply(v, write, "", more))) > 0)) break
	more
}

#' Format a count
#' @param n a number.
#' @return the number in full, without big marks.
#' @noRd
.count <- function(n) format(n, scientific = FALSE, trim = TRUE)

#' Format shares as percentages
#' @param x shares in [0, 1].
#' @return e.g. "33.3\%", without an exponent; a share a little under 1 has the digits that tell it from "100\%".
#' @noRd
.pct <- function(x) {
	percent <- function(p) {
		if (is.na(p)) return("NA%")
		digits <- 3
		while (p < 100 && signif(p, digits) >= 100 && digits < 15) digits <- digits + 1
		paste0(.in_digits(signif(p, digits), 15), "%")
	}
	vapply(100 * x, percent, "", USE.NAMES = FALSE)
}

#' Words for what a share of a column's values is of
#' @param n_missing the column's rows without a value.
#' @return "rows", or "rows with a value" when some have none.
#' @noRd
.rows_words <- function(n_missing) if (n_missing > 0L) "rows with a value" else "rows"

#' Count things in words
#' @param n counts.
#' @param what the singular.
#' @return e.g. "1 row" or "2 rows".
#' @noRd
.n_of <- function(n, what) paste0(vapply(n, .count, ""), " ", what, ifelse(n == 1, "", "s"))

#' Digits for a number of days
#' @param x numbers of days.
#' @return 3, or as many as give whole days in full: 2231 is no 2230.
#' @noRd
.day_digits <- function(x) max(3, floor(log10(abs(x[is.finite(x) & x != 0]))) + 1)

#' A time span
#' @param x a number of days.
#' @return e.g. "1 day" or "2.5 days", and for less than a day the largest unit it holds one of: "1 hour", "15 minutes".
#' @noRd
.days <- function(x) {
	unit <- "day"
	if (isTRUE(x > 0 && signif(x, 3) < 1)) {
		size <- c(hour = 24, minute = 1440, second = 86400)
		fits <- signif(x * size, 3) >= 1
		unit <- if (any(fits)) names(size)[fits][1L] else "second"
		x <- x * size[[unit]]
	}
	paste0(.num(x, .day_digits(x)), " ", unit, if (!isTRUE(signif(x, 3) == 1)) "s")
}

#' Join words
#' @return e.g. "a", "a and b" or "a, b and c".
#' @noRd
.join_words <- function(x, last = " and ") {
	n <- length(x)
	if (n < 2L) x else paste0(paste(x[-n], collapse = ", "), last, x[n])
}

#' List column names
#' @param x column names.
#' @param max how many to name; the rest are counted.
#' @return e.g. "a, b, c, d, e and 3 more".
#' @noRd
.name_list <- function(x, max = .agent_thresholds$names_shown) {
	if (length(x) <= max) return(paste(x, collapse = ", "))
	paste0(paste(x[seq_len(max)], collapse = ", "), " and ", .count(length(x) - max), " more")
}

#' Column names in a sentence
#' @param x column names.
#' @return e.g. "a, b and c", and as \code{.name_list} when there are too many to name.
#' @noRd
.some_names <- function(x) if (length(x) > .agent_thresholds$names_shown) .name_list(x) else .join_words(x)

#' Format evidence
#'
#' Integers are given in full; other numbers are rounded to 3 significant digits, so the text is stable across
#' platforms. A vector is joined by commas: its first \code{.agent_thresholds$evidence_values} values, then how many
#' more, such as "... (290 more)". A number with an attribute \code{digits} keeps that many digits, and one whose name
#' ends in "_days" its whole days.
#' @param evidence a named list.
#' @return a string, e.g. "rows=153; share=0.333".
#' @noRd
.format_evidence <- function(evidence) {
	max_values <- .agent_thresholds$evidence_values
	value <- function(x, name) {
		more <- length(x) - max_values
		if (more > 0L) x <- x[seq_len(max_values)]
		digits <- if (is.numeric(x) && endsWith(name, "_days")) .day_digits(x) else attr(x, "digits")
		if (is.double(x)) x <- signif(as.numeric(x), if (is.null(digits)) 3 else digits)
		if (is.numeric(x)) x <- .in_digits(x, digits)
		x <- as.character(x)
		if (more > 0L) x <- c(x, paste0("... (", .count(more), " more)"))
		paste(x, collapse = ", ")
	}
	paste(paste0(names(evidence), "=", mapply(value, evidence, names(evidence))), collapse = "; ")
}

## Text from the data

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

#' Is a character hidden, or white space other than a space?
#' @param points,ends as in \code{.is_hidden}.
#' @noRd
.is_odd_point <- function(points, ends = integer()) points %in% .space_points | .is_hidden(points, ends)

#' Clean a text from an unknown source
#'
#' An agent reads it as part of the report, so it must not look like another line of it or hold what a person cannot see.
#' @param x a string, in any encoding.
#' @return \code{x} in UTF-8, on one line: without invisible characters or outer spaces, and with one space for each run
#' of white space. Bytes that are not valid text are written as, for example, "<e9>".
#' @noRd
.clean_text <- function(x) {
	if (Encoding(x) == "bytes") Encoding(x) <- "unknown"
	x <- if (validUTF8(x)) .valid_text(x) else enc2utf8(x)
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
	keep <- .agent_thresholds$end_chars
	long <- which(size > most)
	start <- substr(shown[long], 1L, most)
	alike <- start %in% start[duplicated(start)]
	end <- substring(shown[long], size[long] - keep + 1L)
	shown[long] <- ifelse(alike, paste0(substr(start, 1L, most - keep), "...", end), paste0(start, "..."))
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

#' A level's text
#'
#' For a statement: a note of thousands of characters would leave no room for other findings.
#' @param x strings, or \code{NULL}.
#' @return \code{x} as \code{.shown_text} shows it, with the first \code{.agent_thresholds$level_chars} characters and "..." of longer ones.
#' @noRd
.short_level <- function(x) .shown_text(x, .agent_thresholds$level_chars)

#' Quote texts from the data
#' @param x a character vector.
#' @return each text in double quotes, on one line, cut to \code{.agent_thresholds$quote_chars} characters,
#' without the characters that cannot be seen. All its spaces stay, outer and repeated ones too, as they may be what tells it from another; white space outside ASCII, such as
#' a no-break space, becomes a plain space, except the full-width one, which stays. Tabs and line breaks are escaped.
#' @noRd
.quote_text <- function(x) {
	x <- vapply(x, function(text) {
		points <- utf8ToInt(enc2utf8(text))
		hidden <- .is_hidden(points)
		points[points %in% .space_points & points > 127] <- 32L
		## encodeString escapes the control characters of ASCII
		intToUtf8(points[!hidden | points <= 127])
	}, "", USE.NAMES = FALSE)
	most <- .agent_thresholds$quote_chars
	long <- nchar(x) > most
	x[long] <- paste0(substr(x[long], 1L, most), "...")
	encodeString(x, quote = "\"")
}

#' Code points outside ASCII that end a line
#' @noRd
.line_points <- c(0x85, 0x2028, 0x2029)

#' Put a text on one line
#'
#' A name or a level with a line break must not pass for another line of a report. Unlike \code{.clean_text}, this leaves
#' everything else as it is.
#' @param x a character vector.
#' @return \code{x} with a space for each run of line breaks and tabs.
#' @noRd
.one_line <- function(x) {
	x <- gsub("[\r\n\t\v\f]+", " ", .valid_text(x))
	for (point in .line_points) x <- gsub(intToUtf8(point), " ", x, fixed = TRUE)
	x
}

## Code

#' Write a value as code
#'
#' \code{deparse1}, with an escape for each character that cannot be seen, so that a call shows what it holds, and in a
#' session that is not UTF-8 for each one outside ASCII, which \code{deparse1} would write as the text "<U+00E9>" there.
#' @param x a character vector or another simple value.
#' @noRd
.code_text <- function(x) {
	if (is.character(x) && !l10n_info()[["UTF-8"]] && any(Encoding(x) == "UTF-8")) {
		quoted <- vapply(x, function(text) {
			points <- utf8ToInt(enc2utf8(text))
			shown <- vapply(points, intToUtf8, "")
			plain <- points < 128
			shown[plain] <- gsub("^\"|\"$", "", encodeString(shown[plain], quote = "\""))
			shown[!plain] <- sprintf("\\U%08X", points[!plain])
			paste0("\"", paste(shown, collapse = ""), "\"")
		}, "", USE.NAMES = FALSE)
		return(if (length(quoted) == 1L) quoted else paste0("c(", paste(quoted, collapse = ", "), ")"))
	}
	code <- deparse1(x)
	points <- utf8ToInt(enc2utf8(code))
	odd <- .is_odd_point(points, ends = utf8ToInt("\""))
	if (!any(odd)) return(code)
	out <- vapply(points, intToUtf8, "")
	out[odd] <- sprintf("\\U%08X", points[odd])
	paste(out, collapse = "")
}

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
