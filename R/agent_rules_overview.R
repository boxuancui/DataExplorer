## Rules of the overview and structure sections, and the checks of each column behind them

#' Count kinds of columns
#' @param meta output of \code{.col_meta}.
#' @return a named integer vector: continuous, discrete, date (dates and date-times) and all_missing.
#' @noRd
.agent_kinds <- function(meta) {
	c(
		continuous = sum(meta$kind == "continuous"),
		discrete = sum(meta$kind == "discrete"),
		date = sum(meta$kind %in% c("date", "datetime")),
		all_missing = sum(meta$kind == "all_missing")
	)
}

#' Describe kinds of columns
#' @param kinds output of \code{.agent_kinds}.
#' @return e.g. "6 continuous, 0 discrete, 0 date, 0 all-missing".
#' @noRd
.format_kinds <- function(kinds) {
	paste0(.count(kinds[["continuous"]]), " continuous, ", .count(kinds[["discrete"]]), " discrete, ",
	       .count(kinds[["date"]]), " date, ", .count(kinds[["all_missing"]]), " all-missing")
}

#' Count duplicated rows
#' @param ctx the report's context.
#' @return the number of rows that repeat an earlier row.
#' @noRd
.agent_duplicates <- function(ctx) {
	ctx$memo("duplicates", function() {
		if (nrow(ctx$dt) == 0L || ncol(ctx$dt) == 0L) return(0L)
		sum(duplicated(ctx$dt))
	})
}

#' Date formats \code{text_date} reads
#' @noRd
.agent_date_formats <- c("%Y-%m-%d", "%Y/%m/%d")

#' Share of a text column's values that a parser reads
#' @param x a character vector.
#' @param reads a function of distinct values, telling which it reads.
#' @param no_value texts that do not count.
#' @return the share of the other non-missing values read, or \code{NA} when there are none.
#' @noRd
.parsed_share <- function(x, reads, no_value = character()) {
	x <- x[!is.na(x)]
	if (length(no_value)) x <- x[!(x %in% no_value)]
	if (!length(x)) return(NA_real_)
	u <- unique(x)
	mean(reads(u)[match(x, u)])
}

#' Words of a column name
#' @param name a column name.
#' @return its words in lower case, without the numbers: "customer" and "id" for "customer_id", "customerID" and "CustomerID2".
#' @noRd
.id_words <- function(name) {
	words <- gsub("([a-z])([A-Z0-9])", "\\1 \\2", gsub("([A-Z])([A-Z][a-z]|[0-9])", "\\1 \\2", name))
	words <- tolower(strsplit(words, "[^A-Za-z0-9]+")[[1L]])
	words[grepl("[a-z]", words)]
}

#' Does a column name say that it identifies rows?
#' @param name a column name.
#' @return \code{TRUE} when one of the words is an ID, when the last word is a key, a code or a number ("order no" identifies,
#' "no_of_rooms" and "num_votes" count), when the first one is "index" ("price_index" is a measure), or for "order" alone.
#' @noRd
.id_name <- function(name) {
	words <- .id_words(name)
	any(words %in% c("id", "ids", "pid", "uid", "uuid", "guid", "identifier", "ssn", "sku")) || identical(words, "order") ||
		any(utils::tail(words, 1L) %in% c("key", "code", "no", "nr", "num", "number")) || identical(words[1L], "index")
}

#' Is a column an identifier?
#'
#' A different value in every row says it of a text, but not of a whole number: incomes, prices and populations seldom repeat
#' either. So numbers must have the name of an identifier, or count up without wide gaps, in any order. Only integers do the
#' latter: a measure stored as a double can fill a narrow range too. And time counts up as well, one row for each year or day.
#' @param x the column's values in all the rows: a counter has gaps in a sample.
#' @param name the column's name.
#' @return \code{TRUE} or \code{FALSE}; \code{FALSE} for dates, with a missing value and with fewer than
#' \code{.agent_thresholds$id_min_rows} rows.
#' @noRd
.is_identifier <- function(x, name) {
	th <- .agent_thresholds
	n <- length(x)
	if (n < th$id_min_rows || .isDate(x) || anyNA(x) || anyDuplicated(x)) return(FALSE)
	if (!is.numeric(x)) return(TRUE)
	counts <- is.integer(x)
	x <- as.numeric(x)
	if (!all(is.finite(x) & x == round(x))) return(FALSE)
	if (.id_name(name)) return(TRUE)
	time <- any(sub("s$", "", .id_words(name)) %in% c("year", "yr", "quarter", "month", "week", "day")) || (min(x) >= th$years[1L] && max(x) <= th$years[2L])
	counts && !time && max(x) - min(x) <= th$id_range * n
}

#' Which columns are identifiers?
#' @param dt input data.table.
#' @param meta output of \code{.col_meta(dt)}.
#' @return a logical vector, one element per column (see \code{.is_identifier}).
#' @noRd
.id_like <- function(dt, meta) {
	## The distinct values are counted already, so few columns need a look
	out <- meta$kind %in% c("discrete", "continuous") & meta$n_unique %in% nrow(dt)
	out[out] <- vapply(which(out), function(j) .is_identifier(dt[[j]], meta$name[j]), TRUE)
	out
}

#' Check each column's structure
#'
#' The per-column checks behind the overview and structure rules, computed once.
#' @param ctx the report's context.
#' @return a data.table with one row per column: name, kind, n_missing, n_unique, and the flags all_missing,
#' constant, text_number, text_date and id_like, with number_share and date_share for text columns.
#' @noRd
.agent_structure <- function(ctx) {
	ctx$memo("structure", function() {
		dt <- ctx$dt
		meta <- ctx$meta
		th <- .agent_thresholds
		is_text <- vapply(dt, is.character, TRUE)
		## Text that may mean missing, such as "N/A", is no value to read
		no_value <- lapply(.missing_texts(ctx), `[[`, "value")
		share <- function(reads) {
			vapply(seq_along(dt), function(j) if (is_text[j]) .parsed_share(dt[[j]], reads, no_value[[meta$name[j]]]) else NA_real_, 0)
		}
		number_share <- share(function(u) !is.na(suppressWarnings(as.numeric(u))))
		## Each format is tried on every value, so a first value that is not a date does not hide the others
		date_share <- share(function(u) {
			## strptime stops for a text of over 1,000 characters (#309). It skips leading spaces, and none count here.
			u <- gsub("^ +| +$", "", u)
			## as.IDate takes "1-1-1" for a date in the year 1, and ignores what follows a date: only a time may (#380)
			short <- nchar(u, "bytes") <= th$date_chars &
				grepl("^[0-9]{4}([-/][0-9]{1,2}){2}([T ] *[0-9]{1,2}:?[0-9]{2}.*)?$", u, useBytes = TRUE)
			short[short] <- Reduce(`|`, lapply(.agent_date_formats, function(f) !is.na(as.IDate(u[short], format = f))))
			short
		})
		above <- function(x) !is.na(x) & x >= th$text_share
		data.table(
			name = meta$name,
			kind = meta$kind,
			n_missing = meta$n_missing,
			n_unique = meta$n_unique,
			all_missing = meta$kind == "all_missing",
			constant = meta$constant %in% TRUE,
			text_number = above(number_share),
			number_share = number_share,
			text_date = above(date_share),
			date_share = date_share,
			id_like = .id_like(dt, meta)
		)
	})
}

## Overview

.rule_shape <- function(ctx) {
	intro <- ctx$stats("intro")$tables$intro
	kinds <- .agent_kinds(ctx$meta)
	.finding(
		"overview", "shape", .score("shape"),
		paste0(.n_of(intro$rows, "row"), " and ", .n_of(intro$columns, "column"), ": ", .format_kinds(kinds), "."),
		list(rows = intro$rows, columns = intro$columns, complete_rows = intro$complete_rows,
		     missing_values = intro$total_missing_values),
		call = .finding_call("plot_intro", ctx)
	)
}

.rule_all_missing <- function(ctx) {
	cols <- .cols(ctx$meta, "all_missing")
	if (!length(cols)) return(.no_findings())
	.finding(
		"overview", "all_missing", .score("all_missing"),
		paste0(.n_of(length(cols), "column"), if (length(cols) == 1L) " has" else " have", " no values: ", .name_list(cols), "."),
		list(columns = length(cols), share = length(cols) / ncol(ctx$dt)), cols,
		call = .finding_call("plot_missing", ctx, cols)
	)
}

.rule_constant <- function(ctx) {
	cols <- ctx$meta$name[ctx$meta$constant %in% TRUE]
	if (!length(cols)) return(.no_findings())
	.finding(
		"overview", "constant", .score("constant"),
		paste0(.n_of(length(cols), "column"), if (length(cols) == 1L) " has" else " have", " a single value: ", .name_list(cols), "."),
		list(columns = length(cols)), cols
	)
}

.rule_duplicate_rows <- function(ctx) {
	k <- .agent_duplicates(ctx)
	if (k < 1L) return(.no_findings())
	share <- k / nrow(ctx$dt)
	.finding(
		"overview", "duplicate_rows", .score("duplicate_rows", share / .agent_thresholds$duplicate_share),
		paste0(.n_of(k, "row"), " (", .pct(share), ")", if (k == 1L) " repeats" else " repeat", " an earlier row."),
		list(duplicate_rows = k, share = share)
	)
}

## Structure: one finding per column

#' Why the structure rules had nothing to check
#' @noRd
.no_structure <- function(ctx) {
	.not_checked(paste0(
		"No text columns to read as numbers or dates, and too few rows to look for identifiers (", .count(nrow(ctx$dt)),
		"; it needs ", .agent_thresholds$id_min_rows, ")."
	))
}

#' The call that draws a text column of numbers
#' @param ctx the report's context.
#' @param col the column.
#' @return a call of \code{plot_bar} for its texts or, when they are too many for it, of \code{plot_histogram} for the numbers; \code{NA}
#' when those are two or fewer.
#' @noRd
.text_number_call <- function(ctx, col) {
	bar <- .bar_call(ctx, col)
	if (!is.na(bar) || isFALSE(ctx$select)) return(bar)
	numbers <- unique(suppressWarnings(as.numeric(unique(ctx$dt[[col]]))))
	if (sum(is.finite(numbers)) <= 2L) return(NA_character_)
	paste0("DataExplorer::plot_histogram(local({x <- ", .select_expr(ctx, col), "; x[[1]] <- suppressWarnings(as.numeric(x[[1]])); x}))")
}

.rule_text_number <- function(ctx) {
	s <- .agent_structure(ctx)
	if (all(is.na(s$number_share))) return(.no_structure(ctx))
	s <- s[s$text_number]
	s <- s[order(-s$number_share)]
	.per_row(s, function(i) {
		no_value <- .n_missing_text(ctx, s$name[i])
		.finding(
			"structure", "text_number", .score("text_number"),
			paste0(s$name[i], " is text but ", .pct(s$number_share[i]), " of its values are numbers",
			       if (no_value) paste0(", leaving out ", .n_of(no_value, "row"), " with text that may mean missing"), "."),
			list(share = s$number_share[i], values = nrow(ctx$dt) - s$n_missing[i] - no_value), s$name[i],
			call = .text_number_call(ctx, s$name[i])
		)
	})
}

.rule_text_date <- function(ctx) {
	s <- .agent_structure(ctx)
	if (all(is.na(s$date_share))) return(.no_structure(ctx))
	s <- s[s$text_date]
	s <- s[order(-s$date_share)]
	.per_row(s, function(i) {
		.finding(
			"structure", "text_date", .score("text_date"),
			paste0(s$name[i], " is text but holds dates."),
			list(share = s$date_share[i], values = nrow(ctx$dt) - s$n_missing[i] - .n_missing_text(ctx, s$name[i])), s$name[i]
		)
	})
}

.rule_id_like <- function(ctx) {
	s <- .agent_structure(ctx)
	if (nrow(ctx$dt) < .agent_thresholds$id_min_rows) return(.no_structure(ctx))
	s <- s[s$id_like]
	.per_row(s, function(i) {
		.finding(
			"structure", "id_like", .score("id_like"),
			paste0(s$name[i], " is unique per row, likely an identifier."),
			list(unique_values = s$n_unique[i], rows = nrow(ctx$dt)), s$name[i]
		)
	})
}
