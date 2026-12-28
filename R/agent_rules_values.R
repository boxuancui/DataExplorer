## Rules about bad values that look like good ones: codes and text that may stand for missing, levels spelled
## several ways, infinite values and values far from all the others. They read every row, and quote data
## values only when ctx$values.

## Coded missing values

#' Find the codes for missing in a column of numbers
#'
#' Codes beyond the column's other values, so most columns cost one pass. The negative codes come out first, as several
#' often stand side by side, then the positive ones one by one, from the greatest.
#' @param x a numeric vector.
#' @return \code{NULL}, or a list with \code{codes}, a data.table of each \code{code}, its \code{rows} and
#' \code{far}: is it far from the other values, or only negative where they are not? The most common comes first.
#' \code{rare} is such a table of the codes in too few rows to be reported by themselves, and \code{other_min} and
#' \code{other_max} are the least and greatest of the remaining finite values. See \code{coded_missing} in
#' \code{?agent_report}.
#' @noRd
.missing_codes <- function(x) {
	th <- .agent_thresholds
	x <- as.numeric(x)
	x <- x[!is.na(x)]
	finite <- x[is.finite(x)]
	if (!length(finite)) return(NULL)
	listed <- c(th$coded_missing, th$coded_scale)
	ends <- range(finite)
	if (!(ends[1L] %in% listed[listed < 0] || ends[2L] %in% listed)) return(NULL)
	negative <- .negative_codes(x)
	other <- finite[!(finite %in% negative$codes)]
	if (!length(other)) return(NULL)
	found <- list()
	add <- function(code, rows, far) found[[length(found) + 1L]] <<- list(code = code, rows = rows, far = far)
	## The positive codes, down from the greatest value until one is a good value. One in too few rows is set aside too, as
	## it would hide the next
	rest <- other
	repeat {
		code <- max(rest)
		below <- rest[rest != code]
		if (!(code > 0 && code %in% listed) || !length(below) || !.far_code(code, below)) break
		add(code, length(rest) - length(below), TRUE)
		rest <- below
	}
	## Prices such as 9, 29 and 99 are no codes, nor are the steps above a single value, such as 0, 9 and 99
	tiers <- length(found) > 1L && min(rest) == max(rest)
	## Numbers from 1e15 have no last digit to speak of, and R warns about it
	if (tiers || mean(pmin(abs(rest), 1e15) %% 10 == 9) >= th$coded_price_share) found <- list() else other <- rest
	## -1 is often a good value: a negative number among others, or half of a label of -1 and 1
	if (min(other) == -1) {
		rest <- other[other != -1]
		if (length(rest) && min(rest) >= 0 && !all(rest == 1) && .far_code(-1, rest)) {
			add(-1, length(other) - length(rest), TRUE)
			other <- rest
		}
	}
	for (code in negative$codes) {
		far <- .far_code(code, other)
		## Among amounts to 250,000, -999 is not far, but negative where nothing else is
		if (far || negative$alone) add(code, sum(finite == code), far)
	}
	codes <- rbindlist(found)
	if (!any(codes$rows >= th$coded_rows)) return(NULL)
	codes <- codes[order(-codes$rows, codes$code)]
	other <- range(finite[!(finite %in% codes$code)])
	list(codes = codes[codes$rows >= th$coded_rows], rare = codes[codes$rows < th$coded_rows],
	     other_min = other[1L], other_max = other[2L])
}

#' Is a number far from the other values?
#'
#' Further than they are wide, and not the next step of a scale. Close values have little width: the gap is compared with
#' the number itself too, so that 99 is not far from 95 and 96. One other value has none, so it must be further away.
#' @param code the number.
#' @param other the other values.
#' @noRd
.far_code <- function(code, other) {
	th <- .agent_thresholds
	from <- min(other)
	to <- max(other)
	gap <- if (code < from) from - code else code - to
	if (gap == 1 && all(other == round(other))) return(FALSE)
	if (from == to) return(gap >= th$coded_single_gap * abs(code))
	gap >= th$coded_gap * abs(code) && gap > max(to - from, th$coded_iqr * stats::IQR(other))
}

#' The negative numbers of a column that may be codes for missing
#' @param x a numeric vector without missing values.
#' @return a list with \code{codes}, those of \code{.agent_thresholds$coded_missing} the column has, and
#' \code{alone}: does it have no other negative value? If so, \code{codes} has the whole numbers that run on from a
#' listed one too, such as -98 and -97 beside -99.
#' @noRd
.negative_codes <- function(x) {
	th <- .agent_thresholds
	values <- unique(x[x < 0])
	codes <- th$coded_missing[th$coded_missing %in% values]
	if (!length(codes)) return(list(codes = numeric(), alone = FALSE))
	runs <- unlist(lapply(codes, function(code) {
		run <- code + seq_len(th$coded_run) - 1
		enough <- vapply(run, function(value) sum(x == value) >= th$coded_rows, TRUE)
		run[cumsum(!enough) == 0L]
	}))
	alone <- all(values %in% c(codes, runs))
	list(codes = if (alone) union(codes, runs) else codes, alone = alone)
}

#' Codes for missing of every numeric column
#' @param ctx the report's context.
#' @return a named list of the output of \code{.missing_codes}, for the columns that have any.
#' @noRd
.coded_values <- function(ctx) {
	ctx$memo("coded_values", function() {
		features <- .cols(ctx$meta, "continuous")
		Filter(length, lapply(stats::setNames(nm = features), function(f) .missing_codes(ctx$dt[[f]])))
	})
}

#' The sampled rows without the likely codes for missing
#'
#' A code in the same rows of two columns makes them look alike, whatever their other values: relationships are computed
#' without them.
#' @param ctx the report's context.
#' @return \code{ctx$sample}, with \code{NA} in the place of the codes.
#' @noRd
.without_codes <- function(ctx) {
	columns <- names(.coded_values(ctx))
	if (!length(columns)) return(ctx$sample)
	ctx$memo("without_codes", function() {
		x <- as.list(ctx$sample)
		x[columns] <- lapply(columns, function(col) replace(x[[col]], as.numeric(x[[col]]) %in% .all_codes(ctx, col), NA))
		setDT(x)[]
	})
}

#' All likely codes for missing of a column, those in too few rows to be reported included
#' @noRd
.all_codes <- function(ctx, col) {
	found <- .coded_values(ctx)[[col]]
	c(found$codes$code, found$rare$code)
}

#' Words for a relationship of columns with such codes
#' @param ctx the report's context.
#' @param columns the columns.
#' @param charted does the finding's chart show the rows with the codes?
#' @return "" when none of them has any.
#' @noRd
.without_codes_words <- function(ctx, columns, charted = FALSE) {
	if (!any(columns %in% names(.coded_values(ctx)))) return("")
	paste0(" without the likely codes for missing", if (charted) "; the chart includes them")
}

#' Codes for missing in words
#' @param found output of \code{.missing_codes}.
#' @param values may the codes be named?
#' @return the codes, with their rows when there are 2 to \code{.agent_thresholds$coded_named}, and why each may be a code.
#' @noRd
.codes_words <- function(found, values) {
	codes <- found$codes
	k <- nrow(codes)
	only <- function(n) {
		paste0("only negative value", if (n > 1L) "s",
		       if (any(found$rare$code < 0)) paste0(" in ", .agent_thresholds$coded_rows, " or more rows"))
	}
	## One reason for all the negative codes: when one of them is not far, no other value is negative
	is_far <- codes$far & !(codes$code < 0 & any(!codes$far))
	if (!values) {
		why <- if (all(is_far)) {
			"far from its other values"
		} else if (any(is_far)) {
			paste("far from its other values or its", only(sum(!is_far)))
		} else {
			paste("the column's", only(k))
		}
		return(paste0(if (k > 1L) paste("one of", k, "values") else "one value", ", ", why))
	}
	named <- vapply(codes$code, .count, "")
	if (k > 1L && k <= .agent_thresholds$coded_named) named <- paste0(named, " (", .n_of(codes$rows, "row"), ")")
	paste(c(
		if (any(is_far)) paste0(.join_words(named[is_far], " or "), ", far from its other values"),
		if (!all(is_far)) paste0(.join_words(named[!is_far], " or "), ", the column's ", only(sum(!is_far)))
	), collapse = ", or ")
}

#' Codes in too few rows, in words
#' @param rare the table \code{rare} of \code{.missing_codes}.
#' @param values may the codes be named?
#' @return the end of the statement: that they may be codes too; "" without any.
#' @noRd
.rare_words <- function(rare, values) {
	k <- nrow(rare)
	if (!k) return("")
	who <- if (values) {
		each <- paste0(vapply(rare$code, .count, ""), " (", .n_of(rare$rows, "row"), ")")
		.join_words(each)
	} else {
		paste0(if (k > 1L) paste(k, "other values") else "another value", " (", .n_of(sum(rare$rows), "row"), ")")
	}
	paste0("; ", who, if (k > 1L) " may be too" else " may be one too")
}

#' Say what a report computes with the codes for missing of the response
#' @param statement the statement of coded_missing on the response, or none.
#' @param findings the findings of all rules.
#' @param ctx the report's context.
#' @return the statement, naming the baseline, and to forecast the trend and the seasons, where the report has them.
#' @noRd
.with_code_use <- function(statement, findings, ctx) {
	if (!length(statement)) return(statement)
	codes <- .coded_values(ctx)[[ctx$response]]$codes$code
	used <- c(
		if ("baseline" %in% findings$section && any(codes %in% .baseline_values(ctx))) "the baseline",
		if (.when_forecast_numeric(ctx)) c("the trend", "the seasons")
	)
	if (!length(used)) return(statement)
	paste0(
		sub("[.]$", "", statement), "; ", .join_words(used), if (length(used) == 1L) " is" else " are", " computed with ",
		if (length(codes) == 1L) "it" else "them", ", so run the report again after that."
	)
}

.rule_coded_missing <- function(ctx) {
	coded <- .coded_values(ctx)
	if (!length(coded)) return(.no_findings())
	values <- isTRUE(ctx$values)
	coded <- coded[order(-vapply(coded, function(found) sum(found$codes$rows), 0L))]
	rbindlist(lapply(names(coded), function(col) {
		found <- coded[[col]]
		codes <- found$codes
		several <- nrow(codes) > 1L
		rows <- sum(codes$rows)
		share <- rows / nrow(ctx$dt)
		## Codes are whole numbers; as integers they are printed in full
		rare <- found$rare
		evidence <- c(
			list(rows = rows, share = share),
			if (values) list(code = as.integer(codes$code)),
			if (several) list(code_rows = codes$rows),
			if (values && nrow(rare)) list(rare_code = as.integer(rare$code)),
			if (nrow(rare)) list(rare_code_rows = rare$rows),
			if (values) lapply(found[c("other_min", "other_max")], .in_full)
		)
		.finding(
			"missing", "coded_missing",
			.score("coded_missing", if (col %in% ctx$response) 1 else share / .agent_thresholds$missing_full,
			       case = if (col %in% ctx$response) "response"),
			paste0(col, " has ", .n_of(rows, "row"), " (", .pct(share), ") equal to ", .codes_words(found, values),
			       if (several) ": likely codes for missing, so check and set them" else ": likely a code for missing, so check and set it",
			       " to NA before using the column", .rare_words(rare, values), "."),
			evidence, col,
			call = .column_call(ctx, col)
		)
	}))
}

## Text

#' Columns whose text, or name, is not valid UTF-8
#'
#' The report reads them as Windows-1252 (see \code{.plottable}, which counts their rows in all the data), so this is
#' the only finding about it (#307).
#' @noRd
.rule_text_encoding <- function(ctx) {
	rows <- attr(ctx$dt, "invalid_text", exact = TRUE)
	renamed <- .invalid_names(ctx)
	cols <- intersect(names(ctx$dt), c(names(rows), renamed))
	if (!length(cols)) return(.no_findings())
	counts <- vapply(cols, function(col) if (col %in% names(rows)) rows[[col]] else 0L, 0L)
	rbindlist(lapply(cols[order(-counts)], function(col) {
		n <- counts[[col]]
		what <- c(
			if (col %in% renamed) "has a name that is not valid UTF-8",
			if (n) paste0("holds text that is not valid UTF-8 in ", .n_of(n, "row"))
		)
		## No call: a chart shows the text as it was read
		.finding(
			"missing", "text_encoding", .score("text_encoding"),
			paste0(col, " ", paste(what, collapse = " and "), ": read the file again with its encoding, such as fileEncoding = ",
			       "\"latin1\" in read.csv() or encoding = \"Latin-1\" in data.table::fread()."),
			if (n) list(rows = n, share = n / nrow(ctx$dt)) else list(), col
		)
	}))
}

#' What a text says, whatever its case and spacing
#' @param x a character vector.
#' @return \code{x} in lower case, without outer spaces and with one space for each run of inner ones (non-breaking
#' ones too). Text that is not valid in its encoding is left as it is.
#' @noRd
.text_key <- function(x) {
	## Checked first: R before 4.3 writes the bytes it cannot read as <e9>
	ok <- validEnc(x)
	x[ok] <- enc2utf8(x[ok])
	ok <- ok & validUTF8(x)
	x[ok] <- tolower(x[ok])
	## Most texts need no change to their spaces, and finding those that do is faster than changing all
	spaced <- which(ok)[grepl("^ | $|  |[\\t\\n\\r\\f\\v\u00a0]", x[ok], perl = TRUE)]
	x[spaced] <- gsub("^ | $", "", gsub("[\\s\u00a0]+", " ", x[spaced], perl = TRUE), perl = TRUE)
	x
}

#' Distinct values of every text column
#' @param ctx the report's context.
#' @return a list with, for each text or factor column, a data.table of its distinct \code{value}s, the rows of each
#' (\code{n}) and what each says (\code{key}, see \code{.text_key}), the most common first, ties by value.
#' @noRd
.text_values <- function(ctx) {
	ctx$memo("text_values", function() {
		features <- .cols(ctx$meta, "discrete")
		features <- features[vapply(features, function(f) is.character(ctx$dt[[f]]) || is.factor(ctx$dt[[f]]), TRUE)]
		lapply(stats::setNames(nm = features), function(f) {
			x <- ctx$dt[[f]]
			if (is.factor(x)) {
				t <- data.table(value = levels(x), n = tabulate(x, nlevels(x)))
				t <- t[t$n > 0L & !is.na(t$value)]
			} else {
				x <- x[!is.na(x)]
				u <- unique(x)
				t <- data.table(value = u, n = tabulate(match(x, u), length(u)))
			}
			set(t, j = "key", value = .text_key(t$value))
			t[order(-t$n, t$value, method = "radix")]
		})
	})
}

#' Texts that may stand for missing, of every text column
#' @param ctx the report's context.
#' @return a list with, for each text column, its rows of \code{.text_values} that say one of
#' \code{.agent_thresholds$missing_text}; "none" only beside another of them, as it is often a real category, and "-"
#' not beside "+", as in blood groups and DNA strands.
#' @noRd
.missing_texts <- function(ctx) {
	ctx$memo("missing_texts", function() {
		lapply(.text_values(ctx), function(t) {
			plus <- "+" %in% t$key
			t <- t[t$key %in% .agent_thresholds$missing_text & !(plus & t$key == "-")]
			if (all(t$key == "none")) t[0L] else t
		})
	})
}

#' Rows of a text column with text that may stand for missing
#' @noRd
.n_missing_text <- function(ctx, col) sum(.missing_texts(ctx)[[col]]$n)

#' Do most levels of a column look like numbers or dates?
#'
#' Such as "$1,007.69", "33.5%" or "10/05/2020", which text_number and text_date do not read: to pool the rare ones as levels
#' would throw them away.
#' @param ctx the report's context.
#' @param col the column.
#' @return \code{TRUE} when at least \code{.agent_thresholds$digit_levels} of its levels, those that may mean missing aside, have
#' digits and signs only: a letter makes "d101" a code.
#' @noRd
.digit_levels <- function(ctx, col) {
	x <- setdiff(.text_values(ctx)[[col]]$value, .missing_texts(ctx)[[col]]$value)
	if (!length(x)) return(FALSE)
	mean(grepl("[0-9]", x) & !grepl("[[:alpha:]]", x)) >= .agent_thresholds$digit_levels
}

#' Columns by the rows a rule found in them
#' @param found a list of tables with the rows of each text in \code{n}, one table for each column.
#' @return \code{found}, the column with the most rows first.
#' @noRd
.by_rows <- function(found) found[order(-vapply(found, function(t) sum(t$n), 0))]

.rule_text_missing <- function(ctx) {
	found <- .by_rows(Filter(nrow, .missing_texts(ctx)))
	if (!length(found)) return(.no_findings())
	rbindlist(lapply(names(found), function(col) {
		t <- found[[col]]
		n <- sum(t$n)
		share <- n / nrow(ctx$dt)
		evidence <- list(rows = n, share = share)
		such <- ""
		if (isTRUE(ctx$values)) {
			evidence$texts <- .quote_text(t$value)
			such <- paste0(" such as ", paste(evidence$texts[seq_len(min(.agent_thresholds$missing_text_shown, nrow(t)))], collapse = " or "))
		}
		.finding(
			"missing", "text_missing", .score("text_missing", share / .agent_thresholds$missing_full),
			paste0(col, " has ", .n_of(n, "row"), " (", .pct(share), ") holding text", such, " that may mean missing."),
			evidence, col, call = .bar_call(ctx, col)
		)
	}))
}

#' Levels spelled several ways, of every text column
#' @param ctx the report's context.
#' @return a list with, for each text column, its rows of \code{.text_values} whose \code{key} another level has too;
#' none for identifier-like columns, whose case may tell them apart.
#' @noRd
.spelling_variants <- function(ctx) {
	ctx$memo("spelling_variants", function() {
		values <- .text_values(ctx)
		s <- .agent_structure(ctx)
		lapply(values[setdiff(names(values), s$name[s$id_like])], function(t) t[t$key %in% t$key[duplicated(t$key)]])
	})
}

.rule_spelling_variants <- function(ctx) {
	if (!any(vapply(.text_values(ctx), nrow, 0L) >= 2L)) return(.not_checked("No text column has two or more categories."))
	found <- .by_rows(Filter(nrow, .spelling_variants(ctx)))
	if (!length(found)) return(.no_findings())
	rbindlist(lapply(names(found), function(col) {
		t <- found[[col]]
		groups <- length(unique(t$key))
		such <- ""
		if (isTRUE(ctx$values)) {
			## The group with the most rows, by its most common levels
			rows <- tapply(t$n, factor(t$key, unique(t$key)), sum)
			shown <- t$value[t$key == names(rows)[which.max(rows)]]
			shown <- .quote_text(shown[seq_len(min(.agent_thresholds$variants_shown, length(shown)))])
			## Texts that look the same once cut would only confuse
			if (!anyDuplicated(shown)) {
				such <- paste0(", such as ", .join_words(shown))
			}
		}
		.finding(
			"categories", "spelling_variants", .score("spelling_variants"),
			paste0(col, " has ", .n_of(groups, "group"), " of levels that differ only in case or spacing", such, " (",
			       .n_of(sum(t$n), "row"), if (groups > 1L) " in all", "): merge them if they mean the same."),
			list(groups = groups, levels = nrow(t), rows = sum(t$n)), col, call = .bar_call(ctx, col)
		)
	}))
}

## Infinite values

#' Count the infinite values of every numeric column
#' @param ctx the report's context.
#' @return a named integer vector.
#' @noRd
.infinite_counts <- function(ctx) {
	ctx$memo("infinite_counts", function() {
		features <- .cols(ctx$meta, "continuous")
		vapply(stats::setNames(nm = features), function(f) sum(is.infinite(ctx$dt[[f]])), 0L)
	})
}

.rule_infinite_values <- function(ctx) {
	n <- .infinite_counts(ctx)
	n <- n[n > 0L]
	if (!length(n)) return(.no_findings())
	n <- sort(n, decreasing = TRUE)
	rbindlist(lapply(names(n), function(col) {
		## No call: the plots leave infinite values out
		.finding(
			"distribution", "infinite_values", .score("infinite_values"),
			paste0(col, " has ", .n_of(n[[col]], "infinite value"), ": its mean, correlations and pca cannot use ",
			       if (n[[col]] > 1L) "them." else "it."),
			list(infinite = n[[col]], share = n[[col]] / nrow(ctx$dt)), col
		)
	}))
}

## Values far from all the others

#' Find the values far from all the others
#'
#' A few of the greatest or least values, cut off by a gap wider than the others' whole range (#325). In a long tail the last
#' values are far apart too, so the gap must also be out of line with the steps before it (see \code{.beyond_tail}).
#' @param x a numeric vector.
#' @return \code{NULL}, or a list with \code{values}, one for each row, in order, \code{other_min} and \code{other_max}, the
#' ends of the other finite values, and \code{gap}, the least of the gaps over the range of the others.
#' @noRd
.far_values <- function(x) {
	th <- .agent_thresholds
	x <- as.numeric(x)
	x <- sort(x[is.finite(x)])
	n <- length(x)
	most <- .lone_most(n)
	if (most < 1L) return(NULL)
	middle <- x[ceiling(n / 2)]
	on <- seq_len(th$lone_next + 2L) - 1L
	found <- NULL
	## Low and high ends together, so that a value at one does not widen the range for the other
	for (low in 0:most) for (high in 0:most) {
		if (low + high <= length(found$values)) next
		from <- x[low + 1L]
		to <- x[n - high]
		gap <- min(if (low) from - x[low], if (high) x[n - high + 1L] - to) / (to - from)
		if (to == from || gap < th$lone_gap) next
		if (low && !.beyond_tail(middle - x[low + on])) next
		if (high && !.beyond_tail(x[n - high + 1L - on] - middle)) next
		found <- list(values = c(x[seq_len(low)], x[n - rev(seq_len(high)) + 1L]), other_min = from, other_max = to, gap = gap)
	}
	if (is.null(found) || uniqueN(x[x >= found$other_min & x <= found$other_max]) < th$lone_unique) return(NULL)
	found
}

#' Most rows with a lone value at one end
#' @param n the number of finite values of a column.
#' @return a whole number, 0 when the column has too few values to have any.
#' @noRd
.lone_most <- function(n) {
	## The product can be a little under a whole number
	th <- .agent_thresholds
	as.integer(floor(min(max(th$lone_rows, n * th$lone_rows_share), n * th$lone_share) + 1e-9))
}

#' Is a value further out than a long tail explains?
#'
#' On a log scale the step from the greatest value of a long tail to the next is seldom longer than the one from there to
#' \code{.agent_thresholds$lone_next} values further on.
#' @param out distances from the median: of the value, of the next one, and of those after it, towards the median.
#' @noRd
.beyond_tail <- function(out) {
	last <- out[length(out)]
	## The others end at the median itself, or most of them are equal to it
	if (out[2L] <= 0) return(TRUE)
	if (last <= 0) return(FALSE)
	log(out[1L] / out[2L]) >= .agent_thresholds$lone_step * log(out[2L] / last)
}

#' The values far from all the others of every numeric column
#' @param ctx the report's context.
#' @return a named list of the output of \code{.far_values}, for the columns that were looked at: not identifiers, nor columns
#' with too few values. Codes that coded_missing reports are left out first; \code{coded} says whether there were any.
#' @noRd
.lone_values <- function(ctx) {
	ctx$memo("lone_values", function() {
		s <- .agent_structure(ctx)
		cols <- setdiff(.cols(ctx$meta, "continuous"), s$name[s$id_like])
		coded <- .coded_values(ctx)
		out <- list()
		for (col in cols) {
			x <- as.numeric(ctx$dt[[col]])
			codes <- c(coded[[col]]$codes$code, coded[[col]]$rare$code)
			x <- x[is.finite(x) & !(x %in% codes)]
			if (.lone_most(length(x)) < 1L) next
			found <- .far_values(x)
			if (!is.null(found)) found$coded <- length(codes) > 0L
			out[col] <- list(found)
		}
		out
	})
}

#' Would a finding on the shape of a column go without its lone values?
#' @param ctx the report's context.
#' @param rule the finding's rule, one of \code{.shape_flags}.
#' @param column a column with a finding of lone_values.
#' @return \code{TRUE} when the other values would not give it, or a skew to the other side: it is then left out (see
#' \code{.agent_repeats}).
#' @noRd
.only_lone <- function(ctx, rule, column) {
	t <- ctx$memo(paste0("shape_without_lone:", column), function() {
		x <- as.numeric(ctx$sample[[column]])
		x <- x[!(x %in% .lone_values(ctx)[[column]]$values)]
		## With the distinct values of all the data, as in the shape section
		.stats_shape(stats::setNames(data.table(x), column), ctx$meta[ctx$meta$name == column])$tables$numeric
	})
	all <- .agent_table(ctx, "shape", "numeric")
	## Skewed the other way is another finding, not this one
	side <- sign(all$skewness[match(column, all$feature)])
	turned <- rule %in% c("skewed", "target_balance") && !identical(sign(t$skewness), side)
	turned || !.shape_flags[[rule]](t)
}

#' A lone value, or an end of the others, for the statement
#' @param v a number.
#' @param more how many digits more than usual to write it with (see \code{.digits_apart}).
#' @return whole numbers in full; others to 3 significant digits or to the whole number, as a year of 1895 is not 1900.
#' @noRd
.lone_text <- function(v, more = 0L) {
	small <- abs(v) < 1e15
	if (small && v == round(v)) return(.count(v))
	digits <- min(17, more + if (small) max(3, floor(log10(abs(v))) + 1) else 4)
	format(signif(v, digits), digits = digits, scientific = !(small && abs(v) >= 1e-4))
}

#' Digits for the lone values of a column and the ends of the others in the evidence
#' @param found output of \code{.far_values}.
#' @return the digits for \code{.in_full}.
#' @noRd
.lone_digits <- function(found) {
	v <- c(found$values[!duplicated(signif(found$values, 15))], found$other_min, found$other_max)
	min(17L, 7L + .digits_apart(v, function(x, more) as.character(.in_full(x, min(17L, 7L + more)))))
}

#' Say what a report computes with the lone values of the response
#'
#' One of them can hide a relationship with everything else, or make a good model look useless.
#' @param statement the statement of lone_values on the response, or none.
#' @param findings the findings of all rules.
#' @param ran the sections whose rules ran.
#' @param ctx the report's context.
#' @return the statement, naming the baseline and the relationships with the response where the report has them and the rows
#' they are computed from have such a value.
#' @noRd
.with_lone_use <- function(statement, findings, ran, ctx) {
	if (!length(statement)) return(statement)
	y <- ctx$response
	values <- .lone_values(ctx)[[y]]$values
	## Does a column tested against the response have a value in one of their rows?
	related <- function() {
		rows <- which(as.numeric(ctx$sample[[y]]) %in% values)
		t <- .response_table(ctx)
		has_value <- function(f) {
			x <- ctx$sample[[f]][rows]
			any(if (is.numeric(x)) is.finite(as.numeric(x)) else !.is_na(x))
		}
		length(rows) > 0L && any(vapply(t$feature[!is.na(t$p_adjusted)], has_value, TRUE))
	}
	used <- c(
		if ("baseline" %in% findings$section && any(values %in% .baseline_values(ctx))) "the baseline",
		if (any(c("response", "predict") %in% ran) && related()) paste("the relationships with", y)
	)
	if (!length(used)) return(statement)
	one <- length(values) == 1L
	it <- if (one) "it" else "them"
	paste0(
		sub("[.]$", "", statement), ": ", .join_words(used), if (length(used) == 1L && used == "the baseline") " is" else " are",
		" computed with ", it, ", so if ", if (one) "it is" else "they are", " wrong, run the report again without ", it, "."
	)
}

.rule_lone_values <- function(ctx) {
	lone <- .lone_values(ctx)
	if (!length(lone)) {
		return(.not_checked(paste0(
			"No numeric column has the ", 1 / .agent_thresholds$lone_share, " values it takes to tell a few from the rest."
		)))
	}
	lone <- lone[lengths(lone) > 0L]
	if (!length(lone)) return(.no_findings())
	lone <- lone[order(-vapply(lone, `[[`, 0, "gap"))]
	rbindlist(lapply(names(lone), function(col) {
		found <- lone[[col]]
		rows <- length(found$values)
		values <- found$values[!duplicated(signif(found$values, 15))]
		both <- found$other_min > values[1L] && found$other_max < values[length(values)]
		evidence <- list(rows = rows)
		where <- if (isTRUE(ctx$values)) {
			digits <- .lone_digits(found)
			evidence$value <- unlist(lapply(values, .in_full, digits))
			evidence$other_min <- .in_full(found$other_min, digits)
			evidence$other_max <- .in_full(found$other_max, digits)
			more <- .digits_apart(c(values, found$other_min, found$other_max), .lone_text)
			text <- function(v) .lone_text(v, more)
			times <- tabulate(match(signif(found$values, 15), signif(values, 15)))
			named <- paste0(vapply(values, text, ""), ifelse(times > 1L, paste0(" (", times, " rows)"), ""))
			paste0(": ", .some_names(named), ", while the rest", if (found$coded) " without the likely codes for missing",
			       " run from ", text(found$other_min), " to ", text(found$other_max))
		} else {
			paste0(", by ", if (both) "at least ", .num(found$gap), " times the range of the rest")
		}
		evidence$gap_to_range <- found$gap
		.finding(
			"distribution", "lone_values", .score("lone_values", case = if (col %in% ctx$response) "response" else "other"),
			paste0(col, " has ", .n_of(rows, "value"), " far from all the others", where, "; check whether ",
			       if (rows == 1L) "it is an error." else "they are errors."),
			evidence, col, call = .finding_call("plot_histogram", ctx, col)
		)
	}))
}
