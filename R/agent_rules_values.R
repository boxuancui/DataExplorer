## Rules about bad values that look like good ones: codes and text that may stand for missing, levels spelled
## several ways and infinite values. They read every row, and quote data values only when ctx$values.

## Coded missing values

#' Find the codes for missing in a column of numbers
#'
#' Codes beyond the column's other values, so most columns cost one pass. The negative numbers of
#' \code{.agent_thresholds$coded_missing} are not among those other values: several of them often stand side by side.
#' @param x a numeric vector.
#' @return \code{NULL}, or a list with \code{codes}, a data.table of each \code{code}, its \code{rows} and
#' \code{far}: is it far from the other values, or only negative where they are not? The most common comes first. Also
#' the least and greatest of the other finite values, \code{other_min} and \code{other_max}, and \code{rare}: is there
#' another negative number of the list, in too few rows? See \code{coded_missing} in \code{?agent_report}.
#' @noRd
.missing_codes <- function(x) {
	th <- .agent_thresholds
	x <- as.numeric(x)
	x <- x[!is.na(x)]
	finite <- x[is.finite(x)]
	if (!length(finite)) return(NULL)
	negative <- th$coded_missing[th$coded_missing < 0]
	ends <- range(finite)
	if (!(ends[1L] %in% c(negative, th$coded_scale) || ends[2L] %in% c(th$coded_missing, th$coded_scale))) return(NULL)
	other <- finite[!(finite %in% negative)]
	if (!length(other)) return(NULL)
	far <- function(code, other) {
		gap <- if (code < min(other)) min(other) - code else code - max(other)
		gap > max(diff(range(other)), th$coded_iqr * stats::IQR(other))
	}
	found <- list()
	add <- function(code, rows, far) found[[length(found) + 1L]] <<- list(code = code, rows = rows, far = far)
	## The positive codes and -1, at the ends of the other values
	for (code in rev(range(other))) {
		if (!(code %in% c(th$coded_missing, th$coded_scale))) next
		rest <- other[other != code]
		rows <- length(other) - length(rest)
		if (rows < th$coded_rows || !length(rest)) next
		## Prices such as 9, 29 and 99
		if (code > 0 && mean(abs(rest) %% 10 == 9) >= th$coded_price_share) next
		if (code %in% th$coded_scale) {
			## -1 and 9 are often good values: a negative number among others, a label of -1 and 1, or the next step of a scale
			if (code < 0 && (min(rest) < 0 || all(rest == 1))) next
			if (min(abs(rest - code)) == 1 && all(rest == round(rest))) next
		}
		if (!far(code, rest)) next
		add(code, rows, TRUE)
		other <- rest
	}
	here <- vapply(negative, function(code) sum(finite == code), 0L)
	## Among amounts to 250,000, -999 is not far, but negative where nothing else is (-Inf would be)
	alone <- !any(x < 0 & !(x %in% negative))
	for (i in which(here >= th$coded_rows)) {
		is_far <- far(negative[i], other)
		if (is_far || alone) add(negative[i], here[i], is_far)
	}
	if (!length(found)) return(NULL)
	codes <- rbindlist(found)
	list(codes = codes[order(-codes$rows, codes$code)], other_min = min(other), other_max = max(other),
	     rare = any(here > 0L & here < th$coded_rows))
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

#' Codes for missing in words
#' @param found output of \code{.missing_codes}.
#' @param values may the codes be named?
#' @return the codes, with their rows when there are 2 or 3, and why each may be a code.
#' @noRd
.codes_words <- function(found, values) {
	codes <- found$codes
	k <- nrow(codes)
	only <- function(n) {
		paste0("only negative value", if (n > 1L) "s", if (found$rare) paste0(" in ", .agent_thresholds$coded_rows, " or more rows"))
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
	if (k > 1L && k <= 3L) named <- paste0(named, " (", vapply(codes$rows, .count, ""), " rows)")
	join <- function(x) paste0(if (length(x) > 1L) paste0(paste(x[-length(x)], collapse = ", "), " or "), x[length(x)])
	paste(c(
		if (any(is_far)) paste0(join(named[is_far]), ", far from its other values"),
		if (!all(is_far)) paste0(join(named[!is_far]), ", the column's ", only(sum(!is_far)))
	), collapse = ", or ")
}

.rule_coded_missing <- function(ctx) {
	coded <- .coded_values(ctx)
	if (!length(coded)) return(.no_findings())
	values <- isTRUE(ctx$values)
	rbindlist(lapply(names(coded), function(col) {
		found <- coded[[col]]
		codes <- found$codes
		several <- nrow(codes) > 1L
		rows <- sum(codes$rows)
		share <- rows / nrow(ctx$dt)
		## Codes are whole numbers; as integers they are printed in full
		evidence <- c(
			list(rows = rows, share = share),
			if (values) list(code = as.integer(codes$code)),
			if (several) list(code_rows = codes$rows),
			if (values) found[c("other_min", "other_max")]
		)
		## plot_histogram leaves out numbers with at most two values; plot_bar draws them
		few <- ctx$meta$n_unique[match(col, ctx$meta$name)] <= 2L
		.finding(
			"missing", "coded_missing", 0.75,
			paste0(col, " has ", .count(rows), " rows (", .pct(share), ") equal to ", .codes_words(found, values),
			       if (several) ": likely codes for missing, so check and set them" else ": likely a code for missing, so check and set it",
			       " to NA before using the column."),
			evidence, col,
			call = .finding_call(if (few) "plot_bar" else "plot_histogram", ctx, col)
		)
	}))
}

## Text

#' What a text says, whatever its case and spacing
#' @param x a character vector.
#' @return \code{x} in lower case, without outer spaces and with one space for each run of inner ones (non-breaking
#' ones too). Text that is not valid in its encoding is left as it is.
#' @noRd
.text_key <- function(x) {
	x <- enc2utf8(x)
	ok <- validUTF8(x)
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
#' @import data.table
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

#' Quote texts from the data
#' @param x a character vector.
#' @return each text in double quotes, on one line, cut to 40 characters.
#' @noRd
.quote_text <- function(x) {
	long <- nchar(x) > 40L
	x[long] <- paste0(substr(x[long], 1L, 40L), "...")
	encodeString(x, quote = "\"")
}

#' Call drawing a text column, when plot_bar keeps it
#'
#' As \code{.bar_call}, but a missing value counts as one of the categories, as \code{plot_bar} counts it.
#' @noRd
.text_call <- function(ctx, col) {
	i <- match(col, ctx$meta$name)
	.bar_call(ctx, col, ctx$meta$n_unique[i] + (ctx$meta$n_missing[i] > 0L))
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

.rule_text_missing <- function(ctx) {
	found <- Filter(nrow, .missing_texts(ctx))
	if (!length(found)) return(.no_findings())
	rbindlist(lapply(names(found), function(col) {
		t <- found[[col]]
		n <- sum(t$n)
		share <- n / nrow(ctx$dt)
		evidence <- list(rows = n, share = share)
		such <- ""
		if (isTRUE(ctx$values)) {
			evidence$texts <- .quote_text(t$value)
			such <- paste0(" such as ", paste(evidence$texts[seq_len(min(2L, nrow(t)))], collapse = " or "))
		}
		.finding(
			"missing", "text_missing", 0.7,
			paste0(col, " has ", .count(n), " rows (", .pct(share), ") holding text", such, " that may mean missing."),
			evidence, col, call = .text_call(ctx, col)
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
		id_like <- s$name[s$id_like]
		stats::setNames(lapply(names(values), function(col) {
			t <- values[[col]]
			if (col %in% id_like) return(t[0L])
			t[t$key %in% t$key[duplicated(t$key)]]
		}), names(values))
	})
}

.rule_spelling_variants <- function(ctx) {
	found <- Filter(nrow, .spelling_variants(ctx))
	if (!length(found)) return(.no_findings())
	rbindlist(lapply(names(found), function(col) {
		t <- found[[col]]
		groups <- length(unique(t$key))
		such <- ""
		if (isTRUE(ctx$values)) {
			## The group with the most rows, by its most common levels
			rows <- tapply(t$n, factor(t$key, unique(t$key)), sum)
			shown <- t$value[t$key == names(rows)[which.max(rows)]]
			shown <- .quote_text(shown[seq_len(min(3L, length(shown)))])
			such <- paste0(", such as ", paste(shown[-length(shown)], collapse = ", "), " and ", shown[length(shown)])
		}
		.finding(
			"categories", "spelling_variants", 0.7,
			paste0(col, " has ", .count(groups), " groups of levels that differ only in case or spacing", such, " (",
			       .count(sum(t$n)), if (groups > 1L) " rows in all" else " rows", "): merge them if they mean the same."),
			list(groups = groups, levels = nrow(t), rows = sum(t$n)), col, call = .text_call(ctx, col)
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
	rbindlist(lapply(names(n), function(col) {
		## No call: the plots leave infinite values out
		.finding(
			"distribution", "infinite_values", 0.8,
			paste0(col, " has ", .count(n[[col]]), " infinite values: its mean, correlations and pca cannot use them."),
			list(infinite = n[[col]], share = n[[col]] / nrow(ctx$dt)), col
		)
	}))
}
