## Rules about bad values that look like good ones: codes and text that may stand for missing, levels spelled
## several ways and infinite values. They read every row, and quote data values only when ctx$values.

## Coded missing values

#' Find a code for missing in a column of numbers
#'
#' Only the column's least and greatest values are candidates, so most columns cost one pass.
#' @param x a numeric vector.
#' @return \code{NULL}, or a list with the \code{code}, its \code{rows}, the least and greatest of the other finite
#' values, \code{other_min} and \code{other_max}, and \code{far}: is it far from them, or only the one negative value?
#' A far code comes first. See \code{coded_missing} in \code{?agent_report}.
#' @noRd
.missing_code <- function(x) {
	th <- .agent_thresholds
	x <- as.numeric(x)
	x <- x[!is.na(x)]
	finite <- x[is.finite(x)]
	if (!length(finite)) return(NULL)
	ends <- range(finite)
	found <- NULL
	for (code in ends[ends %in% c(th$coded_missing, th$coded_scale)]) {
		other <- finite[finite != code]
		rows <- length(finite) - length(other)
		if (rows < th$coded_rows || !length(other)) next
		from <- min(other)
		to <- max(other)
		gap <- if (code < from) from - code else code - to
		if (code %in% th$coded_scale) {
			## -1 and 9 are often good values: a negative number among others, or the next step of a scale
			if (code < 0 && from < 0) next
			if (gap == 1 && all(other == round(other))) next
			## A label of -1 and 1
			if (code < 0 && from == 1 && to == 1) next
		}
		## Prices such as 9, 29 and 99
		if (code > 0 && mean(abs(other) %% 10 == 9) >= th$coded_price_share) next
		if (gap > max(to - from, th$coded_iqr * stats::IQR(other))) {
			return(list(code = code, rows = rows, other_min = from, other_max = to, far = TRUE))
		}
		## Among amounts to 250,000, -999 is not far, but it is the only negative value (-Inf would be another)
		if (code < 0 && code %in% th$coded_missing && !any(x < 0 & x != code)) {
			found <- list(code = code, rows = rows, other_min = from, other_max = to, far = FALSE)
		}
	}
	found
}

#' Codes for missing of every numeric column
#' @param ctx the report's context.
#' @return a data.table with a row per column that has one: \code{feature} and the fields of \code{.missing_code}.
#' @noRd
#' @import data.table
.coded_values <- function(ctx) {
	ctx$memo("coded_values", function() {
		features <- .cols(ctx$meta, "continuous")
		found <- lapply(features, function(f) .missing_code(ctx$dt[[f]]))
		has <- lengths(found) > 0L
		cbind(data.table(feature = features[has]), rbindlist(found[has]))
	})
}

.rule_coded_missing <- function(ctx) {
	t <- .coded_values(ctx)
	.per_row(t, function(i) {
		col <- t$feature[i]
		share <- t$rows[i] / nrow(ctx$dt)
		evidence <- list(rows = t$rows[i], share = share)
		if (isTRUE(ctx$values)) {
			evidence <- c(evidence, list(code = t$code[i], other_min = t$other_min[i], other_max = t$other_max[i]))
		}
		## plot_histogram leaves out numbers with at most two values; plot_bar draws them
		few <- ctx$meta$n_unique[match(col, ctx$meta$name)] <= 2L
		.finding(
			"missing", "coded_missing", 0.75,
			paste0(col, " has ", .count(t$rows[i]), " rows (", .pct(share), ") equal to ",
			       if (isTRUE(ctx$values)) .count(t$code[i]) else "one value",
			       if (t$far[i]) ", far from its other values" else ", the column's only negative value",
			       ": likely a code for missing, so check and set it to NA before using the column."),
			evidence, col,
			call = .finding_call(if (few) "plot_bar" else "plot_histogram", ctx, col)
		)
	})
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
