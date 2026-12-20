#' Normalise input data
#'
#' Turn the input into a \link[data.table]{data.table} and remember how to give results back in the input's class.
#' Every exported function that takes data starts here, so they all accept and refuse the same inputs.
#' @param data input data.
#' @param plottable convert columns that plots and statistics cannot use as they are? See \code{.plottable}.
#' Functions returning the data leave it \code{FALSE}, so the user's columns keep their type.
#' @param vector_name name of the column a vector becomes.
#' @return a list with \code{dt}, the input as a data.table (a copy, unless the input already is a data.table),
#' and \code{restore}, a function setting the input's class on a result (the identity for data.table and matrix
#' input: results of a matrix are data.tables, #227).
#' @details A vector becomes one column named \code{data}, as \code{data.table()} names it after this argument;
#' that is the name every exported function has always shown for vector input (plot_correlation and plot_prcomp
#' have always called it \code{dt}).
#'
#' Stops when column names are duplicated (#227): columns are selected by name, so a duplicated name would
#' silently stand for its first column only.
#' @noRd
#' @import data.table
.as_dt <- function(data, plottable = FALSE, vector_name = "data") {
	if (is.data.table(data)) {
		out <- list(dt = data, restore = identity)
	} else {
		dt <- data.table(data)
		if (is.null(dim(data)) && !is.list(data) && !identical(vector_name, "data")) setnames(dt, vector_name)
		data_class <- class(data)
		out <- list(
			dt = dt,
			restore = if (is.matrix(data)) identity else function(x) {
				class(x) <- data_class
				x
			}
		)
	}
	dup <- unique(names(out$dt)[duplicated(names(out$dt))])
	if (length(dup)) stop("Column names must be unique: ", paste(dup, collapse = ", "), call. = FALSE)
	if (plottable) out$dt <- .plottable(out$dt)
	out
}

#' Make columns plottable
#'
#' Convert the columns plots and statistics cannot use as they are:
#' \itemize{
#'   \item{integer64 (as \code{data.table::fread} reads large integers) becomes double: data.table reshaping
#'   reinterprets the bits of other numeric columns molten with it (#219). Values beyond 2^53 lose precision, which
#'   plots and statistics do not need; bit64's warning about it is muffled. Without bit64 (needed to read the
#'   values) the column is left as it is.}
#'   \item{list columns (such as nested tibbles) become character, one deparsed value per row, as dummify labels
#'   them, so they can be counted as discrete features (#227). Missing values stay missing.}
#' }
#' @param dt input data.table.
#' @return \code{dt} when nothing needs converting; otherwise a new data.table sharing the other columns, so the
#' input is not modified.
#' @noRd
#' @import data.table
.plottable <- function(dt) {
	convert <- function(x) {
		if (is.list(x)) {
			chr <- as.character(x)
			chr[is.na(x)] <- NA_character_
			return(chr)
		}
		if (inherits(x, "integer64") && requireNamespace("bit64", quietly = TRUE)) return(suppressWarnings(as.double(x)))
		x
	}
	if (!any(vapply(dt, function(x) is.list(x) || inherits(x, "integer64"), TRUE))) return(dt)
	cols <- lapply(dt, convert)
	setDT(cols)
	cols
}

#' Find complete rows
#'
#' \link[stats]{complete.cases}, which refuses list columns: an element of a list column is missing when it is a
#' single \code{NA}, as \code{is.na} says (#227).
#' @param dt input data.table.
#' @return a logical vector, one element per row.
#' @noRd
#' @importFrom stats complete.cases
.complete_cases <- function(dt) {
	is_list <- vapply(dt, is.list, TRUE)
	if (!any(is_list)) return(complete.cases(dt))
	complete <- if (all(is_list)) rep(TRUE, nrow(dt)) else complete.cases(dt[, !is_list, with = FALSE])
	for (x in dt[, is_list, with = FALSE]) complete <- complete & !is.na(x)
	complete
}

#' Classify columns
#'
#' Describe each column in one pass: its kind, missing values and distinct values.
#' @param dt input data.table.
#' @param binary_as_factor treat numeric columns with at most two distinct values as discrete?
#' @param unique count distinct values? Skipping that pass is much faster on large character columns;
#' \code{n_unique}, \code{binary} and \code{constant} are then \code{NA} (\code{binary_as_factor} needs them).
#' @return a data.table with one row per column, in input order:
#' \itemize{
#'   \item{name: original column name}
#'   \item{kind: "all_missing" (every value missing, including no rows), "date" (Date), "datetime" (POSIXt),
#'   "continuous" (numeric) or "discrete" (anything else, and numeric columns with at most two distinct values
#'   when \code{binary_as_factor} is \code{TRUE})}
#'   \item{binary: exactly two distinct values?}
#'   \item{n_missing: number of missing values (\code{is.na})}
#'   \item{n_unique: number of distinct values other than \code{NA}; \code{NaN} counts as a value}
#'   \item{constant: exactly one distinct value?}
#' }
#' @noRd
#' @import data.table
.col_meta <- function(dt, binary_as_factor = FALSE, unique = TRUE) {
	if (binary_as_factor && !unique) stop("`binary_as_factor` needs `unique = TRUE`.")
	count_unique <- unique
	n_rows <- nrow(dt)
	cols <- lapply(dt, function(x) {
		n_missing <- sum(is.na(x))
		n_unique <- if (count_unique) {
			u <- base::unique(x)
			length(u) - (NA %in% u)
		} else {
			NA_integer_
		}
		kind <- if (n_missing == n_rows) {
			"all_missing"
		} else if (inherits(x, "Date")) {
			"date"
		} else if (inherits(x, "POSIXt")) {
			"datetime"
		} else if (is.numeric(x) && !(binary_as_factor && n_unique <= 2L)) {
			"continuous"
		} else {
			"discrete"
		}
		list(kind = kind, n_missing = as.integer(n_missing), n_unique = as.integer(n_unique))
	})
	n_unique <- vapply(cols, "[[", 0L, "n_unique", USE.NAMES = FALSE)
	data.table(
		name = names(dt),
		kind = vapply(cols, "[[", "", "kind", USE.NAMES = FALSE),
		binary = n_unique == 2L,
		n_missing = vapply(cols, "[[", 0L, "n_missing", USE.NAMES = FALSE),
		n_unique = n_unique,
		constant = n_unique == 1L
	)
}

#' Select column names by kind
#'
#' @param meta output of \code{.col_meta}.
#' @param kinds kinds of columns to keep.
#' @return a character vector of column names, in input order.
#' @noRd
.cols <- function(meta, kinds) meta$name[meta$kind %in% kinds]

#' Select columns by kind, as split_columns returns them
#'
#' Columns of the given kinds, with numeric columns after the others and names passed through
#' \code{make.names}: the order and names split_columns has always used, which the plots show.
#' @param dt input data.table.
#' @param meta output of \code{.col_meta(dt)}.
#' @param kinds kinds of columns to keep.
#' @return a data.table.
#' @noRd
#' @import data.table
.select_cols <- function(dt, meta, kinds) {
	ind <- which(meta$kind %in% kinds)
	is_num <- vapply(ind, function(j) is.numeric(dt[[j]]), TRUE)
	out <- dt[, c(ind[!is_num], ind[is_num]), with = FALSE]
	## Non-syntactic names are renamed (#222)
	setnames(out, make.names(names(out)))
	out
}

#' Dummify, keeping the numbers
#'
#' The numeric columns of \code{dummify(data)}, which correlation and principal component analyses use. A dummy
#' column can take the name of another column (a number \code{g_a} and a category \code{a} of \code{g}), so the
#' result is not checked for unique names as input data is.
#' @param data input data.table.
#' @param maxcat maximum categories allowed for each discrete feature.
#' @return a data.table.
#' @noRd
.dummified_numbers <- function(data, maxcat) {
	dummies <- dummify(data, maxcat = maxcat)
	.select_cols(dummies, .col_meta(dummies), "continuous")
}

#' Count categories
#'
#' Number of distinct values in each column, the way \code{maxcat} has always counted them:
#' \code{NA} and \code{NaN} are each one category (unlike \code{n_unique} in \code{.col_meta}).
#' @param dt input data.table.
#' @return a named numeric vector.
#' @noRd
.n_categories <- function(dt) vapply(dt, function(x) length(unique(x)), 0)

#' Drop date columns
#'
#' Columns that are not dates or date-times, including dates with every value missing.
#' @param dt input data.table.
#' @return a data.table.
#' @noRd
#' @import data.table
.drop_dates <- function(dt) dt[, !vapply(dt, .isDate, TRUE), with = FALSE]

#' Drop date columns, keeping column metadata in step
#'
#' \code{.drop_dates}, with the metadata of what is left. When there are no dates, the data and metadata are
#' returned as they are.
#' @param dt input data.table.
#' @param meta output of \code{.col_meta(dt)}.
#' @return a list with \code{dt} and \code{meta}.
#' @noRd
.drop_dates_meta <- function(dt, meta) {
	keep <- !vapply(dt, .isDate, TRUE)
	if (all(keep)) return(list(dt = dt, meta = meta))
	list(dt = dt[, keep, with = FALSE], meta = meta[keep])
}

#' Treat binary numbers as discrete
#'
#' Relabel numeric columns with at most two distinct values as discrete, giving the kinds
#' \code{.col_meta(dt, binary_as_factor = TRUE)} gives, from metadata computed without it.
#' @param meta output of \code{.col_meta}.
#' @return a modified copy of \code{meta}.
#' @noRd
#' @import data.table
.binary_as_discrete <- function(meta) {
	meta <- copy(meta)
	set(meta, i = which(meta$kind == "continuous" & meta$n_unique <= 2L), j = "kind", value = "discrete")
	meta
}
