#' Normalise input data
#'
#' Turn the input into a \link[data.table]{data.table} and remember how to give results back in the input's class.
#' @param data input data.
#' @param integer64_as_double convert \code{integer64} columns (as \code{data.table::fread} reads large integers)
#' to double? Plots and statistics need this: data.table reshaping reinterprets the bits of other numeric columns
#' molten with them (#219). Functions returning the data leave it \code{FALSE}, so the user's columns keep their type.
#' @return a list with \code{dt}, the input as a data.table (a copy, unless the input already is a data.table),
#' and \code{restore}, a function setting the input's class on a result (the identity for data.table input).
#' @details A vector becomes one column named \code{data}, as \code{data.table()} names it after this argument;
#' that is the name every exported function has always shown for vector input.
#' @noRd
#' @import data.table
.as_dt <- function(data, integer64_as_double = FALSE) {
	if (is.data.table(data)) {
		out <- list(dt = data, restore = identity)
	} else {
		data_class <- class(data)
		out <- list(
			dt = data.table(data),
			restore = function(x) {
				class(x) <- data_class
				x
			}
		)
	}
	if (integer64_as_double) out$dt <- .integer64_as_double(out$dt)
	out
}

#' Convert integer64 columns to double
#'
#' Values beyond 2^53 lose precision, which plots and statistics do not need; bit64's warning about it is muffled.
#' Without bit64 (needed to read the values) the data is returned as it is.
#' @param dt input data.table.
#' @return \code{dt} when it has no integer64 columns; otherwise a new data.table sharing the other columns, so the
#' input is not modified.
#' @noRd
#' @import data.table
.integer64_as_double <- function(dt) {
	if (!any(vapply(dt, inherits, TRUE, what = "integer64")) || !requireNamespace("bit64", quietly = TRUE)) return(dt)
	cols <- lapply(dt, function(x) if (inherits(x, "integer64")) suppressWarnings(as.double(x)) else x)
	setDT(cols)
	cols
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
#' Columns are selected by name, as they always have been, so a duplicated name keeps only its first column (#227).
#' @param dt input data; anything else than a data.table is converted (a vector becomes column \code{dt}).
#' @return a data.table.
#' @noRd
#' @import data.table
.drop_dates <- function(dt) {
	if (!is.data.table(dt)) dt <- data.table(dt)
	dt[, setdiff(names(dt), names(dt)[vapply(dt, .isDate, TRUE)]), with = FALSE]
}

#' Does dropping dates change the data?
#'
#' \code{TRUE} when \code{.drop_dates} would change \code{dt}: it has date or date-time columns (including
#' all-missing ones, which \code{.col_meta} calls "all_missing"), or duplicated names.
#' @param dt input data.table.
#' @noRd
.has_dates <- function(dt) anyDuplicated(names(dt)) > 0 || any(vapply(dt, .isDate, TRUE))

#' Drop date columns, keeping column metadata in step
#'
#' \code{.drop_dates}, with the metadata of what is left. When there are no dates and no duplicated names,
#' the data and metadata are returned as they are, so metadata is not computed twice.
#' @param dt input data.table.
#' @param meta output of \code{.col_meta(dt)}.
#' @return a list with \code{dt} and \code{meta}.
#' @noRd
.drop_dates_meta <- function(dt, meta) {
	if (!.has_dates(dt)) return(list(dt = dt, meta = meta))
	dt <- .drop_dates(dt)
	list(dt = dt, meta = .col_meta(dt))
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
