#' Normalise input data
#'
#' Turn the input into a \link[data.table]{data.table} and remember how to give results back in the input's type.
#' Every exported function that takes a data frame starts here (except plot_str, which also takes nested lists and
#' dedupes their names itself), so they all accept and refuse the same inputs.
#' @param data input data.
#' @param plottable convert columns that plots and statistics cannot use as they are? See \code{.plottable}.
#' Functions returning the data leave it \code{FALSE}, so the user's columns keep their type.
#' @param vector_name name of the column a vector becomes.
#' @param unique_names stop when column names are duplicated? See details.
#' @return a list with
#' \itemize{
#'   \item{dt: the input as a data.table (a copy, unless the input already is a data.table).}
#'   \item{restore: a function giving the data back in the input's type: a data.table for a data.table, a matrix or
#'   a table (#227, #251), the input's class for a data frame, and a vector for a vector (see details).}
#'   \item{table: a function giving a summary (such as \code{introduce}'s) as a table: a data.table for a
#'   data.table, a matrix or a table, the input's class for a data frame, and a data.frame for anything else.}
#' }
#' @details A vector becomes one column named \code{data}, as \code{data.table()} names it after this argument;
#' that is the name every exported function has always shown for vector input (plot_correlation and plot_prcomp
#' have always called it \code{dt}). A list is a vector too: one list column, whose elements are its values. A
#' POSIXlt vector, which is a list of date-time components, is one column of POSIXct.
#'
#' Data from a vector comes back as a vector (#244): its one column, with the input's names, and as POSIXlt again
#' for POSIXlt input. With no column left (\code{drop_columns}), it is an empty vector of the input's type; with
#' several columns made from it (\code{dummify}), a matrix, as \code{model.matrix} gives, with the names as row
#' names. A one-dimensional array (other than a table) is a vector, given back without its dim attribute.
#'
#' A table of any dimension is read as a matrix is (#251): by data.table, as one row per cell with a count column
#' \code{N}, and results are data.tables. \code{NULL} stops: there is nothing to explore (#251). So does any other array of
#' more than two dimensions.
#'
#' Stops when column names are duplicated (#227): columns are selected by name, so a duplicated name would
#' silently stand for its first column only. drop_columns, update_columns and set_missing pass
#' \code{unique_names = FALSE}: they work by position or in place, so they can repair such data.
#' @noRd
.as_dt <- function(data, plottable = FALSE, vector_name = "data", unique_names = TRUE) {
	.check_not_null(data)
	if (length(dim(data)) > 2L && !is.table(data)) {
		stop("`data` has ", length(dim(data)), " dimensions: give a data frame, a matrix or a vector.", call. = FALSE)
	}
	## A one-dimensional array is a vector with a dim attribute; a table keeps data.table's reading of it (counts)
	if (length(dim(data)) == 1L && !is.table(data)) data <- stats::setNames(as.vector(data), dimnames(data)[[1L]])
	if (is.data.table(data) || is.matrix(data) || is.table(data)) {
		## A matrix gives data.tables back (#227), and so does a table of any dimension (#251)
		out <- list(dt = if (is.data.table(data)) data else data.table(data), restore = identity, table = identity)
	} else if (is.null(dim(data)) && !is.data.frame(data)) {
		## A vector, including a list (one list column) and POSIXlt (a list, but one date-time per element)
		dt <- data.table(if (inherits(data, "POSIXlt")) as.POSIXct(data) else data)
		setnames(dt, vector_name)
		out <- list(dt = dt, restore = function(x) .as_vector(x, data, vector_name), table = as.data.frame)
	} else {
		## Without the groups, whose rows are no longer known (#353)
		data_class <- setdiff(class(data), c("grouped_df", "rowwise_df"))
		restore <- function(x) {
			class(x) <- data_class
			x
		}
		out <- list(dt = data.table(data), restore = restore, table = restore)
	}
	if (unique_names) {
		dup <- unique(names(out$dt)[duplicated(names(out$dt))])
		if (length(dup)) stop("Column names must be unique: ", paste(dup, collapse = ", "), call. = FALSE)
	}
	if (plottable) out$dt <- .plottable(out$dt)
	out
}

#' Stop for NULL data
#'
#' The message every exported function that takes \code{data} gives for \code{NULL} (#251).
#' @param data input data.
#' @noRd
.check_not_null <- function(data) {
	if (is.null(data)) stop("`data` is NULL: there is nothing to explore.", call. = FALSE)
	invisible(data)
}

#' Stop for columns that are not there
#'
#' The error \code{update_columns} has always given, shared with group_category and the \code{by} and \code{with}
#' checks (#251).
#' @param unknown names or positions that are not columns.
#' @noRd
.stop_unknown_columns <- function(unknown) {
	stop("Column(s) not found: ", paste(unknown, collapse = ", "), call. = FALSE)
}

#' Check that \code{by} or \code{with} is one column
#'
#' Plot functions check this before anything else, so a wrong value gives one of these messages and no note first
#' (#251). It is a user error, not a \code{dataexplorer_skip}. A column is given by name (a factor is read as its
#' label) or by position: a whole number from 1 to the number of columns, as several plot functions have always
#' taken it, becomes that column's name. A name that was not valid UTF-8 may be given as it was or as \code{.plottable}
#' made it, and any other also in its \code{make.names} form (see \code{.match_syntactic}).
#' @param dt input data.table.
#' @param x value of the argument.
#' @param arg name of the argument, for the message.
#' @return the column's name; \code{NULL} for \code{NULL}.
#' @noRd
.check_column <- function(dt, x, arg) {
	if (is.null(x)) return(NULL)
	if (is.factor(x)) x <- as.character(x)
	if (!(is.character(x) || is.numeric(x)) || length(x) != 1L || is.na(x)) {
		stop("`", arg, "` must be one column name.", call. = FALSE)
	}
	if (is.numeric(x)) {
		if (!(x >= 1 && x <= ncol(dt) && x == round(x))) stop("`", arg, "` is not a column: ", format(x), call. = FALSE)
		return(names(dt)[x])
	}
	i <- match(x, attr(dt, "given_names", exact = TRUE))
	if (!is.na(i)) return(names(dt)[i])
	if (!(x %in% names(dt))) x <- .valid_text(x)
	if (x %in% names(dt)) return(x)
	i <- .match_syntactic(x, names(dt))
	if (is.na(i)) stop("`", arg, "` is not a column: ", x, call. = FALSE)
	names(dt)[i]
}

#' Give data back as a vector
#'
#' See \code{.as_dt} (#244).
#' @param x data.table made from \code{data}.
#' @param data the input vector.
#' @param name name of the column \code{data} became.
#' @return the column \code{name} as a vector of the input's type, an empty vector of that type when \code{x} has no
#' columns, or a matrix when \code{x} has other columns (with the input's names as row names).
#' @noRd
.as_vector <- function(x, data, name) {
	if (ncol(x) == 0L) return(data[0L])
	if (!identical(names(x), name)) {
		out <- as.matrix(x)
		if (!is.null(names(data)) && nrow(out) == length(data)) rownames(out) <- names(data)
		return(out)
	}
	out <- x[[1L]]
	if (inherits(data, "POSIXlt")) out <- as.POSIXlt(out)
	if (!is.null(names(data)) && length(out) == length(data)) names(out) <- names(data)
	out
}

#' Make columns plottable
#'
#' Convert the columns plots and statistics cannot use as they are:
#' \itemize{
#'   \item{columns with value labels (haven's) become their plain values, see \code{.plain_values} (#313).}
#'   \item{integer64 (as \code{data.table::fread} reads large integers) becomes double: data.table reshaping
#'   reinterprets the bits of other numeric columns molten with it (#219). Values beyond 2^53 lose precision, which
#'   plots and statistics do not need; bit64's warning about it is muffled. Without bit64 (needed to read the
#'   values) the column is left as it is.}
#'   \item{list columns (such as nested tibbles) become character, one deparsed value per row, as dummify labels
#'   them, so they can be counted as discrete features (#227). Missing values stay missing.}
#'   \item{complex and raw columns, which data.table cannot reshape, become character (#353).}
#'   \item{text and column names that are not valid UTF-8 are made so, see \code{.valid_text} (#307) and \code{.valid_names}.}
#' }
#' @param dt input data.table.
#' @return \code{dt} when nothing needs converting; otherwise a new data.table sharing the other columns, so the
#' input is not modified. It has an attribute \code{given_names}, the names as they were, when some were not valid,
#' \code{invalid_text}, the rows of each column whose text was not, \code{labelled}, the class of each column with
#' value labels (or another class of vctrs), and \code{integer64}, \code{TRUE} for each such column, when there are any.
#' @noRd
.plottable <- function(dt) {
	convert <- function(x) {
		if (is.list(x)) {
			chr <- as.character(x)
			chr[is.na(x)] <- NA_character_
			return(chr)
		}
		if (inherits(x, "integer64") && requireNamespace("bit64", quietly = TRUE)) return(suppressWarnings(as.double(x)))
		if (is.complex(x) || is.raw(x)) return(as.character(x))
		.plain_values(x)
	}
	unusable <- vapply(dt, function(x) is.list(x) || is.complex(x) || is.raw(x) || inherits(x, c("integer64", "haven_labelled", "vctrs_vctr")), TRUE)
	cols <- lapply(dt, function(x) x)
	if (any(unusable)) cols[unusable] <- lapply(cols[unusable], convert)
	valid <- vapply(cols, function(x) {
		if (is.factor(x)) x <- levels(x)
		!is.character(x) || all(.is_valid_text(x))
	}, TRUE)
	given <- names(dt)
	valid_names <- all(.is_valid_name(given))
	if (!any(unusable) && all(valid) && valid_names) return(dt)
	if (!valid_names) names(cols) <- .valid_names(given)
	invalid <- vapply(cols[!valid], .invalid_rows, 0L)
	if (!all(valid)) cols[!valid] <- lapply(cols[!valid], .valid_text)
	setDT(cols)
	if (!valid_names) setattr(cols, "given_names", given)
	labelled <- vapply(dt, function(x) {
		if (inherits(x, "haven_labelled")) return("haven_labelled")
		if (inherits(x, "vctrs_vctr") && !is.list(x)) "vctrs_vctr" else ""
	}, "")
	names(labelled) <- names(cols)
	if (any(nzchar(labelled))) setattr(cols, "labelled", labelled[nzchar(labelled)])
	if (any(invalid > 0L)) setattr(cols, "invalid_text", invalid[invalid > 0L])
	integer64 <- vapply(dt, inherits, TRUE, "integer64")
	names(integer64) <- names(cols)
	if (any(integer64)) setattr(cols, "integer64", integer64[integer64])
	cols
}

#' Read a column with value labels by its plain values
#'
#' haven gives columns read from SPSS, Stata and SAS files a class of the vctrs package, whose methods refuse
#' conversions that plots and statistics need, and those of haven, once it is loaded, count SPSS's user-defined missing
#' values as missing. So the values are read as they are stored, without either package (#313). Other columns of that
#' kind are read in the same way.
#' @param x a column.
#' @return \code{x} without its class and attributes when it has such a class; dates and times stay what they are. A
#' list, and any other column, is returned as it is.
#' @noRd
.plain_values <- function(x) {
	if (!inherits(x, c("haven_labelled", "vctrs_vctr")) || is.list(x)) return(x)
	kept <- list(tzone = attr(x, "tzone", exact = TRUE), units = attr(x, "units", exact = TRUE))
	class <- intersect(oldClass(x), c("IDate", "Date", "POSIXct", "POSIXt", "hms", "difftime"))
	attributes(x) <- NULL
	if (length(class)) attributes(x) <- c(kept[lengths(kept) > 0L], list(class = class))
	x
}

#' Find missing values
#'
#' \code{is.na}, also for integer64 columns: their missing value is a bit pattern only bit64's \code{is.na} method
#' knows, and that method is only registered once bit64 is loaded (data read back with \code{readRDS} does not load
#' it), so bit64 is loaded first when it is installed (#219).
#' @param x a vector or list.
#' @return a logical vector.
#' @noRd
.is_na <- function(x) {
	if (inherits(x, "integer64")) requireNamespace("bit64", quietly = TRUE)
	is.na(x)
}

#' Find complete rows
#'
#' \link[stats]{complete.cases}, which refuses list and raw columns and does not see missing integer64 values: an element
#' of those columns is missing when \code{.is_na} says so (#227, #219, #353). An element of a list column is missing when
#' it is a single \code{NA}.
#' @param dt input data.table.
#' @return a logical vector, one element per row.
#' @noRd
.complete_cases <- function(dt) {
	special <- vapply(dt, function(x) is.list(x) || is.raw(x) || inherits(x, "integer64"), TRUE)
	if (!any(special)) return(complete.cases(dt))
	complete <- if (all(special)) rep(TRUE, nrow(dt)) else complete.cases(dt[, !special, with = FALSE])
	for (x in dt[, special, with = FALSE]) complete <- complete & !.is_na(x)
	complete
}

#' Classify columns
#'
#' Describe each column in one pass: its kind, missing values and distinct values.
#' @param dt input data.table.
#' @param binary_as_factor treat numeric columns with at most two distinct values as discrete?
#' @param unique count distinct values? Skipping that pass is much faster on large character columns;
#' \code{n_unique} and \code{constant} are then \code{NA} (\code{binary_as_factor} needs them).
#' @return a data.table with one row per column, in input order:
#' \itemize{
#'   \item{name: original column name}
#'   \item{kind: "all_missing" (every value missing, including no rows), "date" (Date), "datetime" (POSIXt),
#'   "continuous" (numeric) or "discrete" (anything else, and numeric columns with at most two distinct values
#'   when \code{binary_as_factor} is \code{TRUE})}
#'   \item{n_missing: number of missing values (\code{is.na}; see \code{.is_na} for integer64)}
#'   \item{n_unique: number of distinct values other than \code{NA}; \code{NaN} counts as a value}
#'   \item{constant: exactly one distinct value?}
#' }
#' @noRd
.col_meta <- function(dt, binary_as_factor = FALSE, unique = TRUE) {
	if (binary_as_factor && !unique) stop("`binary_as_factor` needs `unique = TRUE`.")
	count_unique <- unique
	n_rows <- nrow(dt)
	cols <- lapply(dt, function(x) {
		x <- .plain_values(x)
		## .is_na loads bit64 for integer64 columns, so unique() below also uses its method (#219)
		n_missing <- sum(.is_na(x))
		n_unique <- if (count_unique) {
			u <- base::unique(x)
			length(u) - (if (inherits(u, "integer64")) any(.is_na(u)) else NA %in% u)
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

#' Select columns by kind
#'
#' Columns of the given kinds, with numeric columns after the others: the order split_columns has always used,
#' which the plots show. Names are kept as they are, so they match \code{by}, \code{with} and \code{select}
#' (#222); only split_columns passes them through \code{make.names}.
#' @param dt input data.table.
#' @param meta output of \code{.col_meta(dt)}.
#' @param kinds kinds of columns to keep.
#' @return a data.table.
#' @noRd
.select_cols <- function(dt, meta, kinds) {
	ind <- which(meta$kind %in% kinds)
	is_num <- vapply(ind, function(j) is.numeric(dt[[j]]), TRUE)
	dt[, c(ind[!is_num], ind[is_num]), with = FALSE]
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
.binary_as_discrete <- function(meta) {
	meta <- copy(meta)
	set(meta, i = which(meta$kind == "continuous" & meta$n_unique <= 2L), j = "kind", value = "discrete")
	meta
}
