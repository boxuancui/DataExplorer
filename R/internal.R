#' Truncate category
#'
#' Output index and name for features that will be ignored
#' @param dt input data object.
#' @param maxcat maximum categories allowed for each discrete feature.
#' @return a named vector containing number of categories for to-be-ignored features.
#' @keywords internal
#' @import data.table
.ignoreCat <- function(dt, maxcat) {
	if (!is.data.table(dt)) dt <- data.table(dt)
	n_cat <- vapply(dt, function(x) {length(unique(x))}, 0)
	n_cat[which(n_cat > maxcat)]
}

#' Get all missing columns
#'
#' Get number of columns with all values missing
#' @param dt input data object.
#' @return a named logical vector indicating if a column has only missing values.
#' @keywords internal
#' @import data.table
.getAllMissing <- function(dt) {
	if (!is.data.table(dt)) dt <- data.table(dt)
	vapply(dt, function(x) sum(is.na(x)) == length(x), TRUE)
}

#' Calculate page layout index
#'
#' Calculate column index on each page based on row and column counts
#' @param nrow number of rows per page
#' @param ncol number of columns per page
#' @param n number of features
#' @return a list containing column indices for each page
#' @keywords internal
#' @importFrom stats setNames
.getPageLayout <- function(nrow, ncol, n) {
	pp <- nrow * ncol
	pages <- ceiling(n / pp)
	lapply(setNames(seq.int(pages), paste("Page", seq.int(pages))), function(pg) {
		seq.int(from = pp * (pg - 1L) + 1L, to = min(n, pp * pg))
	})
}

#' Parallelization
#'
#' Parallelize jobs based on condition
#' @param parallel enable parallel?
#' @param X a vector (atomic or list) or an expression object
#' @param FUN the function to be applied to each element of X
#' @return list of output from input
#' @keywords internal
#' @importFrom parallel detectCores
#' @importFrom parallel mclapply
.lapply <- function(parallel, X, FUN) {
	if (parallel) {
		mclapply(
			X = X,
			FUN = FUN,
			mc.preschedule = TRUE,
			mc.silent = TRUE,
			mc.cores = max(1L, detectCores() - 1L)
		)
	} else {
		lapply(X = X, FUN = FUN)
	}
}

#' Detect date features
#'
#' Check if a feature is a date or date-time
#' @param x input vector.
#' @return \code{TRUE} if \code{x} is a \code{Date} or \code{POSIXt} object.
#' @keywords internal
.isDate <- function(x) inherits(x, c("Date", "POSIXt"))

#' Group a feature for breakdown
#'
#' Prepare the \code{by} feature for plots that break down distributions.
#' Numeric and date features are split into 5 equal ranges; other features are returned as is.
#' @param x input vector.
#' @return a factor for numeric and date features, otherwise \code{x}.
#' @keywords internal
#' @import ggplot2
.groupBy <- function(x) {
	if (is.numeric(x)) return(cut_interval(x, 5))
	if (!.isDate(x)) return(x)
	groups <- cut_interval(as.numeric(x), 5)
	breaks <- format(seq(min(x, na.rm = TRUE), max(x, na.rm = TRUE), length.out = 6))
	levels(groups) <- paste0(c("[", rep("(", 4)), breaks[-6], ",", breaks[-1], "]")
	groups
}
