#' Calculate page layout index
#'
#' Calculate column index on each page based on row and column counts
#' @param nrow number of rows per page
#' @param ncol number of columns per page
#' @param n number of features
#' @return a list containing column indices for each page
#' @noRd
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
#' @noRd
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
#' @noRd
.isDate <- function(x) inherits(x, c("Date", "POSIXt"))

#' Group a feature for breakdown
#'
#' Prepare the \code{by} feature for plots that break down distributions.
#' Numeric and date features are split into 5 equal ranges; other features are returned as is.
#' @param x input vector.
#' @return a factor for numeric and date features, otherwise \code{x}.
#' @noRd
#' @import ggplot2
.groupBy <- function(x) {
	if (is.numeric(x)) return(cut_interval(x, 5))
	if (!.isDate(x)) return(x)
	groups <- cut_interval(as.numeric(x), 5)
	breaks <- format(seq(min(x, na.rm = TRUE), max(x, na.rm = TRUE), length.out = 6))
	levels(groups) <- paste0(c("[", rep("(", 4)), breaks[-6], ",", breaks[-1], "]")
	groups
}

#' Create distribution pages
#'
#' Melt continuous and date features and lay them out in pages for distribution plots.
#' Numbers, dates and date-times are kept on separate pages so each page has one type of x axis.
#' @param data input data.table.
#' @param by feature name to be broken down by, or \code{NULL}.
#' @param binary_as_factor treat binary as categorical?
#' @param scale_x scale of x axis for continuous features.
#' @param nrow number of rows per page.
#' @param ncol number of columns per page.
#' @param parallel enable parallel?
#' @param FUN function to create a ggplot object from the melted data of one page.
#' @return a list containing \code{plot_list} and \code{page_layout} for \link{plotDataExplorer}.
#' @noRd
#' @import data.table
#' @import ggplot2
.distributionPages <- function(data, by, binary_as_factor, scale_x, nrow, ncol, parallel, FUN) {
	variable <- NULL
	meta <- .col_meta(data, binary_as_factor = binary_as_factor)
	continuous <- .select_cols(data, meta, "continuous")
	## Dates are selected by name, as they always have been (a duplicated name gives its first column, #227)
	discrete <- .select_cols(data, meta, c("discrete", "date", "datetime"))
	dates <- discrete[, names(discrete)[vapply(discrete, .isDate, TRUE)], with = FALSE]
	if (ncol(continuous) == 0 && ncol(dates) == 0) stop("No continuous or date features found!")
	## Group features by type: numbers, dates, date-times
	date_type <- vapply(dates, function(x) if (inherits(x, "Date")) "date" else "datetime", "")
	groups <- c(
		list(continuous),
		lapply(unique(date_type), function(type) dates[, names(date_type)[date_type == type], with = FALSE])
	)
	groups <- Filter(function(features) ncol(features) > 0, groups)
	## Melt each group
	if (is.null(by)) {
		melted <- lapply(groups, function(features) suppressWarnings(melt.data.table(features, measure.vars = names(features))))
	} else {
		by_feature <- data[[by]]
		if (is.null(by_feature)) stop(paste0("Feature \"", by, "\" not found!"))
		by_f <- .groupBy(by_feature)
		melted <- lapply(groups, function(features) {
			suppressWarnings(melt.data.table(data.table(features, "by_f" = by_f), id.vars = "by_f"))[variable != by]
		})
		melted <- Filter(function(dt) nrow(dt) > 0, melted)
		if (length(melted) == 0) stop("No continuous or date features found!")
	}
	## Create pages
	pages <- lapply(melted, function(dt) {
		feature_names <- unique(dt[["variable"]])
		layout <- .getPageLayout(nrow, ncol, length(feature_names))
		value <- dt[["value"]]
		x_scale <- if (inherits(value, "Date")) {
			scale_x_date()
		} else if (inherits(value, "POSIXt")) {
			scale_x_datetime()
		} else {
			do.call(paste0("scale_x_", scale_x), list())
		}
		plot_list <- .lapply(
			parallel = parallel,
			X = layout,
			FUN = function(x) FUN(dt[variable %in% feature_names[x]]) + x_scale
		)
		list(plot_list = plot_list, layout = layout)
	})
	page_layout <- unlist(lapply(pages, "[[", "layout"), recursive = FALSE)
	names(page_layout) <- paste("Page", seq_along(page_layout))
	plot_list <- unlist(lapply(pages, "[[", "plot_list"), recursive = FALSE)
	class(plot_list) <- c("multiple", class(plot_list))
	list(plot_list = plot_list, page_layout = page_layout)
}
