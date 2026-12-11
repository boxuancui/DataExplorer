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

#' Get date feature names
#'
#' Find features that are dates or date-times
#' @param dt input data object.
#' @return a character vector of feature names.
#' @keywords internal
.dateNames <- function(dt) names(dt)[vapply(dt, .isDate, TRUE)]

#' Drop date features
#'
#' Remove dates and date-times from features that are treated as categories
#' @param dt input data object.
#' @return \code{dt} without date features.
#' @keywords internal
#' @import data.table
.dropDates <- function(dt) {
	if (!is.data.table(dt)) dt <- data.table(dt)
	dt[, setdiff(names(dt), .dateNames(dt)), with = FALSE]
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
#' @keywords internal
#' @import data.table
#' @import ggplot2
.distributionPages <- function(data, by, binary_as_factor, scale_x, nrow, ncol, parallel, FUN) {
	variable <- NULL
	split_data <- split_columns(data, binary_as_factor = binary_as_factor)
	dates <- split_data$discrete[, .dateNames(split_data$discrete), with = FALSE]
	if (split_data$num_continuous == 0 && ncol(dates) == 0) stop("No continuous or date features found!")
	## Group features by type: numbers, dates, date-times
	date_type <- vapply(dates, function(x) if (inherits(x, "Date")) "date" else "datetime", "")
	groups <- c(
		list(split_data$continuous),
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
