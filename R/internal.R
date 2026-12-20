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
#' A numeric or date feature with one value is one group, labelled like a range: \code{[2.5,2.5]} (#226).
#' @param x input vector.
#' @return a factor for numeric and date features, otherwise \code{x}.
#' @noRd
#' @import ggplot2
.groupBy <- function(x) {
	if (!is.numeric(x) && !.isDate(x)) return(x)
	values <- x[!is.na(x)]
	if (length(values) && all(values == values[1L])) {
		## cut_interval stops on a range of zero width ("'breaks' are not unique")
		## Numbers are formatted as cut_interval does, with 3 significant digits (#251)
		value <- if (is.numeric(x)) formatC(as.numeric(values[1L]), digits = 3, width = 1) else format(values[1L])
		label <- paste0("[", value, ",", value, "]")
		return(factor(ifelse(is.na(x), NA_character_, label), levels = label))
	}
	if (is.numeric(x)) return(cut_interval(x, 5))
	groups <- cut_interval(as.numeric(x), 5)
	breaks <- format(seq(min(x, na.rm = TRUE), max(x, na.rm = TRUE), length.out = 6))
	levels(groups) <- paste0(c("[", rep("(", 4)), breaks[-6], ",", breaks[-1], "]")
	groups
}

#' Create distribution pages
#'
#' Lay the melted groups of \code{.stats_distribution} out in pages for distribution plots.
#' Each group (numbers, dates, date-times) has its own pages, so each page has one type of x axis.
#' @param groups the \code{groups} table of \code{.stats_distribution}.
#' @param scale_x scale of x axis for continuous features.
#' @param nrow number of rows per page.
#' @param ncol number of columns per page.
#' @param FUN function to create a ggplot object from the melted data of one page.
#' @return a list containing \code{plots} and \code{layout} for \code{.present_pages}.
#' @noRd
#' @import ggplot2
.distributionPages <- function(groups, scale_x, nrow, ncol, FUN) {
	pages <- lapply(unname(groups), function(dt) {
		value <- dt[["value"]]
		x_scale <- if (inherits(value, "Date")) {
			scale_x_date()
		} else if (inherits(value, "POSIXt")) {
			scale_x_datetime()
		} else {
			do.call(paste0("scale_x_", scale_x), list())
		}
		.paginate(unique(dt[["variable"]]), nrow, ncol, function(features) FUN(.page_rows(dt, features)) + x_scale)
	})
	layout <- unlist(lapply(pages, "[[", "layout"), recursive = FALSE)
	names(layout) <- paste("Page", seq_along(layout))
	list(plots = unlist(lapply(pages, "[[", "plots"), recursive = FALSE), layout = layout)
}
