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
#' The ranges cover the finite values, and infinite ones are in no group, unless there are fewer than two distinct
#' finite values: then each distinct value is a group (#294). Without any value, every row is in the group of missing values.
#' @param x input vector.
#' @return a factor for numeric and date features, otherwise \code{x}.
#' @noRd
.groupBy <- function(x) {
	if (!is.numeric(x) && !.isDate(x)) return(x)
	values <- x[!is.na(x)]
	if (!length(values)) return(factor(rep(NA, length(x))))
	finite <- values[is.finite(as.numeric(values))]
	few_finite <- length(finite) < length(values) && length(unique(finite)) < 2L
	if (all(values == values[1L]) || few_finite) {
		## cut_interval stops on a range of zero width ("'breaks' are not unique") and without finite values
		groups <- sort(unique(values))
		## Numbers are formatted as cut_interval does, with 3 significant digits (#251)
		value <- if (is.numeric(x)) {
			trimws(formatC(as.numeric(groups), digits = 3, width = 1))
		} else {
			vapply(seq_along(groups), function(i) format(groups[i]), "")
		}
		labels <- paste0("[", value, ",", value, "]")
		return(factor(labels[match(x, groups)], levels = labels))
	}
	if (is.numeric(x)) return(cut_interval(x, 5))
	groups <- cut_interval(as.numeric(x), 5)
	breaks <- format(seq(min(finite), max(finite), length.out = 6))
	levels(groups) <- paste0(c("[", rep("(", 4)), breaks[-6], ",", breaks[-1], "]")
	groups
}

#' Names for columns the code adds next to the user's
#'
#' \code{names}, each changed only if it is in \code{taken}, so that the code's columns never clash with the user's (#304).
#' @param taken column names of the user's that the columns will sit next to, or \code{NULL}.
#' @param names usual names of the columns.
#' @return a character vector named \code{names}.
#' @noRd
.unused_names <- function(taken, names) {
	setNames(vapply(names, function(name) make.unique(c(taken, name))[length(taken) + 1L], ""), names)
}

#' Arguments of a geom, with defaults for those not given
#' @param args a list of arguments, some of which may have no name.
#' @param defaults a named list.
#' @return \code{defaults} that \code{args} does not name, followed by \code{args}.
#' @noRd
.with_defaults <- function(args, defaults) c(defaults[setdiff(names(defaults), names(args))], args)

#' Melt features next to the groups of \code{by}
#'
#' @param features data.table of features to melt.
#' @param groups values of the grouped \code{by} feature.
#' @param name name of the column holding \code{groups} in the result.
#' @return a long data.table of \code{name}, \code{variable} and \code{value}.
#' @noRd
.melt_by <- function(features, groups, name) {
	## A feature may be called `name`, and melting would then take it for the groups (#304)
	id <- .unused_names(names(features), name)[[1L]]
	dt <- copy(features)
	set(dt, j = id, value = groups)
	long <- suppressWarnings(melt.data.table(dt, id.vars = id))
	setnames(long, id, name)
	long
}

#' Rows a plot is drawn from
#'
#' @param data input data.table.
#' @param sampled_rows number of rows to draw; all rows are kept when there are no more.
#' @return \code{data}, or a random sample of its rows.
#' @noRd
.sample_plot_rows <- function(data, sampled_rows) {
	if (sampled_rows >= nrow(data)) return(data)
	## Drawn outside `[`, where a column called `data` or `sampled_rows` would be read instead (#304)
	rows <- sample.int(nrow(data), sampled_rows)
	data[rows]
}

#' Create distribution pages
#'
#' Lay the melted groups of \code{.stats_distribution} out in pages for distribution plots.
#' Each group (numbers, dates, date-times) has its own pages, so each page has one type of x axis.
#' Numbers so large that the edges of their bins would be infinite, which stops ggplot2, are left out with a warning (#353).
#' @param groups the \code{groups} table of \code{.stats_distribution}.
#' @param scale_x scale of x axis for continuous features.
#' @param nrow number of rows per page.
#' @param ncol number of columns per page.
#' @param FUN function to create a ggplot object from the melted data of one page.
#' @return a list containing \code{plots} and \code{layout} for \code{.present_pages}.
#' @noRd
.distributionPages <- function(groups, scale_x, nrow, ncol, FUN) {
	pages <- lapply(unname(groups), function(dt) {
		value <- dt[["value"]]
		x_scale <- if (inherits(value, "Date")) {
			scale_x_date()
		} else if (inherits(value, "POSIXt")) {
			scale_x_datetime()
		} else {
			large <- if (scale_x == "continuous") which(is.finite(value) & abs(value) > 1e307)
			if (length(large)) {
				warning("Values beyond 1e+307 are too large to draw and are left out: ",
				        toString(unique(dt[["variable"]][large])), call. = FALSE)
				dt <- copy(dt)
				set(dt, i = large, j = "value", value = NA)
			}
			do.call(paste0("scale_x_", scale_x), list())
		}
		.paginate(unique(dt[["variable"]]), nrow, ncol, function(features) FUN(.page_rows(dt, features)) + x_scale)
	})
	layout <- unlist(lapply(pages, "[[", "layout"), recursive = FALSE)
	names(layout) <- paste("Page", seq_along(layout))
	list(plots = unlist(lapply(pages, "[[", "plots"), recursive = FALSE), layout = layout)
}
