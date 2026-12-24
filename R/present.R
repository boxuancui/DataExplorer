#' Calculate page layout
#'
#' Split feature indices into pages of \code{nrow * ncol} features.
#' @param nrow number of rows per page.
#' @param ncol number of columns per page.
#' @param n number of features.
#' @return a list of integer feature indices, named "Page 1", "Page 2", ...; an empty list when \code{n} is 0.
#' @noRd
#' @importFrom stats setNames
.page_layout <- function(nrow, ncol, n) {
	if (n == 0) return(list())
	pp <- nrow * ncol
	pages <- ceiling(n / pp)
	lapply(setNames(seq.int(pages), paste("Page", seq.int(pages))), function(pg) {
		seq.int(from = pp * (pg - 1L) + 1L, to = min(n, pp * pg))
	})
}

#' Build pages of plots
#'
#' Lay features out in pages and build one ggplot per page.
#' @param features features to plot, in page order.
#' @param nrow number of rows per page.
#' @param ncol number of columns per page.
#' @param build_page function taking the features of one page and returning a ggplot object.
#' @return a list containing \code{plots} (one ggplot per page) and \code{layout} (the feature indices of each page).
#' @details Callers stop with a clear message when no feature is left to plot (#226), so having none here means one forgot (#251): it is a skip, not an internal error.
#' @noRd
.paginate <- function(features, nrow, ncol, build_page) {
	if (length(features) == 0) .stats_skip("No features left to plot.")
	layout <- .page_layout(nrow, ncol, length(features))
	list(plots = lapply(layout, function(i) build_page(features[i])), layout = layout)
}

#' Rows of one page
#'
#' Select the rows of long data whose \code{variable} (or \code{column}) is one of the page's features.
#' The rows are computed outside \code{[}, so data.table never reads \code{features} as a column of the same name.
#' @param dt long data.table.
#' @param features features of the page.
#' @param column name of the column of \code{dt} holding the features.
#' @return the matching rows of \code{dt}.
#' @noRd
.page_rows <- function(dt, features, column = "variable") {
	rows <- dt[[column]] %in% features
	dt[rows]
}

#' Present pages of plots
#'
#' Facet, title and theme each page, then draw it (or convert it to plotly).
#' @param plots list of ggplot objects, one per page.
#' @param layout a list of page indices with associated plot indices.
#' @param facet_wrap_args a list of other arguments to \link[ggplot2]{facet_wrap}.
#' @param title plot title.
#' @param ggtheme complete ggplot2 themes.
#' @param theme_config a list of configurations to be passed to \link[ggplot2]{theme}.
#' @param plotly convert to interactive plotly objects?
#' @return invisibly return the ggplot objects named "page_1", "page_2", ...,
#' or a \code{tagList} of plotly objects for plotly in knitr.
#' @noRd
#' @import ggplot2
#' @importFrom stats setNames
#' @importFrom utils capture.output
.present_pages <- function(plots, layout, facet_wrap_args = list(), title, ggtheme, theme_config, plotly = FALSE) {
	n <- length(layout)
	plot_list <- lapply(setNames(seq.int(n), paste0("page_", seq.int(n))), function(i) {
		plots[[i]] +
			do.call("facet_wrap", facet_wrap_args) +
			labs(title = title, caption = ifelse(n > 1, names(layout)[i], "")) +
			ggtitle(title) +
			eval(ggtheme) +
			do.call(theme, theme_config)
	})
	if (plotly) {
		pl_list <- lapply(plot_list, .as_plotly)
		if (isTRUE(getOption("knitr.in.progress"))) {
			return(do.call(htmltools::tagList, pl_list))
		}
		invisible(lapply(pl_list, print))
	} else {
		invisible(capture.output(print(plot_list)))
	}
	invisible(plot_list)
}

#' Present a single plot
#'
#' Title and theme a plot, then draw it (or convert it to plotly).
#' @param plot a ggplot object.
#' @param title plot title.
#' @param ggtheme complete ggplot2 themes.
#' @param theme_config a list of configurations to be passed to \link[ggplot2]{theme}.
#' @param plotly convert to an interactive plotly object?
#' @return invisibly return the ggplot object, or the plotly object for plotly in knitr.
#' @noRd
#' @import ggplot2
.present_single <- function(plot, title, ggtheme, theme_config, plotly = FALSE) {
	plot <- plot +
		ggtitle(title) +
		eval(ggtheme) +
		do.call(theme, theme_config)
	if (plotly) {
		pl <- .as_plotly(plot)
		if (isTRUE(getOption("knitr.in.progress"))) return(pl)
		print(pl)
	} else {
		print(plot)
	}
	invisible(plot)
}

#' Convert a plot to an interactive plotly chart
#'
#' Without the formulas plotly keeps in it for its own R functions (\code{x$attrs}): the browser does not read them, and
#' jsonlite 2.1.0 or later warns about each when the chart is written (#329).
#' @param plot a ggplot object.
#' @return a plotly object. Stops when plotly is not installed.
#' @noRd
.as_plotly <- function(plot) {
	if (!requireNamespace("plotly", quietly = TRUE)) {
		stop("Package \"plotly\" is required for plotly = TRUE. Install it with install.packages(\"plotly\").")
	}
	chart <- suppressWarnings(plotly::ggplotly(plot))
	chart$x$attrs <- NULL
	chart
}

## Deprecation warnings already given in this session
.warned_once <- new.env(parent = emptyenv())

#' Check the deprecated parallel argument
#'
#' Plots are always built serially; any value other than \code{FALSE} warns once per session.
#' @param parallel value of the \code{parallel} argument.
#' @return \code{NULL}, invisibly.
#' @noRd
.check_parallel <- function(parallel) {
	if (!identical(parallel, FALSE) && is.null(.warned_once$parallel)) {
		.warned_once$parallel <- TRUE
		warning("`parallel` is deprecated and ignored; plots are built serially.", call. = FALSE)
	}
	invisible(NULL)
}
