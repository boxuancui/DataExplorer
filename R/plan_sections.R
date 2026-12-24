#' Plan report sections
#'
#' Decide which sections a report shows, in order, and the call that draws each one. Every rule about which
#' sections apply to the data lives here, so the report and other readers of the plan agree. Columns are
#' classified with \code{.col_meta}, as the plot functions classify them, so a planned section has something
#' to plot.
#' @param data input data.
#' @param response name of the response variable, or \code{NULL}.
#' @param config report configuration, as \link{configure_report} returns it: a named list of argument lists,
#' one for each function to include. Other names are ignored.
#' @return a list of sections, in report order, each a list with:
#' \itemize{
#'   \item{id: the chunk label, which also names the section's figures}
#'   \item{heading: the heading text}
#'   \item{level: the heading level, 3L or 4L}
#'   \item{fun: name of the (exported) function drawing the section, or \code{NULL} for a heading alone}
#'   \item{args: list of arguments to \code{fun}. The report adds \code{plotly} to functions that have it.}
#'   \item{reason: \code{NULL}, or why the section is skipped: the report shows it instead of calling \code{fun}}
#'   \item{html_only: does the section only render in HTML output?}
#' }
#' @details The rules on which sections have something to plot have twins in the statistics they mirror:
#' \code{.bar_draws} mirrors \code{.stats_bar}, and \code{.nothing_to_analyse} mirrors \code{.stats_correlation},
#' \code{.stats_prcomp} and \code{dummify}. Change them together.
#' @noRd
#' @import data.table
#' @importFrom stats na.omit
.plan_sections <- function(data, response, config) {
	## Sections draw the data as it is; the rules see them converted as the plots see them (#219, #227)
	input <- .as_dt(data)$dt
	dt <- .plottable(input)
	## A column given by position, or by a name that .plottable changed, by its name in `dt` (#307); what is no column is left
	## for the plot function to refuse
	column_name <- function(x) tryCatch(.check_column(dt, x, "by"), error = function(e) x)
	if (is.character(response)) response <- column_name(response)
	for (fun in intersect(names(config), c("plot_bar", "plot_qq", "plot_boxplot", "plot_scatterplot"))) {
		for (name in intersect(names(config[[fun]]), c("by", "with"))) config[[fun]][name] <- list(column_name(config[[fun]][[name]]))
	}
	meta <- .col_meta(dt)
	has <- function(fun) fun %in% names(config)
	## Arguments configured for `fun`, leaving out those named in `drop`
	opts <- function(fun, drop = NULL) config[[fun]][setdiff(names(config[[fun]]), drop)]
	section <- function(id, heading, level, fun = NULL, args = list(), reason = NULL, html_only = FALSE) {
		list(id = id, heading = heading, level = level, fun = fun, args = args, reason = reason, html_only = html_only)
	}
	## The configured value of an argument of `fun`, or its default
	arg <- function(fun, name) {
		value <- config[[fun]][[name]]
		if (is.null(value)) eval(formals(get(fun, mode = "function"))[[name]]) else value
	}
	## Features as a plot function sees them: numbers with at most two values are discrete when its
	## `binary_as_factor` is TRUE
	kinds <- function(fun) if (isTRUE(arg(fun, "binary_as_factor"))) .binary_as_discrete(meta) else meta
	continuous <- function(fun) .cols(kinds(fun), "continuous")
	## Would plot_bar draw a feature other than `exclude`?
	bar_draws <- function(exclude = NULL) {
		.bar_draws(dt, meta, exclude, arg("plot_bar", "maxcat"), isTRUE(arg("plot_bar", "binary_as_factor")))
	}
	## An analysis of the data `data()` returns by `fun` (correlation or principal components), or why it is skipped
	analysis <- function(id, heading, fun, skipping, no_features, data, type = "all", variance = FALSE) {
		reason <- if (no_features) {
			"No continuous or discrete features!"
		} else if (complete_rows == 0) {
			"Insufficient complete rows!"
		} else {
			data <- data()
			.nothing_to_analyse(data, arg(fun, "maxcat"), type, variance)
		}
		if (is.null(reason)) return(section(id, heading, 3L, fun, c(list(data = data), opts(fun))))
		## The plot functions' messages, ended as sentences
		if (!grepl("[.!?]$", reason)) reason <- paste0(reason, ".")
		section(id, heading, 3L, fun, reason = paste0(reason, " Skipping ", skipping, "."))
	}
	## Is there another feature than `by` among `features`, and can `by` be cut into groups or set an axis? (Numbers
	## and dates without any value cannot: a scatterplot against a date without values cannot place its breaks.)
	besides <- function(features, by) {
		x <- dt[[by]]
		groupable <- is.null(x) || !((is.numeric(x) || .isDate(x)) && all(is.na(x)))
		groupable && any(features != by)
	}
	is_date <- function(name) .isDate(dt[[name]]) && !all(is.na(dt[[name]]))
	## Kinds of features, as the report has always counted them
	dates <- .cols(meta, c("date", "datetime"))
	discrete <- .cols(meta, "discrete")
	n_features <- length(.cols(meta, "continuous")) + length(discrete)
	complete_rows <- sum(.complete_cases(dt))
	has_y <- !is.null(response)

	plan <- list()
	add_section <- function(x) plan[[length(plan) + 1L]] <<- x
	add <- function(...) add_section(section(...))

	## Basic statistics
	if (has("introduce")) {
		add("basic_statistics_header", "Basic Statistics", 3L)
		add("introduce", "Raw Counts", 4L, "introduce", c(list(data = input), opts("introduce")))
	}
	if (has("plot_intro")) add("plot_intro", "Percentages", 4L, "plot_intro", c(list(data = input), opts("plot_intro")))
	## Data structure (the network diagram only renders in HTML)
	if (has("plot_str")) {
		add("data_structure", "Data Structure", 3L, "plot_str", c(list(data = input), opts("plot_str")), html_only = TRUE)
	}
	## Missing values
	if (has("plot_missing")) {
		add("missing_profile", "Missing Data Profile", 3L, "plot_missing", c(list(data = input), opts("plot_missing")))
	}

	## Univariate distribution
	if (any(has(c("plot_bar", "plot_histogram", "plot_density", "plot_qq")))) {
		add("univariate_distribution_header", "Univariate Distribution", 3L)
	}
	for (fun in c("plot_histogram", "plot_density")) {
		if (!has(fun)) next
		label <- if (fun == "plot_histogram") "Histogram" else "Density Estimates"
		## Numbers and dates are plotted as distributions
		features <- c(continuous(fun), dates)
		if (length(features) > 0) {
			add(fun, label, 4L, fun, c(list(data = input), opts(fun, "by")))
		}
		if (has_y && besides(features, response)) {
			add(sub("plot_", "plot_response_", fun, fixed = TRUE), paste0(label, " (by ", response, ")"), 4L, fun,
			    c(list(data = input, by = response), opts(fun, "by")))
		}
	}
	## Features plot_bar draws as bars: with its `binary_as_factor`, also numbers with at most two values (#246)
	bars <- .cols(kinds("plot_bar"), "discrete")
	if (has("plot_bar") && length(bars) > 0) {
		if (bar_draws()) {
			add("plot_frequency_bar", "Bar Chart (with frequency)", 4L, "plot_bar", c(list(data = input), opts("plot_bar", "with")))
		}
		## Bars broken down by a discrete or date y, when there are other discrete features
		if (has_y && (response %in% bars || is_date(response)) && besides(bars, response) && bar_draws(response)) {
			add("plot_response_bar", paste0("Bar Chart (by ", response, ")"), 4L, "plot_bar",
			    c(list(data = input, by = response), opts("plot_bar", "with")))
		}
		with <- config[["plot_bar"]][["with"]]
		if (!is.null(with) && !identical(response, with) && bar_draws(with)) {
			add("plot_with_bar", paste0("Bar Chart (with ", with, ")"), 4L, "plot_bar", c(list(data = input), opts("plot_bar")))
		}
	}
	if (has("plot_qq") && length(continuous("plot_qq")) > 0) {
		features <- continuous("plot_qq")
		add("plot_normal_qq", "QQ Plot", 4L, "plot_qq", c(list(data = input), opts("plot_qq", "by")))
		if (has_y && besides(features, response)) {
			add("plot_response_qq", paste0("QQ Plot (by ", response, ")"), 4L, "plot_qq",
			    c(list(data = input, by = response), opts("plot_qq", "by")))
		}
		by <- config[["plot_qq"]][["by"]]
		if (!is.null(by) && besides(features, by) && !identical(response, by)) {
			add("plot_by_qq", paste0("QQ Plot (by ", by, ")"), 4L, "plot_qq", c(list(data = input), opts("plot_qq")))
		}
	}

	## Correlation analysis
	if (has("plot_correlation")) {
		type <- match.arg(arg("plot_correlation", "type"), c("all", "discrete", "continuous"))
		add_section(analysis("correlation_analysis", "Correlation Analysis", "plot_correlation", "correlation analysis",
		                     n_features == 0, function() na.omit(dt), type))
	}
	## Principal component analysis, without y
	if (has("plot_prcomp")) {
		add_section(analysis("principal_component_analysis", "Principal Component Analysis", "plot_prcomp",
		                     "principal component analysis", n_features - (has_y && !is_date(response)) <= 0,
		                     function() if (has_y) na.omit(dt[, -response, with = FALSE]) else na.omit(dt), variance = TRUE))
	}

	## Bivariate distribution, broken down by y or by a configured feature
	bivariate <- list()
	add_bivariate <- function(...) bivariate[[length(bivariate) + 1L]] <<- section(...)
	if (has("plot_boxplot")) {
		features <- continuous("plot_boxplot")
		if (has_y && besides(features, response)) {
			add_bivariate("plot_response_boxplot", paste0("Boxplot (by ", response, ")"), 4L, "plot_boxplot",
			              c(list(data = input, by = response), opts("plot_boxplot", "by")))
		}
		by <- config[["plot_boxplot"]][["by"]]
		if (!is.null(by) && besides(features, by) && !identical(response, by)) {
			add_bivariate("plot_by_boxplot", paste0("Boxplot (by ", by, ")"), 4L, "plot_boxplot",
			              c(list(data = input), opts("plot_boxplot")))
		}
	}
	if (has("plot_scatterplot")) {
		## plot_scatterplot draws the continuous features other than `by` only (#220), against a `by` with values
		features <- continuous("plot_scatterplot")
		if (has_y && besides(features, response)) {
			add_bivariate("plot_response_scatterplot", paste0("Scatterplot (by ", response, ")"), 4L, "plot_scatterplot",
			              c(list(data = input, by = response), opts("plot_scatterplot", "by")))
		}
		by <- config[["plot_scatterplot"]][["by"]]
		if (!is.null(by) && besides(features, by) && !identical(response, by)) {
			add_bivariate("plot_by_scatterplot", paste0("Scatterplot (by ", by, ")"), 4L, "plot_scatterplot",
			              c(list(data = input), opts("plot_scatterplot")))
		}
	}
	if (any(has(c("plot_boxplot", "plot_scatterplot"))) && (has_y || length(bivariate) > 0)) {
		add("bivariate_distribution_header", "Bivariate Distribution", 3L)
	}
	c(plan, bivariate)
}

#' Would plot_bar draw a feature?
#'
#' The planner's twin of \code{.stats_bar}'s rule: plot_bar draws discrete features (and numbers with at most two
#' values, when \code{binary_as_factor}), leaving out dates and features with more than \code{maxcat} categories,
#' a missing value counting as one. Change them together.
#' @param dt input data.table.
#' @param meta output of \code{.col_meta(dt)}.
#' @param exclude names of features not to count (\code{by} or \code{with}).
#' @param maxcat maximum categories.
#' @param binary_as_factor treat numbers with at most two values as discrete?
#' @return \code{TRUE} when a feature other than \code{exclude} would be drawn.
#' @noRd
.bar_draws <- function(dt, meta, exclude = NULL, maxcat = 50, binary_as_factor = TRUE) {
	if (binary_as_factor) meta <- .binary_as_discrete(meta)
	for (name in setdiff(.cols(meta, "discrete"), exclude)) {
		i <- match(name, meta$name)
		n_cat <- if (is.numeric(dt[[i]])) length(unique(dt[[i]])) else meta$n_unique[i] + (meta$n_missing[i] > 0)
		if (n_cat <= maxcat) return(TRUE)
	}
	FALSE
}

#' Why there is nothing to analyse
#'
#' The planner's twin of the rules of \code{.stats_correlation} and \code{.stats_prcomp}: they leave dates out, and
#' \code{dummify} leaves out discrete features with more than \code{maxcat} categories; \code{.stats_prcomp} also
#' needs a feature with variance (#226), and in one no infinite value (#294) or values too large for it (#307). Change
#' them together.
#' @param data data to analyse (complete rows).
#' @param maxcat maximum categories.
#' @param type features to analyse: "all", "discrete" or "continuous" (plot_correlation's \code{type}).
#' @param variance does the analysis need a feature with variance (principal components)? A number varies when it
#' has two values; a discrete feature's dummies vary when it has two categories (and at most \code{maxcat}).
#' @return \code{NULL} when there is something to analyse, otherwise why not.
#' @noRd
.nothing_to_analyse <- function(data, maxcat, type = c("all", "discrete", "continuous"), variance = FALSE) {
	type <- match.arg(type)
	data <- Filter(function(x) !.isDate(x), as.list(data))
	numeric <- vapply(data, is.numeric, TRUE)
	dummies <- function() any(vapply(data[!numeric], function(x) length(unique(x)) <= maxcat, TRUE))
	if (type == "continuous") {
		if (!any(numeric)) return("Not enough continuous features!")
	} else if (type == "discrete") {
		if (all(numeric)) return("No discrete features found!")
		if (!dummies()) return(paste0("Every discrete feature has more than ", maxcat, " categories!"))
	} else if (!any(numeric) && !dummies()) {
		return(paste0("No continuous features, and every discrete feature has more than ", maxcat, " categories!"))
	}
	if (variance) {
		varies <- function(x) length(x) > 1L && any(x != x[1L])
		dummy_varies <- function(x) varies(x) && length(unique(x)) <= maxcat
		if (!any(vapply(data[numeric], varies, TRUE)) && !any(vapply(data[!numeric], dummy_varies, TRUE))) {
			return("No features with variance left for PCA")
		}
		## Features without variance are dropped before prcomp, whatever they hold (#294)
		return(.no_pca_reason(Filter(varies, data[numeric])))
	}
	NULL
}
