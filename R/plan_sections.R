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
#'   \item{fun: name of the function drawing the section, or \code{NULL} for a heading alone.
#'   "message" means the section is skipped, and \code{args} says why.}
#'   \item{args: list of arguments to \code{fun}. The report adds \code{plotly} to those of plot functions.}
#' }
#' @noRd
#' @import data.table
#' @importFrom stats complete.cases na.omit
.plan_sections <- function(data, response, config) {
	dt <- .as_dt(data)$dt
	meta <- .col_meta(dt)
	has <- function(fun) fun %in% names(config)
	## Arguments configured for `fun`, leaving out those named in `drop`
	opts <- function(fun, drop = NULL) config[[fun]][setdiff(names(config[[fun]]), drop)]
	section <- function(id, heading, level, fun = NULL, args = list()) {
		list(id = id, heading = heading, level = level, fun = fun, args = args)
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
	## Would plot_bar draw a feature other than `exclude`? It leaves out features with more than `maxcat`
	## categories, a missing value counting as one.
	bar_draws <- function(exclude = NULL) {
		maxcat <- arg("plot_bar", "maxcat")
		for (name in setdiff(.cols(kinds("plot_bar"), "discrete"), exclude)) {
			i <- match(name, meta$name)
			n_cat <- if (is.numeric(dt[[i]])) length(unique(dt[[i]])) else meta$n_unique[i] + (meta$n_missing[i] > 0)
			if (n_cat <= maxcat) return(TRUE)
		}
		FALSE
	}
	## Why plot_correlation or plot_prcomp would have nothing to analyse in `data`, or NULL. They leave dates out,
	## and dummify leaves out discrete features with more than `maxcat` categories.
	nothing_to_analyse <- function(fun, data, type = "all") {
		maxcat <- arg(fun, "maxcat")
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
		NULL
	}
	## Is there another feature than `by` among `features`, and can `by` be cut into groups? (Numbers and dates
	## without any value cannot.)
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
	complete_rows <- sum(complete.cases(dt))
	has_y <- !is.null(response)

	plan <- list()
	add <- function(...) plan[[length(plan) + 1L]] <<- section(...)

	## Basic statistics
	if (has("introduce")) {
		add("basic_statistics_header", "Basic Statistics", 3L)
		add("introduce", "Raw Counts", 4L, "introduce", c(list(data = dt), opts("introduce")))
	}
	if (has("plot_intro")) add("plot_intro", "Percentages", 4L, "plot_intro", c(list(data = dt), opts("plot_intro")))
	## Data structure (the report leaves it out of output other than HTML)
	if (has("plot_str")) add("data_structure", "Data Structure", 3L, "plot_str", c(list(data = dt), opts("plot_str")))
	## Missing values
	if (has("plot_missing")) {
		add("missing_profile", "Missing Data Profile", 3L, "plot_missing", c(list(data = dt), opts("plot_missing")))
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
			add(fun, label, 4L, fun, c(list(data = dt), opts(fun, "by")))
		}
		if (has_y && besides(features, response)) {
			add(sub("plot_", "plot_response_", fun, fixed = TRUE), paste0(label, " (by ", response, ")"), 4L, fun,
			    c(list(data = dt, by = response), opts(fun, "by")))
		}
	}
	if (has("plot_bar") && length(discrete) > 0) {
		if (bar_draws()) {
			add("plot_frequency_bar", "Bar Chart (with frequency)", 4L, "plot_bar", c(list(data = dt), opts("plot_bar", "with")))
		}
		## Bars broken down by a discrete or date y, when there are other discrete features
		if (has_y && (response %in% discrete || is_date(response)) && besides(discrete, response) && bar_draws(response)) {
			add("plot_response_bar", paste0("Bar Chart (by ", response, ")"), 4L, "plot_bar",
			    c(list(data = dt, by = response), opts("plot_bar", "with")))
		}
		with <- config[["plot_bar"]][["with"]]
		if (!is.null(with) && !identical(response, with) && bar_draws(with)) {
			add("plot_with_bar", paste0("Bar Chart (with ", with, ")"), 4L, "plot_bar", c(list(data = dt), opts("plot_bar")))
		}
	}
	if (has("plot_qq") && length(continuous("plot_qq")) > 0) {
		features <- continuous("plot_qq")
		add("plot_normal_qq", "QQ Plot", 4L, "plot_qq", c(list(data = dt), opts("plot_qq", "by")))
		if (has_y && besides(features, response)) {
			add("plot_response_qq", paste0("QQ Plot (by ", response, ")"), 4L, "plot_qq",
			    c(list(data = dt, by = response), opts("plot_qq", "by")))
		}
		by <- config[["plot_qq"]][["by"]]
		if (!is.null(by) && besides(features, by) && !identical(response, by)) {
			add("plot_by_qq", paste0("QQ Plot (by ", by, ")"), 4L, "plot_qq", c(list(data = dt), opts("plot_qq")))
		}
	}

	## Correlation analysis
	if (has("plot_correlation")) {
		skip <- function(reason) section("correlation_analysis", "Correlation Analysis", 3L, "message",
		                                 list(paste0(reason, " Skipping correlation analysis.")))
		plan[[length(plan) + 1L]] <- if (n_features == 0) {
			skip("No continuous or discrete features!")
		} else if (complete_rows > 0) {
			cor_data <- na.omit(dt)
			reason <- nothing_to_analyse("plot_correlation", cor_data, arg("plot_correlation", "type")[1])
			if (is.null(reason)) {
				section("correlation_analysis", "Correlation Analysis", 3L, "plot_correlation",
				        c(list(data = cor_data), opts("plot_correlation")))
			} else {
				skip(reason)
			}
		} else {
			skip("Insufficient complete rows!")
		}
	}
	## Principal component analysis, without y
	if (has("plot_prcomp")) {
		skip <- function(reason) section("principal_component_analysis", "Principal Component Analysis", 3L, "message",
		                                 list(paste0(reason, " Skipping principal component analysis.")))
		plan[[length(plan) + 1L]] <- if (n_features - (has_y && !is_date(response)) <= 0) {
			skip("No continuous or discrete features!")
		} else if (complete_rows > 0) {
			pca_data <- if (has_y) na.omit(dt[, -response, with = FALSE]) else na.omit(dt)
			reason <- nothing_to_analyse("plot_prcomp", pca_data)
			if (is.null(reason)) {
				section("principal_component_analysis", "Principal Component Analysis", 3L, "plot_prcomp",
				        c(list(data = pca_data), opts("plot_prcomp")))
			} else {
				skip(reason)
			}
		} else {
			skip("Insufficient complete rows!")
		}
	}

	## Bivariate distribution, broken down by y or by a configured feature
	bivariate <- list()
	add_bivariate <- function(...) bivariate[[length(bivariate) + 1L]] <<- section(...)
	if (has("plot_boxplot")) {
		features <- continuous("plot_boxplot")
		if (has_y && besides(features, response)) {
			add_bivariate("plot_response_boxplot", paste0("Boxplot (by ", response, ")"), 4L, "plot_boxplot",
			              c(list(data = dt, by = response), opts("plot_boxplot", "by")))
		}
		by <- config[["plot_boxplot"]][["by"]]
		if (!is.null(by) && besides(features, by) && !identical(response, by)) {
			add_bivariate("plot_by_boxplot", paste0("Boxplot (by ", by, ")"), 4L, "plot_boxplot",
			              c(list(data = dt), opts("plot_boxplot")))
		}
	}
	if (has("plot_scatterplot")) {
		if (has_y) {
			add_bivariate("plot_response_scatterplot", paste0("Scatterplot (by ", response, ")"), 4L, "plot_scatterplot",
			              c(list(data = dt, by = response), opts("plot_scatterplot", "by")))
		}
		by <- config[["plot_scatterplot"]][["by"]]
		if (!is.null(by) && !identical(response, by)) {
			add_bivariate("plot_by_scatterplot", paste0("Scatterplot (by ", by, ")"), 4L, "plot_scatterplot",
			              c(list(data = dt), opts("plot_scatterplot")))
		}
	}
	if (any(has(c("plot_boxplot", "plot_scatterplot"))) && (has_y || length(bivariate) > 0)) {
		add("bivariate_distribution_header", "Bivariate Distribution", 3L)
	}
	c(plan, bivariate)
}
