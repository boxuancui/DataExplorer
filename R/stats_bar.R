#' Bar chart statistics
#'
#' Count (or sum \code{with} over) the categories of each discrete feature, optionally broken down by \code{by}.
#' Dates are left out (they are plotted by plot_histogram), except a date \code{by}, which is grouped into 5 equal
#' time periods.
#' @param dt input data.table.
#' @param meta output of \code{.col_meta(dt, binary_as_factor)}.
#' @param with name of continuous feature to be summed, or \code{NULL} for frequency.
#' @param by discrete or date feature name to be broken down by, or \code{NULL}.
#' @param maxcat maximum categories allowed for each feature other than \code{by}.
#' @param call the call errors (and coercion warnings) carry, usually the plot function's; \code{NULL} looks up the
#' caller's call.
#' @return a \code{de_stats} object with tables:
#' \itemize{
#'   \item{counts: long table of \code{variable}, \code{value}, the \code{by} feature if any, and \code{frequency}}
#'   \item{ignored: \code{name} and number of \code{categories} of features above \code{maxcat}}
#'   \item{features: the \code{feature}s, in order (including \code{by} and \code{with}); plot_bar lays out all
#'   but \code{by}}
#' }
#' and, when features are ignored, the "columns ignored" message as a note.
#' Stops with a \code{dataexplorer_skip} error when no discrete feature is left, or none besides \code{by}.
#' @noRd
#' @import data.table
.stats_bar <- function(dt, meta, with, by, maxcat, call = NULL) {
	## Declare variable first to pass R CMD check
	frequency <- measure <- variable <- value <- NULL
	## Errors carry the plot function's call, as they always have; without one, look up the caller's
	if (is.null(call)) call <- sys.call(sys.parent())
	notes <- character()
	## Get discrete features (dates are plotted by plot_histogram instead)
	discrete <- .select_cols(dt, meta, "discrete")
	## Split a date `by` feature into time periods
	if (!is.null(by) && .isDate(dt[[by]])) set(discrete, j = by, value = .groupBy(dt[[by]]))
	## A colour scale of numbers cannot place infinite values, so they are categories (#294)
	if (!is.null(by) && is.numeric(discrete[[by]]) && any(is.infinite(discrete[[by]]))) {
		set(discrete, j = by, value = factor(discrete[[by]]))
	}
	if (ncol(discrete) == 0) .stats_skip("No discrete features found!", call, "bar", notes)
	## Drop features with categories greater than `maxcat`, except `by` (#223).
	## The report planner has a twin of this rule, .bar_draws() in plan_sections.R: change them together.
	n_cat <- .n_categories(discrete)
	ind <- n_cat[which(n_cat > maxcat & !(names(n_cat) %in% by))]
	if (length(ind)) {
		notes <- c(notes, .stats_note(paste0(c(
			length(ind), " columns ignored with more than ", maxcat, " categories.\n",
			paste0(names(ind), ": ", ind, " categories\n")
		), collapse = "")))
		drop_columns(discrete, names(ind))
		if (length(discrete) == 0) .stats_skip("Note: All discrete features ignored! Nothing to plot!", call, "bar", notes)
	}
	## Nothing to plot besides `by` (#226). The planner's twin is .bar_draws(exclude = by): change them together.
	if (!is.null(by) && identical(names(discrete), by)) .stats_skip_by(by, call, "bar", notes)
	## Aggregate feature categories
	feature_names <- names(discrete)
	if (is.null(with)) {
		agg <- discrete[, list(frequency = .N), by = feature_names]
	} else {
		if (is.factor(dt[[with]])) {
			measure_var <- suppressWarnings(as.numeric(levels(dt[[with]]))[dt[[with]]])
		} else if (is.character(dt[[with]])) {
			## Coercion warnings carry the plot function's call, as they always have
			measure_var <- withCallingHandlers(as.numeric(dt[[with]]), warning = function(w) {
				warning(simpleWarning(conditionMessage(w), call))
				invokeRestart("muffleWarning")
			})
		} else {
			measure_var <- dt[[with]]
		}
		if (all(is.na(measure_var))) stop(simpleError(paste0("Failed to convert `", with, "` to continuous!"), call))
		if (with %in% names(discrete)) drop_columns(discrete, with)
		tmp_dt <- data.table(discrete, "measure" = measure_var)
		agg <- tmp_dt[, list(frequency = sum(measure, na.rm = TRUE)), by = feature_names]
	}
	if (is.null(by)) {
		dt_tmp <- suppressWarnings(melt.data.table(agg, measure.vars = feature_names))
		counts <- dt_tmp[, list(frequency = sum(frequency)), by = list(variable, value)]
	} else {
		if (!(by %in% feature_names)) stop(simpleError(paste0(by, " is not found as a discrete feature!"), call))
		dt_tmp <- suppressWarnings(melt.data.table(agg, measure.vars = setdiff(feature_names, by)))
		counts <- dt_tmp[, list(frequency = sum(frequency)), by = c("variable", "value", by)]
	}
	new_de_stats(
		"bar",
		tables = list(
			counts = counts,
			ignored = data.table(name = names(ind), categories = unname(ind)),
			features = data.table(feature = feature_names)
		),
		notes = notes
	)
}
