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
#' @return a \code{de_stats} object. Its \code{columns} are the names of the \code{variable}, \code{value} and
#' \code{frequency} columns of \code{counts}, and its tables:
#' \itemize{
#'   \item{counts: long table of \code{variable}, \code{value}, the \code{by} feature if any, and \code{frequency};
#'   one of these three is renamed when \code{by} has its name}
#'   \item{ignored: \code{name} and number of \code{categories} of features above \code{maxcat}}
#'   \item{features: the \code{feature}s, in order (including \code{by}, but not \code{with}); plot_bar lays out
#'   all but \code{by}}
#' }
#' and, when features are ignored, the "columns ignored" message as a note.
#' Stops with a \code{dataexplorer_skip} error when no discrete feature is left, or none besides \code{by}.
#' @noRd
#' @import data.table
.stats_bar <- function(dt, meta, with, by, maxcat, call = NULL) {
	## Declare variable first to pass R CMD check
	n <- measure <- variable <- value <- NULL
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
	## Aggregate feature categories. A copy, since renaming the columns below renames names(discrete) in place.
	feature_names <- copy(names(discrete))
	if (!is.null(with)) {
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
		if (with %in% feature_names) {
			drop_columns(discrete, with)
			feature_names <- setdiff(feature_names, with)
		}
	}
	if (!is.null(by) && !(by %in% feature_names)) stop(simpleError(paste0(by, " is not found as a discrete feature!"), call))
	## `with` may have been the only feature besides `by`
	if (!is.null(by) && identical(feature_names, by)) .stats_skip_by(by, call, "bar", notes)
	if (!length(feature_names)) .stats_skip("No features left to plot.", call, "bar", notes)
	## Count under placeholder names, so that no feature's name can clash with a name used here (#304)
	keys <- paste0("f", seq_along(feature_names))
	setnames(discrete, keys)
	by_key <- keys[feature_names %in% by]
	if (is.null(with)) {
		agg <- discrete[, list(n = .N), by = keys]
	} else {
		set(discrete, j = "measure", value = measure_var)
		agg <- discrete[, list(n = sum(measure, na.rm = TRUE)), by = keys]
	}
	long <- suppressWarnings(melt.data.table(agg, measure.vars = setdiff(keys, by_key)))
	## Put the features' names back
	if (is.factor(long$variable)) setattr(long$variable, "levels", feature_names[match(levels(long$variable), keys)])
	counts <- long[, list(frequency = sum(n)), by = c("variable", "value", by_key)]
	## The other columns make way for `by` if it has one of their names
	cols <- .unused_names(by, c("variable", "value", "frequency"))
	setnames(counts, c(cols[["variable"]], cols[["value"]], by, cols[["frequency"]]))
	out <- new_de_stats(
		"bar",
		tables = list(
			counts = counts,
			ignored = data.table(name = names(ind), categories = unname(ind)),
			features = data.table(feature = feature_names)
		),
		notes = notes
	)
	out$columns <- cols
	out
}
