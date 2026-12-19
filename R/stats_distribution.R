#' Distribution statistics
#'
#' Melt continuous and date features into long tables for distribution plots, one table per type of x axis:
#' numbers, dates and date-times. ggplot computes the histograms and densities from these when drawing.
#' @param dt input data.table.
#' @param meta output of \code{.col_meta(dt)}.
#' @param by feature name to be broken down by, or \code{NULL}. Numeric and date features are cut into 5 ranges.
#' @param binary_as_factor treat numeric features with at most two distinct values as discrete (and leave them out)?
#' @return a \code{de_stats} object with table \code{groups}: a list of long tables (\code{variable}, \code{value},
#' and \code{by_f} with \code{by}) named "continuous", "date" and "datetime", for the types present.
#' Stops with a \code{dataexplorer_skip} error when there are no continuous or date features.
#' @noRd
#' @import data.table
.stats_distribution <- function(dt, meta, by, binary_as_factor) {
	## Declare variable first to pass R CMD check
	variable <- NULL
	## Errors carry the plot function's call, as they always have
	call <- sys.call(sys.parent())
	if (binary_as_factor) meta <- .binary_as_discrete(meta)
	continuous <- .select_cols(dt, meta, "continuous")
	## Dates are selected by name, as they always have been (a duplicated name gives its first column, #227)
	discrete <- .select_cols(dt, meta, c("discrete", "date", "datetime"))
	dates <- discrete[, names(discrete)[vapply(discrete, .isDate, TRUE)], with = FALSE]
	if (ncol(continuous) == 0 && ncol(dates) == 0) .stats_skip("No continuous or date features found!", call, "distribution")
	## Group features by type: numbers, dates, date-times
	date_type <- vapply(dates, function(x) if (inherits(x, "Date")) "date" else "datetime", "")
	groups <- c(
		list(continuous = continuous),
		lapply(setNames(nm = unique(date_type)), function(type) dates[, names(date_type)[date_type == type], with = FALSE])
	)
	groups <- Filter(function(features) ncol(features) > 0, groups)
	## Melt each group
	if (is.null(by)) {
		melted <- lapply(groups, function(features) suppressWarnings(melt.data.table(features, measure.vars = names(features))))
	} else {
		by_feature <- dt[[by]]
		if (is.null(by_feature)) stop(simpleError(paste0("Feature \"", by, "\" not found!"), call))
		by_f <- .groupBy(by_feature)
		melted <- lapply(groups, function(features) {
			suppressWarnings(melt.data.table(data.table(features, "by_f" = by_f), id.vars = "by_f"))[variable != by]
		})
		melted <- Filter(function(group) nrow(group) > 0, melted)
		if (length(melted) == 0) .stats_skip("No continuous or date features found!", call, "distribution")
	}
	new_de_stats("distribution", tables = list(groups = melted))
}
