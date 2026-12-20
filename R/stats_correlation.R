#' Correlation statistics
#'
#' Correlate features; discrete features are dummified first and dates are left out.
#' @param dt input data.table.
#' @param meta output of \code{.col_meta(dt)}.
#' @param type column type to be included: "all", "discrete" or "continuous".
#' @param maxcat maximum categories allowed for each discrete feature.
#' @param cor_args a list of other arguments to \link[stats]{cor}.
#' @return a \code{de_stats} object with table \code{matrix}, the correlation matrix.
#' Stops with a \code{dataexplorer_skip} error when there is nothing of \code{type} to correlate.
#' @noRd
#' @import data.table
#' @importFrom stats cor
.stats_correlation <- function(dt, meta, type = c("all", "discrete", "continuous"), maxcat, cor_args) {
	## Errors carry the plot function's call, as they always have
	call <- sys.call(sys.parent())
	## Leave dates out. The report planner has a twin of the rules below (which features are left to correlate),
	## .nothing_to_analyse() in plan_sections.R: change them together.
	input <- .drop_dates_meta(dt, meta)
	data <- input$dt
	if (ncol(data) == 0) .stats_skip("No continuous or discrete features found!", call, "correlation")
	## Split data
	continuous <- .select_cols(data, input$meta, "continuous")
	discrete <- .select_cols(data, input$meta, "discrete")
	## Match column type and raise appropriate alerts if necessary
	col_type <- match.arg(type)
	if (col_type == "continuous") {
		if (ncol(continuous) == 0) .stats_skip("Not enough continuous features!", call, "correlation")
		final_data <- continuous
	}

	if (col_type == "discrete") {
		if (ncol(discrete) == 0) .stats_skip("No discrete features found!", call, "correlation")
		final_data <- split_columns(dummify(discrete, maxcat = maxcat))$continuous
	}

	if (col_type == "all") {
		if (ncol(discrete) == 0) {
			final_data <- data
		} else {
			final_data <- split_columns(dummify(data, maxcat = maxcat))$continuous
		}
	}

	## Calculate correlation
	cor_args_list <- list("x" = final_data)
	new_de_stats("correlation", tables = list(matrix = do.call("cor", c(cor_args_list, cor_args))))
}
