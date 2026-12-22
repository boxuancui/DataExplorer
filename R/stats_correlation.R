#' Correlation statistics
#'
#' Correlate features; discrete features are dummified first and dates are left out.
#' @param dt input data.table.
#' @param meta output of \code{.col_meta(dt)}.
#' @param type column type to be included: "all", "discrete" or "continuous".
#' @param maxcat maximum categories allowed for each discrete feature.
#' @param cor_args a list of other arguments to \link[stats]{cor}.
#' @param call the call errors carry, usually the plot function's; \code{NULL} looks up the caller's call.
#' @return a \code{de_stats} object with table \code{matrix}, the correlation matrix.
#' Stops with a \code{dataexplorer_skip} error when there is nothing of \code{type} to correlate.
#' @noRd
#' @import data.table
#' @importFrom stats cor
.stats_correlation <- function(dt, meta, type = c("all", "discrete", "continuous"), maxcat, cor_args, call = NULL) {
	## Errors carry the plot function's call, as they always have; without one, look up the caller's
	if (is.null(call)) call <- sys.call(sys.parent())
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
		final_data <- .dummified_numbers(discrete, maxcat)
	}

	if (col_type == "all") {
		if (ncol(discrete) == 0) {
			final_data <- data
		} else {
			final_data <- .dummified_numbers(data, maxcat)
		}
	}

	## Calculate correlation: it does not depend on the scale, but fails for huge and tiny values (#307)
	scaled <- lapply(final_data, .near_one)
	if (!identical(scaled, as.list(final_data))) final_data <- setDT(scaled)
	cor_args_list <- list("x" = final_data)
	new_de_stats("correlation", tables = list(matrix = do.call("cor", c(cor_args_list, cor_args))))
}
