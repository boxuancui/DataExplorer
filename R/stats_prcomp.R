#' Principal component statistics
#'
#' Run \link[stats]{prcomp} on the features, with discrete features dummified, dates left out and
#' zero-variance features dropped.
#' @param dt input data.table. Column metadata is not needed: dummify classifies the columns it gets.
#' @param maxcat maximum categories allowed for each discrete feature.
#' @param prcomp_args a list of other arguments to \link[stats]{prcomp}.
#' @param variance_cap maximum cumulative explained variance of the components kept in \code{rotation}.
#' @param call the call errors carry, usually the plot function's; \code{NULL} looks up the caller's call.
#' @return a \code{de_stats} object with tables:
#' \itemize{
#'   \item{variance: \code{pc}, \code{var}, \code{pct} and \code{cum_pct} of every principal component, and
#'   whether it is \code{kept} under \code{variance_cap}}
#'   \item{rotation: \code{Feature} and the rotation of the kept components}
#'   \item{dropped: \code{name} of the features dropped for zero variance}
#' }
#' and, when features are dropped, the zero-variance warning as a note.
#' Stops with a \code{dataexplorer_skip} error when there are no features, when no feature has variance, when a
#' feature that has variance has infinite values or values too large or too small for it, or when prcomp fails on
#' missing values; other prcomp errors are not caught.
#' @noRd
#' @import data.table
#' @importFrom stats prcomp
.stats_prcomp <- function(dt, maxcat, prcomp_args, variance_cap, call = NULL) {
	## Errors carry the plot function's call, as they always have; without one, look up the caller's
	if (is.null(call)) call <- sys.call(sys.parent())
	notes <- character()
	## Leave dates out (dummify classifies the columns it gets). The report planner has a twin of these rules,
	## .nothing_to_analyse() in plan_sections.R: change them together.
	data <- .drop_dates(dt)
	if (ncol(data) == 0) .stats_skip("No continuous or discrete features found!", call, "prcomp", notes)
	## Dummify data
	pc_data <- suppressWarnings(.dummified_numbers(data, maxcat))
	zv_search <- sapply(pc_data, function(x) length(unique(x)) == 1)
	if (any(zv_search)) {
		notes <- c(notes, .stats_note(paste0(c(
			"The following features are dropped due to zero variance:\n",
			paste0("\t* ", names(zv_search)[which(zv_search)], "\n")
		), collapse = ""), "warning"))
		set(pc_data, j = which(zv_search), value = NULL)
	}
	dropped <- if (any(zv_search)) names(zv_search)[which(zv_search)] else character(0)
	## Nothing left to analyse (#226). The planner's twin is .nothing_to_analyse(variance = TRUE): change them together.
	if (ncol(pc_data) == 0) .stats_skip("No features with variance left for PCA", call, "prcomp", notes)
	## prcomp cannot use infinite values (#294), or a variance that is infinite. The planner's twin is
	## .nothing_to_analyse(variance = TRUE).
	reason <- .no_pca_reason(pc_data)
	if (!is.null(reason)) .stats_skip(reason, call, "prcomp", notes)
	prcomp_args_list <- list("x" = pc_data, "retx" = FALSE)
	## Analyze principal components: missing values skip the section, other errors stop as they are (#226)
	pca <- tryCatch(
		do.call("prcomp", c(prcomp_args_list, prcomp_args)),
		error = function(e) {
			if (!grepl("missing", e$message)) stop(e)
			notes <<- c(notes, .stats_note(e$message))
			.stats_skip("\nConsider passing `na.omit(data)` as input.", sys.call(), "prcomp", notes)
		}
	)

	## Calculate principal components standard deviation
	var_exp <- pca$sdev ^ 2
	pc_var <- data.table(
		"pc" = paste0("PC", seq_along(pca$sdev)),
		"var" = var_exp,
		"pct" = var_exp / sum(var_exp),
		"cum_pct" = cumsum(var_exp) / sum(var_exp)
	)
	## Components kept under variance_cap (at least the first)
	min_cum_pct <- min(pc_var$cum_pct)
	kept <- pc_var$cum_pct <= max(variance_cap, min_cum_pct)
	set(pc_var, j = "kept", value = !is.na(kept) & kept)
	pc_var2 <- pc_var[pc_var$kept]
	## Format rotation data
	rotation_dt <- data.table(
		"Feature" = rownames(pca$rotation),
		data.table(pca$rotation)[, seq.int(nrow(pc_var2)), with = FALSE]
	)
	new_de_stats(
		"prcomp",
		tables = list(variance = pc_var, rotation = rotation_dt, dropped = data.table(name = dropped)),
		notes = notes
	)
}

#' Why the values of some features stop principal components
#'
#' From about 1e154 on, the squares of the values are infinite, so \code{prcomp} divides the feature by an infinite
#' standard deviation: it becomes all zeros, or \code{NaN} (#307).
#' @param data a data.frame or list of features.
#' @return \code{NULL} when no numeric feature has infinite values or values that large, otherwise the reason, naming up
#' to 5 of them.
#' @noRd
.no_pca_reason <- function(data) {
	data <- Filter(is.numeric, as.list(data))
	infinite <- names(data)[vapply(data, function(x) any(is.infinite(x)), TRUE)]
	if (length(infinite)) {
		return(paste0("Infinite values in ", .name_list(infinite, 5L), ". Replace them with NA to include them."))
	}
	large <- vapply(data, .too_large, TRUE)
	small <- vapply(data, .too_small, TRUE)
	if (!any(large, small)) return(NULL)
	paste0(
		"Values in ", .name_list(names(data)[if (any(large)) large else small], 5L), " are too ",
		if (any(large)) "large" else "small", " to compute their variance. Rescale them to include them."
	)
}

#' Are values too large to compute their variance?
#' @param x a numeric vector without infinite values.
#' @noRd
.too_large <- function(x) {
	x <- as.numeric(x[!is.na(x)])
	!is.finite(sum((x - mean(x))^2))
}

#' Are values that vary too small to compute their variance?
#'
#' From about 1e-162 down the squares are 0, and \code{prcomp} stops at a standard deviation of 0.
#' @param x a numeric vector without infinite values.
#' @noRd
.too_small <- function(x) {
	x <- as.numeric(x[!is.na(x)])
	length(x) > 1L && any(x != x[1L]) && isTRUE(stats::sd(x) == 0)
}

#' Differences from the mean, for moments
#'
#' Skewness and kurtosis do not depend on the scale, but the fourth power of a value of about 1e77 is infinite, and that
#' of one of about 1e-81 is 0 (#307).
#' @param x a numeric vector without missing values.
#' @return \code{x} less its mean, divided by the largest difference when that is huge or tiny.
#' @noRd
.centered <- function(x) {
	x <- x - mean(x)
	most <- if (length(x)) max(abs(x)) else 0
	if (is.finite(most) && (most > 1e50 || (most > 0 && most < 1e-75))) x / most else x
}
