#' Principal component statistics
#'
#' Run \link[stats]{prcomp} on the features, with discrete features dummified, dates left out and
#' zero-variance features dropped.
#' @param dt input data.table. Column metadata is not needed: dummify classifies the columns it gets.
#' @param maxcat maximum categories allowed for each discrete feature.
#' @param prcomp_args a list of other arguments to \link[stats]{prcomp}.
#' @param variance_cap maximum cumulative explained variance of the components kept in \code{rotation}.
#' @param call the call errors carry, usually the plot function's; \code{NULL} looks up the caller's call.
#' @param wide use \code{.prcomp_wide} for more than 200 features and at least twice as many rows? Only the agent report
#' does, with \code{scale. = TRUE}: \code{plot_prcomp} keeps its results to the last digit.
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
.stats_prcomp <- function(dt, maxcat, prcomp_args, variance_cap, call = NULL, wide = FALSE) {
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
		if (wide && ncol(pc_data) > 200L && nrow(pc_data) >= 2L * ncol(pc_data) && !anyNA(pc_data)) {
			.prcomp_wide(pc_data)
		} else {
			do.call("prcomp", c(prcomp_args_list, prcomp_args))
		},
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

#' Principal components of many columns from their correlation matrix
#'
#' What \code{prcomp(x, retx = FALSE, scale. = TRUE)} gives, for at least twice as many rows as columns, without a singular
#' value decomposition of all the rows, which takes minutes for 100,000 rows of 800 columns (#317).
#' @param x a data.frame of numeric columns that vary, without missing values.
#' @return a list with \code{sdev} and \code{rotation}. A component's sign says nothing, but the same data should always print
#' the same: when no column follows from others the signs are those of \code{prcomp}. When some do (the 0/1 columns of a
#' category add up to 1) rounding decides \code{prcomp}'s signs, so the first of a component's largest loadings is positive.
#' @noRd
.prcomp_wide <- function(x) {
	n <- nrow(x)
	p <- ncol(x)
	features <- names(x)
	x <- as.matrix(x)
	flag <- colSums(x * (x - 1) != 0) == 0
	## Flags keep their 0s and 1s, for .cross_products
	mean <- colMeans(x)
	unit <- sqrt(vapply(seq_len(p), function(j) sum((x[, j] - mean[j])^2), 0) / (n - 1))
	for (j in which(!flag)) x[, j] <- (x[, j] - mean[j]) / unit[j]
	mean[!flag] <- 0
	unit[!flag] <- 1
	m <- (.cross_products(x, flag) - n * tcrossprod(mean)) / tcrossprod(unit)
	e <- eigen(m, symmetric = TRUE)
	if (min(e$values) > 1e-9 * max(e$values)) {
		r <- chol(m)
		## The first rows of the standardised columns, as prcomp's own decomposition starts from them
		top <- sweep(sweep(x[seq_len(p), , drop = FALSE], 2L, mean), 2L, unit, "/")
		s <- La.svd(.householder_signs(t(backsolve(r, t(top), transpose = TRUE))) * r, 0L, p)
		sdev <- s$d / sqrt(n - 1)
		rotation <- t(s$vt)
	} else {
		sdev <- sqrt(pmax(e$values, 0) / (n - 1))
		rotation <- e$vectors
		first <- apply(abs(rotation), 2L, function(v) which(v >= max(v) * (1 - 1e-6))[1L])
		rotation <- sweep(rotation, 2L, sign(rotation[cbind(first, seq_len(p))]), "*")
	}
	dimnames(rotation) <- list(features, paste0("PC", seq_len(p)))
	list(sdev = sdev, rotation = rotation)
}

#' Cross products of columns, many of which are 0/1
#'
#' Flags of which no row has two, as those of a category, are one grouping of the rows, and the sums of its groups are
#' their cross products with every column: 30 times faster than \code{crossprod}.
#' @param x a numeric matrix.
#' @param flag which columns hold only 0 and 1?
#' @return \code{crossprod(x)}.
#' @noRd
.cross_products <- function(x, flag) {
	out <- matrix(0, ncol(x), ncol(x))
	add <- function(code, columns) {
		## Rows of no flag are group 0
		sums <- rowsum(x, code)
		sums <- sums[match(columns, as.integer(rownames(sums))), , drop = FALSE]
		out[columns, ] <<- sums
		out[, columns] <<- t(sums)
	}
	code <- integer(nrow(x))
	columns <- integer()
	for (j in which(flag)) {
		rows <- which(x[, j] == 1)
		if (any(code[rows] > 0L)) {
			add(code, columns)
			code <- integer(nrow(x))
			columns <- integer()
		}
		code[rows] <- j
		columns <- c(columns, j)
	}
	if (length(columns)) add(code, columns)
	if (!all(flag)) out[!flag, !flag] <- crossprod(x[, !flag, drop = FALSE])
	out
}

#' The signs a Householder decomposition gives the rows of R
#' @param q the first rows, as many as columns, of the Q of a decomposition whose R has a positive diagonal.
#' @return 1 or -1 for each row of R, found as each reflection is chosen: away from the sign of the element it starts from.
#' @noRd
.householder_signs <- function(q) {
	p <- ncol(q)
	s <- numeric(p)
	for (j in seq_len(p)) {
		s[j] <- if (q[j, j] >= 0) -1 else 1
		if (j == p) break
		below <- (j + 1L):p
		q[below, below] <- q[below, below] - tcrossprod(q[below, j] / (q[j, j] - s[j]), q[j, below])
	}
	s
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
