#' Stop for a target that is not a column
#' @param dt input data.table.
#' @param target name of the target.
#' @noRd
.check_target <- function(dt, target) {
	if (!is.character(target) || length(target) != 1L || is.na(target) || !target %in% names(dt)) {
		stop("`target` is not a column: ", paste(format(target), collapse = ", "), call. = FALSE)
	}
	invisible(target)
}

#' Read a column as numeric or discrete
#'
#' Discrete columns (and numeric ones with at most two distinct values) become integer codes, numeric columns
#' (and dates and date-times) become doubles.
#' @param x a column.
#' @param kind its kind in \code{.col_meta}.
#' @param n_unique its number of distinct values.
#' @return a list with \code{discrete} (logical), \code{value} (codes or doubles), \code{na} (missing?) and
#' \code{levels} (number of codes).
#' @noRd
.assoc_column <- function(x, kind, n_unique) {
	na <- .is_na(x)
	if (kind == "discrete" || (kind == "continuous" && n_unique <= 2L)) {
		if (is.list(x)) x <- vapply(x, function(e) paste(format(e), collapse = ","), "")
		u <- unique(x[!na])
		list(discrete = TRUE, value = match(x, u), na = na, levels = length(u))
	} else {
		list(discrete = FALSE, value = as.numeric(x), na = na, levels = NA_integer_)
	}
}

#' Correlation ratio
#' @param x numeric vector without missing values.
#' @param g integer group codes (no missing values), from 1.
#' @noRd
.eta <- function(x, g) {
	x <- x - mean(x)
	total <- sum(x^2)
	if (!is.finite(total) || total <= 0) return(NA_real_)
	s <- rowsum(x, g)[, 1L]
	n <- rowsum(rep(1, length(x)), g)[, 1L]
	between <- sum(s^2 / n)
	sqrt(min(1, max(0, between / total)))
}

#' Cramer's V, without continuity correction
#' @param a,b integer codes (no missing values), from 1.
#' @param na,nb number of codes.
#' @noRd
.cramers_v <- function(a, b, na, nb) {
	n <- length(a)
	tab <- matrix(tabulate(a + (b - 1L) * na, na * nb), na, nb)
	tab <- tab[rowSums(tab) > 0, colSums(tab) > 0, drop = FALSE]
	k <- min(dim(tab))
	if (k < 2L) return(NA_real_)
	expected <- outer(rowSums(tab), colSums(tab)) / n
	sqrt(min(1, max(0, sum((tab - expected)^2 / expected) / (n * (k - 1)))))
}

#' Association statistics
#'
#' Measure how strongly each feature goes with the target: Pearson correlation for two numeric columns, the
#' correlation ratio for a numeric and a discrete one, Cramer's V for two discrete ones.
#' @param dt input data.table.
#' @param meta output of \code{.col_meta(dt)}.
#' @param target name of the target column.
#' @param maxcat discrete features with more levels are ignored.
#' @return a \code{de_stats} object with table \code{association}: \code{feature}, \code{measure}, \code{value}
#' (in [0, 1]; the absolute correlation for \code{pearson}), \code{n} (rows where both are present) and \code{sign}
#' (+1 or -1 for \code{pearson}, \code{NA} otherwise), sorted by \code{value} descending, ties in column order.
#' Features whose value cannot be computed are left out. Skips when no feature qualifies.
#' @noRd
#' @import data.table
.stats_association <- function(dt, meta, target, maxcat = 50L) {
	value <- NULL
	.check_target(dt, target)
	row <- match(target, meta$name)
	if (meta$kind[row] %in% c("all_missing")) {
		.stats_skip(paste0("No features to compare with ", target, "."), section = "association")
	}
	tg <- .assoc_column(dt[[target]], meta$kind[row], meta$n_unique[row])
	ok <- meta$name != target & !meta$kind %in% c("date", "datetime", "all_missing") & !(meta$constant %in% TRUE)
	ok <- ok & !(meta$kind == "discrete" & meta$n_unique > maxcat)
	ok <- ok & !(meta$kind == "continuous" & meta$n_unique <= 2L & meta$n_unique > maxcat)
	features <- meta$name[ok]
	if (!length(features)) .stats_skip(paste0("No features to compare with ", target, "."), section = "association")
	rows <- lapply(features, function(f) {
		i <- match(f, meta$name)
		ft <- .assoc_column(dt[[f]], meta$kind[i], meta$n_unique[i])
		keep <- !ft$na & !tg$na
		n <- sum(keep)
		out <- list(feature = f, measure = NA_character_, value = NA_real_, n = n, sign = NA_real_)
		if (n < 2L) return(out)
		fv <- ft$value[keep]
		tv <- tg$value[keep]
		if (ft$discrete && tg$discrete) {
			out$measure <- "cramers_v"
			out$value <- .cramers_v(fv, tv, ft$levels, tg$levels)
		} else if (ft$discrete || tg$discrete) {
			out$measure <- "eta"
			out$value <- if (ft$discrete) .eta(tv, fv) else .eta(fv, tv)
		} else {
			out$measure <- "pearson"
			r <- suppressWarnings(stats::cor(fv, tv))
			out$value <- abs(r)
			out$sign <- sign(r)
		}
		out
	})
	tbl <- rbindlist(rows)
	tbl <- tbl[!is.na(value)]
	tbl <- tbl[order(-value)]
	set(tbl, j = "n", value = as.integer(tbl$n))
	new_de_stats("association", tables = list(association = tbl))
}
