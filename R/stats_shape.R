#' Shape statistics
#'
#' Summarise the distribution of each continuous column in one row: location, spread, quantiles, skewness, kurtosis,
#' zeros and outliers. The table is one row per column, never data-sized.
#' @param dt input data.table.
#' @param meta output of \code{.col_meta(dt)}.
#' @return a \code{de_stats} object with table \code{numeric}: one row per continuous column with \code{feature},
#' \code{n} (non-missing values), \code{n_missing}, \code{mean}, \code{sd}, \code{min}, \code{q1}, \code{median},
#' \code{q3}, \code{max}, \code{skewness} (g1) and \code{kurtosis} (excess, g2) from population moments (\code{NA}
#' when \code{sd} is 0 or \code{n < 3}), \code{pct_zero}, \code{pct_outlier} (share of values, infinite ones aside, outside
#' \code{[q1 - k * IQR, q3 + k * IQR]}, k being \code{.agent_thresholds$outlier_iqr}) and \code{n_unique}.
#' Missing values are excluded. With infinite values,
#' \code{mean}, \code{sd}, \code{skewness} and \code{kurtosis} are \code{NA}, as is any quantile they leave undefined.
#' Skips when there are no continuous columns.
#' @noRd
#' @import data.table
.stats_shape <- function(dt, meta) {
	features <- .cols(meta, "continuous")
	if (!length(features)) .stats_skip("No continuous features!", section = "shape")
	rows <- lapply(features, function(f) {
		x <- as.numeric(dt[[f]])
		x <- x[!is.na(x)]
		n <- length(x)
		q <- stats::quantile(x, c(0.25, 0.5, 0.75), names = FALSE, type = 7)
		mu <- mean(x)
		z <- .centered(x)
		m2 <- mean(z^2)
		sd <- if (n > 1L) stats::sd(x) else NA_real_
		moments_ok <- n >= 3L && is.finite(m2) && m2 > 0 && !isTRUE(sd == 0)
		skew <- kurt <- NA_real_
		if (moments_ok) {
			skew <- mean(z^3) / m2^1.5
			kurt <- mean(z^4) / m2^2 - 3
		}
		## Infinite values leave no mean or spread (#294)
		if (any(is.infinite(x))) {
			mu <- sd <- NA_real_
			q[is.nan(q)] <- NA_real_
		}
		fence <- .agent_thresholds$outlier_iqr * (q[3] - q[1])
		list(
			feature = f, n = n, n_missing = meta$n_missing[match(f, meta$name)],
			mean = mu, sd = sd, min = min(x), q1 = q[1], median = q[2], q3 = q[3], max = max(x),
			skewness = skew, kurtosis = kurt,
			pct_zero = sum(x == 0) / n,
			pct_outlier = sum(is.finite(x) & (x < q[1] - fence | x > q[3] + fence)) / n,
			n_unique = meta$n_unique[match(f, meta$name)]
		)
	})
	tbl <- rbindlist(rows)
	set(tbl, j = "n", value = as.integer(tbl$n))
	new_de_stats("shape", tables = list(numeric = tbl))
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

#' Skewness (g1) of the values
#' @noRd
.skew <- function(x) {
	z <- .centered(x)
	m2 <- mean(z^2)
	if (!is.finite(m2) || m2 <= 0) return(0)
	mean(z^3) / m2^1.5
}
