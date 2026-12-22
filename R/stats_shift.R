#' The best single level shift of a series
#'
#' Two levels, one before and one after a point in time, compared with a straight line, and what is left around them. The
#' break is the one leaving the least variance, found with cumulative sums: linear in the rows, once they are sorted.
#'
#' Seasons beyond chance (see \code{.detect_seasons}) are then taken out and the break is looked for again. They are
#' measured around the two levels, not on the series as it is: a jump hides a season, and a season's means over the whole
#' series would hold a part of a jump that is not in the middle.
#'
#' Several series share the time of the break, but each has its own levels and line. A series is centred on its mean and
#' divided by its standard deviation first, so that none counts for more for its scale. One with too few points on a side
#' of the break says nothing about it and is left out of the rest.
#' @param x the times, without missing values, in any order.
#' @param y the values at those times, finite.
#' @param series the series of each value: integer codes from 1, each with a value.
#' @return \code{NULL} when no break leaves enough points on each side, otherwise a list:
#' \itemize{
#'   \item{time, share_before: the first time after the break, and the share of the values before it.}
#'   \item{before, after: the levels, seasons aside, averaged over the series.}
#'   \item{jump_sd: the jump in standard deviations within the levels, below 0 for a jump down; averaged over the series.}
#'   \item{least_sd: the smallest jump of a series, counted in the direction of \code{jump_sd}.}
#'   \item{line_ratio: the variance left around the levels, over that left around the lines.}
#'   \item{autocorrelation: that of neighbouring times around the levels, corrected for its bias in short series.}
#'   \item{flat: does no level hold a trend or a second jump (see \code{.flat_levels} and \code{.second_jump})?}
#'   \item{series, series_total, share: the series compared, all of them, and the share of the values in those compared.}
#' }
#' @noRd
.level_shift <- function(x, y, series = rep(1L, length(y))) {
	th <- .agent_thresholds
	ord <- order(x)
	x <- x[ord]
	y <- as.numeric(y[ord])
	series <- series[ord]
	t <- .time_days(x)
	n <- length(y)
	if (!n) return(NULL)
	## A break falls between two times, so values of the same time stay together
	last <- which(c(t[-1L] != t[-n], TRUE))
	times <- seq_along(last)
	breaks <- last[pmin(times, length(last) - times) >= th$level_shift_points & pmin(last, n - last) >= th$level_shift_share * n]
	if (!length(breaks)) return(NULL)

	center <- stats::ave(y, series)
	spread <- sqrt(stats::ave((y - center)^2, series))
	## A constant series has nothing but rounding errors around its mean
	spread[spread <= 1e-10 * abs(center)] <- Inf
	z <- (y - center) / spread
	best_break <- function(z) {
		## What a break explains in each series, summed over all of them up to each time
		gain <- stats::ave(.break_gain(z, series), series, FUN = function(e) c(e[1L], diff(e)))
		breaks[which.max(cumsum(gain)[breaks])]
	}
	side_of <- function(k) 2L * series - (seq_len(n) <= k)
	around <- function(z, side) {
		r <- z - stats::ave(z, side)
		r[abs(r) <= 1e-10] <- 0
		r
	}
	k <- best_break(z)
	r <- around(z, side_of(k))
	seasons <- .detect_seasons(x, r, NA, t[n] - t[1L], stats::median(diff(t[last])), 2 * max(series) - 1)
	absorbed <- 0
	for (p in seasons$period[.beyond_chance(.adjust_p(seasons$p))]) {
		index <- .season_index(x, p)
		z <- z - stats::ave(r, index)
		r <- r - stats::ave(r, index)
		absorbed <- absorbed + length(unique(index)) - 1
	}
	if (absorbed > 0) k <- best_break(z)

	## Only series with enough points on both sides; then side after side, each in time order
	side <- side_of(k)
	count <- matrix(tabulate(side, 2L * max(series)), 2L)
	compared <- which(count[1L, ] >= th$level_shift_points & count[2L, ] >= th$level_shift_points)
	if (!length(compared)) return(NULL)
	m <- length(compared)
	count <- count[, compared, drop = FALSE]
	rows <- which(series %in% compared)
	rows <- rows[order(side[rows])]
	side <- side[rows]
	z <- z[rows]
	when <- t[rows]
	code <- match(series[rows], compared)
	r <- around(z, side)

	by_series <- function(v) rowsum(v, code)[, 1L]
	level <- matrix(rowsum(z, side)[, 1L], 2L) / count
	jump <- level[2L, ] - level[1L, ]
	left <- by_series(r^2)
	jump_sd <- jump / sqrt(left / pmax(1, colSums(count) - 2 - absorbed / m))
	jump_sd[jump == 0] <- 0
	about_y <- z - stats::ave(z, code)
	about_t <- when - stats::ave(when, code)
	line <- sum(about_y^2) - sum(by_series(about_y * about_t)^2 / by_series(about_t^2))
	## Of neighbouring times, so that the values of one time do not count as each other's neighbours
	point <- cumsum(c(TRUE, diff(when) != 0 | diff(side) != 0))
	total <- rowsum(r, point)[, 1L] / sqrt(tabulate(point))
	of_side <- side[!duplicated(point)]
	i <- which(of_side[-1L] == of_side[-length(of_side)])
	neighbours <- if (sum(left) > 0) sum(total[i] * total[i + 1L]) / sum(left) else 0
	## An estimate from k times is about (1 + 4 r) / k too low, which hides a random walk in 10 of them
	k_side <- length(of_side) / (2 * m)
	neighbours <- (neighbours + 1 / k_side) / (1 - 4 / k_side)
	first <- match(compared, series)
	unscaled <- function(level) mean(center[first] + ifelse(is.finite(spread[first]), spread[first], 0) * level)
	list(
		time = x[k + 1L], share_before = k / n, before = unscaled(level[1L, ]), after = unscaled(level[2L, ]),
		jump_sd = mean(jump_sd), least_sd = min(jump_sd * sign(mean(jump_sd))), line_ratio = sum(left) / line,
		autocorrelation = neighbours, flat = .flat_levels(when, r, code, side %% 2L == 0L) && !.second_jump(when, r, side),
		series = m, series_total = max(series), share = length(rows) / n
	)
}

#' The variance a break after each value explains
#' @param z the values, in time order within each group.
#' @param group integer codes from 1 of the groups, each with its own break.
#' @return for each value, the drop of its group's sum of squares when it is split after that value into two levels; 0
#' for the last one.
#' @noRd
.break_gain <- function(z, group) {
	size <- tabulate(group)[group]
	at <- stats::ave(z, group, FUN = seq_along)
	sums <- stats::ave(z - stats::ave(z, group), group, FUN = cumsum)
	ifelse(at < size, sums^2 * size / (at * (size - at)), 0)
}

#' Does a side of a shift jump again?
#'
#' Such as a bump that goes back near the end, whose few last values make no trend. The second jump is as large as the
#' first must be, with at least \code{.agent_thresholds$level_shift_second} times on each side of it, and beyond chance
#' for the breaks and the sides tried: with many short series, one of them jumps in noise too.
#' @param t the times.
#' @param r the values around their level.
#' @param side integer codes of a series and a side, one after the other, each in time order.
#' @noRd
.second_jump <- function(t, r, side) {
	th <- .agent_thresholds
	side <- match(side, unique(side))
	n <- tabulate(side)
	explained <- .break_gain(r, side)
	last <- which(c(t[-1L] != t[-length(t)] | side[-1L] != side[-length(side)], TRUE))
	of_side <- side[last]
	before <- sequence(tabulate(of_side))
	last <- last[pmin(before, tabulate(of_side)[of_side] - before) >= th$level_shift_second]
	if (!length(last)) return(FALSE)
	total <- rowsum(r^2, side)[, 1L]
	tried <- tabulate(side[last], length(n))
	## The best break of each side
	k <- last[order(side[last], -explained[last])]
	k <- k[!duplicated(side[k])]
	s <- side[k]
	at <- k - (cumsum(n) - n)[s]
	left <- pmax(0, total[s] - explained[k]) / (n[s] - 2)
	left[left <= 1e-20 * total[s]] <- 0
	size <- explained[k] * n[s] / (at * (n[s] - at))
	jump <- ifelse(size > 0, sqrt(size / left), 0)
	p <- 2 * stats::pt(-jump * sqrt(at * (n[s] - at) / n[s]), n[s] - 2)
	any(jump >= th$level_shift_jump & .beyond_chance(pmin(1, p * tried[s] * length(n))))
}

#' Are the levels of a shift flat?
#'
#' A side is not when its values trend as the trend rule asks: an absolute Spearman correlation with time of at least
#' \code{.agent_thresholds$trend}, beyond chance. With several series that holds for each of them and for all together,
#' so that a slope they share is seen where each alone is too short to show it.
#' @param t the times.
#' @param r the values around their level.
#' @param code integer codes of the series.
#' @param after is the value after the break?
#' @noRd
.flat_levels <- function(t, r, code, after) {
	tests <- lapply(list(!after, after), function(rows) {
		s <- .spearman_within(t[rows], r[rows], code[rows])
		each <- if (length(s$groups) > 1L) s$groups else numeric()
		data.frame(rho = c(s$value, each), p = c(s$p, .p_correlation(each, tabulate(code[rows]))))
	})
	tests <- do.call(rbind, tests)
	!any(abs(tests$rho) >= .agent_thresholds$trend & .beyond_chance(.adjust_p(tests$p)))
}

#' Is it a change of level?
#' @param s output of \code{.level_shift}.
#' @return \code{TRUE} for a jump that is large enough, in every series, that two levels fit clearly better than a
#' straight line, and that leaves both sides flat, without a second jump and without strong autocorrelation (as a random walk's would have).
#' @noRd
.is_level_shift <- function(s) {
	th <- .agent_thresholds
	!is.null(s) && abs(s$jump_sd) >= th$level_shift_jump && s$least_sd >= th$level_shift_each &&
		s$share >= th$level_shift_series && s$line_ratio <= th$level_shift_line && s$flat &&
		s$autocorrelation < th$level_shift_autocorrelation
}
