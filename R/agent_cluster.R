## Cluster tendency: do the columns form clusters at all, and more than data without any? The rule is in agent_rules_goals.R

#' Mean silhouette of a clustering
#' @param d a distance matrix.
#' @param cluster integer cluster of each row.
#' @return the mean silhouette width; rows alone in a cluster count 0.
#' @noRd
.silhouette <- function(d, cluster) {
	k <- max(cluster)
	M <- vapply(seq_len(k), function(j) as.numeric(cluster == j), numeric(length(cluster)))
	size <- colSums(M)
	means <- sweep(d %*% M, 2, size, "/")
	own <- cbind(seq_along(cluster), cluster)
	a <- (means[own] * size[cluster]) / pmax(size[cluster] - 1, 1)
	means[own] <- Inf
	b <- apply(means, 1L, min)
	s <- (b - a) / pmax(a, b)
	s[size[cluster] < 2 | !is.finite(s)] <- 0
	mean(s)
}

#' Mean silhouette of each k
#' @param m a numeric matrix.
#' @return the mean silhouette of k-means for each of \code{.agent_thresholds$cluster_k}, named by k; \code{NA} for
#' those that cannot be fitted.
#' @noRd
.silhouettes <- function(m) {
	d <- as.matrix(stats::dist(m))
	vapply(stats::setNames(nm = .agent_thresholds$cluster_k), function(k) {
		fit <- tryCatch(suppressWarnings(stats::kmeans(m, centers = k, nstart = .agent_thresholds$cluster_starts)),
		                error = function(e) NULL)
		if (is.null(fit) || length(unique(fit$cluster)) != k) NA_real_ else .silhouette(d, fit$cluster)
	}, 0)
}

#' The silhouette k-means reaches without clusters
#'
#' k-means splits any data, and in a few columns even noise gets a silhouette above \code{cluster_weak}. As in the gap
#' statistic (Tibshirani and others, 2001), the reference is data spread evenly over the box of the data's principal
#' components.
#' @param m a numeric matrix.
#' @return the best mean silhouette of \code{.agent_thresholds$cluster_references} such data sets, of at most
#' \code{cluster_reference_rows} rows each.
#' @noRd
.chance_silhouette <- function(m) {
	z <- m %*% svd(m, nu = 0L)$v
	n <- min(nrow(z), .agent_thresholds$cluster_reference_rows)
	even <- function(x) stats::runif(n, min(x), max(x))
	best <- replicate(.agent_thresholds$cluster_references, max(-1, .silhouettes(apply(z, 2L, even)), na.rm = TRUE))
	max(best)
}

#' Is there a gap between the groups of a clustering?
#'
#' k-means cuts a curve, or a cloud that widens, into groups with a high silhouette although nothing separates them. Between
#' real groups few rows lie halfway from one centre to the next.
#' @param m a numeric matrix.
#' @param k the number of clusters.
#' @return \code{TRUE} when, for each cluster and its nearest one, the middle fifth of the way between their centres holds under
#' \code{.agent_thresholds$cluster_gap} of the rows that as wide a stretch around the emptier centre does.
#' @noRd
.has_gap <- function(m, k) {
	fit <- suppressWarnings(stats::kmeans(m, centers = k, nstart = .agent_thresholds$cluster_starts))
	apart <- as.matrix(stats::dist(fit$centers))
	diag(apart) <- Inf
	all(vapply(seq_len(k), function(a) {
		b <- which.min(apart[a, ])
		way <- fit$centers[b, ] - fit$centers[a, ]
		rows <- m[fit$cluster %in% c(a, b), , drop = FALSE]
		at <- drop(sweep(rows, 2L, fit$centers[a, ]) %*% way) / sum(way^2)
		near <- function(place) sum(abs(at - place) < 0.1)
		near(0.5) < .agent_thresholds$cluster_gap * max(1, min(near(0), near(1)))
	}, TRUE))
}

#' Cluster some columns by k-means
#' @param x a data.table of numeric columns, missing values allowed.
#' @return \code{NULL} with too few complete rows or no column with a standard deviation above 0 on them, else a list
#' with \code{columns} (those with one), \code{k} (the best), \code{silhouette} (that k's mean silhouette),
#' \code{by_k} (the mean silhouette of each k tried, named by k), \code{chance} (see \code{.chance_silhouette}),
#' \code{structured}: is the silhouette high enough, and beyond chance?, \code{gap} (see \code{.has_gap}; \code{NA} without
#' structure) and \code{rows_share}, the share of the rows that are complete.
#' @noRd
.cluster_fit <- function(x) {
	th <- .agent_thresholds
	## Not inside the brackets, where `x` would be a column of that name
	complete <- stats::complete.cases(x)
	x <- x[complete]
	if (nrow(x) < th$cluster_min_rows) return(NULL)
	cols <- names(x)[vapply(x, stats::sd, 0) > 0]
	if (!length(cols)) return(NULL)
	m <- scale(as.matrix(.sample_rows(x[, cols, with = FALSE], th$cluster_rows, 1L)$dt))
	by_k <- .with_seed(1L, .silhouettes(m))
	if (all(is.na(by_k))) return(NULL)
	best <- which.max(by_k)
	s <- by_k[[best]]
	chance <- .with_seed(1L, .chance_silhouette(m))
	k <- as.integer(names(by_k)[best])
	structured <- s >= th$cluster_weak && s > chance
	list(columns = cols, k = k, silhouette = s, by_k = by_k, chance = chance, structured = structured,
	     gap = if (structured) .with_seed(1L, .has_gap(m, k)) else NA, rows_share = mean(complete))
}

#' Cluster tendency
#'
#' The numeric columns with a standard deviation above 0 (the response and the columns of \code{.cluster_left_out}
#' aside), scaled on their complete rows, are sampled to \code{.agent_thresholds$cluster_rows} rows and clustered by
#' k-means for each k of \code{cluster_k}. Skewed columns are transformed by \code{log1p} first, by the baseline's rule. Columns whose shape alone forms groups (see
#' \code{.shape_groups}) can hide the groups of the others or pass for groups, so the others are clustered first; only
#' when those have no structure are all the columns clustered.
#' @param ctx the report's context.
#' @return \code{NULL} when too few columns or rows, else what \code{.cluster_fit} gives for the columns clustered, with
#' \code{logged} (those transformed), \code{left_out} (the columns left out for their shape) and \code{shape} (those
#' that may be all there is to the structure found). The last two are named by cause.
#' @noRd
.cluster_tendency <- function(ctx) {
	spread <- .cluster_spread(ctx)
	if (is.null(spread)) return(NULL)
	cols <- spread$feature
	if (length(cols) < 2L) return(NULL)
	finite <- function(v) replace(v, !is.finite(v), NA_real_)
	## As a list: in the brackets a column named .N or .I would stop data.table
	x <- setDT(lapply(as.list(ctx$sample)[cols], function(v) finite(as.numeric(v))))
	logged <- cols[vapply(x, function(v) .learn_numeric(v, TRUE)$log, TRUE)]
	if (length(logged)) set(x, j = logged, value = lapply(x[, logged, with = FALSE], log1p))
	cause <- vapply(cols, function(col) .shape_groups(x[[col]][!is.na(x[[col]])], col %in% logged), "")
	shape <- stats::setNames(cols, cause)[!is.na(cause)]
	none <- character()
	r <- if (length(shape) && anyNA(cause)) .cluster_fit(x[, cols[is.na(cause)], with = FALSE])
	if (isTRUE(r$structured)) {
		left_out <- shape
		shape <- none
	} else {
		r <- .cluster_fit(x)
		if (length(r$columns) < 2L) return(NULL)
		left_out <- none
		shape <- if (r$structured) shape[shape %in% r$columns] else none
	}
	c(r, list(logged = intersect(r$columns, logged), left_out = left_out, shape = shape))
}

#' What k-means may separate in a column without clusters
#' @param v numeric, without missing values.
#' @param logged is it transformed by \code{log1p}?
#' @return \code{"zeros from non-zeros"} or \code{"repeated values from the rest"} when one value is in at least
#' \code{.agent_thresholds$cluster_repeated} of the rows, \code{"extreme values from the rest"} when very skewed or
#' heavy-tailed, \code{"the few distinct values"} with at most \code{.agent_thresholds$cluster_few_values} of them
#' (such as weekdays, where every value repeats and k-means splits between them), else \code{NA}. A transformed column
#' counts as very skewed from a lower skewness: with several of them, those that happen to be the least skewed would
#' otherwise pass for groups.
#' @noRd
.shape_groups <- function(v, logged = FALSE) {
	u <- unique(v)
	count <- tabulate(match(v, u))
	if (max(count) >= .agent_thresholds$cluster_repeated * length(v)) {
		return(if (u[which.max(count)] == 0) "zeros from non-zeros" else "repeated values from the rest")
	}
	least <- .agent_thresholds[[if (logged) "cluster_log_skewed" else "skewed"]]
	z <- .centered(v)
	tails <- mean(z^4) / mean(z^2)^2 - 3
	if (abs(.skew(v)) >= least || isTRUE(tails >= .agent_thresholds$heavy_tails)) return("extreme values from the rest")
	if (length(u) <= .agent_thresholds$cluster_few_values) "the few distinct values" else NA_character_
}
