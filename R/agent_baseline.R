#' Baseline model
#'
#' Fit a plain model on automatically cleaned features and say how well it predicts \code{response} on held-out
#' rows: a yardstick for what the features carry, before any modelling. A numeric response gets a linear regression,
#' a binary one a logistic regression, and one with 3 to 10 classes one-vs-rest logistic regressions. Only base R's
#' \code{stats} is used. \code{agent_report} gives the same baseline, for the predict goal.
#'
#' The data is cleaned in this order, with every statistic learned on the training rows only:
#' \itemize{
#'   \item{Rows whose response is missing are dropped. Columns that are identifier-like (a different value in every
#'   row), constant or all missing are dropped.}
#'   \item{Dates and date-times are split into year, month and weekday, and hour when the column has a time part;
#'   a part with one value is left out, and the recipe names those kept.}
#'   \item{Numeric columns: one whose most common value (missing values counted as the median) covers 99\% of the
#'   rows is dropped as near-constant. Missing values are replaced by the median, with a \code{<column>_missing} 0/1
#'   flag when any was missing; \code{log1p} is applied when the minimum is at least 0 and the skewness at least 1 in
#'   absolute value; the column is then standardised.}
#'   \item{Character, factor and logical columns: missing values are replaced by the most frequent level, with a
#'   flag as above, and levels outside the 10 most frequent, or with under 1\% of the rows, are lumped into "Other";
#'   a column with no level that large is dropped ("all levels rare"), and one left with a single level is dropped
#'   as near-constant.}
#'   \item{Of two numeric columns correlating at 0.95 or more in absolute value, the one less correlated with the
#'   response (for a class response, the largest correlation with a class's 0/1 indicator) is dropped, taking pairs in
#'   decreasing correlation, and the recipe names the one it duplicates, and what became of that one when it was dropped
#'   too. A model column (a level's dummy, a missing flag) whose
#'   coefficient the fit cannot estimate (aliased with others) is left out and the model refitted; the feature goes
#'   only when all its model columns do. Features dropped after cleaning are listed with an importance of 0.}
#'   \item{Columns missing in the same rows share one missing flag, named after the first of them.}
#'   \item{Of more than 500 model columns, the 500 most correlated with the response (as for near-duplicates) are kept, so
#'   that the fit takes seconds; the recipe says so, and names the features left without any.}
#' }
#' Data with more than \code{max_rows} rows is sampled (see \code{agent_report}, "Sampling"), then split at random,
#' 80\% to train and 20\% to test, with the same seed. The user's random numbers are left as they were. Warnings
#' that fitted probabilities are 0 or 1 are not shown: they set \code{note} to "perfect separation".
#'
#' Importance is by permutation on the test rows: each original column is shuffled (a date's parts together), 10 times
#' with up to 1,000 test rows and once with more, and the loss, averaged over the shuffles, rises by some amount:
#' RMSE for a regression, log loss for a classification. A column's importance is its share of the total rise, columns
#' whose loss fell counting as 0. A column of noise has a share too: some loss rises by chance. So the rise in each
#' test row's average loss (the squared error for a regression) is tested for a mean above 0 with a one-sided t test,
#' adjusted over the columns (Benjamini-Hochberg).
#' @section Forecast: With \code{goal = "forecast"} the response must be numeric and the data must have a date or
#' date-time column. If repeated times are told apart by a column or pair of columns (the series key of
#' \code{agent_report}), each series is scored on its own, the 10 with the most rows at most, and the errors are
#' averaged weighted by held-out points. Rows with the same time in a series are averaged. Rows with a missing response,
#' time or key are dropped (\code{rows_dropped}, with the columns concerned in \code{dropped_for}). Each series
#' is cut at the last 20\% of its distinct time points: the held-out points are forecast from the training points
#' alone. A series needs at least 10 held-out points and 2 full seasons of training data (20 training
#' points without a season), or it is skipped and listed in the recipe; with no series left it is an error. The season
#' is the strongest one \code{agent_report}'s seasonality finding detects in the training rows (large enough, and
#' beyond chance): hour of day (steps under a day), weekday or month. Yardsticks:
#' \code{last_value} (the last training value), \code{seasonal_repeat} (the last season's value at the same hour,
#' weekday or month; none without a season) and the linear model, whose terms are a factor for each detected season with
#' 2 levels in training and, when the trend is beyond chance in the training part (the Spearman correlation with time
#' once the seasons are taken out, adjusted with the tests of the seasons and of the other series) and validation
#' prefers it, numeric time in days. The form is chosen on the training part alone: its last 20\% validates a model with
#' and one without the trend (both fitted on the rest), the lower error wins, and the trend is left out when the rest is
#' too short; the recipe says which and gives the two errors. Importance is the rise in held-out error when a term is
#' dropped and the model refitted (negative rises counting as 0), as shares of the chosen model's terms. The result has
#' \code{type = "forecast"}; \code{metrics} holds \code{mae_last}, \code{mae_seasonal}, \code{mae_model},
#' \code{mae_mean}, \code{skill_seasonal} and \code{skill_model} (one minus the error over \code{mae_last}),
#' \code{n_train}, \code{n_test}, \code{n_series}, \code{season} and \code{horizon} (the held-out span in days);
#' \code{model} is the list of fitted models, and \code{series} the held-out times and errors of each, with the validation
#' errors with and without the trend (\code{val_trend}, \code{val_level}), the choice (\code{use_trend}) and the slope.
#' @param data input data, as \link{create_report} takes it. \code{NaN} is read as \code{NA}.
#' @param response name (or position) of the response column.
#' @param seed an integer seed for the sample, the split and the shuffles. \code{goal = "forecast"} draws nothing at random:
#' it only keeps the seed in its result.
#' @param max_rows most rows to use; more are sampled. Not used by \code{goal = "forecast"}, which does not sample.
#' @param goal "predict" (the default) fits the baseline above. "forecast" scores a time-based holdout instead, as
#' described under "Forecast".
#' @param time for \code{goal = "forecast"}, the date or date-time column to order by; the first one found when
#' \code{NULL}.
#' @return an object of class \code{de_agent_baseline}, a list with
#' \itemize{
#'   \item{type: "regression", "binary" or "multiclass".}
#'   \item{model: the fitted \code{lm} or \code{glm}; for "multiclass" a list of \code{glm}s, one per class.}
#'   \item{metrics: a one-row data.frame, on the test rows. Regression: \code{r2}, \code{rmse}, and \code{rmse_mean}
#'   (predicting the training mean). Binary: \code{auc}, \code{accuracy} and \code{accuracy_majority} (always
#'   guessing the more frequent class). Multiclass: \code{accuracy}, \code{balanced_accuracy} and
#'   \code{accuracy_majority}. All have \code{n_train} and \code{n_test}.}
#'   \item{p_value: how often a model that predicts nothing would score as well on the test rows: the one-sided t test
#'   of the correlation between predictions and response for a regression, the Wilcoxon test behind the AUC for a binary
#'   response, and the binomial test of the accuracy against the most frequent class's share of the training rows for
#'   "multiclass". \code{NULL} for a forecast.}
#'   \item{importance: a data.frame of \code{feature}, \code{importance} and \code{p_adjusted}, in decreasing order of
#'   importance; the importances are shares and sum to 1. \code{p_adjusted} says how easily chance alone would make the
#'   loss rise (see above); it is \code{NA} for features dropped after cleaning, and not there for a forecast.}
#'   \item{recipe: a data.frame of \code{column} and \code{action}, one row for each thing done to a column.}
#'   \item{rows_dropped: rows without a response.}
#'   \item{seed, split: the seed, and "random 80/20".}
#'   \item{response, features, cleaning, positive, majority, note, has_date: the response; the columns used; what was learned
#'   to clean each of them (for the model's use, on the training rows); the less frequent
#'   class of a binary response, and the most frequent class (\code{NULL} for a regression); "perfect separation" or
#'   \code{NULL}; and whether the data has a date column.}
#' }
#' A column's name with characters that cannot be seen, or of more than 60 characters, is given as \code{agent_report} prints
#' it (see "Text from the data" there).
#' @export
#' @seealso \link{agent_report}, whose predict goal reports the baseline.
#' @examples
#' agent_baseline(mtcars, "mpg")
agent_baseline <- function(data, response, seed = 1L, max_rows = 1e5, goal = c("predict", "forecast"), time = NULL) {
	goal <- match.arg(goal)
	.check_count(max_rows, "max_rows")
	if (!(is.numeric(seed) && length(seed) == 1L && !is.na(seed))) stop("`seed` must be one number.", call. = FALSE)
	dt <- .with_shown_names(.without_nan(.plottable(.as_dt(.without_posixlt(data, "data")$data)$dt)))
	if (is.null(response)) stop("`response` must be one column name.", call. = FALSE)
	response <- .check_shown_column(dt, response, "response")
	if (goal == "forecast") return(.forecast_baseline_standalone(dt, response, time, as.integer(seed)))
	.baseline_run(dt, response, as.integer(seed), max_rows)
}

## Cleaning

#' Is a column identifier-like?
#' @param dt input data.table.
#' @param meta output of \code{.col_meta(dt)}.
#' @return a logical vector, one element per column: text, factor, logical or integer columns with a different
#' value in every row, in data with at least \code{.agent_thresholds$id_min_rows} rows.
#' @noRd
.id_like <- function(dt, meta) {
	is_integer <- vapply(dt, is.integer, TRUE)
	(meta$kind == "discrete" | (meta$kind == "continuous" & is_integer)) & meta$n_unique %in% nrow(dt) &
		nrow(dt) >= .agent_thresholds$id_min_rows
}

#' Is a column a date or a date-time?
#' @noRd
.is_date <- function(x) inherits(x, "Date") || inherits(x, "POSIXt")

#' Skewness (g1) of the values
#' @noRd
.skew <- function(x) {
	z <- .centered(x)
	m2 <- mean(z^2)
	if (!is.finite(m2) || m2 <= 0) return(0)
	mean(z^3) / m2^1.5
}

#' Order the levels of a categorical column
#' @param x a character vector.
#' @return the distinct non-missing values, most frequent first, ties by name.
#' @noRd
.levels_by_count <- function(x) {
	tab <- table(x[!is.na(x)])
	names(tab)[order(-as.integer(tab), names(tab), method = "radix")]
}

#' Learn the cleaning of the features
#'
#' The statistics every cleaning step needs, from the training rows only.
#' @param train the training rows, a data.table.
#' @param features the columns to clean (not the response).
#' @param meta output of \code{.col_meta(train)}.
#' @return a list with \code{specs}, a named list with each kept column's recipe (see \code{.baseline_encode}), and
#' \code{recipe}, the data.frame of \code{column} and \code{action}.
#' @noRd
.baseline_learn <- function(train, features, meta) {
	max_levels <- .agent_thresholds$baseline_levels
	id_like <- stats::setNames(.id_like(train, meta), meta$name)
	actions <- list()
	act <- function(column, action) actions[[length(actions) + 1L]] <<- data.frame(column = column, action = action)
	specs <- list()
	for (f in features) {
		x <- train[[f]]
		i <- match(f, meta$name)
		if (meta$kind[i] == "all_missing") {
			act(f, "dropped: all missing")
			next
		}
		if (id_like[[f]]) {
			act(f, "dropped: id-like")
			next
		}
		if (meta$constant[i] %in% TRUE) {
			act(f, "dropped: constant")
			next
		}
		flag <- any(is.na(x))
		if (.is_date(x)) {
			parts <- .date_parts(x)
			spec <- list(type = "date", flag = flag, parts = list(
				year = .learn_numeric(parts$year, FALSE),
				month = .learn_categorical(parts$month, Inf),
				weekday = .learn_categorical(parts$weekday, Inf)
			))
			if (!is.null(parts$hour)) spec$parts$hour <- .learn_numeric(parts$hour, FALSE)
			## A part with a single value (such as the year of a single year of data) says nothing
			varies <- vapply(names(spec$parts), function(p) {
				v <- parts[[p]]
				length(unique(v[!is.na(v)])) > 1L
			}, TRUE)
			spec$parts <- spec$parts[varies]
			if (!length(spec$parts)) {
				act(f, "dropped: every part of the date is constant")
				next
			}
			constant <- names(varies)[!varies]
			act(f, paste0("date split into ", paste(names(spec$parts), collapse = ", "),
			              if (length(constant)) paste0(" (", .join_words(constant), " constant, left out)")))
		} else if (is.numeric(x)) {
			x <- as.numeric(x)
			x[!is.finite(x)] <- NA_real_
			flag <- any(is.na(x))
			## The most common value, with missing values counted as the median that replaces them
			z <- ifelse(is.na(x), stats::median(x, na.rm = TRUE), x)
			if (max(tabulate(match(z, unique(z)))) / length(z) >= .agent_thresholds$baseline_near_constant) {
				act(f, "dropped: near-constant")
				next
			}
			spec <- .learn_numeric(x, TRUE)
			spec$flag <- flag
			if (flag) act(f, "imputed median + missing flag")
			if (spec$log) act(f, "log1p")
		} else {
			x <- as.character(x)
			spec <- .learn_categorical(x, max_levels, .agent_thresholds$baseline_rare_share)
			if (spec$n_kept == 0L) {
				act(f, "dropped: all levels rare")
				next
			}
			if (length(spec$levels) < 2L) {
				act(f, "dropped: near-constant")
				next
			}
			spec$flag <- flag
			if (flag) act(f, "imputed mode + missing flag")
			if (spec$lumped) {
				act(f, paste0("rare levels lumped (top ", max_levels, " and >= ", .pct(.agent_thresholds$baseline_rare_share), " kept)"))
			}
		}
		specs[[f]] <- spec
	}
	recipe <- if (length(actions)) do.call(rbind, actions) else data.frame(column = character(), action = character())
	list(specs = specs, recipe = recipe)
}

#' Share missing flags between columns missing in the same rows
#'
#' Such columns would give identical flags: the first column still in the model keeps its flag for the group, the
#' others' recipe rows say so. Run after the near-duplicates are dropped, so the flag stays with a column that is
#' in the model.
#' @param specs the cleaning of each feature.
#' @param recipe the recipe so far.
#' @param train the training rows.
#' @return a list with \code{specs} and \code{recipe}.
#' @noRd
.share_missing_flags <- function(specs, recipe, train) {
	flagged <- names(specs)[vapply(specs, function(sp) isTRUE(sp$flag), TRUE)]
	if (length(flagged) < 2L) return(list(specs = specs, recipe = recipe))
	key <- vapply(flagged, function(f) {
		x <- train[[f]]
		miss <- if (is.numeric(x)) is.na(x) | !is.finite(x) else is.na(x)
		paste(which(miss), collapse = ",")
	}, "")
	for (k in unique(key)) {
		members <- flagged[key == k]
		for (m in members[-1L]) {
			specs[[m]]$flag <- FALSE
			idx <- recipe$column == m & grepl(" \\+ missing flag$", recipe$action)
			recipe$action[idx] <- sub(" \\+ missing flag$", paste0(" (missing flag shared with ", members[1L], ")"), recipe$action[idx])
		}
	}
	list(specs = specs, recipe = recipe)
}

#' Year, month, weekday and hour of dates
#' @param x a Date or POSIXt vector.
#' @param hour give the hour? \code{NULL} gives it when a date-time has a time part.
#' @return a list with \code{year} (numeric), \code{month} and \code{weekday} (character), and \code{hour} (numeric)
#' when a date-time has a time part.
#' @noRd
.date_parts <- function(x, hour = NULL) {
	out <- list(
		year = as.numeric(format(x, "%Y")), month = format(x, "%m"), weekday = format(x, "%u")
	)
	if (is.null(hour)) hour <- inherits(x, "POSIXt") && any(format(x[!is.na(x)], "%H%M%S") != "000000")
	if (hour) out$hour <- as.numeric(format(x, "%H"))
	out
}

#' Learn how to clean a numeric column
#' @param x numeric, with non-finite values already missing.
#' @param log may \code{log1p} be applied?
#' @return a list: \code{median}, \code{log}, \code{center} and \code{scale} (of the transformed, imputed values).
#' @noRd
.learn_numeric <- function(x, log) {
	x <- as.numeric(x)
	med <- stats::median(x, na.rm = TRUE)
	v <- x[!is.na(x)]
	log <- log && length(v) > 0L && min(v) >= 0 && abs(.skew(v)) >= .agent_thresholds$skewed
	z <- ifelse(is.na(x), med, x)
	if (log) z <- log1p(z)
	sdz <- stats::sd(z)
	## Values too large or too small for a standard deviation are brought to a size the model can use all the same (#307)
	if (is.infinite(sdz) || (isTRUE(sdz == 0) && any(z != z[1L]))) sdz <- max(abs(z))
	list(type = "numeric", median = med, log = log, center = mean(z), scale = if (is.finite(sdz) && sdz > 0) sdz else 1, flag = FALSE)
}

#' Learn how to clean a categorical column
#' @param x a character vector.
#' @param max_levels most levels kept; the others are lumped into "Other".
#' @param min_share least share of the training rows (missing ones included) a level needs to be kept.
#' @return a list: \code{mode}, \code{levels} (the model's levels, most frequent first; "Other" last when lumped)
#' \code{lumped} and \code{n_kept}, the number of levels kept.
#' @noRd
.learn_categorical <- function(x, max_levels, min_share = 0) {
	lv <- .levels_by_count(x)
	share <- vapply(lv, function(l) sum(x == l, na.rm = TRUE), 0) / length(x)
	keep <- seq_along(lv) <= max_levels & share >= min_share
	lumped <- !all(keep)
	lv <- if (lumped) c(lv[keep], "Other") else lv
	list(type = "categorical", mode = lv[1L], levels = lv, lumped = lumped, flag = FALSE, n_kept = sum(keep))
}

#' Apply the cleaning to rows
#'
#' @param specs the \code{specs} of \code{.baseline_learn}.
#' @param dt rows with the features' columns, a data.table.
#' @return a data.frame of numbers: for a numeric column the standardised value (and its \code{_missing} flag),
#' for a categorical column a 0/1 column for each level but the first, for a date its parts the same ways; with
#' the attribute \code{owner}, the column each model column comes from.
#' @noRd
.baseline_encode <- function(specs, dt) {
	cols <- list()
	owner <- character()
	for (f in names(specs)) {
		spec <- specs[[f]]
		x <- dt[[f]]
		fc <- list()
		if (spec$type == "date") {
			parts <- .date_parts(x, hour = !is.null(spec$parts$hour))
			for (p in names(spec$parts)) fc <- c(fc, .encode_one(paste0(f, "_", p), spec$parts[[p]], parts[[p]]))
			missing <- is.na(x)
		} else {
			if (spec$type == "numeric") {
				x <- as.numeric(x)
				x[!is.finite(x)] <- NA_real_
			} else {
				x <- as.character(x)
			}
			fc <- .encode_one(f, spec, x)
			missing <- is.na(x)
		}
		if (spec$flag) fc[[paste0(f, "_missing")]] <- as.numeric(missing)
		## Design columns the fit found aliased are left out
		if (length(spec$exclude)) fc <- fc[setdiff(names(fc), spec$exclude)]
		cols <- c(cols, fc)
		owner <- c(owner, rep(f, length(fc)))
	}
	out <- as.data.frame(cols, optional = TRUE, stringsAsFactors = FALSE)
	## Making the data frame translates the names, which a C locale cannot do for accents
	names(out) <- names(cols)
	attr(out, "owner") <- owner
	out
}

#' Encode a column
#' @return a named list of numeric vectors.
#' @noRd
.encode_one <- function(name, spec, x) {
	if (spec$type == "numeric") {
		z <- ifelse(is.na(x), spec$median, x)
		if (spec$log) z <- log1p(pmax(z, 0))
		return(stats::setNames(list((z - spec$center) / spec$scale), name))
	}
	x[is.na(x)] <- spec$mode
	## A level not seen in training is "Other" when it was lumped, else the mode
	x[!(x %in% spec$levels)] <- if (spec$lumped) "Other" else spec$mode
	lv <- spec$levels[-1L]
	if (!length(lv)) return(list())
	out <- lapply(lv, function(l) as.numeric(x == l))
	stats::setNames(out, paste0(name, "=", lv))
}

## Metrics

#' Area under the ROC curve, by the Mann-Whitney rank formula
#' @param p predicted probabilities.
#' @param y logical: positive?
#' @return a number, \code{NA} when a class is missing.
#' @noRd
.auc <- function(p, y) {
	n1 <- sum(y)
	n0 <- sum(!y)
	if (n1 == 0L || n0 == 0L) return(NA_real_)
	(sum(rank(p)[y]) - n1 * (n1 + 1) / 2) / (n1 * n0)
}

#' Log loss of each row
#' @param p probabilities of the true classes.
#' @noRd
.log_loss <- function(p) -log(pmin(pmax(p, 1e-15), 1 - 1e-15))

#' Predict with a fitted lm or glm
#'
#' By hand, so that a column the fit could not estimate (aliased, with a missing coefficient) counts for nothing
#' instead of making \code{predict} warn.
#' @param model an \code{lm} or \code{glm}.
#' @param X a matrix with a column of 1s and the model columns, in the order of the fit.
#' @return the predictions of an lm, and the probabilities of a glm.
#' @noRd
.model_predict <- function(model, X) {
	beta <- stats::coef(model)
	beta[is.na(beta)] <- 0
	eta <- as.vector(X %*% beta)
	if (inherits(model, "glm")) model$family$linkinv(eta) else eta
}

#' Fit a glm, noting perfect separation
#' @return the fit, with attribute \code{separated}.
#' @noRd
.fit_glm <- function(y, X) {
	separated <- FALSE
	fit <- withCallingHandlers(
		stats::glm(.response ~ ., data = cbind(.response = y, X), family = stats::binomial(), control = stats::glm.control(maxit = 50L)),
		warning = function(w) {
			if (grepl("fitted probabilities numerically 0 or 1|did not converge", conditionMessage(w))) {
				separated <<- TRUE
				invokeRestart("muffleWarning")
			}
		}
	)
	attr(fit, "separated") <- separated
	fit
}

## Fit

#' Recipe action for an aliased design column
#' @param column the model column's name: \code{<feature>=<level>}, \code{<feature>_<part>=<level>} of a date,
#' \code{<feature>_missing}, or the feature's name.
#' @param feature the feature it belongs to.
#' @noRd
.alias_action <- function(column, feature) {
	if (column == paste0(feature, "_missing")) return("missing flag aliased, left out")
	rest <- substring(column, nchar(feature) + 1L)
	if (startsWith(rest, "=")) return(paste0("level ", .short_level(substring(rest, 2L)), " aliased, left out"))
	## A date's part, and of a month or a weekday which one
	if (startsWith(rest, "_")) return(paste0(sub("=", " ", substring(rest, 2L), fixed = TRUE), " aliased, left out"))
	"column aliased, left out"
}

#' Drop near-duplicate numeric features
#'
#' Of each pair of numeric features whose training columns correlate at least \code{baseline_duplicate_r} in
#' absolute value, the one less related to the response goes, taking pairs in decreasing correlation.
#' @param specs the cleaning of each feature (see \code{.baseline_learn}).
#' @param X the encoded training rows.
#' @param targets a list of numeric vectors the features are compared with: the response, or the 0/1 indicator of
#' each class (the largest absolute correlation counts).
#' @return a list with \code{specs} (without the duplicates), \code{recipe} (the \code{column} and \code{action} of
#' each) and \code{dropped} (their names).
#' @noRd
.drop_near_duplicates <- function(specs, X, targets) {
	none <- list(specs = specs, recipe = data.frame(column = character(), action = character()), dropped = character())
	nums <- names(specs)[vapply(specs, function(sp) sp$type == "numeric", TRUE)]
	if (length(nums) < 2L) return(none)
	cm <- suppressWarnings(stats::cor(X[nums]))
	relevance <- .relevance(X[nums], targets)
	pairs <- which(upper.tri(cm) & is.finite(cm) & abs(cm) >= .agent_thresholds$baseline_duplicate_r, arr.ind = TRUE)
	if (!nrow(pairs)) return(none)
	pairs <- pairs[order(-abs(cm[pairs]), pairs[, 1L], pairs[, 2L]), , drop = FALSE]
	alive <- stats::setNames(rep(TRUE, length(nums)), nums)
	actions <- list()
	for (k in seq_len(nrow(pairs))) {
		a <- nums[pairs[k, 1L]]
		b <- nums[pairs[k, 2L]]
		if (!(alive[[a]] && alive[[b]])) next
		keep <- if (relevance[[b]] > relevance[[a]]) b else a
		drop <- if (keep == a) b else a
		alive[[drop]] <- FALSE
		actions[[length(actions) + 1L]] <- data.frame(
			column = drop, kept = keep, action = paste0("dropped: near-duplicate of ", keep, " (r = ", signif(cm[a, b], 3), ")")
		)
	}
	if (!length(actions)) return(none)
	recipe <- do.call(rbind, actions)
	## The column kept may have gone later, as a duplicate of a third
	for (i in which(recipe$kept %in% recipe$column)) {
		final <- recipe$kept[i]
		while (final %in% recipe$column) final <- recipe$kept[match(final, recipe$column)]
		recipe$action[i] <- paste0(recipe$action[i], ", itself dropped for ", final)
	}
	recipe$kept <- NULL
	list(specs = specs[setdiff(names(specs), recipe$column)], recipe = recipe, dropped = recipe$column)
}

#' How much each model column goes with the response
#' @param x a list of numeric columns.
#' @param targets see \code{.drop_near_duplicates}.
#' @return for each column its largest absolute correlation with one of the targets, 0 when it has none.
#' @noRd
.relevance <- function(x, targets) {
	vapply(x, function(v) {
		r <- vapply(targets, function(t) suppressWarnings(abs(stats::cor(v, t))), 0)
		max(c(0, r), na.rm = TRUE)
	}, 0)
}

#' Keep the model columns that go with the response most
#'
#' The time of a fit grows with the square of the number of columns, and 100 categories of 10 levels make 1,000 (#317).
#' @param specs the cleaning of each feature.
#' @param train the training rows.
#' @param targets see \code{.drop_near_duplicates}.
#' @return a list as \code{.drop_near_duplicates} gives; without anything to do when there are at most
#' \code{.agent_thresholds$baseline_columns}.
#' @noRd
.limit_columns <- function(specs, train, targets) {
	most <- .agent_thresholds$baseline_columns
	none <- list(specs = specs, recipe = data.frame(column = character(), action = character()), dropped = character())
	x <- .baseline_encode(specs, train)
	if (ncol(x) <= most) return(none)
	owner <- attr(x, "owner")
	left_out <- !(seq_along(x) %in% order(-.relevance(x, targets))[seq_len(most)])
	for (f in unique(owner[left_out])) specs[[f]]$exclude <- c(specs[[f]]$exclude, names(x)[left_out & owner == f])
	gone <- setdiff(names(specs), owner[!left_out])
	recipe <- data.frame(
		column = c("model", gone),
		action = c(
			paste0("the ", .count(most), " of ", .count(ncol(x)), " model columns most correlated with the response are kept"),
			rep(paste0("dropped: not among the ", .count(most), " model columns kept"), length(gone))
		), stringsAsFactors = FALSE
	)
	list(specs = specs[setdiff(names(specs), gone)], recipe = recipe, dropped = gone)
}

#' Fit the model and score it
#' @param type "regression", "binary" or "multiclass".
#' @param specs the cleaning of each feature.
#' @param train,test the rows.
#' @param y_train,y_test the response of those rows.
#' @param lv,positive,majority the classes, the positive class and the most frequent one (\code{NULL} for a
#' regression).
#' @return a list with \code{model}, \code{metrics} (without the row counts), \code{p_value}, \code{note}, \code{loss}
#' (a function of encoded test rows giving the loss of each: the squared error, or the log loss; the rows may be the
#' test rows several times over), \code{X_test} (those rows: a matrix with a column of 1s before the model columns),
#' \code{design} (the \code{feature} and \code{column} of each model
#' column) and \code{aliased}: the rows of \code{design} the fit could not estimate.
#' @noRd
.baseline_fit <- function(type, specs, train, test, y_train, y_test, lv, positive, majority) {
	X_train <- .baseline_encode(specs, train)
	## Syntactic names for the formula, apart from the response's own column
	original <- names(X_train)
	safe <- make.names(c(".response", original), unique = TRUE)[-1L]
	owner <- stats::setNames(attr(X_train, "owner"), safe)
	names(X_train) <- safe
	X_test <- cbind(1, as.matrix(.baseline_encode(specs, test)))
	colnames(X_test) <- c("(Intercept)", safe)
	note <- NULL
	if (type == "regression") {
		model <- stats::lm(.response ~ ., data = cbind(.response = as.numeric(y_train), X_train))
		predict_fun <- function(X) .model_predict(model, X)
		pred <- predict_fun(X_test)
		yt <- as.numeric(y_test)
		sse <- sum((yt - pred)^2)
		sst <- sum((yt - mean(as.numeric(y_train)))^2)
		metrics <- data.frame(
			r2 = if (sst > 0) 1 - sse / sst else NA_real_, rmse = sqrt(mean((yt - pred)^2)),
			rmse_mean = sqrt(mean((yt - mean(as.numeric(y_train)))^2))
		)
		p_value <- .p_better(suppressWarnings(stats::cor(.near_one(pred), .near_one(yt))), length(yt))
		loss <- function(X) (yt - predict_fun(X))^2
		models <- list(model)
	} else if (type == "binary") {
		model <- .fit_glm(y_train == positive, X_train)
		if (isTRUE(attr(model, "separated"))) note <- "perfect separation"
		predict_fun <- function(X) .model_predict(model, X)
		p <- predict_fun(X_test)
		pos <- y_test == positive
		metrics <- data.frame(
			auc = .auc(p, pos), accuracy = mean((p >= 0.5) == pos), accuracy_majority = mean(y_test == majority)
		)
		## The Wilcoxon test, whose statistic is the AUC
		n_pos <- as.numeric(sum(pos))
		n_neg <- sum(!pos)
		p_value <- stats::pnorm((metrics$auc - 0.5) / sqrt((n_pos + n_neg + 1) / (12 * n_pos * n_neg)), lower.tail = FALSE)
		loss <- function(X) {
			p <- predict_fun(X)
			.log_loss(ifelse(rep_len(pos, length(p)), p, 1 - p))
		}
		models <- list(model)
	} else {
		model <- stats::setNames(lapply(lv, function(l) .fit_glm(y_train == l, X_train)), lv)
		if (any(vapply(model, function(m) isTRUE(attr(m, "separated")), TRUE))) note <- "perfect separation"
		predict_fun <- function(X) {
			p <- vapply(model, function(m) .model_predict(m, X), numeric(nrow(X)))
			if (is.null(dim(p))) p <- matrix(p, nrow = nrow(X))
			p / rowSums(p)
		}
		p <- predict_fun(X_test)
		guess <- lv[max.col(p, ties.method = "first")]
		recall <- vapply(lv[lv %in% y_test], function(l) mean(guess[y_test == l] == l), 0)
		metrics <- data.frame(
			accuracy = mean(guess == y_test), balanced_accuracy = mean(recall), accuracy_majority = mean(y_test == majority)
		)
		p_value <- stats::pbinom(sum(guess == y_test) - 1, length(y_test), mean(y_train == majority), lower.tail = FALSE)
		truth <- match(y_test, lv)
		loss <- function(X) {
			p <- predict_fun(X)
			.log_loss(p[cbind(seq_len(nrow(p)), rep_len(truth, nrow(p)))])
		}
		models <- model
	}
	na_terms <- unique(unlist(lapply(models, function(m) setdiff(names(stats::coef(m))[is.na(stats::coef(m))], "(Intercept)"))))
	design <- data.frame(feature = unname(owner), column = original, stringsAsFactors = FALSE)
	aliased <- design[safe %in% na_terms, , drop = FALSE]
	list(model = model, metrics = metrics, p_value = p_value, note = note, loss = loss, X_test = X_test,
	     aliased = aliased, design = design)
}

#' P-value of a prediction better than nothing
#' @param r the correlation of the predictions with the response, on held-out rows.
#' @param n those rows.
#' @return the one-sided p-value: only predictions that go with the response count.
#' @noRd
.p_better <- function(r, n) {
	p <- .p_correlation(r, n) / 2
	if (isTRUE(r < 0)) 1 - p else p
}

#' Fit the baseline on a data.table
#' @param dt a plottable data.table.
#' @param response the response's name.
#' @param seed an integer seed.
#' @param max_rows most rows to use.
#' @return a \code{de_agent_baseline} (see \code{agent_baseline}).
#' @noRd
#' @import data.table
.baseline_run <- function(dt, response, seed, max_rows) {
	y_all <- dt[[response]]
	keep <- if (is.numeric(y_all)) is.finite(y_all) else !.is_na(y_all)
	rows_dropped <- sum(!keep)
	## Infinite values count as distinct ones, but their rows are left out (#294)
	if (is.numeric(y_all) && any(is.infinite(y_all)) && data.table::uniqueN(y_all[keep]) < 2L) {
		stop("agent_baseline() needs a response with at least 2 finite values: ", response, call. = FALSE)
	}
	if (is.numeric(y_all) && .too_large(y_all[keep])) {
		stop("agent_baseline() cannot use a response with values this large: ", response, ". Rescale it first.", call. = FALSE)
	}
	if (is.numeric(y_all) && .too_small(y_all[keep])) {
		stop("agent_baseline() cannot use a response that varies this little: ", response, ". Rescale it first.", call. = FALSE)
	}
	## The model's type is that of the rows it can use
	n_unique <- .col_meta(dt[keep, response, with = FALSE])$n_unique
	type <- if (.is_date(y_all)) {
		NA_character_
	} else if (is.numeric(y_all) && n_unique > 10L) {
		"regression"
	} else if (n_unique == 2L) {
		"binary"
	} else if (n_unique >= 3L && n_unique <= 10L) {
		"multiclass"
	} else {
		NA_character_
	}
	if (is.na(type)) stop("agent_baseline() needs a numeric response or one with 2-10 classes: ", response, call. = FALSE)
	dt <- dt[keep]
	if (nrow(dt) < 10L) stop("agent_baseline() needs at least 10 rows with a response.", call. = FALSE)
	features <- setdiff(names(dt), response)
	## An infinite date or time has no parts: it is missing (#294)
	for (f in features[vapply(dt[, features, with = FALSE], .is_date, TRUE)]) {
		data.table::set(dt, i = which(is.infinite(as.numeric(dt[[f]]))), j = f, value = NA)
	}
	has_date <- any(vapply(dt[, features, with = FALSE], .is_date, TRUE))
	dt <- .sample_rows(dt, max_rows, seed)$dt
	n <- nrow(dt)
	y <- dt[[response]]
	if (type != "regression") y <- as.character(y)
	perm <- .with_seed(seed, sample.int(n))
	n_test <- max(1L, as.integer(round(0.2 * n)))
	test_rows <- sort(perm[seq_len(n_test)])
	train_rows <- sort(perm[-seq_len(n_test)])
	train <- dt[train_rows]
	test <- dt[test_rows]
	y_train <- y[train_rows]
	y_test <- y[test_rows]

	lv <- positive <- majority <- NULL
	if (type != "regression") {
		counts <- table(y)
		lv <- names(counts)[order(-as.integer(counts), names(counts), method = "radix")]
		majority <- lv[1L]
		if (type == "binary") positive <- lv[2L]
	}
	## What each numeric feature is compared with when two of them duplicate each other
	targets <- if (type == "regression") {
		list(as.numeric(y_train))
	} else if (type == "binary") {
		list(as.numeric(y_train == positive))
	} else {
		lapply(lv, function(l) as.numeric(y_train == l))
	}

	learned <- .baseline_learn(train, features, .col_meta(train))
	specs <- learned$specs
	recipe <- learned$recipe
	## Features dropped after learning, reported with an importance of 0
	zero <- character()
	if (!length(specs)) stop("agent_baseline() has no features left after cleaning.", call. = FALSE)
	dup <- .drop_near_duplicates(specs, .baseline_encode(specs, train), targets)
	specs <- dup$specs
	recipe <- rbind(recipe, dup$recipe)
	zero <- c(zero, dup$dropped)
	shared <- .share_missing_flags(specs, recipe, train)
	limited <- .limit_columns(shared$specs, train, targets)
	specs <- limited$specs
	recipe <- rbind(shared$recipe, limited$recipe)
	zero <- c(zero, limited$dropped)
	repeat {
		fit <- .baseline_fit(type, specs, train, test, y_train, y_test, lv, positive, majority)
		if (!nrow(fit$aliased)) break
		## Only the aliased design columns go; a feature goes when every one of its columns is aliased
		for (f in unique(fit$aliased$feature)) {
			bad <- fit$aliased$column[fit$aliased$feature == f]
			if (all(fit$design$column[fit$design$feature == f] %in% bad)) {
				recipe <- rbind(recipe, data.frame(column = f, action = "dropped: aliased in the fit"))
				zero <- c(zero, f)
				specs[[f]] <- NULL
			} else {
				specs[[f]]$exclude <- c(specs[[f]]$exclude, bad)
				recipe <- rbind(recipe, data.frame(column = f, action = vapply(bad, .alias_action, "", feature = f, USE.NAMES = FALSE)))
			}
		}
		if (!length(specs)) stop("agent_baseline() has no features left after cleaning.", call. = FALSE)
	}
	model <- fit$model
	metrics <- fit$metrics
	note <- fit$note
	metrics$n_train <- length(train_rows)
	metrics$n_test <- length(test_rows)

	## Permutation importance on the test rows: each original column shuffled, several times when the rows are few, and
	## each row's loss averaged over the shuffles. The shuffles are stacked, to be predicted in one go
	total <- if (type == "regression") function(loss) sqrt(mean(loss)) else mean
	base <- fit$loss(fit$X_test)
	used <- names(specs)
	shuffles <- if (n_test <= .agent_thresholds$baseline_shuffle_rows) .agent_thresholds$baseline_shuffles else 1L
	stacked <- fit$X_test[rep(seq_len(n_test), shuffles), , drop = FALSE]
	rises <- matrix(0, 2L, length(used))
	.with_seed(seed, for (i in seq_along(used)) {
		rows <- unlist(lapply(seq_len(shuffles), function(k) sample.int(n_test)))
		## One matrix for all: a feature's columns are shuffled in it, and put back
		columns <- 1L + which(fit$design$feature == used[i])
		kept <- stacked[, columns]
		stacked[, columns] <- fit$X_test[rows, columns]
		loss <- rowMeans(matrix(fit$loss(stacked), n_test))
		stacked[, columns] <- kept
		rises[, i] <- c(total(loss) - total(base), .p_rise(loss - base))
	})
	rise <- pmax(rises[1L, ], 0)
	share <- if (sum(rise) > 0) rise / sum(rise) else rise
	importance <- data.frame(
		feature = c(used, zero), importance = c(share, rep(0, length(zero))),
		p_adjusted = c(.adjust_p(rises[2L, ]), rep(NA_real_, length(zero))), stringsAsFactors = FALSE
	)
	importance <- importance[order(-importance$importance, seq_len(nrow(importance))), , drop = FALSE]
	rownames(importance) <- NULL
	rownames(recipe) <- NULL

	structure(list(
		type = type, model = model, metrics = metrics, p_value = fit$p_value, importance = importance, recipe = recipe,
		rows_dropped = as.integer(rows_dropped), seed = seed, split = "random 80/20", response = response,
		features = used, cleaning = specs, positive = positive, majority = majority, note = note, has_date = has_date
	), class = "de_agent_baseline")
}

#' @export
print.de_agent_baseline <- function(x, ...) {
	if (identical(x$type, "forecast")) return(.print_forecast_baseline(x))
	cat("Baseline ", switch(x$type, regression = "linear regression", binary = "logistic regression",
	                        multiclass = "one-vs-rest logistic regressions"), " for ", .one_line(x$response), " (",
	    x$split, ", seed ", x$seed, ")\n\n", sep = "")
	cat("Metrics on ", x$metrics$n_test, " held-out rows (", x$metrics$n_train, " to train)\n", sep = "")
	m <- x$metrics[setdiff(names(x$metrics), c("n_train", "n_test"))]
	print(data.frame(lapply(m, function(v) signif(v, 3))), row.names = FALSE)
	if (!is.null(x$note)) cat("Note: ", .one_line(x$note), "\n", sep = "")
	cat("\nTop features by share of permutation importance\n")
	top <- utils::head(x$importance, 10L)
	top$importance <- signif(top$importance, 3)
	top$p_adjusted <- signif(top$p_adjusted, 3)
	print(top, row.names = FALSE)
	cat("\nRecipe\n")
	if (nrow(x$recipe)) print(x$recipe, row.names = FALSE) else cat("No column needed cleaning.\n")
	invisible(x)
}

## Rules

#' Does the baseline run?
#' @noRd
.when_baseline <- function(ctx) .when_predict(ctx) && !is.null(ctx$response)

#' The report's baseline
#'
#' Fitted once (see \code{agent_baseline}) on all the data, whatever \code{max_rows} the report was given, so that
#' its call reproduces it. A failure marks the baseline section skipped, with the error's message.
#' @param ctx the report's context.
#' @return a \code{de_agent_baseline}, or \code{NULL} when the fit failed.
#' @noRd
.report_baseline <- function(ctx) {
	rows <- nrow(ctx$dt) - ctx$meta$n_missing[match(ctx$response, ctx$meta$name)]
	least <- .agent_thresholds$baseline_min_rows
	if (rows < least) {
		ctx$skip("baseline", paste0("Too few rows with ", ctx$response, " for a baseline model (", .count(rows), "; it needs ", least, ")."))
		return(NULL)
	}
	b <- ctx$memo("baseline", function() {
		tryCatch(
			.baseline_run(ctx$dt, ctx$response, 1L, .agent_thresholds$baseline_max_rows),
			error = function(e) structure(list(message = conditionMessage(e)), class = "baseline_error")
		)
	})
	if (inherits(b, "baseline_error")) {
		ctx$skip("baseline", b$message)
		return(NULL)
	}
	b
}

#' The baseline findings' call
#' @noRd
.baseline_call <- function(ctx) {
	paste0("DataExplorer::agent_baseline(", ctx$data_expr, ", ", .code_text(.exact_names(ctx$dt, ctx$response)), ")")
}

.rule_baseline_fit <- function(ctx) {
	b <- .report_baseline(ctx)
	if (is.null(b)) return(.no_findings())
	y <- ctx$response
	m <- b$metrics
	k <- length(b$features)
	values <- isTRUE(ctx$values)
	classes <- if (values) .short_level(c(b$majority, b$positive))
	guess <- if (values) classes[1L] else "the majority class"
	positive <- if (values && !is.null(b$positive)) classes[2L]
	on <- paste0(" on ", .n_of(k, "cleaned feature"))
	tested <- paste0(" on ", .n_of(m$n_test, "held-out row"))
	used <- m$n_train + m$n_test
	usable <- nrow(ctx$dt) - b$rows_dropped
	evidence <- c(
		list(type = b$type), as.list(m[setdiff(names(m), c("n_train", "n_test"))]),
		list(features = k, n_train = m$n_train, n_test = m$n_test)
	)
	if (!is.null(b$note)) evidence$note <- b$note
	statement <- switch(
		b$type,
		regression = paste0(
			"A linear regression", on, " explains R\u00b2 = ", .num(m$r2), " of ", y,
			" on held-out rows (RMSE ", .num(m$rmse), " vs ", .num(m$rmse_mean), " predicting the mean)."
		),
		binary = {
			evidence$positive <- positive
			paste0(
				"A logistic regression", on, " reaches AUC ", .num(m$auc), " for ",
				if (values) paste0(y, " = ", positive) else paste0("the less frequent class of ", y),
				" on held-out rows (accuracy ", .num(m$accuracy), " vs ", .num(m$accuracy_majority), " always guessing ",
				guess, ")."
			)
		},
		multiclass = paste0(
			"One-vs-rest logistic regressions", on, " reach accuracy ", .num(m$accuracy), " for ", y,
			" (balanced ", .num(m$balanced_accuracy), "; ", .num(m$accuracy_majority), " always guessing ", guess, ")."
		)
	)
	if (used < usable) {
		statement <- paste0(statement, " It read a sample of ", .count(used), " of the ", .count(usable), " rows with ", y, ".")
	}
	if (b$has_date) {
		statement <- paste0(statement, " The split is random; if rows are ordered in time, a time-based split is more honest.")
	}
	.finding("baseline", "baseline_fit", 0.9, statement, evidence, y, call = .baseline_call(ctx))
}

.rule_baseline_importance <- function(ctx) {
	b <- .report_baseline(ctx)
	## Importances of a model that predicts nothing are noise
	if (is.null(b) || .baseline_weak(b) || !.beyond_chance(b$p_value)) return(.no_findings())
	t <- b$importance
	t <- t[t$importance >= .agent_thresholds$baseline_share & .beyond_chance(t$p_adjusted), , drop = FALSE]
	t <- utils::head(t, .agent_thresholds$predictors_top)
	.per_row(t, function(i) {
		.finding(
			"baseline", "baseline_importance", 0.5 + 0.4 * t$importance[i],
			paste0(t$feature[i], " carries ", .pct(t$importance[i]), " of the baseline's importance."),
			list(importance = t$importance[i]), c(t$feature[i], ctx$response), call = .baseline_call(ctx)
		)
	})
}

.rule_baseline_dominant <- function(ctx) {
	b <- .report_baseline(ctx)
	if (is.null(b) || !nrow(b$importance) || b$importance$importance[1L] < .agent_thresholds$baseline_dominant ||
	    !.beyond_chance(b$importance$p_adjusted[1L]) || .baseline_weak(b) || !.beyond_chance(b$p_value)) {
		return(.no_findings())
	}
	f <- b$importance$feature[1L]
	share <- b$importance$importance[1L]
	.finding(
		"baseline", "baseline_dominant", 0.95,
		paste0(f, " alone carries ", .pct(share), " of the baseline's importance: check that it is known at prediction time."),
		list(importance = share), c(f, ctx$response), call = .baseline_call(ctx)
	)
}

#' Does the baseline barely beat a trivial guess?
#' @param b a \code{de_agent_baseline}.
#' @return \code{TRUE} for a regression with R-squared under \code{baseline_weak_r2}, a binary baseline with an AUC
#' under \code{baseline_weak_auc}, or a multiclass one with an accuracy at most \code{baseline_weak_accuracy} above
#' always guessing the majority class.
#' @noRd
.baseline_weak <- function(b) {
	m <- b$metrics
	th <- .agent_thresholds
	switch(
		b$type,
		regression = isTRUE(m$r2 < th$baseline_weak_r2),
		binary = isTRUE(m$auc < th$baseline_weak_auc),
		multiclass = isTRUE(m$accuracy <= m$accuracy_majority + th$baseline_weak_accuracy)
	)
}

.rule_baseline_weak <- function(ctx) {
	b <- .report_baseline(ctx)
	if (is.null(b)) return(.no_findings())
	m <- b$metrics
	statement <- if (.baseline_weak(b)) {
		paste0("The baseline barely beats a trivial guess: the features as given carry little linear signal for ",
		       ctx$response, "; try interactions, a non-linear model, or more data.")
	} else if (!.beyond_chance(b$p_value)) {
		paste0("The baseline's score could be chance: ",
		       if (is.na(b$p_value)) "it cannot be tested on " else "a model that predicts nothing scores as well on ",
		       .n_of(m$n_test, "held-out row"),
		       if (!is.na(b$p_value)) paste0(" ", .pct(b$p_value), " of the time"),
		       "; get more data, or repeat it with other seeds, before relying on it.")
	}
	if (is.null(statement)) return(.no_findings())
	.finding(
		"baseline", "baseline_weak", 0.7, statement,
		as.list(m[setdiff(names(m), c("n_train", "n_test"))]), ctx$response, call = .baseline_call(ctx)
	)
}

.numbers_baseline <- function(ctx) {
	if (identical(ctx$goal, "forecast")) {
		b <- .report_forecast_baseline(ctx)
		return(if (is.null(b)) data.frame() else .numbers_forecast_baseline(b))
	}
	b <- .report_baseline(ctx)
	if (is.null(b)) return(data.frame())
	m <- b$metrics
	## Level names are values
	if (!isTRUE(ctx$values)) {
		b$recipe$action <- sub("^level .* aliased, left out$", "a level aliased, left out", b$recipe$action)
		b$recipe$action <- sub("^(month|weekday) .* aliased, left out$", "a \\1 aliased, left out", b$recipe$action)
	}
	part <- .baseline_part
	.baseline_table(
		part("metric", names(m), unlist(m, use.names = FALSE), rep(NA_character_, length(m))),
		part("metric", "p_value", b$p_value, NA_character_),
		part("importance", b$importance$feature, b$importance$importance,
		     ifelse(is.na(b$importance$p_adjusted), "not tested", paste("p_adjusted =", signif(b$importance$p_adjusted, 3)))),
		part("recipe", b$recipe$column, rep(NA_real_, nrow(b$recipe)), b$recipe$action)
	)
}

#' Rows of the baseline's table
#' @noRd
.baseline_part <- function(part, name, value, detail) {
	data.frame(part = rep(part, length(name)), name = name, value = value, detail = detail, stringsAsFactors = FALSE)
}

#' The baseline's table
#' @param \dots its parts, from \code{.baseline_part}.
#' @return a data.frame that prints each value by itself: \code{print.data.frame} gives a column one format, in which a p-value
#' of 1e-200 turns a count into 2.3e+03.
#' @noRd
.baseline_table <- function(...) {
	out <- rbind(...)
	class(out) <- c("de_agent_numbers", "data.frame")
	out
}

#' Print the baseline's table
#' @param x a \code{de_agent_numbers}.
#' @param \dots arguments to \code{print.data.frame}.
#' @return \code{x}, invisibly.
#' @noRd
#' @export
print.de_agent_numbers <- function(x, ...) {
	table <- as.data.frame(x)
	if (is.numeric(table[["value"]])) table$value <- vapply(table$value, .value_text, "")
	print(table, ...)
	invisible(x)
}

#' A number to read by itself
#' @param v a number.
#' @return whole numbers in full; others to 4 significant digits, with an exponent only when they are tiny or huge.
#' @noRd
.value_text <- function(v) {
	if (is.na(v)) return("NA")
	if (v == round(v) && abs(v) < 1e15) return(.count(v))
	format(signif(v, 4), digits = 4L, scientific = if (abs(v) >= 1e-4 && abs(v) < 1e15) FALSE else TRUE)
}

## Cluster tendency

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
		fit <- tryCatch(suppressWarnings(stats::kmeans(m, centers = k, nstart = 5L)), error = function(e) NULL)
		if (is.null(fit) || length(unique(fit$cluster)) != k) NA_real_ else .silhouette(d, fit$cluster)
	}, 0)
}

#' The silhouette k-means reaches without clusters
#'
#' k-means splits any data, and in a few columns even noise gets a silhouette above 0.25. As in the gap statistic
#' (Tibshirani and others, 2001), the reference is data spread evenly over the box of the data's principal components.
#' @param m a numeric matrix.
#' @return the best mean silhouette of \code{.agent_thresholds$cluster_references} such data sets, of at most 300 rows
#' each. With 19, data without clusters beats it 1 time in 20.
#' @noRd
.chance_silhouette <- function(m) {
	z <- m %*% svd(m, nu = 0L)$v
	n <- min(nrow(z), 300L)
	even <- function(x) stats::runif(n, min(x), max(x))
	best <- replicate(.agent_thresholds$cluster_references, max(-1, .silhouettes(apply(z, 2L, even)), na.rm = TRUE))
	max(best)
}

#' Cluster some columns by k-means
#' @param x a data.table of numeric columns, missing values allowed.
#' @return \code{NULL} with too few complete rows or no column with a standard deviation above 0 on them, else a list
#' with \code{columns} (those with one), \code{k} (the best), \code{silhouette} (that k's mean silhouette),
#' \code{by_k} (the mean silhouette of each k tried, named by k), \code{chance} (see \code{.chance_silhouette}) and
#' \code{structured}: is the silhouette high enough, and beyond chance?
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
	list(columns = cols, k = as.integer(names(by_k)[best]), silhouette = s, by_k = by_k, chance = chance,
	     structured = s >= th$cluster_weak && s > chance)
}

#' Cluster tendency
#'
#' The numeric columns with a standard deviation above 0 (the response and the columns the structure section finds
#' identifier-like left out, as the cluster section flags them), scaled on their complete rows, are sampled to
#' \code{.agent_thresholds$cluster_rows} rows and clustered by k-means for each k from 2 to 6. Skewed columns are
#' transformed by \code{log1p} first, by the baseline's rule. Columns whose shape alone forms groups (see
#' \code{.shape_groups}) can hide the groups of the others or pass for groups, so the others are clustered first; only
#' when those have no structure are all the columns clustered.
#' @param ctx the report's context.
#' @return \code{NULL} when too few columns or rows, else what \code{.cluster_fit} gives for the columns clustered, with
#' \code{logged} (those transformed), \code{left_out} (the columns left out for their shape) and \code{shape} (those
#' that may be all there is to the structure found). The last two are named by cause.
#' @noRd
.cluster_tendency <- function(ctx) {
	ctx$memo("cluster_tendency", function() {
		spread <- .cluster_spread(ctx)
		if (is.null(spread)) return(NULL)
		s <- .agent_structure(ctx)
		cols <- setdiff(spread$feature, s$name[s$id_like %in% TRUE])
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
	})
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

.rule_cluster_tendency <- function(ctx) {
	r <- .cluster_tendency(ctx)
	th <- .agent_thresholds
	if (is.null(r)) {
		return(.not_checked(paste0(
			"k-means needs two numeric columns with values that vary, and ", th$cluster_min_rows, " rows with a value in all of them."
		)))
	}
	s <- r$silhouette
	may_only <- function(columns, max = th$per_rule) {
		causes <- vapply(unique(names(columns)), function(cause) {
			paste0(cause, " in ", .name_list(columns[names(columns) == cause], max))
		}, "")
		paste0("may only separate ", paste(causes, collapse = ", or "))
	}
	shape <- length(r$shape) > 0L
	verdict <- if (shape) {
		paste0(", but it ", may_only(r$shape), ": plot it before calling the groups clusters.")
	} else if (!r$structured) {
		paste0(": no clear cluster structure", if (s >= th$cluster_weak) ", as data without clusters reaches that too", ".")
	} else {
		paste0(": ", if (s >= th$cluster_strong) "strong" else "weak", " cluster structure.",
		       if (length(r$left_out)) paste0(" Left out, as k-means ", may_only(r$left_out, 3L), "."))
	}
	of <- if (length(r$left_out)) paste0("of ", .name_list(r$columns), " ")
	on <- if (length(r$logged)) paste0("on log1p of ", .name_list(r$logged), " ")
	if (!is.null(of) && !is.null(on)) {
		of <- sub(" $", ", ", of)
		on <- sub(" $", ", ", on)
	}
	cols <- r$columns
	drawn <- NULL
	if (length(cols) > th$call_columns) {
		drawn <- c(th$call_columns, length(cols))
		cols <- cols[seq_len(th$call_columns)]
	}
	data <- if (isFALSE(ctx$select)) {
		paste0("Filter(is.numeric, as.data.frame(", ctx$data_expr, "))")
	} else {
		.select_expr(ctx, cols)
	}
	if (!isFALSE(ctx$select)) data <- .plain_expr(ctx, data, cols)
	logged <- vapply(.exact_names(ctx$dt, intersect(cols, r$logged)), .name_expr, "")
	if (length(logged)) data <- paste0("transform(", data, ", ", paste0(logged, " = log1p(", logged, ")", collapse = ", "), ")")
	call <- paste0("stats::kmeans(scale(na.omit(", data, ")), centers = ", r$k, ", nstart = 5)")
	## Without column names in the calls, none can name the columns to transform or to leave out
	if ((length(logged) || length(r$left_out)) && isFALSE(ctx$select)) call <- NA_character_
	if (anyNA(logged) || (length(logged) && .renamed(ctx, intersect(cols, r$logged)))) call <- NA_character_
	if (!is.null(drawn) && !is.na(call)) attr(call, "columns_drawn") <- as.integer(drawn)
	.finding(
		"cluster", "cluster_tendency", if (shape) 0.4 else 0.7,
		paste0("The best k-means split ", of, on, "is k = ", r$k, " with mean silhouette ", .num(s), verdict),
		c(list(k = r$k, silhouette = s, silhouette_by_k = r$by_k, chance_silhouette = r$chance),
		  if (length(r$logged)) list(log1p = r$logged),
		  if (length(r$left_out)) list(left_out = unname(r$left_out)),
		  if (shape) list(shape_only = unname(r$shape))),
		r$columns, call = call
	)
}
