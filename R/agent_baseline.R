#' Baseline model
#'
#' Fit a plain model on automatically cleaned features and say how well it predicts \code{response} on held-out
#' rows: a yardstick for what the features carry, before any modelling. A numeric response gets a linear regression,
#' a binary one a logistic regression, and one with 3 to 10 classes one-vs-rest logistic regressions. Only base R's
#' \code{stats} is used. \code{agent_report} gives the same baseline, for the predict goal.
#'
#' The data is cleaned in this order, with every statistic learned on the training rows only:
#' \itemize{
#'   \item{Rows whose response is missing are dropped. Columns that look like identifiers (by the rule of id_like in
#'   \code{agent_report}, on all the rows), constant or all missing are dropped.}
#'   \item{A column whose values say nothing, as it is constant, near-constant or has rare levels only (see below), can still say
#'   something by where it is missing: with 1\% to 99\% of its values missing, a \code{<column>_missing} 0/1 flag takes its
#'   place, unless another column is missing in the same rows.}
#'   \item{Dates and date-times are split into year, month and weekday, and hour when the column has a time part;
#'   a part with one value is left out, and the recipe names those kept.}
#'   \item{Numeric columns: one whose most common value (missing values counted as the median) covers 99\% of the
#'   rows is dropped as near-constant. Missing values are replaced by the median, with a \code{<column>_missing} 0/1
#'   flag when any was missing; \code{log1p} is applied when the minimum is at least 0 and the skewness at least 1, unless
#'   the column by itself explains the response clearly better without it (at least 5\% less is left unexplained); the column is
#'   then standardised.}
#'   \item{Character, factor and logical columns: missing values are replaced by the most frequent level, with a
#'   flag as above, and levels outside the 10 most frequent, or with under 1\% of the rows, are lumped into "Other"
#'   ("Other levels" when the column has a level "Other" of its own, which the recipe then says);
#'   a column with no level that large, or with each level in one row, is dropped ("all levels rare"), and one left with a
#'   single level is dropped as near-constant.}
#'   \item{Of two numeric columns correlating at 0.95 or more in absolute value, the one less correlated with the
#'   response (for a class response, the largest correlation with a class's 0/1 indicator) is dropped, taking pairs in
#'   decreasing correlation, and the recipe names the one it duplicates, and what became of that one when it was dropped
#'   too. Both stay when their difference matters, as for a gain between two prices: when the partial correlation of the one
#'   with the response, given the other, is at least 0.5. A model column (a level's dummy, a missing flag) whose
#'   coefficient the fit cannot estimate (aliased with others) is left out and the model refitted; the feature goes
#'   only when all its model columns do. Features dropped after cleaning are listed with an importance of 0.}
#'   \item{Columns missing in the same rows share one missing flag, named after the first of them.}
#'   \item{The model has at most 500 columns, to limit the time of the fit, and at most half as many as there are training rows,
#'   as with more it would fit their noise. Those most correlated with the response (as for near-duplicates) are kept; the recipe
#'   says so, and names the features left without any.}
#' }
#' Data with more than \code{max_rows} rows is sampled (see \code{agent_report}, "Sampling"), then split at random,
#' 80\% to train and 20\% to test, with the same seed. When a class has fewer than 50 rows, each class is split so by itself, with
#' at least one row in each part. The user's random numbers are left as they were. Warnings that fitted probabilities are 0 or 1
#' are not shown: \code{note} says when the model sets a class of the training rows apart completely ("perfect separation").
#'
#' Small data takes a second or less. The time grows with the rows, with the model columns and with the classes, each of
#' which has a model of its own: 100,000 rows took 24 seconds with 100 numeric columns and 10 classes, and 22 seconds with
#' 300 columns and 2 classes, on one machine. A smaller \code{max_rows} makes it faster.
#'
#' Importance is by permutation on the test rows: each original column is shuffled (a date's parts together), 10 times
#' with up to 1,000 test rows and once with more, and the loss, averaged over the shuffles, rises by some amount:
#' RMSE for a regression, log loss for a classification. A column's importance is its share of the total rise, columns
#' whose loss fell counting as 0. A column of noise has a share too: some loss rises by chance. So the rise in each
#' test row's average loss (the squared error for a regression) is tested for a mean above 0 with a one-sided t test,
#' adjusted over the columns (Benjamini-Hochberg).
#' @section Forecast: With \code{goal = "forecast"} the response must be numeric and the data must have a date or
#' date-time column. If repeated times are told apart by a column or pair of columns (the series key of
#' \code{agent_report}), each series is scored on its own, the 10 with the most rows at most (of equal ones the first by key), and the errors are
#' averaged weighted by held-out points. Rows with the same time in a series are averaged. Rows with a missing response,
#' time or key are dropped (\code{rows_dropped}, with the columns concerned in \code{dropped_for}). Each series
#' is cut at the last 20\% of its distinct time points: the held-out points are forecast from the training points
#' alone. A series needs at least 10 held-out points, or it is skipped and listed in the recipe; with no series left it
#' is an error. One without 2 full seasons of training data is scored without that season. The season
#' is the strongest one \code{agent_report}'s seasonality finding detects in the training rows (large enough, and
#' beyond chance, around a straight line for each series): hour of day (steps under a day), weekday or month. Yardsticks:
#' \code{last_value} (the last training value), \code{seasonal_repeat} (the last season's value at the same hour,
#' weekday or month; none without a season, and over the series that have it) and the linear model, whose terms are a factor for each detected season with
#' 2 levels in training and, when the trend is beyond chance in the training part (the Spearman correlation with time
#' once the seasons are taken out, adjusted with the tests of the seasons and of the other series) and validation
#' prefers it, numeric time in days. The form is chosen on the training part alone: its last 20\% validates a model with
#' and one without the trend (both fitted on the rest), and the lower error wins; the recipe says which and gives the two errors. Importance is the rise in held-out error when a term is
#' dropped and the model refitted (negative rises counting as 0), as shares of the chosen model's terms. The result has
#' \code{type = "forecast"}; \code{metrics} holds \code{mae_last}, \code{mae_seasonal}, \code{mae_model},
#' \code{mae_mean}, \code{skill_seasonal} and \code{skill_model} (one minus the error over \code{mae_last}),
#' \code{n_train}, \code{n_test}, \code{n_series}, \code{season} and \code{horizon} (the held-out span in days);
#' \code{model} is the list of fitted models, and \code{series} the held-out times and errors of each, with the validation
#' errors with and without the trend (\code{val_trend}, \code{val_level}), whether the training part has a trend
#' beyond chance (\code{found_trend}), the choice (\code{use_trend}) and the slope.
#' @param data input data, as \link{create_report} takes it. \code{NaN} is read as \code{NA}. A time
#' difference is read as a number, in its own units.
#' @param response name (or position) of the response column.
#' @param goal "predict" (the default) fits the baseline above. "forecast" scores a time-based holdout instead, as
#' described under "Forecast".
#' @param time for \code{goal = "forecast"}, the date or date-time column to order by; the first one found when
#' \code{NULL}. With another goal it is an error.
#' @param seed an integer seed for the sample, the split and the shuffles. \code{goal = "forecast"} draws nothing at random:
#' it only keeps the seed in its result.
#' @param max_rows most rows to use, at least 10; more are sampled. Not used by \code{goal = "forecast"}, which does not sample.
#' @param values may the recipe name levels, months and weekdays of the data? \code{FALSE} leaves them out, so that none is
#' printed, as \code{agent_report(values = FALSE)} does. The model in the result still holds the data. The recipe of
#' \code{goal = "forecast"} never names any.
#' @return an object of class \code{de_agent_baseline}, a list with
#' \itemize{
#'   \item{type: "regression", "binary" or "multiclass".}
#'   \item{model: the fitted \code{lm} or \code{glm}; for "multiclass" a list of \code{glm}s, one per class. It
#'   takes the cleaned and standardised columns, so \code{predict} with it on the data as given stops or gives wrong numbers.}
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
#'   \item{relations: a list of the numeric columns that follow exactly from each other, such as a total and its parts, in all
#'   rows with values: for each relation its \code{columns}, and in \code{sum} whether they add up as they are, or only
#'   with weights. The split of the importance between them is arbitrary, as any of them could be left out. A total can be
#'   missed when many values are missing, or when one of its parts is nearly always 0. More than 500 numeric columns are not
#'   searched, as that would take as long as the model. Not there for a forecast.}
#'   \item{recipe: a data.frame of \code{column} and \code{action}, one row for each thing done to a column.}
#'   \item{rows_dropped: rows without a response, also those of a factor whose missing values are a level.}
#'   \item{seed, split: the seed, and "random 80/20".}
#'   \item{response, features, cleaning, positive, majority, class_rows, left_out, note, has_date: the response; the columns used; what
#'   was learned to clean each of them (for the model's use, on the training rows); the less frequent
#'   class of a binary response, the most frequent class, and the test rows of each class (all \code{NULL} for a
#'   regression); how many model columns were left out for their number, of how many, and the most the model uses (\code{NULL} when
#'   all stay); a note of perfect separation or \code{NULL}; and whether the data has a date column.}
#' }
#' Code can rely on \code{type}, \code{metrics}, \code{importance}, \code{recipe} and \code{rows_dropped}. The other fields,
#' such as \code{cleaning}, and the wording of the actions may change between versions. Shares are from 0 to 1.
#' A column's name with characters that cannot be seen, or of more than 60 characters, is given as \code{agent_report} prints
#' it (see "Text from the data" there).
#' @export
#' @seealso \link{agent_report}, whose predict goal reports the baseline.
#' @examples
#' agent_baseline(mtcars, "mpg")
agent_baseline <- function(data, response, goal = c("predict", "forecast"), time = NULL, seed = 1L, max_rows = 1e5, values = TRUE) {
	goal <- if (missing(goal)) "predict" else .check_goal(goal, c("predict", "forecast"))
	.check_count(max_rows, "max_rows")
	.check_values(values)
	least <- .agent_thresholds$baseline_fit_rows
	if (goal != "forecast" && max_rows < least) stop("`max_rows` must be at least ", least, ".", call. = FALSE)
	largest <- .Machine$integer.max
	if (!(is.numeric(seed) && length(seed) == 1L && isTRUE(abs(seed) <= largest))) {
		stop("`seed` must be one number from -", largest, " to ", largest, ".", call. = FALSE)
	}
	force(data)
	force(response)
	force(time)
	if (goal != "forecast" && !is.null(time)) stop("`time` is only used with goal = \"forecast\".", call. = FALSE)
	b <- .with_point(.baseline_of(data, response, goal, time, as.integer(seed), max_rows))
	if (!values) b$recipe$action <- .without_levels(b$recipe$action)
	b
}

#' Leave the levels out of a recipe
#' @param action the recipe's actions.
#' @return \code{action}, without the names of levels, months and weekdays, which are values from the data.
#' @noRd
.without_levels <- function(action) {
	action <- sub("^level .* aliased, left out$", "a level aliased, left out", action)
	action <- sub("^(rare levels lumped .* kept\\)) as .*", "\\1", action)
	sub("^(month|weekday) .* aliased, left out$", "a \\1 aliased, left out", action)
}

#' The baseline of a goal
#' @param data,response,goal,time,seed,max_rows as in \code{agent_baseline}, checked but for the response and the time.
#' @return a \code{de_agent_baseline}.
#' @noRd
.baseline_of <- function(data, response, goal, time, seed, max_rows) {
	dt <- .with_shown_names(.without_nan(.plottable(.as_dt(.converted(data)$data)$dt)))
	if (is.null(response)) stop("`response` must be one column name.", call. = FALSE)
	response <- .check_shown_column(dt, response, "response")
	if (goal == "forecast") return(.forecast_baseline_standalone(dt, response, time, seed))
	.baseline_run(dt, response, seed, max_rows)
}

## Cleaning

#' Count the distinct texts of a column
#' @param x a character vector.
#' @return a table of the values that are not missing, most frequent first, ties by name. The text "NaN" is one of them, which
#' \code{table} leaves out by default (#349).
#' @noRd
.count_levels <- function(x) {
	counts <- table(x, exclude = NA)
	counts[order(-as.integer(counts), names(counts), method = "radix")]
}

#' Learn the cleaning of the features
#'
#' The statistics every cleaning step needs, from the training rows only.
#' @param train the training rows, a data.table.
#' @param features the columns to clean (not the response).
#' @param meta output of \code{.col_meta(train)}.
#' @param ids names of the identifiers, judged on all the rows (see \code{.is_identifier}).
#' @param targets see \code{.drop_near_duplicates}.
#' @return a list with \code{specs}, a named list with each kept column's recipe (see \code{.baseline_encode}), and
#' \code{recipe}, the data.frame of \code{column} and \code{action}.
#' @noRd
.baseline_learn <- function(train, features, meta, ids, targets) {
	max_levels <- .agent_thresholds$baseline_levels
	actions <- list()
	act <- function(column, action) actions[[length(actions) + 1L]] <<- data.frame(column = column, action = action)
	specs <- list()
	## The values of a column say nothing, but where they are missing may
	without_values <- function(f, x, reason) {
		present <- mean(!.unusable_values(x))
		most <- .agent_thresholds$baseline_near_constant
		flag <- present > 1 - most && present < most
		act(f, if (flag) paste0(reason, .only_flag) else paste0("dropped: ", reason))
		if (flag) list(type = "flag", flag = TRUE)
	}
	for (f in features) {
		x <- train[[f]]
		i <- match(f, meta$name)
		if (meta$kind[i] == "all_missing") {
			act(f, "dropped: all missing")
			next
		}
		if (f %in% ids) {
			act(f, "dropped: id-like")
			next
		}
		if (meta$constant[i] %in% TRUE) {
			specs[[f]] <- without_values(f, x, "constant")
			next
		}
		flag <- any(is.na(x))
		if (.isDate(x)) {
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
				specs[[f]] <- without_values(f, x, "every part of the date is constant")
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
				specs[[f]] <- without_values(f, x, "near-constant")
				next
			}
			spec <- .learn_numeric(x, TRUE)
			if (spec$log) {
				## A column that goes with the response in a straight line loses that by a log. It must be clearly better without: for
				## a column that hardly matters the two differ by chance, and without a log its far values move the predictions a lot
				plain <- .learn_numeric(x, FALSE)
				r <- .relevance(lapply(list(plain, spec), function(sp) .encode_one(f, sp, x)[[1L]]), targets)
				if (1 - r[1L]^2 <= (1 - .agent_thresholds$baseline_unlogged_gain) * (1 - r[2L]^2)) spec <- plain
			}
			spec$flag <- flag
			if (flag) act(f, "imputed median + missing flag")
			if (spec$log) act(f, "log1p")
		} else {
			x <- as.character(x)
			spec <- .learn_categorical(x, max_levels, .agent_thresholds$baseline_rare_share)
			## A level of one row has nothing to learn from
			if (spec$n_kept == 0L || !anyDuplicated(x[!is.na(x)])) {
				specs[[f]] <- without_values(f, x, "all levels rare")
				next
			}
			if (length(spec$levels) < 2L) {
				specs[[f]] <- without_values(f, x, "near-constant")
				next
			}
			spec$flag <- flag
			if (flag) act(f, "imputed mode + missing flag")
			if (spec$lumped) {
				act(f, paste0("rare levels lumped (top ", max_levels, " and >= ", .pct(.agent_thresholds$baseline_rare_share), " kept)",
				              if (spec$lumped_name != "Other") paste0(" as \"", spec$lumped_name, "\"")))
			}
		}
		specs[[f]] <- spec
	}
	recipe <- if (length(actions)) do.call(rbind, actions) else data.frame(column = character(), action = character())
	list(specs = specs, recipe = recipe)
}

#' The end of the recipe action of a column of which only the missing flag is used
#' @noRd
.only_flag <- ": only its missing flag is used"

#' Which values can the model not use?
#' @param x a column.
#' @return a logical vector: missing or, in numbers, infinite.
#' @noRd
.unusable_values <- function(x) if (is.numeric(x)) !is.finite(x) else is.na(x)

#' Share missing flags between columns missing in the same rows
#'
#' Such columns would give identical flags: the first column still in the model keeps its flag for the group, the
#' others' recipe rows say so. Run after the near-duplicates are dropped, so the flag stays with a column that is
#' in the model. A column with nothing but its flag is the last to keep it, and goes without it.
#' @param specs the cleaning of each feature.
#' @param recipe the recipe so far.
#' @param train the training rows.
#' @return a list with \code{specs} and \code{recipe}.
#' @noRd
.share_missing_flags <- function(specs, recipe, train) {
	flagged <- names(specs)[vapply(specs, function(sp) isTRUE(sp$flag), TRUE)]
	if (length(flagged) < 2L) return(list(specs = specs, recipe = recipe))
	only <- vapply(specs[flagged], function(sp) sp$type == "flag", TRUE)
	flagged <- flagged[order(only)]
	key <- vapply(flagged, function(f) paste(which(.unusable_values(train[[f]])), collapse = ","), "")
	for (k in unique(key)) {
		members <- flagged[key == k]
		for (m in members[-1L]) {
			if (only[[m]]) {
				specs[[m]] <- NULL
				idx <- recipe$column == m & endsWith(recipe$action, .only_flag)
				reason <- substring(recipe$action[idx], 1L, nchar(recipe$action[idx]) - nchar(.only_flag))
				recipe$action[idx] <- paste0("dropped: ", reason, ", and missing in the same rows as ", members[1L])
				next
			}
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
#' @param log may \code{log1p} be applied? It is to a column without negative values that is skewed to the right.
#' @return a list: \code{median}, \code{log}, \code{center} and \code{scale} (of the transformed, imputed values).
#' @noRd
.learn_numeric <- function(x, log) {
	x <- as.numeric(x)
	med <- stats::median(x, na.rm = TRUE)
	v <- x[!is.na(x)]
	log <- log && length(v) > 0L && min(v) >= 0 && .skew(v) >= .agent_thresholds$skewed
	z <- ifelse(is.na(x), med, x)
	if (log) z <- log1p(z)
	sdz <- stats::sd(z)
	## Values too large or too small for a standard deviation are brought to a size the model can use all the same (#307)
	if (is.infinite(sdz) || (isTRUE(sdz == 0) && any(z != z[1L]))) sdz <- max(abs(z))
	list(type = "numeric", median = med, log = log, center = mean(z), scale = if (is.finite(sdz) && sdz > 0) sdz else 1, flag = FALSE)
}

#' A name for the levels lumped together
#' @param levels the column's own levels, with those that are lumped.
#' @return "Other", or when a level has that name "Other levels", "Other levels 2" and so on: the first that none has.
#' @noRd
.lumped_name <- function(levels) {
	names <- c("Other", "Other levels", paste("Other levels", 1L + seq_along(levels)))
	setdiff(names, levels)[1L]
}

#' Learn how to clean a categorical column
#' @param x a character vector.
#' @param max_levels most levels kept; the others are lumped into one, "Other" or a name like it that no level has.
#' @param min_share least share of the training rows (missing ones included) a level needs to be kept.
#' @return a list: \code{mode}, \code{levels} (the model's levels, most frequent first; the lumped one last), \code{lumped},
#' \code{lumped_name} (\code{NULL} when nothing was lumped) and \code{n_kept}, the number of levels kept.
#' @noRd
.learn_categorical <- function(x, max_levels, min_share = 0) {
	counts <- .count_levels(x)
	lv <- names(counts)
	keep <- seq_along(lv) <= max_levels & as.integer(counts) / length(x) >= min_share
	lumped <- !all(keep)
	name <- if (lumped) .lumped_name(lv)
	lv <- c(lv[keep], name)
	list(type = "categorical", mode = lv[1L], levels = lv, lumped = lumped, lumped_name = name, flag = FALSE, n_kept = sum(keep))
}

#' Apply the cleaning to rows
#'
#' @param specs the \code{specs} of \code{.baseline_learn}.
#' @param dt rows with the features' columns, a data.table.
#' @return a data.frame of numbers: for a numeric column the standardised value (and its \code{_missing} flag),
#' for a categorical column a 0/1 column for each level but the first, for a date its parts the same ways, and for a
#' "flag" its \code{_missing} flag alone; with the attribute \code{owner}, the column each model column comes from.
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
		} else if (spec$type == "numeric") {
			fc <- .encode_one(f, spec, replace(as.numeric(x), .unusable_values(x), NA_real_))
		} else if (spec$type == "categorical") {
			fc <- .encode_one(f, spec, as.character(x))
		}
		if (spec$flag) fc[[paste0(f, "_missing")]] <- as.numeric(.unusable_values(x))
		## Design columns the fit found aliased are left out
		if (length(spec$exclude)) fc <- fc[setdiff(names(fc), spec$exclude)]
		cols <- c(cols, fc)
		owner <- c(owner, rep(f, length(fc)))
	}
	out <- as.data.frame(cols, optional = TRUE)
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
	## A level not seen in training goes with the lumped ones when there are any, else with the mode
	x[!(x %in% spec$levels)] <- if (spec$lumped) spec$lumped_name else spec$mode
	lv <- spec$levels[-1L]
	if (!length(lv)) return(list())
	out <- lapply(lv, function(l) as.numeric(x == l))
	stats::setNames(out, paste0(name, "=", lv))
}

## Columns that add up

#' Find the numeric columns that follow exactly from others
#'
#' Such as a total and its parts. The model can give the importance of one of them to the others, whichever it leaves out or
#' transforms, so their shares say little (#340). The fit itself finds such columns only when none was transformed by
#' \code{log1p}, so they are looked for in the data: in a decomposition of up to 1,000 rows (more for over 250 columns), each
#' relation of which is then checked on every row. Its time grows with the cube of the columns, so more than the model takes
#' (\code{.agent_thresholds$baseline_columns}) are not searched.
#' @param dt the rows the baseline uses, a data.table.
#' @param columns names of numeric columns.
#' @return a list with, for each relation, a list of its \code{columns}, three or more, in the order given, and \code{sum}: is one of
#' them the sum of the others, some of them subtracted, or do they add up to a constant? Columns with a missing value in most rows
#' are left out, and so are the last ones where there are too few rows to tell.
#' @noRd
.exact_relations <- function(dt, columns) {
	if (length(columns) > .agent_thresholds$baseline_columns) return(list())
	number <- function(col, rows = NULL) {
		x <- as.numeric(if (is.null(rows)) dt[[col]] else dt[[col]][rows])
		x[!is.finite(x)] <- NA_real_
		x
	}
	gone <- lapply(columns, function(col) which(is.na(number(col))))
	## The most columns, the most complete first, of which enough rows are complete
	first <- order(lengths(gone))
	complete <- rep(TRUE, nrow(dt))
	use <- integer()
	for (j in first) {
		left <- replace(complete, gone[[j]], FALSE)
		if (sum(left) < max(nrow(dt) / 2, 2 * (length(use) + 2))) break
		complete <- left
		use <- c(use, j)
	}
	if (length(use) < 3L) return(list())
	columns <- columns[sort(use)]
	rows <- which(complete)
	most <- max(1000L, 4L * length(columns))
	if (length(rows) > most) rows <- sort(rows[.with_seed(1L, sample.int(length(rows), most))])
	x <- vapply(columns, number, numeric(length(rows)), rows)
	mean <- colMeans(x)
	sd <- apply(x, 2L, stats::sd)
	ok <- is.finite(sd) & sd > 0
	if (sum(ok) < 3L) return(list())
	x <- x[, ok, drop = FALSE]
	columns <- columns[ok]
	sd <- sd[ok]
	q <- qr(sweep(sweep(x, 2L, mean[ok]), 2L, sd, "/"), tol = 1e-7)
	r <- qr.R(q)
	free <- seq_len(q$rank)
	found <- lapply(seq_along(columns)[-free], function(k) {
		b <- backsolve(r[free, free, drop = FALSE], r[free, k])
		from <- which(abs(b) > 1e-6)
		if (length(from) < 2L) return(NULL)
		own <- q$pivot[k]
		others <- q$pivot[from]
		b <- b[from] * sd[own] / sd[others]
		sum <- all(abs(abs(b) - 1) < 1e-6)
		## Weights are found but for rounding
		whole <- round(b)
		b <- ifelse(whole != 0 & abs(b - whole) < 1e-6, whole, b)
		if (!.adds_up(lapply(columns[c(own, others)], number), c(-1, b))) return(NULL)
		list(columns = columns[sort(c(own, others))], sum = sum)
	})
	found <- Filter(length, found)
	found[order(vapply(found, function(relation) match(relation$columns[1L], columns), 0L))]
}

#' Do weighted columns add up to the same number in every row?
#' @param x a list of numeric vectors; rows with a missing value in one of them are left out.
#' @param weights a number for each.
#' @return \code{TRUE} when they do but for rounding: in the last digits of the largest numbers and, when a weight is not whole, in
#' those of the weight. Whole numbers that are off by one are never taken for rounding.
#' @noRd
.adds_up <- function(x, weights) {
	terms <- Map(`*`, x, weights)
	total <- Reduce(`+`, terms)
	largest <- function(size) max(vapply(terms, size, 0))
	most <- largest(function(x) max(abs(x), na.rm = TRUE))
	whole <- function(x) all(x == round(x), na.rm = TRUE)
	numbers <- all(vapply(x, whole, TRUE))
	## Sums of whole numbers up to 2^53 have no rounding
	rounding <- if (numbers && whole(weights) && most * length(x) < 2^53) 0 else 100 * .Machine$double.eps * most
	if (!whole(weights)) {
		spread <- 1e-9 * largest(function(x) diff(range(x, na.rm = TRUE)))
		rounding <- rounding + if (numbers) min(spread, 0.01 * min(abs(weights))) else spread
	}
	isTRUE(diff(range(total, na.rm = TRUE)) <= rounding)
}

#' What a feature of a baseline adds up with, in words
#' @param b a \code{de_agent_baseline}.
#' @param feature a feature.
#' @return e.g. "adds up exactly with a, b and c", of the smallest relation the feature is in (see \code{.exact_relations});
#' \code{NULL} when it is in none.
#' @noRd
.adds_up_with <- function(b, feature) {
	among <- Filter(function(relation) feature %in% relation$columns, b$relations)
	if (!length(among)) return(NULL)
	relation <- among[[which.min(vapply(among, function(relation) length(relation$columns), 0L))]]
	paste(if (relation$sum) "adds up exactly with" else "follows exactly from", .some_names(setdiff(relation$columns, feature)))
}

## Metrics

#' Area under the ROC curve, by the Mann-Whitney rank formula
#' @param p predicted probabilities.
#' @param y logical: positive?
#' @return a number, \code{NA} when a class is missing.
#' @noRd
.auc <- function(p, y) {
	## As doubles: their product exceeds the largest integer from about 92,000 rows
	n1 <- as.numeric(sum(y))
	n0 <- as.numeric(sum(!y))
	if (n1 == 0 || n0 == 0) return(NA_real_)
	(sum(rank(p)[y]) - n1 * (n1 + 1) / 2) / (n1 * n0)
}

#' Log loss of each row
#' @param p probabilities of the true classes.
#' @noRd
.log_loss <- function(p) -log(pmin(pmax(p, 1e-15), 1 - 1e-15))

#' Drop the calling frame a fitted model holds
#'
#' A formula keeps the frame it was written in, here all the training and test data, and saving the model saves them too.
#' @param model an \code{lm} or \code{glm}.
#' @return \code{model}, with the global environment in the place of that frame.
#' @noRd
.without_frame <- function(model) {
	environment(model$terms) <- environment(attr(model$model, "terms")) <- globalenv()
	if (!is.null(model$formula)) environment(model$formula) <- globalenv()
	model
}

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
#'
#' R's warning that fitted probabilities are 0 or 1 is no sign of it: one far value of a long-tailed column is enough (#355).
#' @return the fit, with attribute \code{separated}: does it set all the rows of \code{y} apart from the others?
#' @noRd
.fit_glm <- function(y, X) {
	fit <- withCallingHandlers(
		stats::glm(.response ~ ., data = cbind(.response = y, X), family = stats::binomial(), control = stats::glm.control(maxit = 50L)),
		warning = function(w) {
			if (grepl("fitted probabilities numerically 0 or 1|did not converge", conditionMessage(w))) invokeRestart("muffleWarning")
		}
	)
	eta <- fit$linear.predictors
	attr(fit, "separated") <- min(eta[y]) > max(eta[!y])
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
#' absolute value, the one less related to the response goes, taking pairs in decreasing correlation. Both stay when what
#' the one has of its own goes with the response (\code{baseline_duplicate_own}), as in a gain of closing over opening prices.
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
	pairs <- which(upper.tri(cm) & is.finite(cm) & abs(cm) >= .agent_thresholds$baseline_duplicate_r, arr.ind = TRUE)
	if (!nrow(pairs)) return(none)
	relevance <- .relevance(X[nums], targets)
	pairs <- pairs[order(-abs(cm[pairs]), pairs[, 1L], pairs[, 2L]), , drop = FALSE]
	alive <- stats::setNames(rep(TRUE, length(nums)), nums)
	actions <- list()
	for (k in seq_len(nrow(pairs))) {
		a <- nums[pairs[k, 1L]]
		b <- nums[pairs[k, 2L]]
		if (!(alive[[a]] && alive[[b]])) next
		keep <- if (relevance[[b]] > relevance[[a]]) b else a
		drop <- if (keep == a) b else a
		if (.own_relevance(X[[drop]], X[[keep]], targets) >= .agent_thresholds$baseline_duplicate_own) next
		alive[[drop]] <- FALSE
		actions[[length(actions) + 1L]] <- data.frame(
			column = drop, kept = keep, action = paste0("dropped: near-duplicate of ", keep, " (r = ", signif(cm[a, b], 3), ")")
		)
	}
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

#' How much what a column has of its own goes with the response
#' @param x,other two numeric columns.
#' @param targets see \code{.drop_near_duplicates}.
#' @return the largest absolute partial correlation of \code{x} with one of the targets, given \code{other}; 0 for a copy.
#' @noRd
.own_relevance <- function(x, other, targets) {
	z <- other - mean(other)
	rest <- function(v) v - mean(v) - z * sum(z * v) / sum(z^2)
	own <- rest(x)
	## What is left of a copy is rounding
	if (stats::sd(own) < 1e-6 * stats::sd(x)) return(0)
	.relevance(list(own), lapply(targets, rest))[[1L]]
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
#' The time of a fit grows with the square of the number of columns, and 100 categories of 10 levels make 1,000 (#317). A model
#' with nearly as many columns as training rows fits their noise and predicts nothing.
#' @param specs the cleaning of each feature.
#' @param train the training rows.
#' @param targets see \code{.drop_near_duplicates}.
#' @return a list as \code{.drop_near_duplicates} gives, with \code{left_out}: the number of model columns left out, those
#' there were, and the most the model uses (\code{NULL} when all stay); without anything to do when there are at most
#' \code{.agent_thresholds$baseline_columns}, and at most \code{.agent_thresholds$baseline_columns_share} of the rows.
#' @noRd
.limit_columns <- function(specs, train, targets) {
	most <- min(.agent_thresholds$baseline_columns, max(1, floor(.agent_thresholds$baseline_columns_share * nrow(train))))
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
		)
	)
	list(specs = specs[setdiff(names(specs), gone)], recipe = recipe, dropped = gone,
	     left_out = c(columns = ncol(x) - most, of = ncol(x), most = most))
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
		apart <- sum(vapply(model, function(m) isTRUE(attr(m, "separated")), TRUE))
		if (apart > 0L) note <- paste("perfect separation of", apart, "of the", length(lv), "classes from the others")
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
	model <- if (type == "multiclass") lapply(model, .without_frame) else .without_frame(model)
	na_terms <- unique(unlist(lapply(models, function(m) setdiff(names(stats::coef(m))[is.na(stats::coef(m))], "(Intercept)"))))
	design <- data.frame(feature = unname(owner), column = original)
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

#' Read a level that is missing as a missing value
#'
#' \code{addNA} and \code{factor(exclude = NULL)} make \code{NA} a level, whose rows \code{is.na} does not see.
#' @param dt a data.table, which is not changed.
#' @return \code{dt}, or a copy in which the factors with such a level have none.
#' @noRd
.without_missing_level <- function(dt) {
	with_level <- names(dt)[vapply(dt, function(x) is.factor(x) && anyNA(levels(x)), TRUE)]
	if (!length(with_level)) return(dt)
	dt <- copy(dt)
	for (f in with_level) set(dt, j = f, value = factor(dt[[f]], levels = setdiff(levels(dt[[f]]), NA)))
	dt
}

#' Draw the held-out rows
#'
#' At random from all the rows. When a class has under \code{.agent_thresholds$baseline_small_class} rows, which could all come
#' to be in one part, the same share of each class is drawn: at least one row, but not the only one.
#' @param y the response.
#' @param type "regression", "binary" or "multiclass".
#' @param seed an integer seed.
#' @return the positions of the rows held out, in increasing order.
#' @noRd
.split_rows <- function(y, type, seed) {
	perm <- .with_seed(seed, sample.int(length(y)))
	small <- type != "regression" && min(.count_levels(as.character(y))) < .agent_thresholds$baseline_small_class
	groups <- if (small) split(perm, as.character(y)[perm]) else list(perm)
	sort(unlist(lapply(groups, function(rows) {
		if (length(rows) > 1L) rows[seq_len(max(1, round(.agent_thresholds$baseline_holdout * length(rows))))]
	}), use.names = FALSE))
}

#' Fit the baseline on a data.table
#' @param dt a plottable data.table.
#' @param response the response's name.
#' @param seed an integer seed.
#' @param max_rows most rows to use.
#' @return a \code{de_agent_baseline} (see \code{agent_baseline}).
#' @noRd
.baseline_run <- function(dt, response, seed, max_rows) {
	all_rows <- dt <- .without_missing_level(dt)
	y_all <- dt[[response]]
	keep <- if (is.numeric(y_all)) is.finite(y_all) else !.is_na(y_all)
	rows_dropped <- sum(!keep)
	## Infinite values count as distinct ones, but their rows are left out (#294)
	if (is.numeric(y_all) && any(is.infinite(y_all)) && data.table::uniqueN(y_all[keep]) < 2L) {
		stop("agent_baseline() needs a response with at least 2 finite values: ", response, call. = FALSE)
	}
	## With room to spare, as the errors of a model can be larger than the values (#349)
	if (is.numeric(y_all) && .too_large(1e3 * y_all[keep])) {
		stop("agent_baseline() cannot use a response with values this large: ", response, ". Rescale it first.", call. = FALSE)
	}
	if (is.numeric(y_all) && .too_small(y_all[keep])) {
		stop("agent_baseline() cannot use a response that varies this little: ", response, ". Rescale it first.", call. = FALSE)
	}
	## The model's type is that of the rows it can use
	n_unique <- .col_meta(dt[keep, response, with = FALSE])$n_unique
	most <- .agent_thresholds$classes
	## Classes go by their text, which numbers that differ by rounding share
	if (n_unique <= most) n_unique <- length(unique(as.character(y_all[keep])))
	type <- if (.isDate(y_all)) {
		NA_character_
	} else if (is.numeric(y_all) && (n_unique > most || (n_unique > 2L && sum(keep) < 2L * n_unique))) {
		## Also a few numbers that hardly repeat
		"regression"
	} else if (n_unique == 2L) {
		"binary"
	} else if (n_unique >= 3L && n_unique <= most) {
		"multiclass"
	} else {
		NA_character_
	}
	if (is.na(type)) stop("agent_baseline() needs a numeric response or one with 2-", most, " classes: ", response, call. = FALSE)
	dt <- dt[keep]
	least <- .agent_thresholds$baseline_fit_rows
	if (nrow(dt) < least) stop("agent_baseline() needs at least ", least, " rows with a response.", call. = FALSE)
	features <- setdiff(names(dt), response)
	ids <- features[vapply(features, function(f) .is_identifier(all_rows[[f]], f), TRUE)]
	## An infinite date or time has no parts: it is missing (#294)
	for (f in features[vapply(dt[, features, with = FALSE], .isDate, TRUE)]) {
		data.table::set(dt, i = which(is.infinite(as.numeric(dt[[f]]))), j = f, value = NA)
	}
	has_date <- any(vapply(dt[, features, with = FALSE], .isDate, TRUE))
	drawn <- .sample_rows(dt, max_rows, seed)
	dt <- drawn$dt
	holdout <- .agent_thresholds$baseline_holdout
	y <- dt[[response]]
	if (type != "regression") {
		y <- as.character(y)
		if (sum(.count_levels(y) >= 2L) < 2L) {
			stop("agent_baseline() needs at least 2 classes with 2 or more rows each: ", response,
			     if (!is.null(drawn$sampled)) paste0(", in the ", .count(nrow(dt)), " rows sampled. A larger `max_rows` reads more"), ".", call. = FALSE)
		}
	}
	test_rows <- .split_rows(y, type, seed)
	n_test <- length(test_rows)
	train_rows <- seq_along(y)[-test_rows]
	train <- dt[train_rows]
	test <- dt[test_rows]
	y_train <- y[train_rows]
	y_test <- y[test_rows]

	lv <- positive <- majority <- NULL
	if (type != "regression") {
		lv <- names(.count_levels(y))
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

	learned <- .baseline_learn(train, features, .col_meta(train), ids, targets)
	specs <- learned$specs
	numbers <- names(specs)[vapply(specs, function(spec) spec$type == "numeric", TRUE)]
	relations <- .exact_relations(dt, numbers)
	if (!length(specs)) stop("agent_baseline() has no features left after cleaning.", call. = FALSE)
	dup <- .drop_near_duplicates(specs, .baseline_encode(specs, train), targets)
	shared <- .share_missing_flags(dup$specs, rbind(learned$recipe, dup$recipe), train)
	limited <- .limit_columns(shared$specs, train, targets)
	specs <- limited$specs
	recipe <- rbind(shared$recipe, limited$recipe)
	## Features dropped after learning, reported with an importance of 0
	zero <- c(dup$dropped, limited$dropped)
	repeat {
		fit <- .baseline_fit(type, specs, train, test, y_train, y_test, lv, positive, majority)
		if (!nrow(fit$aliased)) {
			base <- fit$loss(fit$X_test)
			## A test value so far from the training ones that its squared error is infinite, or nearly so, leaves no metric or
			## importance to compute (#349)
			if (is.finite(1e6 * sum(base))) break
			f <- fit$design$feature[which.max(apply(abs(fit$X_test[, -1L, drop = FALSE]), 2L, max))]
			recipe <- rbind(recipe, data.frame(column = f, action = "dropped: a test value is too far from the training ones"))
			zero <- c(zero, f)
			specs[[f]] <- NULL
		}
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
	if (any(vapply(specs, function(spec) spec$type == "numeric", TRUE))) {
		recipe <- rbind(recipe, data.frame(
			column = "(numeric columns)", action = "standardised: mean 0 and standard deviation 1 in the training rows"
		))
	}
	metrics <- fit$metrics
	metrics$n_train <- length(train_rows)
	metrics$n_test <- length(test_rows)

	## Permutation importance on the test rows: each original column shuffled, several times when the rows are few, and
	## each row's loss averaged over the shuffles. The shuffles are stacked, to be predicted in one go
	total <- if (type == "regression") function(loss) sqrt(mean(loss)) else mean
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
		p_adjusted = c(.adjust_p(rises[2L, ]), rep(NA_real_, length(zero)))
	)
	importance <- importance[order(-importance$importance, seq_len(nrow(importance))), , drop = FALSE]
	rownames(importance) <- NULL
	rownames(recipe) <- NULL

	structure(list(
		type = type, model = fit$model, metrics = metrics, p_value = fit$p_value, importance = importance, relations = relations,
		recipe = recipe, rows_dropped = rows_dropped, seed = seed,
		split = paste0("random ", 100 * (1 - holdout), "/", 100 * holdout), response = response,
		features = used, cleaning = specs, positive = positive, majority = majority,
		class_rows = if (type != "regression") vapply(lv, function(l) sum(y_test == l), 0L), left_out = limited$left_out,
		note = fit$note, has_date = has_date
	), class = "de_agent_baseline")
}

#' @export
print.de_agent_baseline <- function(x, ...) {
	.with_point(if (identical(x$type, "forecast")) .print_forecast_baseline(x) else .print_baseline(x))
	invisible(x)
}

#' Print a baseline of the predict goal
#' @noRd
.print_baseline <- function(x) {
	cat("Baseline ", switch(x$type, regression = "linear regression", binary = "logistic regression",
	                        multiclass = "one-vs-rest logistic regressions"), " for ", .one_line(x$response), " (",
	    x$split, ", seed ", x$seed, ")\n\n", sep = "")
	cat("Metrics on ", x$metrics$n_test, " held-out rows (", x$metrics$n_train, " to train)\n", sep = "")
	m <- x$metrics[setdiff(names(x$metrics), c("n_train", "n_test"))]
	print(data.frame(lapply(m, function(v) signif(v, 3))), row.names = FALSE)
	if (!is.null(x$note)) cat("Note: ", .one_line(x$note), "\n", sep = "")
	cat("\nTop features by share of permutation importance\n")
	top <- utils::head(x$importance, .agent_thresholds$baseline_printed)
	top$importance <- signif(top$importance, 3)
	top$p_adjusted <- signif(top$p_adjusted, 3)
	print(top, row.names = FALSE)
	for (relation in x$relations) {
		## Not of columns that carry nothing, or are not in this table
		if (!any(relation$columns %in% top$feature[top$importance > 0])) next
		cat(.some_names(relation$columns), if (relation$sum) " add up exactly" else " follow exactly from each other",
		    ": the split of the importance between them is arbitrary.\n", sep = "")
	}
	cat("\nRecipe\n")
	if (nrow(x$recipe)) print(x$recipe, row.names = FALSE) else cat("No column needed cleaning.\n")
}
