## The rules of the agent report: their thresholds, their scores and the numbers of their sections. The functions are in the
## agent_rules_*.R files, by section, and .run_rules (agent_engine.R) runs them.
##
## To add a rule:
## 1. Write .rule_<id>(ctx), next to the rules of its section. It gives findings (.finding), one per row for a table
##    (.per_row), or .no_findings(), or .not_checked("why") when the data has nothing for it to compute. What it reads is in
##    .agent_context: take statistics from ctx$stats and share your own through ctx$memo. Quote values from the data only
##    when ctx$values.
## 2. Add it to .agent_rules, with a score beside those of rules that matter as much, and score its findings with .score.
##    `when` says for which goal or response it runs. `summary` is needed for a rule with a finding per column or pair: beyond
##    .agent_thresholds$per_rule they become one, "3 more columns: <summary>; <call> lists them", which prints NA without it.
##    Those named must be the worst: when scores can tie, give the findings in that order and set in_order.
## 3. As that call says, the section's full details list what was found: add it to the section's function in .agent_numbers,
##    for every column, and describe the new column under ?agent_section (agent_report.R). A reader has to tell from the table
##    which columns were meant: add data and how to tell them to test-agent-order.R, which checks this and the order.
## 4. Put every number that decides what is found, shown or cut in .agent_thresholds, and say there what it means.
## 5. When another rule can say the same of the same columns, say in .agent_repeats (agent_engine.R) which one covers which.
##    A rule claiming a relationship needs a p-value too, adjusted for all that it compared (.adjust_p, .beyond_chance).
## 6. Describe it in the Rules section of ?agent_report (agent_report.R), score and thresholds included, and what it says of
##    the baseline in ?agent_baseline (agent_baseline.R). Run roxygen2::roxygenise(). test-agent-help.R compares every number
##    on these pages and in ?agent_section with this file: add the new ones.
## 7. Test data where it fires, also in more than per_rule columns, data just under its thresholds, and values = FALSE.

#' Thresholds of the agent report's rules
#'
#' Every number that decides what is found, shown or cut. Those a reader needs are in \code{?agent_report} under "Rules" too,
#' and those of the baseline in \code{?agent_baseline}.
#' @noRd
.agent_thresholds <- list(
	## All rules
	fdr = 0.05, # largest adjusted p-value of a finding that claims a relationship (see .beyond_chance)
	per_rule = 5L, # most findings one rule gives; the rest are summed up in one more finding
	names_shown = 5L, # most columns a statement or reason names (.name_list); the rest are counted
	call_columns = 10L, # most columns a finding's call draws; a finding about more says how many it draws

	## Printing: characters and rows kept
	max_chars = 8000L, # of the printed report, newlines included, so that it fits an agent's context
	evidence_values = 10L, # most values of an evidence vector; the rest are counted
	full_rows = 50L, # most rows of a correlation or pca table in the Full details call and in profile_section
	component_rows = 10L, # features of each component that a cut pca table keeps before any component gets more
	label_columns = 15L, # most columns whose label the report prints
	label_chars = 60L, # of a label in the report
	label_print_chars = 500L, # of a label under the printed structure table
	data_expr_chars = 60L, # of a data expression written out in every call; a longer one is only in the Setup line
	setup_chars = 1000L, # of a Setup line, an eighth of max_chars; a data expression that makes it longer is not printed
	name_chars = 60L, # of a column's name
	level_chars = 100L, # of a level in a finding
	## Wider ones would leave no room for another cell beside them, and pass for a line of the text around the table
	cell_chars = 40L, # of a level in the categories table
	pca_chars = 60L, # of a level with its column in the pca table
	end_chars = 20L, # how many of a name's or level's are its last ones, for long ones that start alike
	quote_chars = 40L, # of a text quoted from the data (text_missing, spelling_variants)

	## Chance: tests of tables and ranks with few rows in a cell (stats_chance.R)
	chance_expected = 5, # least rows expected in the smallest cell for a test's own p-value to stand
	chance_p = 0.2, # largest p-value that is then drawn at random instead (see .p_drawn)
	chance_draws = 9999, # most draws
	chance_first = 999, # draws after which it stops when enough reached the statistic
	chance_reached = 20, # how many are enough
	chance_numbers = 5e6, # most numbers handled over all the draws

	## Overview and structure
	duplicate_share = 0.05, # share of duplicated rows from which duplicate_rows scores highest
	text_share = 0.95, # least share of a text column's values that are numbers (text_number) or dates (text_date)
	date_chars = 80L, # most bytes, without outer spaces, of a text that may be a date, with its time and zone
	id_min_rows = 20L, # least rows of the data for id_like, and least values of a column for high_cardinality
	id_range = 2, # widest range of whole numbers that count up, over the rows; wider ones need the name of an identifier
	years = c(1700, 2100), # whole numbers that all lie between these can be years, which count up without being identifiers

	## Missing
	missing_heavy = 0.2, # least share of a column missing
	missing_together = 0.9, # least Jaccard index of the missing rows of each pair of columns in a group
	missing_together_gain = 0.5, # least share of the way from the index of columns missing at random to 1 that it goes
	missing_together_share = 0.05, # least share missing of each of them
	missing_full = 0.05, # share of the rows with codes or text for missing from which their rules score highest
	coded_missing = c(-9, -99, -999, -9999, -99999, 99, 999, 9999, 99999), # numbers that may be codes for missing
	coded_scale = c(-1, 9), # those that count only beside values they do not continue
	coded_rows = 3L, # least rows with the code
	## How many IQRs of the other values a code is away from them, when that is more than their range. The negative numbers of
	## coded_missing need no gap when no other value is negative
	coded_iqr = 3,
	coded_gap = 0.25, # how far a code is at least from the other values, over the code's size
	coded_single_gap = 0.5, # the same when there is only one other value
	coded_run = 3L, # most whole numbers in a row, from a negative code up, that are codes too when no other is negative
	coded_price_share = 0.5, # share of the other values ending in 9 at which a positive code is taken for a price
	coded_named = 3L, # most codes of a column named each with its rows; of more, only the codes are named
	## Texts that may mean missing, in lower case: "none" counts only beside another, "-" not beside "+"
	missing_text = c("", "na", "n/a", "#n/a", "nan", "null", "nil", "missing", "unknown", "?", "-", "--", ".", "none"),
	missing_text_shown = 2L, # most of them quoted

	## Distribution
	skewed = 1, # least absolute skewness
	skewed_unique = 10L, # least distinct values
	skewed_full = 5, # absolute skewness from which skewed scores highest
	heavy_tails = 7, # least excess kurtosis
	outliers = 0.01, # least share of outliers
	outlier_iqr = 3, # how many IQRs beyond the quartiles a value is one
	many_zeros = 0.5, # least share of zeros
	lone_rows = 5L, # most rows at one end of a column with values far from all the others (lone_values)
	lone_rows_share = 1e-5, # or this share of its values, when that is more
	lone_share = 0.001, # and largest share of its values, so a column needs 1,000
	lone_gap = 1, # least gap to the others, over their range
	## Chance alone leaves such a gap in 6 to 9% of columns of lognormal numbers, as the greatest values of a long tail are far
	## apart. So the step to a lone value, on a log scale of the distances from the median, must also be long beside the step
	## from the next value to one further on: that leaves under 0.1%, and 0.3% for t with 3 degrees of freedom
	lone_step = 3, # how many times that step it is at least
	lone_next = 20L, # how many values further on that step ends
	lone_unique = 10L, # least distinct values among the others
	gap_steps = 1.5, # a gap in time is a step of at least this many times the usual one: at least one is missing
	placeholder_dates = c( # dates that may stand for missing when far from all the others
		"0001-01-01", "1899-12-30", "1900-01-01", "1970-01-01", "2099-12-31", "2999-12-31", "9999-12-31"
	),
	usual_steps = 0.5, # least share of the steps about as long as the usual one: with fewer, no gaps are counted

	## Categories
	dominant_level = 0.9, # least share of the most common level
	rare_level = 0.01, # a level with a smaller share of the rows is rare
	rare_share = 0.05, # least share of rows in rare levels
	rare_levels = 10L, # or least number of rare levels
	high_cardinality = 0.5, # more levels than this share of the values are very many; so are more than bar_maxcat
	bar_maxcat = 50L, # plot_bar's default maxcat: beyond it calls are left out, and so are associations with the response
	variants_shown = 3L, # most spellings of a level quoted
	digit_levels = 0.5, # share of the levels of digits and signs only from which they are not advised to be pooled

	## Correlation and principal components
	strong_correlation = 0.7, # least absolute correlation of a pair of numeric columns
	near_duplicate = 0.98, # the same for near duplicates
	pca_columns = 1000L, # most columns, one per category, that principal components are computed for
	pca_wide = 200L, # most columns for which prcomp does it (see .prcomp_wide)
	pca_variance = 0.8, # share of the variance up to which components are kept: plot_prcomp's default variance_cap
	pca_rows = 0.5, # share of the rows without a missing value under which pca_compact and pca_structure say it
	pca_components = 2L, # components pca_drivers describes
	pca_features = 3L, # most features it names for each
	pca_loading = 0.5, # least loading of these over the largest one

	## Response
	response_strongest = 0.3, # least association with the response
	response_top = 5L, # most features listed
	response_time_trend = 0.3, # least absolute Spearman correlation with a date response

	## Likely targets
	likely_target = 0.4, # least candidate score
	likely_targets_top = 3L, # most listed
	outcome_chars = 4L, # least letters of an outcome word that also counts as the start of a longer word

	## Predict
	classes = 10L, # most classes of a response; a numeric one with more values is a number (also for likely targets)
	welch_rows = 5L, # least rows of a group for its spread to count beside larger ones
	classes_gain = 0.1, # how much higher an association is at least with a number read as classes for it to be given
	target_balance = 0.1, # largest share of the smallest class of a discrete response
	target_even = 0.5, # the same as a share of what it would hold if all classes were of one size: counts with 6 or more
	target_skew = 1, # least absolute skewness of a numeric one
	leakage = 0.9, # least association with the response of a feature suspected of leaking it (also for missing_by_target)
	leakage_rank_biserial = 0.99, # the same for a number and two classes, measured by the ranks: an AUC of 0.995
	leakage_level_rows = 3, # least rows per level of the feature for Cramer's V to count without its correction
	top_predictors = 0.2, # least association of a predictor (also for no_predictors, uncertain_predictors and reversal)
	predictors_top = 5L, # most predictors listed, and most features of baseline_importance
	reversal_levels = 20L, # most levels of a category whose groups are compared
	reversal_group_rows = 30L, # least pairs of values of a group that counts
	reversal_share = 0.8, # least share of the pairs that those groups hold
	reversal_within = 0.2, # least absolute correlation within groups, pooled
	reversal_each = 0.1, # the same in each group
	reversal_top = 3L, # most predictors listed
	reversal_numbers = 2e6, # most numbers of the predictors compared at a time, to spare memory
	missing_by_target = 0.2, # least difference of the response where a feature is missing
	missing_by_target_share = 0.01, # least share missing of the feature

	## Forecast
	trend = 0.3, # least absolute Spearman correlation of a numeric response with the time column
	level_shift_jump = 3, # least jump, in standard deviations within the levels
	level_shift_each = 1.5, # least jump of each of several series
	level_shift_points = 10L, # least times on each side of the jump
	level_shift_share = 0.1, # least share of the values there
	level_shift_second = 3L, # least times on each side of a second jump, which rules out a change of level
	level_shift_second_size = 0.25, # its least size as a share of the first
	level_shift_trained = 3L, # least training times after a jump to say that the baseline's trend comes from it
	level_shift_line = 0.7, # most variance left around the two levels, as a share of that around a straight line
	level_shift_autocorrelation = 0.45, # autocorrelation of neighbouring values around the levels from which it is no jump
	level_shift_series = 0.8, # least share of the values in series with enough points on both sides of the jump
	seasonality = 0.1, # least share of the response's variance between months or weekdays
	seasonality_drift = 2, # times the p-value of a season beside a line, as over few years a random walk often seems to have one
	seasonality_months = 24L, # least months of data
	seasonality_weeks = 4L, # least weeks of data
	seasonality_days = 14L, # least days of data with steps under a day
	seasonality_hour = 0.2, # least share of the response's variance within a day between hours of the day
	series_key_together = 0.3, # least share of the times due in several series at once that they do share
	series_key_rows = 2L, # least rows for each series, on average
	series_key_levels = 50L, # most levels of a column tried as the key of repeated times
	series_key_unique = 0.99, # least share of rows a key makes distinct
	series_key_columns = 10L, # how many of the first columns are tried in pairs
	series_key_early = 0.2, # share of the rows, those of the earliest times, enough to see that most columns are no key
	series_key_values = 1000L, # most values of a column read to choose the levels whose series are counted first
	series_key_some = 2.5, # least rows of these levels, as a multiple of the rows that share their time
	series_key_most = 0.5, # and the share of all rows they stay under

	## Baseline (?agent_baseline)
	baseline_min_rows = 50L, # least rows with a response for the baseline in a report
	baseline_fit_rows = 10L, # least rows with a response for agent_baseline to fit at all
	baseline_max_rows = 1e5, # most rows it fits in a report: agent_baseline's default max_rows, as the finding's call has none
	baseline_holdout = 0.2, # share of the rows held out
	baseline_levels = 10L, # most levels kept in a categorical column; the rest are lumped
	baseline_near_constant = 0.99, # share of the training rows with one value at which a numeric column is dropped
	## Least share of the training rows for a level of a categorical column to be kept; under 2 levels left, the column goes
	baseline_rare_share = 0.01,
	baseline_unlogged_gain = 0.05, # least cut in the response's unexplained variance for a skewed column to stay without a log
	baseline_duplicate_r = 0.95, # least absolute correlation of two numeric columns to drop one
	baseline_duplicate_own = 0.5, # least absolute partial correlation with the response, given the other one, to keep it
	baseline_columns = 500L, # most columns of the model matrix
	baseline_columns_share = 0.5, # the same as a share of the training rows
	baseline_columns_many = 0.2, # and the share above which a weak baseline may be weak for its many columns
	baseline_small_class = 50L, # rows under which a class is split by itself
	baseline_shuffles = 10L, # times each column is shuffled for its importance
	baseline_shuffle_rows = 1000L, # most held-out rows for that; with more, once
	baseline_printed = 10L, # most features the printed baseline lists
	baseline_share = 0.05, # least share of the importance for baseline_importance
	baseline_dominant = 0.8, # the same for baseline_dominant
	baseline_weak_r2 = 0.05, # largest R-squared of a weak baseline
	baseline_weak_auc = 0.6, # largest AUC of one
	baseline_weak_accuracy = 0.02, # how far above always guessing the majority class a multiclass accuracy, or balanced accuracy, may be
	baseline_few_rows = 50L, # held-out rows under which the statement says that another split can score differently
	baseline_few_of_class = 10L, # the same for those of the smallest class

	## Forecast baseline
	forecast_holdout = 0.2, # share of each series' time points held out
	forecast_min_holdout = 10L, # least held-out points for a series to be scored
	forecast_max_series = 10L, # most series scored, those with the most rows
	forecast_train_seasons = 2L, # least full seasons of training data a series needs to have the season in its model
	forecast_driver_share = 0.1, # least share of the model's gain for forecast_drivers
	forecast_drivers_top = 3L, # most terms it lists
	forecast_weak_skill = 0.1, # skill against the last value under which forecast_weak fires
	forecast_unrelated = 0.2, # largest autocorrelation of neighbouring values that are called unrelated, and of the changes of a random walk
	forecast_walk = 0.8, # least one of a series called close to a random walk
	forecast_walk_error = 0.9, # and the most error of its last value, as a share of the average's
	forecast_same_error = 0.01, # difference from the average's error under which the model does about the same

	## Clusters
	scale_spread = 100, # least ratio of the largest to the smallest standard deviation of numeric columns
	correlated_groups = 0.8, # least absolute correlation linking two columns of a group
	correlated_group_size = 3L, # least columns in a group
	counter_steps = 0.95, # least share of a column's steps from one row to the next that are 1 for it to count up row by row
	counter_run = 32L, # least rows of its runs of such steps, on average: more than the 31 days of a month
	cluster_min_rows = 30L, # least complete rows for cluster_tendency
	cluster_rows = 2000L, # most rows clustered; the rest are sampled
	cluster_k = 2:6, # numbers of clusters tried
	cluster_starts = 5L, # random starts of k-means for each
	cluster_strong = 0.5, # least mean silhouette of strong cluster structure
	cluster_weak = 0.25, # and of weak
	cluster_gap = 0.5, # most rows halfway between two centres, over those at the emptier centre, for a gap between the groups
	cluster_references = 19L, # data sets without clusters whose silhouettes the data's must beat: 1 time in 20 by chance
	cluster_reference_rows = 300L, # most rows of each
	cluster_left_out = 3L, # most columns named that were left out for the same reason
	cluster_repeated = 0.2, # least share of the rows with one value for a column to form groups by itself
	cluster_few_values = 15L, # or most distinct values
	cluster_log_skewed = 0.7 # or least absolute skewness left after log1p (skewed for a column not transformed)
)

#' Rules of the agent report
#'
#' Each rule is a list with
#' \itemize{
#'   \item{id: its name, which its findings carry.}
#'   \item{section: one of \code{.agent_sections}.}
#'   \item{score: how important its findings are, in [0, 1], before the goal weighs their section (\code{.agent_goal_weight}).
#'   \code{.score} reads it, and scales or shifts it by what the rule found. Two numbers \code{from} and \code{to} are the
#'   scores of the slightest and of the worst case. Other names are those of the rule's cases. Those of likely_targets are the
#'   terms that a column's score adds up, and \code{guess}, the finding's own score when the name gives no hint.}
#'   \item{when: optionally, the name of a function of the context: the rule runs only when it gives \code{TRUE}, such as
#'   the goal rules for their goal.}
#'   \item{fun: the name of a function of the report's context giving a data.table of findings (see \code{.finding}), with no
#'   rows when nothing is found, or \code{.not_checked} with the reason when the data has nothing for the rule to compute.}
#'   \item{summary: a short phrase describing the findings beyond \code{.agent_thresholds$per_rule}, for rules giving one
#'   finding per column, and \code{summary_one}, the phrase for a single column, where it differs.}
#'   \item{chart: optionally, the plot function that draws the columns of the \code{summary} finding together.}
#'   \item{pairs: \code{TRUE} for a rule giving one finding per pair of columns.}
#'   \item{in_order: \code{TRUE} for a rule whose findings keep their order when their scores are equal, instead of their
#'   columns' order. A rule with a \code{summary} gives its worst first, as only the first are named.}
#'   \item{aside: \code{TRUE} for a rule that says too little about its section for it to count as checked.}
#'   \item{many_levels: \code{TRUE} for a rule that also runs when its section is skipped for too many levels (see
#'   \code{.skip_many_levels}).}
#' }
#' Rules run in this order, only for sections the plan keeps.
#' @noRd
## Functions are named as strings, looked up when the report runs (.run_rules), so files sourced after this one can define them.
.agent_rules <- list(
	list(id = "shape",                section = "overview",     score = 0.3,
	     fun = ".rule_shape", summary = NA_character_),
	list(id = "all_missing",          section = "overview",     score = 0.9,
	     fun = ".rule_all_missing", summary = NA_character_),
	list(id = "constant",             section = "overview",     score = 0.7,
	     fun = ".rule_constant", summary = NA_character_),
	list(id = "duplicate_rows",       section = "overview",     score = c(from = 0.4, to = 0.9),
	     fun = ".rule_duplicate_rows", summary = NA_character_),
	list(id = "text_number",          section = "structure",    score = 0.6,
	     fun = ".rule_text_number", summary = "text holding numbers", in_order = TRUE),
	list(id = "text_date",            section = "structure",    score = 0.6,
	     fun = ".rule_text_date", summary = "text holding dates", in_order = TRUE),
	list(id = "id_like",              section = "structure",    score = 0.5,
	     fun = ".rule_id_like", summary = "unique per row, likely identifiers", summary_one = "unique per row, likely an identifier"),
	list(id = "missing_heavy",        section = "missing",      score = 1,
	     fun = ".rule_missing_heavy", summary = paste0(100 * .agent_thresholds$missing_heavy, "% or more missing")),
	list(id = "missing_together",     section = "missing",      score = 0.5,
	     fun = ".rule_missing_together", summary = "in groups missing together", in_order = TRUE),
	## On the response, as lone_values
	list(id = "coded_missing",        section = "missing",      score = c(from = 0.5, to = 0.75, response = 1),
	     fun = ".rule_coded_missing", summary = "with likely codes for missing", in_order = TRUE),
	list(id = "text_encoding",        section = "missing",      score = 0.75,
	     fun = ".rule_text_encoding", summary = "with text that is not valid UTF-8", in_order = TRUE),
	list(id = "text_missing",         section = "missing",      score = c(from = 0.35, to = 0.7),
	     fun = ".rule_text_missing", summary = "with text that may mean missing", in_order = TRUE),
	list(id = "skewed",               section = "distribution", score = 0.6,
	     fun = ".rule_skewed", summary = "skewed", chart = "plot_histogram", in_order = TRUE),
	list(id = "heavy_tails",          section = "distribution", score = 0.4,
	     fun = ".rule_heavy_tails", summary = "with heavy tails", in_order = TRUE),
	list(id = "outliers",             section = "distribution", score = 0.3,
	     fun = ".rule_outliers", summary = "with outliers or mostly one value"),
	list(id = "many_zeros",           section = "distribution", score = 0.5,
	     fun = ".rule_many_zeros", summary = "mostly zeros"),
	## On the response it comes first: .run_rules gives it the goal's largest weight
	list(id = "lone_values",          section = "distribution", score = c(response = 1, other = 0.65),
	     fun = ".rule_lone_values", summary = "with values far from all the others", in_order = TRUE),
	list(id = "infinite_values",      section = "distribution", score = 0.8,
	     fun = ".rule_infinite_values", summary = "with infinite values", aside = TRUE, in_order = TRUE),
	list(id = "date_range",           section = "distribution", score = 0.35,
	     fun = ".rule_date_range", summary = "date ranges", summary_one = "a date range"),
	list(id = "date_gaps",            section = "distribution", score = 0.5,
	     fun = ".rule_date_gaps", summary = "with gaps in time", in_order = TRUE),
	list(id = "dominant_level",       section = "categories",   score = 0.6,
	     fun = ".rule_dominant_level", summary = "dominated by one level"),
	list(id = "high_cardinality",     section = "categories",   score = 0.45,
	     fun = ".rule_high_cardinality", summary = "with very many levels", many_levels = TRUE, in_order = TRUE),
	list(id = "rare_levels",          section = "categories",   score = 0.35,
	     fun = ".rule_rare_levels", summary = "with many rare levels", in_order = TRUE),
	list(id = "spelling_variants",    section = "categories",   score = 0.7,
	     fun = ".rule_spelling_variants", summary = "with levels spelled several ways", many_levels = TRUE, in_order = TRUE),
	list(id = "strong_correlation",   section = "correlation",  score = 0.7,
	     fun = ".rule_strong_correlation", summary = "strongly correlated", pairs = TRUE),
	list(id = "near_duplicate",       section = "correlation",  score = 0.85,
	     fun = ".rule_near_duplicate", summary = "almost perfectly correlated", pairs = TRUE, in_order = TRUE),
	list(id = "pca_compact",          section = "pca",          score = 0.3,
	     fun = ".rule_pca_compact", summary = NA_character_),
	list(id = "pca_drivers",          section = "pca",          score = 0.3,
	     fun = ".rule_pca_drivers", summary = NA_character_, in_order = TRUE),
	## Under the predict goal, top_predictors and leakage take its place
	list(id = "response_strongest",   section = "response",     score = 0.8, when = ".when_not_predict",
	     fun = ".rule_response_strongest", summary = "associated with the response"),
	## Under the predict goal, missing_by_target takes its place
	list(id = "response_missing",     section = "response",     score = 0.6, when = ".when_not_predict",
	     fun = ".rule_response_missing", summary = "missing where the response differs", in_order = TRUE),
	## Gives level_shift findings, for a date response
	list(id = "response_level_shift", section = "response",     score = 0.75, when = ".when_date_response",
	     fun = ".rule_response_level_shift", summary = "that jump at one date", summary_one = "that jumps at one date", in_order = TRUE),
	list(id = "response_time_trend",  section = "response",     score = 0.5, when = ".when_date_response",
	     fun = ".rule_response_time_trend", summary = "trending with the response", in_order = TRUE),
	## Goal rules, each for its goal
	list(id = "likely_targets",       section = "targets",      score = c(name = 0.5, last = 0.2, kind = 0.2, against = -1, guess = 0.01),
	     when = ".when_targets", fun = ".rule_likely_targets", summary = NA_character_),
	list(id = "target_balance",       section = "predict",      score = 0.8, when = ".when_predict",
	     fun = ".rule_target_balance", summary = NA_character_, aside = TRUE),
	list(id = "leakage",              section = "predict",      score = 0.95, when = ".when_predict",
	     fun = ".rule_leakage", summary = "that may leak the response", in_order = TRUE),
	list(id = "reversal",             section = "predict",      score = 0.85, when = ".when_predict",
	     fun = ".rule_reversal", summary = NA_character_),
	list(id = "top_predictors",       section = "predict",      score = 0.8, when = ".when_predict",
	     fun = ".rule_top_predictors", summary = NA_character_),
	list(id = "no_predictors",        section = "predict",      score = c(missing = 0.5, none = 0.7), when = ".when_predict",
	     fun = ".rule_no_predictors", summary = NA_character_),
	list(id = "uncertain_predictors", section = "predict",      score = 0.3, when = ".when_predict",
	     fun = ".rule_uncertain_predictors", summary = NA_character_),
	list(id = "missing_by_target",    section = "predict",      score = 0.6, when = ".when_predict",
	     fun = ".rule_missing_by_target", summary = "missing where the response differs", in_order = TRUE),
	## The baseline fits a model once; a failure skips the section (.report_baseline)
	list(id = "baseline_fit",         section = "baseline",     score = 0.9, when = ".when_predict",
	     fun = ".rule_baseline_fit", summary = NA_character_),
	list(id = "baseline_importance",  section = "baseline",     score = c(from = 0.5, to = 0.9), when = ".when_predict",
	     fun = ".rule_baseline_importance", summary = NA_character_),
	list(id = "baseline_dominant",    section = "baseline",     score = 0.95, when = ".when_predict",
	     fun = ".rule_baseline_dominant", summary = NA_character_),
	list(id = "baseline_weak",        section = "baseline",     score = 0.7, when = ".when_predict",
	     fun = ".rule_baseline_weak", summary = NA_character_),
	## Under the forecast goal, the same section holds the forecast baseline
	list(id = "forecast_baseline",    section = "baseline",     score = 0.9, when = ".when_forecast",
	     fun = ".rule_forecast_baseline", summary = NA_character_),
	list(id = "forecast_drivers",     section = "baseline",     score = c(from = 0.5, to = 0.9), when = ".when_forecast",
	     fun = ".rule_forecast_drivers", summary = NA_character_),
	list(id = "forecast_weak",        section = "baseline",     score = 0.7, when = ".when_forecast",
	     fun = ".rule_forecast_weak", summary = NA_character_),
	list(id = "scale_spread",         section = "cluster",      score = 0.7, when = ".when_cluster",
	     fun = ".rule_scale_spread", summary = NA_character_),
	list(id = "correlated_groups",    section = "cluster",      score = 0.6, when = ".when_cluster",
	     fun = ".rule_correlated_groups", summary = "in groups of correlated columns", in_order = TRUE),
	list(id = "ids_to_drop",          section = "cluster",      score = 0.7, when = ".when_cluster",
	     fun = ".rule_ids_to_drop", summary = NA_character_, aside = TRUE),
	list(id = "pca_structure",        section = "cluster",      score = 0.5, when = ".when_cluster",
	     fun = ".rule_pca_structure", summary = NA_character_),
	list(id = "cluster_tendency",     section = "cluster",      score = c(clusters = 0.7, shape = 0.4), when = ".when_cluster",
	     fun = ".rule_cluster_tendency", summary = NA_character_),
	list(id = "time_column",          section = "forecast",     score = 0.8, when = ".when_forecast",
	     fun = ".rule_time_column", summary = "date columns", summary_one = "a date column"),
	list(id = "irregular_time",       section = "forecast",     score = 0.7, when = ".when_forecast",
	     fun = ".rule_irregular_time", summary = NA_character_),
	list(id = "series_key",           section = "forecast",     score = 0.75, when = ".when_forecast",
	     fun = ".rule_series_key", summary = NA_character_),
	list(id = "level_shift",          section = "forecast",     score = 0.75, when = ".when_forecast_numeric",
	     fun = ".rule_level_shift", summary = NA_character_),
	list(id = "trend",                section = "forecast",     score = 0.6, when = ".when_forecast_numeric",
	     fun = ".rule_trend", summary = NA_character_),
	list(id = "seasonality",          section = "forecast",     score = 0.5, when = ".when_forecast_numeric",
	     fun = ".rule_seasonality", summary = NA_character_)
)
names(.agent_rules) <- vapply(.agent_rules, `[[`, "", "id")

#' Score a finding
#' @param id its rule's id: the score is that of \code{.agent_rules}.
#' @param by what scales the score, such as a share or a correlation: 0 gives 0 and 1 or more the whole score, or for a rule
#' with a score \code{from} and \code{to}, 0 the first and 1 or more the second.
#' @param plus what is added to the score.
#' @param case for a rule whose cases have a score each, the name of one.
#' @return a number in [0, 1].
#' @noRd
.score <- function(id, by = 1, plus = 0, case = NULL) {
	score <- .agent_rules[[id]]$score
	if (!is.null(case)) score <- score[[case]]
	from <- if ("from" %in% names(score)) score[["from"]] else 0
	to <- if ("to" %in% names(score)) score[["to"]] else score[[length(score)]]
	min(1, from + (to - from) * min(1, by) + plus)
}

#' Full details of each section
#'
#' A function of the report's context for each section with numbers, giving a data.frame; \code{agent_section}
#' returns it.
#' @noRd
.agent_numbers <- list(
	overview = function(ctx) {
		intro <- as.data.frame(ctx$stats("intro")$tables$intro)
		intro$duplicate_rows <- .agent_duplicates(ctx)
		intro
	},
	structure = function(ctx) {
		## Every table calls the data's columns `feature`
		s <- as.data.frame(.agent_structure(ctx))
		names(s)[names(s) == "name"] <- "feature"
		s
	},
	missing = function(ctx) .numbers_missing(ctx),
	distribution = function(ctx) .numbers_distribution(ctx),
	categories = function(ctx) .numbers_categories(ctx),
	correlation = function(ctx) .numbers_correlation(ctx),
	pca = function(ctx) .numbers_pca(ctx),
	response = function(ctx) .numbers_response(ctx),
	targets = function(ctx) .numbers_targets(ctx),
	predict = function(ctx) .numbers_predict(ctx),
	baseline = function(ctx) .numbers_baseline(ctx),
	cluster = function(ctx) .numbers_cluster(ctx),
	forecast = function(ctx) .numbers_forecast(ctx)
)
