## The rules of the agent report: their thresholds, their scores and the numbers of their sections. The functions are in the
## agent_rules_*.R files, by section, and .run_rules (agent_engine.R) runs them.
##
## To add a rule:
## 1. Write .rule_<id>(ctx), next to the rules of its section. It gives findings (.finding), one per row for a table (.per_row),
##    or .no_findings(), or .not_checked("why") when the data has nothing for it to compute. What it reads is in .agent_context:
##    take statistics from ctx$stats and share your own through ctx$memo. Quote values from the data only when ctx$values.
## 2. Add it to .agent_rules, with a score beside those of rules that matter as much, and score its findings with .score.
## 3. Put every number that decides what is found, shown or cut in .agent_thresholds.
## 4. When another rule can say the same of the same columns, say in .agent_repeats (agent_engine.R) which one covers which.
##    A rule claiming a relationship needs a p-value too, adjusted for all that it compared (.adjust_p, .beyond_chance).
## 5. Describe it in the Rules section of ?agent_report (agent_report.R), score and thresholds included, and run
##    devtools::document(). test-agent-help.R compares every number there with this file: add the rule's.
## 6. Test data where it fires, data just under its thresholds where it does not, and values = FALSE.

#' Thresholds of the agent report's rules
#'
#' Every number that decides what is found, shown or cut. Those a reader needs are in \code{?agent_report} under "Rules" too.
#' \itemize{
#'   \item{fdr: largest adjusted p-value of a finding that claims a relationship (see \code{.beyond_chance}).}
#'   \item{per_rule: most findings one rule gives; the rest are summed up in one more finding.}
#'   \item{call_columns: most columns a finding's call draws; a finding about more says how many it draws.}
#'   \item{evidence_values: most values of an evidence vector printed; the rest are counted.}
#'   \item{max_chars: most characters of the printed report, newlines included, so that it fits an agent's context.}
#'   \item{full_rows, component_rows: most rows of a correlation or pca table in the Full details call and in
#'   \code{profile_section}, and features of each component that a cut pca table keeps before any component gets more.}
#'   \item{label_columns, label_chars: most columns whose label the report prints, and characters of a label kept.}
#'   \item{data_expr_chars: most characters of a data expression written out in every call.}
#'   \item{name_chars, level_chars: characters of a column's name and of a level kept.}
#'   \item{end_chars: how many of them are the text's last ones, for long texts that start alike.}
#'   \item{quote_chars: characters of a text quoted from the data kept (\code{text_missing}, \code{spelling_variants}).}
#'   \item{label_print_chars: characters of a label kept under the printed structure table.}
#'   \item{chance_expected, chance_p: least rows expected in the smallest cell for a test's own p-value to stand, and the largest
#'   p-value that is then drawn at random instead (see \code{.p_drawn}).}
#'   \item{chance_draws, chance_first, chance_reached, chance_numbers: most draws, the draws after which it stops when at least
#'   that many reached the statistic, and most numbers handled over all the draws.}
#'   \item{duplicate_share: share of duplicated rows at which \code{duplicate_rows} scores highest.}
#'   \item{text_share: least share of a text column's values that are numbers (\code{text_number}) or dates
#'   (\code{text_date}).}
#'   \item{date_chars: most bytes, without outer spaces, of a text that may be a date, with its time and zone
#'   (\code{text_date}).}
#'   \item{id_min_rows: least rows for \code{id_like}.}
#'   \item{missing_heavy: least share of a column missing.}
#'   \item{missing_together, missing_together_share: least Jaccard index of the missing rows of each pair of columns in a
#'   group, and least share missing of each column.}
#'   \item{missing_full: share of the rows with codes or text for missing from which they score highest.}
#'   \item{coded_missing, coded_scale: numbers that may be codes for missing, and those that count only beside values
#'   they do not continue.}
#'   \item{coded_rows, coded_iqr: least rows with the code, and how many IQRs of the other values it is away from them,
#'   when that is more than their range; the negative numbers of \code{coded_missing} need no gap when no other
#'   value is negative.}
#'   \item{coded_gap, coded_single_gap: how far a code is at least from the other values, over the code's size; the second
#'   when there is only one other value.}
#'   \item{coded_run: most whole numbers in a row, from a negative number of \code{coded_missing} up, that are codes too
#'   when no other value is negative.}
#'   \item{coded_named: most codes of a column named each with its rows; of more, only the codes are named.}
#'   \item{coded_price_share: share of the other values ending in 9 at which a positive code is taken for a price.}
#'   \item{missing_text: texts that may mean missing, in lower case; "none" counts only beside another, "-" not
#'   beside "+".}
#'   \item{missing_text_shown, variants_shown: most texts quoted by \code{text_missing}, and most spellings of a level by
#'   \code{spelling_variants}.}
#'   \item{skewed, skewed_unique, skewed_full: least absolute skewness, least distinct values, and the absolute skewness from
#'   which \code{skewed} scores highest.}
#'   \item{heavy_tails: least excess kurtosis.}
#'   \item{outliers, outlier_iqr: least share of outliers, and how many IQRs a value is beyond the quartiles to be one.}
#'   \item{many_zeros: least share of zeros.}
#'   \item{gap_steps: a gap in time is longer than this many times the usual step (\code{irregular_time} says "twice").}
#'   \item{dominant_level: least share of the most common level.}
#'   \item{rare_level, rare_share, rare_levels: a level with a smaller share of the rows is rare; least share of rows in rare
#'   levels, and least number of rare levels.}
#'   \item{high_cardinality: a column with more levels than this share of its values has very many; so has one with more than
#'   \code{bar_maxcat}.}
#'   \item{bar_maxcat: most levels \code{plot_bar} draws (its default \code{maxcat}); calls are left out beyond it, and so are
#'   associations with the response.}
#'   \item{strong_correlation, near_duplicate: least absolute correlation of a pair of numeric columns for each rule.}
#'   \item{pca_columns, pca_wide: most columns, one per category, that principal components are computed for, and most for
#'   which \code{prcomp} does it (see \code{.prcomp_wide}).}
#'   \item{pca_variance: share of the variance up to which components are kept (the default \code{variance_cap} of
#'   \code{plot_prcomp}).}
#'   \item{pca_components, pca_features: components \code{pca_drivers} describes, and features it names for each.}
#'   \item{response_strongest, response_top: least association with the response, and most features listed.}
#'   \item{response_time_trend: least absolute Spearman correlation with a date response.}
#'   \item{likely_target, likely_targets_top: least candidate score of a likely target, and most listed.}
#'   \item{outcome_chars: least letters of an outcome word that also counts as the start of a longer word.}
#'   \item{classes: most classes of a response; a numeric one with more values is a number to the baseline, and a likely target
#'   as one.}
#'   \item{target_balance, target_skew: largest share of the smallest class of a discrete response, and least absolute
#'   skewness of a numeric one.}
#'   \item{leakage, leakage_level_rows: least association with the response of a feature suspected of leaking it, and
#'   least rows per level of the feature for Cramer's V to count without its correction.}
#'   \item{top_predictors, predictors_top: least association of a predictor (also for \code{no_predictors} and
#'   \code{uncertain_predictors}), and most listed.}
#'   \item{reversal_levels, reversal_group_rows, reversal_share: most levels of a category whose groups
#'   \code{reversal} compares, least pairs of values of a group that counts, and least share of the pairs those hold.}
#'   \item{reversal_within, reversal_each, reversal_top: least absolute correlation within groups, pooled and in each
#'   group, and most predictors listed.}
#'   \item{reversal_numbers: most numbers of the predictors compared at a time, to spare memory.}
#'   \item{missing_by_target, missing_by_target_share: least difference of the response where a feature is missing, and least
#'   share missing of the feature.}
#'   \item{scale_spread: least ratio of the largest to the smallest standard deviation of numeric columns.}
#'   \item{correlated_groups, correlated_group_size: least absolute correlation linking two columns of a group, and
#'   least columns in a group.}
#'   \item{trend: least absolute Spearman correlation of a numeric response with the time column.}
#'   \item{level_shift_jump, level_shift_each: least jump of a change of level, in standard deviations within the levels,
#'   and least jump of each of several series.}
#'   \item{level_shift_points, level_shift_share: least times, and least share of the values, on each side of the jump.}
#'   \item{level_shift_second, level_shift_second_size: least times on each side of a second jump, which rules out a change
#'   of level, and its least size as a share of the first.}
#'   \item{level_shift_trained: least training times after a jump to say that the forecast baseline's trend comes from it.}
#'   \item{level_shift_line, level_shift_autocorrelation: most variance left around the two levels, as a share of that left
#'   around a straight line, and the autocorrelation of neighbouring values around them from which it is no jump.}
#'   \item{level_shift_series: least share of the values in series with enough points on both sides of the jump.}
#'   \item{seasonality, seasonality_months, seasonality_weeks: least share of the response's variance between months
#'   (or weekdays), and least months (or weeks) of data.}
#'   \item{seasonality_days, seasonality_hour: least days of sub-daily data, and least share of the response's variance
#'   within a day between hours of the day.}
#'   \item{series_key_levels, series_key_unique, series_key_columns: most levels of a column tried as the key of repeated
#'   times, least share of rows it makes distinct, and how many of the first columns are tried in pairs.}
#'   \item{baseline_min_rows, baseline_max_rows, baseline_levels: least rows with a response for the baseline in a report,
#'   most rows it fits there (the rest are sampled; the default \code{max_rows} of \code{agent_baseline}, which the finding's
#'   call relies on) and most levels it keeps in a categorical column (the rest are lumped).}
#'   \item{baseline_fit_rows, baseline_holdout: least rows with a response for \code{agent_baseline} to fit at all, and the
#'   share of the rows held out.}
#'   \item{baseline_near_constant, baseline_rare_share, baseline_duplicate_r: least share of the training rows held by
#'   the most common value of a numeric column for the baseline to drop it, least share of the training rows a
#'   level of a categorical column needs to be kept (and, under 2 levels left, the column goes), and least absolute
#'   correlation of two numeric columns for the baseline to drop one.}
#'   \item{baseline_columns: most columns of the baseline's model matrix.}
#'   \item{baseline_shuffles, baseline_shuffle_rows: times the baseline shuffles each column for its importance, and
#'   most held-out rows it does so with; above that it shuffles once.}
#'   \item{baseline_printed: most features the printed baseline lists.}
#'   \item{baseline_share, baseline_dominant: least share of the baseline's importance for \code{baseline_importance},
#'   and for \code{baseline_dominant}.}
#'   \item{baseline_weak_r2, baseline_weak_auc, baseline_weak_accuracy: largest R-squared and AUC of a weak
#'   baseline, and how far above always guessing the majority class a multiclass accuracy may be.}
#'   \item{forecast_holdout, forecast_min_holdout, forecast_max_series: share of each series' time points held out by
#'   the forecast baseline, least held-out points for a series to be scored, and most series scored (those with the
#'   most rows).}
#'   \item{forecast_train_seasons, forecast_min_train: least full seasons of training data a series needs when a
#'   season is found, and least training points when none is.}
#'   \item{forecast_driver_share, forecast_drivers_top, forecast_weak_skill: least share of the forecast model's gain for
#'   \code{forecast_drivers}, most terms it lists, and the skill against the last value under which \code{forecast_weak} fires.}
#'   \item{cluster_min_rows, cluster_rows, cluster_k, cluster_starts: least complete rows for \code{cluster_tendency}, most
#'   rows clustered (the rest are sampled), the numbers of clusters tried, and the random starts of k-means for each.}
#'   \item{cluster_strong, cluster_weak: least mean silhouette of strong and of weak cluster structure.}
#'   \item{cluster_references, cluster_reference_rows: data sets without clusters whose silhouettes the data's must beat, and
#'   most rows of each.}
#'   \item{cluster_left_out: most columns named that were left out for the same reason.}
#'   \item{cluster_repeated, cluster_few_values, cluster_log_skewed: least share of the rows with one value, most
#'   distinct values, and least absolute skewness left after \code{log1p}, for a column to form groups by itself
#'   (\code{skewed} for a column not transformed).}
#' }
#' @noRd
.agent_thresholds <- list(
	fdr = 0.05,
	per_rule = 5L,
	call_columns = 10L,
	evidence_values = 10L,
	max_chars = 8000L,
	full_rows = 50L,
	component_rows = 10L,
	label_columns = 15L,
	label_chars = 60L,
	label_print_chars = 500L,
	data_expr_chars = 60L,
	name_chars = 60L,
	level_chars = 100L,
	end_chars = 20L,
	quote_chars = 40L,
	chance_expected = 5,
	chance_p = 0.2,
	chance_draws = 9999,
	chance_first = 999,
	chance_reached = 20,
	chance_numbers = 5e6,
	duplicate_share = 0.05,
	text_share = 0.95,
	date_chars = 80L,
	id_min_rows = 20L,
	missing_heavy = 0.2,
	missing_together = 0.9,
	missing_together_share = 0.05,
	missing_full = 0.05,
	coded_missing = c(-9, -99, -999, -9999, -99999, 99, 999, 9999, 99999),
	coded_scale = c(-1, 9),
	coded_rows = 3L,
	coded_iqr = 3,
	coded_price_share = 0.5,
	coded_gap = 0.25,
	coded_single_gap = 0.5,
	coded_run = 3L,
	coded_named = 3L,
	missing_text = c("", "na", "n/a", "#n/a", "nan", "null", "nil", "missing", "unknown", "?", "-", "--", ".", "none"),
	missing_text_shown = 2L,
	variants_shown = 3L,
	skewed = 1,
	skewed_unique = 10L,
	skewed_full = 5,
	heavy_tails = 7,
	outliers = 0.01,
	outlier_iqr = 3,
	many_zeros = 0.5,
	gap_steps = 2,
	dominant_level = 0.9,
	rare_level = 0.01,
	rare_share = 0.05,
	rare_levels = 10L,
	high_cardinality = 0.5,
	bar_maxcat = 50L,
	strong_correlation = 0.7,
	near_duplicate = 0.98,
	pca_columns = 1000L,
	pca_wide = 200L,
	pca_variance = 0.8,
	pca_components = 2L,
	pca_features = 3L,
	response_strongest = 0.3,
	response_top = 5L,
	response_time_trend = 0.3,
	likely_target = 0.4,
	likely_targets_top = 3L,
	outcome_chars = 4L,
	classes = 10L,
	target_balance = 0.1,
	target_skew = 1,
	leakage = 0.9,
	leakage_level_rows = 3,
	top_predictors = 0.2,
	predictors_top = 5L,
	reversal_levels = 20L,
	reversal_group_rows = 30L,
	reversal_share = 0.8,
	reversal_within = 0.2,
	reversal_each = 0.1,
	reversal_top = 3L,
	reversal_numbers = 2e6,
	missing_by_target = 0.2,
	missing_by_target_share = 0.01,
	scale_spread = 100,
	correlated_groups = 0.8,
	correlated_group_size = 3L,
	trend = 0.3,
	level_shift_jump = 3,
	level_shift_each = 1.5,
	level_shift_points = 10L,
	level_shift_share = 0.1,
	level_shift_second = 3L,
	level_shift_second_size = 0.25,
	level_shift_trained = 3L,
	level_shift_line = 0.7,
	level_shift_autocorrelation = 0.45,
	level_shift_series = 0.8,
	seasonality = 0.1,
	seasonality_months = 24L,
	seasonality_weeks = 4L,
	seasonality_days = 14L,
	seasonality_hour = 0.2,
	series_key_levels = 50L,
	series_key_unique = 0.99,
	series_key_columns = 10L,
	baseline_min_rows = 50L,
	baseline_max_rows = 1e5,
	baseline_fit_rows = 10L,
	baseline_holdout = 0.2,
	baseline_levels = 10L,
	baseline_near_constant = 0.99,
	baseline_rare_share = 0.01,
	baseline_duplicate_r = 0.95,
	baseline_columns = 500L,
	baseline_shuffles = 10L,
	baseline_shuffle_rows = 1000L,
	baseline_printed = 10L,
	baseline_share = 0.05,
	baseline_dominant = 0.8,
	baseline_weak_r2 = 0.05,
	baseline_weak_auc = 0.6,
	baseline_weak_accuracy = 0.02,
	forecast_holdout = 0.2,
	forecast_min_holdout = 10L,
	forecast_max_series = 10L,
	forecast_driver_share = 0.1,
	forecast_drivers_top = 3L,
	forecast_weak_skill = 0.1,
	forecast_train_seasons = 2L,
	forecast_min_train = 20L,
	cluster_min_rows = 30L,
	cluster_rows = 2000L,
	cluster_k = 2:6,
	cluster_starts = 5L,
	cluster_strong = 0.5,
	cluster_weak = 0.25,
	cluster_references = 19L,
	cluster_reference_rows = 300L,
	cluster_left_out = 3L,
	cluster_repeated = 0.2,
	cluster_few_values = 15L,
	cluster_log_skewed = 0.7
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
#'   terms that a column's score adds up.}
#'   \item{when: optionally, the name of a function of the context: the rule runs only when it gives \code{TRUE}, such as
#'   the goal rules for their goal.}
#'   \item{fun: the name of a function of the report's context giving a data.table of findings (see \code{.finding}), with no
#'   rows when nothing is found, or \code{.not_checked} with the reason when the data has nothing for the rule to compute.}
#'   \item{summary: a short phrase describing the findings beyond \code{.agent_thresholds$per_rule}, for rules giving one
#'   finding per column, and \code{summary_one}, the phrase for a single column, where it differs.}
#'   \item{pairs: \code{TRUE} for a rule giving one finding per pair of columns.}
#'   \item{in_order: \code{TRUE} for a rule whose findings keep their order when their scores are equal, instead of their
#'   columns' order.}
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
	     fun = ".rule_text_number", summary = "text holding numbers"),
	list(id = "text_date",            section = "structure",    score = 0.6,
	     fun = ".rule_text_date", summary = "text holding dates"),
	list(id = "id_like",              section = "structure",    score = 0.5,
	     fun = ".rule_id_like", summary = "unique per row, likely identifiers", summary_one = "unique per row, likely an identifier"),
	list(id = "missing_heavy",        section = "missing",      score = 1,
	     fun = ".rule_missing_heavy", summary = paste0(100 * .agent_thresholds$missing_heavy, "% or more missing")),
	list(id = "missing_together",     section = "missing",      score = 0.5,
	     fun = ".rule_missing_together", summary = "in groups missing together"),
	list(id = "coded_missing",        section = "missing",      score = c(from = 0.5, to = 0.75),
	     fun = ".rule_coded_missing", summary = "with likely codes for missing"),
	list(id = "text_encoding",        section = "missing",      score = 0.75,
	     fun = ".rule_text_encoding", summary = "with text that is not valid UTF-8"),
	list(id = "text_missing",         section = "missing",      score = c(from = 0.35, to = 0.7),
	     fun = ".rule_text_missing", summary = "with text that may mean missing"),
	list(id = "skewed",               section = "distribution", score = 0.6,
	     fun = ".rule_skewed", summary = "skewed", in_order = TRUE),
	list(id = "heavy_tails",          section = "distribution", score = 0.4,
	     fun = ".rule_heavy_tails", summary = "with heavy tails"),
	list(id = "outliers",             section = "distribution", score = 0.3,
	     fun = ".rule_outliers", summary = "with outliers"),
	list(id = "many_zeros",           section = "distribution", score = 0.5,
	     fun = ".rule_many_zeros", summary = "mostly zeros"),
	list(id = "infinite_values",      section = "distribution", score = 0.8,
	     fun = ".rule_infinite_values", summary = "with infinite values", aside = TRUE),
	list(id = "date_range",           section = "distribution", score = 0.35,
	     fun = ".rule_date_range", summary = "date ranges", summary_one = "a date range"),
	list(id = "date_gaps",            section = "distribution", score = 0.5,
	     fun = ".rule_date_gaps", summary = "with gaps in time"),
	list(id = "dominant_level",       section = "categories",   score = 0.6,
	     fun = ".rule_dominant_level", summary = "dominated by one level"),
	list(id = "high_cardinality",     section = "categories",   score = 0.45,
	     fun = ".rule_high_cardinality", summary = "with very many levels", many_levels = TRUE),
	list(id = "rare_levels",          section = "categories",   score = 0.35,
	     fun = ".rule_rare_levels", summary = "with many rare levels"),
	list(id = "spelling_variants",    section = "categories",   score = 0.7,
	     fun = ".rule_spelling_variants", summary = "with levels spelled several ways", many_levels = TRUE),
	list(id = "strong_correlation",   section = "correlation",  score = 0.7,
	     fun = ".rule_strong_correlation", summary = "strongly correlated", pairs = TRUE),
	list(id = "near_duplicate",       section = "correlation",  score = 0.85,
	     fun = ".rule_near_duplicate", summary = "near duplicates", pairs = TRUE),
	list(id = "pca_compact",          section = "pca",          score = 0.3,
	     fun = ".rule_pca_compact", summary = NA_character_),
	list(id = "pca_drivers",          section = "pca",          score = 0.3,
	     fun = ".rule_pca_drivers", summary = NA_character_, in_order = TRUE),
	## Under the predict goal, top_predictors and leakage take its place
	list(id = "response_strongest",   section = "response",     score = 0.8, when = ".when_not_predict",
	     fun = ".rule_response_strongest", summary = "associated with the response"),
	## Gives level_shift findings, for a date response
	list(id = "response_level_shift", section = "response",     score = 0.75, when = ".when_date_response",
	     fun = ".rule_response_level_shift", summary = "that jump at one date", summary_one = "that jumps at one date"),
	list(id = "response_time_trend",  section = "response",     score = 0.5, when = ".when_date_response",
	     fun = ".rule_response_time_trend", summary = "trending with the response"),
	## Goal rules, each for its goal
	list(id = "likely_targets",       section = "targets",      score = c(name = 0.5, last = 0.2, kind = 0.2, against = -1),
	     when = ".when_targets", fun = ".rule_likely_targets", summary = NA_character_),
	list(id = "target_balance",       section = "predict",      score = 0.8, when = ".when_predict",
	     fun = ".rule_target_balance", summary = NA_character_, aside = TRUE),
	list(id = "leakage",              section = "predict",      score = 0.95, when = ".when_predict",
	     fun = ".rule_leakage", summary = "that may leak the response"),
	list(id = "reversal",             section = "predict",      score = 0.85, when = ".when_predict",
	     fun = ".rule_reversal", summary = NA_character_),
	list(id = "top_predictors",       section = "predict",      score = 0.8, when = ".when_predict",
	     fun = ".rule_top_predictors", summary = NA_character_),
	list(id = "no_predictors",        section = "predict",      score = 0.7, when = ".when_predict",
	     fun = ".rule_no_predictors", summary = NA_character_),
	list(id = "uncertain_predictors", section = "predict",      score = 0.3, when = ".when_predict",
	     fun = ".rule_uncertain_predictors", summary = NA_character_),
	list(id = "missing_by_target",    section = "predict",      score = 0.6, when = ".when_predict",
	     fun = ".rule_missing_by_target", summary = "missing where the response differs"),
	## The baseline fits a model once; a failure skips the section (.report_baseline)
	list(id = "baseline_fit",         section = "baseline",     score = 0.9, when = ".when_baseline",
	     fun = ".rule_baseline_fit", summary = NA_character_),
	list(id = "baseline_importance",  section = "baseline",     score = c(from = 0.5, to = 0.9), when = ".when_baseline",
	     fun = ".rule_baseline_importance", summary = NA_character_),
	list(id = "baseline_dominant",    section = "baseline",     score = 0.95, when = ".when_baseline",
	     fun = ".rule_baseline_dominant", summary = NA_character_),
	list(id = "baseline_weak",        section = "baseline",     score = 0.7, when = ".when_baseline",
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
	     fun = ".rule_correlated_groups", summary = "in groups of correlated columns"),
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
	from <- if (length(score) == 2L) score[["from"]] else 0
	to <- score[[length(score)]]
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
	structure = function(ctx) as.data.frame(.agent_structure(ctx)),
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
