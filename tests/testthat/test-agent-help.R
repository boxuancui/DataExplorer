## The help pages state the scores and thresholds of the rules by hand. Here each number in them is compared with the lists in
## R/agent_rules.R, in the order of the text; a number that no list holds, such as one of an example, stands as it is.

## Some parts of a help page, by their tags: an installed page has them in another order than its source
help_page <- function(topic, tags) {
	file <- paste0(topic, ".Rd")
	source <- test_path("../../man", file)
	rd <- unclass(if (file.exists(source)) tools::parse_Rd(source) else tools::Rd_db("DataExplorer")[[file]])
	of <- vapply(rd, function(part) attr(part, "Rd_tag"), "")
	text <- unlist(lapply(tags, function(tag) as.character(structure(rd[of == tag], class = "Rd"))))
	gsub("\\%", "%", paste(text, collapse = ""), fixed = TRUE)
}

## The sections of ?agent_report, by title
help_text <- function() {
	parts <- strsplit(help_page("agent_report", "\\section"), "\\section{", fixed = TRUE)[[1L]][-1L]
	stats::setNames(parts, sub("\\}.*", "", parts))
}

## The numbers of a text: not those in a name (PC1, log1p), and without their signs
numbers <- function(text) {
	found <- regmatches(text, gregexpr("(?<![A-Za-z_0-9.])[0-9]+(,[0-9]{3})*(\\.[0-9]+)?%?", text, perl = TRUE))[[1L]]
	as.numeric(gsub("[,%]", "", found)) / ifelse(endsWith(found, "%"), 100, 1)
}

expect_numbers <- function(text, expected, info) {
	expect_equal(numbers(text), abs(as.numeric(unlist(expected))), info = info)
}

test_that("the help page gives each rule's section, score and thresholds as they are", {
	rules <- help_text()[["Rules"]]
	head <- "\\\\item\\{([a-z_]+) \\(([a-z]+), score ([^\n]*?)\\)\\}\\{"
	at <- gregexpr(head, rules, perl = TRUE)[[1L]]
	items <- substring(rules, at, c(at[-1L] - 1L, nchar(rules)))
	heads <- regmatches(items, regexpr(head, items, perl = TRUE))
	names(items) <- sub(head, "\\1", heads, perl = TRUE)
	expect_setequal(names(items), setdiff(names(.agent_rules), "response_level_shift"))
	expect_identical(sub(head, "\\2", heads, perl = TRUE), unname(vapply(.agent_rules[names(items)], `[[`, "", "section")))

	th <- .agent_thresholds
	score <- lapply(.agent_rules, `[[`, "score")
	range <- lapply(Filter(function(s) "from" %in% names(s), score), function(s) c(s, rise = s[["to"]] - s[["from"]]))
	expected <- list(
		duplicate_rows = c(range$duplicate_rows[c("from", "to", "from", "rise")], 1, th$duplicate_share, th$duplicate_share),
		text_number = c(score$text_number, th$text_share, th$bar_maxcat),
		text_date = c(score$text_date, th$text_share, 2020, 1, 31, 2020, 1, 31, 4, th$date_chars, 2, 3),
		id_like = c(score$id_like, th$id_min_rows, th$id_range, th$years),
		## Its score is the share alone
		missing_heavy = th$missing_heavy,
		missing_together = c(score$missing_together, th$missing_together_share, th$missing_together, 1),
		coded_missing = c(
			range$coded_missing[c("from", "to")], th$coded_missing, th$coded_rows, th$coded_iqr, 99, 74, 95, 96,
			range$coded_missing[c("from", "rise")], 1, th$missing_full, score$coded_missing[["response"]], 98, 97, 99, th$coded_run, th$coded_rows,
			th$coded_scale[1L], 1, th$coded_scale[2L], 9, 0, 9, 99, th$coded_rows, 999, 9, 1, 5, 99, 9, 1
		),
		text_encoding = c(score$text_encoding, 8, 1, 1252, 1252, 81),
		text_missing = c(range$text_missing[c("from", "to", "from", "rise")], 1, th$missing_full, th$bar_maxcat),
		skewed = c(score$skewed, 1, th$skewed_full, th$skewed, th$skewed_unique, th$per_rule),
		heavy_tails = c(score$heavy_tails, th$heavy_tails),
		outliers = c(score$outliers, th$outliers, th$outlier_iqr),
		lone_values = c(score$lone_values[c("response", "other")], th$lone_rows, th$lone_rows_share, th$lone_share, 1 / th$lone_share, th$lone_step, th$lone_next, th$lone_unique),
		date_range = c(score$date_range, abs(as.numeric(unlist(strsplit(th$placeholder_dates, "-"))))),
		date_gaps = c(score$date_gaps, th$gap_steps, 6, 5, 0.5, th$gap_steps),
		dominant_level = c(score$dominant_level, 2, th$dominant_level),
		high_cardinality = c(score$high_cardinality, th$bar_maxcat, th$id_min_rows),
		rare_levels = c(score$rare_levels, th$rare_level, 1 / th$rare_level, th$rare_share, th$rare_levels, 1007.69, 10, 5, 2020, th$bar_maxcat),
		spelling_variants = c(score$spelling_variants, th$variants_shown, th$quote_chars, th$bar_maxcat),
		strong_correlation = c(score$strong_correlation, th$strong_correlation, th$near_duplicate),
		near_duplicate = c(score$near_duplicate, th$near_duplicate),
		pca_compact = c(score$pca_compact, th$pca_variance, th$pca_wide),
		pca_drivers = c(score$pca_drivers, 3, th$pca_features, 1),
		response_strongest = c(score$response_strongest, th$response_top, th$response_strongest, 3, th$classes, th$classes_gain, th$bar_maxcat),
		response_missing = score$response_missing,
		response_time_trend = c(score$response_time_trend, th$response_time_trend),
		likely_targets = c(th$likely_targets_top, th$likely_target, score$likely_targets[["guess"]], 2, th$bar_maxcat),
		target_balance = c(score$target_balance, th$classes, th$target_balance, ceiling(th$target_even / th$target_balance) + 1, th$target_skew),
		leakage = c(score$leakage, th$leakage, th$leakage_rank_biserial, (1 + th$leakage_rank_biserial) / 2, 1, th$leakage_level_rows),
		top_predictors = c(score$top_predictors, th$predictors_top, th$top_predictors, 2, 1, 0.5, 1),
		reversal = c(
			score$reversal, 2, th$top_predictors, 2, th$reversal_levels, th$reversal_group_rows, 2, th$reversal_share, th$reversal_each,
			th$reversal_within, th$reversal_each, th$reversal_top
		),
		no_predictors = c(score$no_predictors[["none"]], th$top_predictors, th$bar_maxcat, score$no_predictors[["missing"]]),
		uncertain_predictors = c(score$uncertain_predictors, th$top_predictors, th$names_shown, 20, 10),
		missing_by_target = c(score$missing_by_target, th$missing_by_target, th$missing_by_target_share, th$leakage),
		baseline_fit = c(
			score$baseline_fit, th$baseline_min_rows, th$baseline_max_rows, 1, th$baseline_holdout, th$classes, 2, 3, th$classes,
			th$baseline_few_rows, th$baseline_few_of_class, 2, th$baseline_few_of_class, 3, th$baseline_near_constant, th$baseline_rare_share, th$baseline_duplicate_r
		),
		baseline_importance = c(range$baseline_importance[c("from", "rise")], th$predictors_top, th$baseline_share),
		baseline_dominant = c(score$baseline_dominant, th$baseline_dominant),
		baseline_weak = c(score$baseline_weak, th$baseline_weak_r2, th$baseline_weak_auc, th$baseline_weak_accuracy, th$baseline_columns_many, th$fdr),
		scale_spread = c(score$scale_spread, th$scale_spread, 0),
		correlated_groups = c(score$correlated_groups, th$correlated_group_size, th$correlated_groups),
		ids_to_drop = c(score$ids_to_drop, th$counter_steps, 1, th$counter_run, 31),
		cluster_tendency = c(
			score$cluster_tendency[c("clusters", "shape")], 2, 0, th$cluster_min_rows, th$cluster_rows, 1, th$cluster_starts,
			base::range(th$cluster_k), th$skewed, th$cluster_strong, th$cluster_weak, th$cluster_strong, th$cluster_weak,
			th$cluster_references, th$cluster_reference_rows, 1, score$cluster_tendency[["shape"]], th$cluster_repeated, th$cluster_few_values, th$skewed,
			th$cluster_log_skewed, th$heavy_tails, score$cluster_tendency[["shape"]], 0.2, 0.4
		),
		level_shift = c(
			score$level_shift, th$level_shift_points, th$level_shift_share, th$level_shift_jump, 0, th$level_shift_line,
			th$level_shift_jump, th$level_shift_second, th$level_shift_autocorrelation, 0.5, th$seasonality_months, th$level_shift_jump, th$level_shift_each,
			th$level_shift_series, th$level_shift_points
		),
		trend = c(score$trend, th$trend),
		series_key = c(
			score$series_key, 2, th$series_key_levels, th$series_key_columns, th$series_key_rows, th$series_key_unique,
			th$series_key_together, 3
		),
		seasonality = c(
			score$seasonality, th$seasonality, th$seasonality_months, th$seasonality_weeks, th$seasonality_days, th$seasonality_hour
		),
		forecast_baseline = c(
			score$forecast_baseline, th$forecast_max_series, 1 - th$forecast_holdout, th$forecast_holdout, th$forecast_min_holdout,
			th$forecast_train_seasons, th$forecast_holdout, th$forecast_same_error,
			th$forecast_same_error
		),
		forecast_drivers = c(range$forecast_drivers[c("from", "rise")], th$forecast_drivers_top, th$forecast_driver_share, 0, 0),
		forecast_weak = c(
			score$forecast_weak, th$forecast_weak_skill, th$forecast_walk, th$forecast_unrelated, 0, th$forecast_walk_error,
			th$forecast_unrelated, 0
		)
	)
	## The other rules' texts have no number but the score
	for (id in names(items)) expect_numbers(items[[id]], if (is.null(expected[[id]])) score[[id]] else expected[[id]], id)
	expect_numbers(
		substr(rules, 1L, at[1L] - 1L),
		c(th$fdr, 1, 1 / th$fdr, th$welch_rows, th$missing_by_target, th$chance_expected, th$chance_expected, th$chance_draws, 1,
		  1 / (th$chance_draws + 1), th$chance_numbers / (th$chance_first + 1)),
		"what all rules share"
	)
	## The help page names one rule for both, and a share alone as the score
	expect_equal(score$response_level_shift, score$level_shift)
	expect_identical(score$missing_heavy, 1)
	## The text has these in words: half, a quarter, PC1 and PC2
	expect_equal(
		th[c("coded_price_share", "coded_gap", "coded_single_gap", "many_zeros", "lone_gap", "usual_steps", "high_cardinality", "pca_components",
		     "pca_rows", "level_shift_second_size", "digit_levels", "target_even",
		     "pca_loading", "missing_together_gain", "cluster_gap")],
		list(coded_price_share = 0.5, coded_gap = 0.25, coded_single_gap = 0.5, many_zeros = 0.5, lone_gap = 1, usual_steps = 0.5, high_cardinality = 0.5,
		     pca_components = 2L, pca_rows = 0.5, level_shift_second_size = 0.25, digit_levels = 0.5, target_even = 0.5, pca_loading = 0.5, missing_together_gain = 0.5,
		     cluster_gap = 0.5)
	)
})

test_that("the help page gives the candidate scores, the weights and the limits of the text as they are", {
	th <- .agent_thresholds
	text <- help_text()
	points <- .agent_rules$likely_targets$score
	expect_numbers(
		text[["Likely targets"]],
		c(1, points[["name"]], th$outcome_chars, points[["last"]], points[["kind"]], 3, th$classes, th$classes, points[["against"]],
		  th$likely_targets_top, th$likely_target),
		"Likely targets"
	)
	weights <- lapply(.agent_goal_weight, function(w) sort(unlist(w)[unlist(w) != 1], decreasing = TRUE))
	expect_numbers(text[["Ranking"]], c(0, 1, weights$predict, weights$cluster, weights$forecast, 1, th$per_rule, th$per_rule), "Ranking")
	expect_numbers(text[["Text from the data"]], c(th$name_chars, th$level_chars, th$label_columns, th$label_chars, th$max_chars, 1),
	               "Text from the data")
	expect_numbers(text[["Full details"]], c(2, 2, th$full_rows, th$full_rows, 2, th$max_chars), "Full details")
	expect_numbers(text[["Sections"]], c(th$bar_maxcat, th$pca_columns), "Sections")
	expect_identical(numbers(sub(".*(A response that is neither)", "\\1", text[["Goals"]])), as.numeric(c(2, th$classes)))
})

test_that("a rule's score is the registry's, scaled or shifted", {
	expect_identical(.score("shape"), 0.3)
	expect_identical(.score("near_duplicate", 0.5), 0.425)
	expect_identical(.score("skewed", 3), 0.6)
	expect_identical(.score("duplicate_rows", 0), 0.4)
	expect_identical(.score("duplicate_rows", 0.5), 0.65)
	expect_identical(.score("duplicate_rows", 2), 0.9)
	expect_identical(.score("outliers", plus = 0.9), 1)
	expect_identical(.score("cluster_tendency", case = "shape"), 0.4)
})

test_that("every rule gives its own findings, scored with .score and its own id", {
	calls <- function(x, name) {
		if (is.call(x)) c(if (identical(x[[1L]], as.name(name))) list(x), unlist(lapply(as.list(x), calls, name), FALSE))
	}
	for (rule in .agent_rules) {
		code <- body(get(rule$fun))
		## Those that find a jump leave the finding to .shift_finding, which takes the rule's id. A likely target's score is
		## that of its column (.target_candidates)
		shift <- calls(code, ".shift_finding")
		for (call in shift) expect_identical(call[[4L]], rule$id)
		scored <- calls(code, ".score")
		if (!length(shift) && rule$id != "likely_targets") expect_gt(length(scored), 0L)
		for (call in scored) expect_identical(call[[2L]], rule$id)
		for (call in calls(code, ".finding")) {
			expect_identical(call[[3L]], rule$id)
			if (rule$id == "likely_targets") next
			expect_true(is.call(call[[4L]]) && identical(call[[4L]][[1L]], as.name(".score")), info = rule$id)
		}
	}
})

test_that("?agent_baseline and ?agent_section give the thresholds as they are", {
	th <- .agent_thresholds
	held <- th$baseline_holdout
	expect_numbers(
		help_page("agent_baseline", c("\\value", "\\description", "\\details", "\\section")),
		c(
			## Value and description
			1, 0, th$baseline_columns, 100 * (1 - held), 100 * held, 0, 1, th$name_chars, 3, th$classes,
			## Cleaning
			1 - th$baseline_near_constant, th$baseline_near_constant, 0, 1,
			th$baseline_near_constant, 0, 1, 0, th$skewed, th$baseline_unlogged_gain, th$baseline_levels, th$baseline_rare_share, th$baseline_duplicate_r, 0, 1,
			th$baseline_duplicate_own, 0, th$baseline_columns,
			## Split and importance, and between them what two large baselines took
			1 - held, held, th$baseline_small_class, 0, 1, 1e5, 24, 100, 10, 22, 300, 2, th$baseline_shuffles, th$baseline_shuffle_rows, 0, 0,
			## Forecast
			th$forecast_max_series, th$forecast_holdout, th$forecast_min_holdout, th$forecast_train_seasons, 2,
			th$forecast_holdout, 0
		),
		"agent_baseline"
	)
	## The text has this in words: half
	expect_identical(th$baseline_columns_share, 0.5)
	expect_numbers(
		help_page("agent_section", c("\\arguments", "\\value", "\\section")),
		c(th$component_rows, 8, 8, th$cell_chars, th$pca_chars, 0, 1, th$fdr, th$missing_by_target, 0, th$label_print_chars),
		"agent_section"
	)
})

test_that("thresholds that repeat a default agree with it", {
	expect_equal(formals(agent_baseline)$max_rows, .agent_thresholds$baseline_max_rows)
	expect_equal(formals(plot_bar)$maxcat, .agent_thresholds$bar_maxcat)
	expect_equal(formals(plot_prcomp)$maxcat, .agent_thresholds$bar_maxcat)
	expect_equal(formals(plot_prcomp)$variance_cap, .agent_thresholds$pca_variance)
})
