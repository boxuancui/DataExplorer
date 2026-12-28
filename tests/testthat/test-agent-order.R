## A rule with more findings than .agent_thresholds$per_rule names some and sums up the rest, "3 more columns: ...; <call> lists
## them". Those it names are the worst, and the table that the call gives tells which the others are (#334).

n <- 400L

## 8 columns v1 to v8, each worse than the one before
eight <- function(make) as.data.frame(lapply(stats::setNames(1:8, paste0("v", 1:8)), make))

## 8 pairs of columns with the correlations r
pairs_of <- function(r) {
	do.call(cbind, lapply(1:8, function(i) {
		a <- stats::rnorm(n)
		stats::setNames(data.frame(a, a + stats::rnorm(n, sd = sqrt(1 / r[i]^2 - 1))), paste0("v", i, c("a", "b")))
	}))
}

with_text <- function(text, rows) {
	x <- sample(c("up", "down", "flat"), n, TRUE)
	x[sample(n, rows)] <- text
	x
}

with_date <- function(d) cbind(data.frame(when = as.Date("2020-01-01") + seq_len(n)), d)

## By rule: data in which it finds 8 columns (or pairs, or groups), how bad a finding is by its evidence, and what tells the
## columns it found in its section's table
cases <- list(
	text_number = list(
		data = function() eight(function(i) replace(as.character(sample(50, n, TRUE)), seq_len(16 - 2 * i), "x")),
		worse = function(e) e$share, listed = function(t) t$text_number
	),
	text_date = list(
		data = function() eight(function(i) replace(format(as.Date("2020-01-01") + sample(50, n, TRUE)), seq_len(16 - 2 * i), "x")),
		worse = function(e) e$share, listed = function(t) t$text_date
	),
	missing_heavy = list(
		data = function() eight(function(i) replace(stats::rnorm(n), sample(n, 80 + 10 * i), NA)),
		worse = function(e) e$pct_missing, listed = function(t) t$pct_missing >= 0.2
	),
	missing_together = list(
		## All with a Jaccard index of 1
		data = function() do.call(cbind, lapply(1:8, function(i) {
			gone <- sample(n, 20 + 10 * i)
			stats::setNames(data.frame(replace(stats::rnorm(n), gone, NA), replace(stats::rnorm(n), gone, NA)), paste0("v", i, c("a", "b")))
		})),
		worst = lapply(8:4, function(i) paste0("v", i, c("a", "b"))), listed = function(t) nzchar(t$missing_with)
	),
	coded_missing = list(
		data = function() eight(function(i) replace(sample(20:60, n, TRUE), seq_len(20 + 10 * i), -999)),
		worse = function(e) e$share, listed = function(t) t$n_coded > 0
	),
	text_encoding = list(
		data = function() eight(function(i) with_text("caf\xe9", 5 * i)),
		worse = function(e) e$share, listed = function(t) t$n_invalid_text > 0
	),
	text_missing = list(
		data = function() eight(function(i) with_text("unknown", 20 + 10 * i)),
		worse = function(e) e$share, listed = function(t) t$n_missing_text > 0
	),
	skewed = list(
		data = function() eight(function(i) stats::rexp(n)^(1 + i / 2)),
		worse = function(e) abs(e$skewness), listed = function(t) abs(t$skewness) >= 1
	),
	heavy_tails = list(
		data = function() eight(function(i) replace(stats::rnorm(n), 1:4, c(-1, 1, -1, 1) * (7 + i))),
		worse = function(e) e$kurtosis, listed = function(t) t$kurtosis >= 7
	),
	outliers = list(
		data = function() eight(function(i) replace(stats::rnorm(n), seq_len(4 + 2 * i), 50)),
		worse = function(e) e$pct_outlier, listed = function(t) t$pct_outlier >= 0.01
	),
	many_zeros = list(
		data = function() eight(function(i) replace(stats::rnorm(n), seq_len(200 + 10 * i), 0)),
		worse = function(e) e$pct_zero, listed = function(t) t$pct_zero >= 0.5
	),
	lone_values = list(
		data = function() eight(function(i) c(stats::runif(1199), 5 + 10 * i)),
		worse = function(e) e$gap_to_range, listed = function(t) t$n_lone > 0
	),
	infinite_values = list(
		data = function() eight(function(i) replace(stats::rnorm(n), seq_len(i), Inf)),
		worse = function(e) e$infinite, listed = function(t) t$n_infinite > 0
	),
	date_gaps = list(
		data = function() eight(function(i) as.Date("2020-01-01") + c(1:200, 200 + 10 * i + 1:200)),
		worse = function(e) e$longest_gap_days, listed = function(t) t$n_gaps > 0
	),
	dominant_level = list(
		data = function() eight(function(i) replace(rep("a", n), sample(n, 40 - 4 * i), "b")),
		worse = function(e) e$top_share, listed = function(t) t$top_share >= 0.9
	),
	high_cardinality = list(
		data = function() cbind(eight(function(i) paste0("l", sample(rep_len(seq_len(60 + 10 * i), n)))), id = paste0("id", 1:n)),
		worse = function(e) e$levels, listed = function(t) t$high_cardinality & !t$id_like
	),
	rare_levels = list(
		data = function() eight(function(i) c(paste0("r", seq_len(20 + 3 * i)), rep_len(c("a", "b"), n - 20 - 3 * i))),
		worse = function(e) e$rare_share, listed = function(t) !t$id_like & (t$rare_share >= 0.05 | t$n_rare >= 10)
	),
	spelling_variants = list(
		data = function() eight(function(i) c(rep(c("a", "A"), 10 * i), rep("c", n - 20 * i))),
		worse = function(e) e$rows, listed = function(t) t$variant_groups > 0
	),
	strong_correlation = list(
		data = function() pairs_of(0.78 + 0.02 * 1:8),
		worse = function(e) abs(e$r), listed = function(t) abs(t$r) >= 0.7 & abs(t$r) < 0.98
	),
	near_duplicate = list(
		data = function() pairs_of(0.985 + 0.0015 * 1:8),
		worse = function(e) abs(e$r), listed = function(t) abs(t$r) >= 0.98
	),
	response_level_shift = list(
		data = function() with_date(eight(function(i) (4 + i) * (seq_len(n) > n / 2) + stats::rnorm(n))),
		args = list(response = "when", goal = "explore"), finding = "level_shift",
		worse = function(e) abs(e$jump_sd), listed = function(t) !is.na(t$jump_sd)
	),
	response_time_trend = list(
		data = function() with_date(eight(function(i) (seq_len(n) / 400) * (1 + i / 2) + stats::rnorm(n))),
		args = list(response = "when", goal = "explore"),
		worse = function(e) abs(e$rho), listed = function(t) abs(t$trend_rho) >= 0.3 & t$trend_p_adjusted <= 0.05 & is.na(t$jump_sd)
	),
	leakage = list(
		data = function() {
			y <- stats::rnorm(n)
			cbind(y = y, eight(function(i) y + stats::rnorm(n, sd = 0.45 - 0.05 * i)))
		},
		args = list(response = "y"), worse = function(e) e$value, listed = function(t) t$leakage
	),
	missing_by_target = list(
		## A text of many levels, a date and a column of one value are not compared with the response themselves
		data = function() {
			y <- stats::rnorm(n)
			d <- eight(function(i) replace(stats::rnorm(n), rank(-y + stats::rnorm(n, sd = 8 / i), ties.method = "first") <= 80, NA))
			gone <- is.na(d$v8)
			d$v2 <- replace(paste0("l", seq_len(n) %% 90), is.na(d$v2), NA)
			d$v3 <- replace(as.Date("2020-01-01") + seq_len(n), is.na(d$v3), NA)
			d$v4 <- ifelse(is.na(d$v4), NA, "yes")
			cbind(y = y, d)
		},
		args = list(response = "y"), worse = function(e) e$difference,
		listed = function(t) t$missing_difference >= 0.2 & t$missing_p_adjusted <= 0.05
	),
	correlated_groups = list(
		data = function() do.call(cbind, lapply(1:8, function(i) {
			f <- stats::rnorm(n)
			stats::setNames(as.data.frame(replicate(2 + i, f + stats::rnorm(n, sd = 0.3))), paste0("v", i, letters[seq_len(2 + i)]))
		})),
		args = list(goal = "cluster"), worse = function(e) e$columns, listed = function(t) !is.na(t$correlated_group)
	)
)

## The same under the other goals
cases$response_missing <- utils::modifyList(cases$missing_by_target, list(args = list(goal = "explore")))

test_that("every rule that can sum up findings has a case here", {
	summed <- names(Filter(function(rule) !is.na(rule$summary), .agent_rules))
	## None of these is worse than another, so they come in the order of the columns; the last gives at most 5
	expect_setequal(setdiff(summed, names(cases)), c("id_like", "date_range", "time_column", "response_strongest"))
	expect_lte(.agent_thresholds$response_top, .agent_thresholds$per_rule)
})

for (id in names(cases)) {
	case <- cases[[id]]
	set.seed(1)
	d <- case$data()
	report <- function(per_rule = 5L) {
		local_mocked_bindings(.agent_thresholds = utils::modifyList(.agent_thresholds, list(per_rule = per_rule)))
		r <- do.call(agent_report, c(list(d, data_expr = "d", max_findings = 500L), case$args))
		found <- r$findings$rule == (if (is.null(case$finding)) id else case$finding)
		list(f = r$findings[found], sections = r$sections)
	}

	test_that(paste("the findings named are the worst:", id), {
		## All the findings, to rank them by their evidence
		all <- report(100L)$f
		expect_identical(nrow(all), 8L)
		worst <- case$worst
		if (is.null(worst)) {
			by <- vapply(all$evidence, case$worse, 0)
			expect_false(anyDuplicated(by) > 0L)
			worst <- all$columns[order(-by)][1:5]
		}
		## In the order of the columns the first would be named, not the worst
		expect_false(identical(worst, all$columns[order(match(vapply(all$columns, `[`, "", 1L), names(d)))][1:5]))
		f <- report()$f
		expect_identical(nrow(f), 6L)
		expect_match(f$statement[6], "^[0-9]+ more ")
		expect_identical(f$columns[1:5], worst)
	})

	test_that(paste("the table that the summary points to has the others:", id), {
		all <- report(100L)$f
		r <- report()
		t <- r$sections[[.agent_rules[[id]]$section]]
		t <- t[case$listed(t) %in% TRUE, , drop = FALSE]
		if (isTRUE(.agent_rules[[id]]$pairs)) {
			key <- function(columns) vapply(columns, paste, "", collapse = " ")
			expect_setequal(paste(t$feature_1, t$feature_2), key(all$columns))
		} else {
			expect_setequal(t$feature, setdiff(unlist(all$columns), case$args$response))
		}
		expect_match(r$f$statement[6], paste0("agent_section\\(d, \"", .agent_rules[[id]]$section, "\""))
	})
}

test_that("pairs of correlated columns are all counted, though only the strongest become findings", {
	set.seed(1)
	f <- stats::rnorm(200)
	d <- data.frame(y = f + stats::rnorm(200), as.data.frame(lapply(stats::setNames(nm = paste0("x", 1:12)), function(i) f + stats::rnorm(200, sd = 0.3))))
	r <- agent_report(d, response = "y", data_expr = "d", max_findings = 500L)
	pairs <- r$findings[r$findings$rule == "strong_correlation"]
	expect_match(pairs$statement[6], paste0("^", 12 * 11 / 2 - 5, " more pairs: strongly correlated; "))
	expect_identical(pairs$evidence[[6]], list(pairs = 61L))
	expect_setequal(unlist(pairs$columns[1:6]), paste0("x", 1:12))
	r <- abs(stats::cor(d[-1]))
	strongest <- sort(r[upper.tri(r)], decreasing = TRUE)[1:5]
	expect_equal(vapply(pairs$evidence[1:5], function(e) e$r, 0), strongest)
	## The pairs with the response are left to the finding about it, and are not counted
	made <- .rule_strong_correlation(.agent_context(data.table::as.data.table(d), .col_meta(data.table::as.data.table(d)), "x1", "predict", TRUE, "d"))
	expect_identical(sum(vapply(made$columns, function(cols) "x1" %in% cols, TRUE)), 11L)
	expect_length(attr(made, "more"), 11 * 10 / 2 - 5)
})

test_that("the tables say nothing of what was not checked", {
	set.seed(1)
	d <- data.frame(when = as.Date("2020-01-01") + 1:60, x = 1:60 + stats::rnorm(60), g = rep(c("a", "caf\xe9"), 30), one = 1)
	t <- agent_section(d, "missing")
	expect_identical(t$n_invalid_text, c(NA, NA, 30L, NA))
	expect_false("invalid_name" %in% names(t))
	names(d)[3] <- "caf\xe9"
	expect_identical(agent_section(d, "missing")$invalid_name, c(FALSE, FALSE, TRUE, FALSE))
	names(d)[3] <- "g"
	trend <- c("trend_rho", "trend_p_adjusted")
	t <- agent_section(d, "response", response = "when", goal = "explore")
	expect_true(all(trend %in% names(t)))
	expect_equal(t$trend_rho[t$feature == "x"], stats::cor(d$x, 1:60, method = "spearman"))
	expect_true(all(is.na(t$trend_rho[t$feature != "x"])))
	expect_false(any(trend %in% names(agent_section(d, "response", response = "x", goal = "explore"))))
})
