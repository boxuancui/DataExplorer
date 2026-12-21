## Findings of one rule, from a report on `d`
rule_findings <- function(d, rule_id, ...) {
	f <- agent_report(d, max_findings = 100L, data_expr = "d", ...)$findings
	f[which(f$rule == rule_id)]
}

## Run every call of a report on `d` (written against the expression "d"), with no graphics file
expect_calls_run <- function(d) {
	r <- agent_report(d, max_findings = 100L, data_expr = "d")
	calls <- r$findings$call[!is.na(r$findings$call)]
	grDevices::pdf(NULL)
	on.exit(grDevices::dev.off())
	for (call in calls) expect_no_error(eval(parse(text = call), list(d = d)))
	invisible(calls)
}

test_that("shape always fires, with a call to plot_intro", {
	f <- rule_findings(airquality, "shape")
	expect_identical(nrow(f), 1L)
	expect_identical(f$section, "overview")
	expect_identical(f$score, 0.3)
	expect_identical(f$statement, "153 rows and 6 columns: 6 continuous, 0 discrete, 0 date, 0 all-missing.")
	expect_identical(f$call, "DataExplorer::plot_intro(d)")
	expect_identical(f$evidence[[1]]$rows, 153L)
	expect_identical(nrow(rule_findings(data.frame(), "shape")), 1L)
})

test_that("all_missing fires for columns without values, with a call to plot_missing", {
	d <- data.frame(a = c(NA, NA), b = 1:2, c = NA_character_)
	f <- rule_findings(d, "all_missing")
	expect_identical(f$section, "overview")
	expect_identical(f$score, 0.9)
	expect_identical(f$statement, "2 columns have no values: a, c.")
	expect_identical(f$columns[[1]], c("a", "c"))
	expect_identical(f$call, 'DataExplorer::plot_missing(as.data.frame(d)[c("a", "c")])')
	expect_calls_run(d)
	expect_identical(rule_findings(data.frame(a = c(NA, NA), b = 1:2), "all_missing")$statement, "1 columns have no values: a.")
	expect_identical(nrow(rule_findings(data.frame(a = c(NA, 1)), "all_missing")), 0L)
})

test_that("constant fires for columns with a single value", {
	d <- data.frame(a = rep(1, 4), b = 1:4, c = c("x", "x", NA, "x"))
	f <- rule_findings(d, "constant")
	expect_identical(f$section, "overview")
	expect_identical(f$score, 0.7)
	expect_identical(f$statement, "2 columns have a single value: a, c.")
	expect_true(is.na(f$call))
	expect_identical(nrow(rule_findings(data.frame(a = 1:2, b = c(NA, NA)), "constant")), 0L)
})

test_that("constant and all_missing name at most five columns in the statement", {
	d <- as.data.frame(stats::setNames(as.list(rep(1, 8)), paste0("k", 1:8)))
	f <- rule_findings(d, "constant")
	expect_identical(f$statement, "8 columns have a single value: k1, k2, k3, k4, k5 and 3 more.")
	expect_identical(f$columns[[1]], paste0("k", 1:8))
})

test_that("duplicate_rows fires when a row repeats another, scored by share", {
	d <- data.frame(a = c(1, 1, 2, 3), b = c("x", "x", "y", "z"))
	f <- rule_findings(d, "duplicate_rows")
	expect_identical(f$section, "overview")
	expect_identical(f$score, 0.9)
	expect_identical(f$statement, "1 rows (25%) duplicate another row.")
	expect_true(is.na(f$call))
	expect_identical(f$evidence[[1]], list(duplicate_rows = 1L, share = 0.25))
	d <- data.frame(a = c(1:99, 1))
	expect_equal(rule_findings(d, "duplicate_rows")$score, 0.4 + 0.5 * 0.01 / 0.05)
	expect_identical(nrow(rule_findings(data.frame(a = 1:4), "duplicate_rows")), 0L)
	expect_identical(nrow(rule_findings(iris[0, ], "duplicate_rows")), 0L)
})

test_that("text_number fires for text holding numbers", {
	f <- rule_findings(data.frame(n = c("1", "2", "3.5", NA)), "text_number")
	expect_identical(f$section, "structure")
	expect_identical(f$score, 0.6)
	expect_identical(f$statement, "n is text but 100% of its values are numbers.")
	expect_identical(f$columns[[1]], "n")
	expect_true(is.na(f$call))
	expect_identical(nrow(rule_findings(data.frame(n = c("a", "2")), "text_number")), 0L)
	expect_identical(nrow(rule_findings(data.frame(n = c(NA_character_, NA)), "text_number")), 0L)
	expect_identical(nrow(rule_findings(data.frame(n = factor(c("1", "2"))), "text_number")), 0L)
	## 19 of 20 values (95%) are numbers
	expect_identical(rule_findings(data.frame(n = c(as.character(1:19), "x")), "text_number")$statement, "n is text but 95% of its values are numbers.")
})

test_that("text_date fires for text holding dates", {
	f <- rule_findings(data.frame(d = c("2020-01-01", "2020-02-01", NA)), "text_date")
	expect_identical(f$section, "structure")
	expect_identical(f$score, 0.6)
	expect_identical(f$statement, "d is text but holds dates.")
	expect_true(is.na(f$call))
	expect_identical(nrow(rule_findings(data.frame(d = c("2020/01/01", "2020/02/01")), "text_date")), 1L)
	## A value that is not a date first does not hide the others
	expect_identical(nrow(rule_findings(data.frame(d = c("x", as.character(as.Date("2020-01-01") + 0:18))), "text_date")), 1L)
	expect_identical(nrow(rule_findings(data.frame(d = c("2020-01-01", "x")), "text_date")), 0L)
	expect_identical(nrow(rule_findings(data.frame(d = as.Date("2020-01-01") + 0:1), "text_date")), 0L)
})

test_that("id_like fires for discrete or integer columns unique per row", {
	d <- data.frame(id = 1:25, code = paste0("c", 1:25), x = seq(0.5, 12.5, 0.5))
	f <- rule_findings(d, "id_like")
	expect_identical(f$section, c("structure", "structure"))
	expect_identical(f$score, c(0.5, 0.5))
	expect_identical(f$statement, c("id is unique per row, likely an identifier.", "code is unique per row, likely an identifier."))
	expect_identical(nrow(rule_findings(d[1:19, ], "id_like")), 0L)
	expect_identical(nrow(rule_findings(data.frame(id = c(1:24, 1L)), "id_like")), 0L)
	expect_identical(nrow(rule_findings(data.frame(day = data.table::as.IDate("2020-01-01") + 0:24), "id_like")), 0L)
})

test_that("a rule matching more than five columns keeps its top five and sums up the rest", {
	d <- as.data.frame(stats::setNames(lapply(1:8, function(i) as.character(1:4 + i)), paste0("t", 1:8)))
	f <- rule_findings(d, "text_number")
	expect_identical(nrow(f), 6L)
	expect_identical(unlist(f$columns[1:5]), paste0("t", 1:5))
	expect_identical(f$columns[[6]], paste0("t", 6:8))
	expect_identical(f$score[6], 0.6)
	expect_identical(f$statement[6], '3 more columns: text holding numbers; agent_section(report, "structure") lists them.')
	s <- agent_section(agent_report(d), "structure")
	expect_identical(s$name[s$text_number], paste0("t", 1:8))
})

test_that("every call parses and runs", {
	expect_calls_run(airquality)
	expect_calls_run(data.frame(a = c(NA, NA), `b c` = 1:2, check.names = FALSE))
	expect_calls_run(data.frame(id = 1:25, n = as.character(1:25), d = "2020-01-01", k = 1, e = NA))
	expect_calls_run(data.table::data.table(a = c(NA, NA), b = 1:2))
	expect_calls_run(matrix(c(NA, NA, 1, 2), 2))
	## A vector's column is named otherwise by as.data.frame: the call draws the whole vector
	expect_identical(expect_calls_run(c(NA, NA)), c("DataExplorer::plot_missing(d)", "DataExplorer::plot_intro(d)"))
	expect_calls_run(table(c(NA, NA), useNA = "always"))
})

test_that("calls parse and run for a data symbol that is not syntactic", {
	`my data` <- data.frame(a = c(NA, NA), b = 1:2)
	r <- agent_report(`my data`)
	expect_identical(r$header$data_expr, "`my data`")
	calls <- r$findings$call[!is.na(r$findings$call)]
	expect_length(calls, 2L)
	grDevices::pdf(NULL)
	on.exit(grDevices::dev.off())
	for (call in calls) expect_no_error(eval(parse(text = call)))
})

test_that("findings carry the documented columns and are sorted by score, section and column", {
	r <- agent_report(data.frame(id = 1:25, n = as.character(1:25), d = "2020-01-01", k = 1, e = NA))
	expect_identical(names(r$findings), c("id", "section", "rule", "score", "statement", "evidence", "columns", "call"))
	expect_identical(r$findings$rule, c("all_missing", "constant", "text_number", "text_date", "id_like", "id_like", "shape"))
	expect_identical(r$findings$columns[[5]], "id")
	expect_identical(r$findings$columns[[6]], "n")
})

test_that("every rule in the registry names a function that resolves", {
	ns <- asNamespace("DataExplorer")
	for (rule in .agent_rules) {
		expect_true(is.character(rule$fun) && length(rule$fun) == 1L, info = rule$id)
		expect_true(is.function(get0(rule$fun, envir = ns, mode = "function")), info = rule$id)
		expect_true(rule$section %in% .agent_sections, info = rule$id)
	}
	ids <- vapply(.agent_rules, function(rule) rule$id, "")
	expect_false(anyDuplicated(ids) > 0L)
})

test_that(".finding checks its arguments", {
	f <- .finding("overview", "x", 0.5, "A statement.", list(n = 1L), "a")
	expect_identical(nrow(f), 1L)
	expect_identical(f$evidence[[1]], list(n = 1L))
	expect_error(.finding("nope", "x", 0.5, "s"), "section")
	expect_error(.finding("overview", "x", 1.5, "s"), "score")
	expect_error(.finding("overview", "x", 0.5, "s", list(1)), "evidence")
})

test_that(".finding_call writes one line of R with deparsed arguments", {
	ctx <- list(data_expr = "x")
	expect_identical(.finding_call("plot_intro", ctx), "DataExplorer::plot_intro(x)")
	expect_identical(
		.finding_call("plot_bar", ctx, "a", list(maxcat = 10L, by = "g")),
		'DataExplorer::plot_bar(as.data.frame(x)["a"], maxcat = 10L, by = "g")'
	)
	expect_identical(.finding_call("plot_missing", ctx, c("a", "b c")), 'DataExplorer::plot_missing(as.data.frame(x)[c("a", "b c")])')
})

test_that("the evidence and thresholds are formatted for the text", {
	expect_identical(.format_evidence(list(n = 12345678L, share = 1 / 3, s = "a", v = c(1.23456, 2))), "n=12345678; share=0.333; s=a; v=1.23, 2")
	expect_identical(.pct(1 / 3), "33.3%")
	expect_true(all(c("per_rule", "duplicate_share", "text_share", "id_min_rows") %in% names(.agent_thresholds)))
	expect_true(all(vapply(.agent_rules, function(r) r$section %in% .agent_sections, TRUE)))
	expect_identical(.goal_weight("predict", "overview"), 1)
})
