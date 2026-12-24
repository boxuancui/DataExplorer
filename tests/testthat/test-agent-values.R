## Bad values that look like good ones (#297): coded_missing, text_missing, spelling_variants and infinite_values

## Findings of one rule, from a report on `d`
value_findings <- function(d, rule_id, ...) {
	f <- agent_report(d, max_findings = 100L, data_expr = "d", ...)$findings
	f[which(f$rule == rule_id)]
}

## Columns of `d` that `rule_id` reports
flagged <- function(d, rule_id) as.character(unlist(value_findings(d, rule_id)$columns))

## Coded missing values

test_that("coded_missing fires for a repeated code far from the other values", {
	set.seed(1)
	d <- data.frame(age = c(rep(-999, 4), sample(18:90, 96, TRUE)), n = rnorm(100))
	f <- value_findings(d, "coded_missing")
	expect_identical(f$columns, list("age"))
	expect_identical(f$section, "missing")
	expect_equal(f$score, 0.5 + 0.25 * 0.04 / 0.05)
	expect_identical(f$statement, paste0(
		"age has 4 rows (4%) equal to -999, far from its other values: likely a code for missing, so check and set it to NA ",
		"before using the column."
	))
	expect_identical(f$evidence[[1L]][c("rows", "share", "code")], list(rows = 4L, share = 0.04, code = -999L))
	expect_identical(f$evidence[[1L]][c("other_min", "other_max")], list(other_min = as.integer(min(d$age[5:100])), other_max = as.integer(max(d$age[5:100]))))
	expect_identical(f$call, 'DataExplorer::plot_histogram(as.data.frame(d)["age"])')
	expect_calls_run(d)
})

test_that("coded_missing knows every code, at its own end of the column", {
	for (code in c(-9, -99, -999, -9999, -99999, 99, 999, 9999, 99999)) {
		d <- data.frame(x = c(rep(c(1, 2, 3), 20), rep(code, 3)))
		expect_identical(value_findings(d, "coded_missing")$evidence[[1L]]$code, as.integer(code), info = code)
		## An integer column too
		expect_identical(flagged(data.frame(x = as.integer(d$x)), "coded_missing"), "x", info = code)
	}
	for (other in c(-98, -8, 98, 500, 1000, 77)) {
		expect_identical(flagged(data.frame(x = c(rep(c(1, 2, 3), 20), rep(other, 3))), "coded_missing"), character(), info = other)
	}
})

test_that("coded_missing needs 3 rows, an end of the column and a gap wider than the range or 3 IQR", {
	x <- rep(20:40, 3)
	expect_identical(flagged(data.frame(x = c(x, rep(999, 2))), "coded_missing"), character())
	expect_identical(flagged(data.frame(x = c(x, rep(999, 3))), "coded_missing"), "x")
	expect_identical(flagged(data.frame(x = c(x, rep(999, 3), 1500)), "coded_missing"), character())
	## 99 is as far from 60 as the range of 21 to 60 (39): not further
	expect_identical(flagged(data.frame(x = c(rep(60, 30), 21, rep(99, 3))), "coded_missing"), character())
	expect_identical(flagged(data.frame(x = c(rep(60, 30), 22, rep(99, 3))), "coded_missing"), "x")
	## 3 IQR is larger than the range when most values are at the ends: 50 and 68 (IQR 18), 99 is 31 away
	expect_identical(flagged(data.frame(x = c(rep(c(50, 68), each = 30), rep(99, 3))), "coded_missing"), character())
	expect_identical(flagged(data.frame(x = c(rep(50, 57), rep(68, 3), rep(99, 3))), "coded_missing"), "x")
	## A negative code above the other values
	expect_identical(flagged(data.frame(x = c(rep(-1020:-1000, 3), rep(-9, 3))), "coded_missing"), "x")
})

test_that("coded_missing takes -1 and 9 only beside values they do not continue", {
	expect_identical(flagged(data.frame(sex = c(rep(1:2, 20), rep(9, 3))), "coded_missing"), "sex")
	expect_identical(flagged(data.frame(x = c(rep(5, 20), rep(-1, 3))), "coded_missing"), "x")
	## A scale that goes on to the value
	expect_identical(flagged(data.frame(x = c(rep(8, 20), rep(9, 3))), "coded_missing"), character())
	expect_identical(flagged(data.frame(x = c(rep(0, 20), rep(-1, 3))), "coded_missing"), character())
	expect_identical(flagged(data.frame(x = rep(-1:3, 9)), "coded_missing"), character())
	## Other values below 0
	expect_identical(flagged(data.frame(x = c(rep(-0.1, 20), rep(-1, 3))), "coded_missing"), character())
})

test_that("a negative code needs no gap when it is the column's only negative value", {
	set.seed(1)
	add <- function(x, code) c(rep(code, 3), x)
	income <- round(rlnorm(300, 10.8, 0.5))
	d <- data.frame(income = add(income, -999))
	expect_identical(value_findings(d, "coded_missing")$statement, paste0(
		"income has 3 rows (0.99%) equal to -999, the column's only negative value: likely a code for missing, so check and ",
		"set it to NA before using the column."
	))
	expect_identical(value_findings(d, "coded_missing", values = FALSE)$statement, paste0(
		"income has 3 rows (0.99%) equal to one value, the column's only negative value: likely a code for missing, so check and ",
		"set it to NA before using the column."
	))
	age <- sample(18:90, 300, TRUE)
	for (code in c(-9, -99, -999, -9999, -99999)) {
		expect_identical(flagged(data.frame(x = add(income, code)), "coded_missing"), "x", info = code)
		expect_identical(flagged(data.frame(x = add(age, code)), "coded_missing"), "x", info = code)
	}
	## Far away, the distance is the reason
	expect_match(value_findings(data.frame(x = add(age, -999)), "coded_missing")$statement, "far from its other values", fixed = TRUE)
	## Beside other negative values the gap counts, infinite ones included
	temperature <- round(rnorm(300, 0, 25))
	expect_identical(flagged(data.frame(x = add(temperature, -99)), "coded_missing"), character())
	expect_identical(flagged(data.frame(x = add(temperature, -9999)), "coded_missing"), "x")
	expect_identical(flagged(data.frame(x = add(c(income, -5), -999)), "coded_missing"), character())
	expect_identical(flagged(data.frame(x = add(c(income, -Inf), -999)), "coded_missing"), character())
	## -1 and the positive codes always need it, and 3 rows are needed too
	expect_identical(flagged(data.frame(x = add(sample(1:871, 300, TRUE), -1)), "coded_missing"), character())
	expect_identical(flagged(data.frame(x = add(sample(300:850, 300, TRUE), 999)), "coded_missing"), character())
	expect_identical(flagged(data.frame(x = c(-999, -999, income)), "coded_missing"), character())
})

test_that("several codes in a column are one finding that names each", {
	set.seed(1)
	add <- function(x, code, n = 3L) c(rep(code, n), x)
	income <- round(rlnorm(300, 10.8, 0.5))
	age <- sample(18:90, 300, TRUE)
	statement <- function(x, ...) value_findings(data.frame(x = x), "coded_missing", ...)$statement
	na <- ": likely codes for missing, so check and set them to NA before using the column."
	## Neither code hides the other
	expect_identical(statement(add(add(income, -9), -999, 5L)), paste0(
		"x has 8 rows (2.6%) equal to -999 (5 rows) or -9 (3 rows), the column's only negative values", na
	))
	expect_identical(statement(add(add(age, -9), -99)), paste0(
		"x has 6 rows (1.96%) equal to -99 (3 rows) or -9 (3 rows), the column's only negative values", na
	))
	## Both far from the rest, beside negative values too
	temperature <- round(rnorm(300, 0, 25))
	expect_identical(statement(add(add(temperature, -999), -9999, 4L)), paste0(
		"x has 7 rows (2.28%) equal to -9999 (4 rows) or -999 (3 rows), far from its other values", na
	))
	expect_identical(flagged(data.frame(x = add(add(temperature, -99), -9)), "coded_missing"), character())
	## At both ends, each with its reason
	expect_identical(statement(add(add(age, -9), 999, 4L)), paste0(
		"x has 7 rows (2.28%) equal to 999 (4 rows), far from its other values, or -9 (3 rows), the column's only negative value", na
	))
	expect_identical(statement(add(add(rep(1:5, 60), -99), 999)), paste0(
		"x has 6 rows (1.96%) equal to -99 (3 rows) or 999 (3 rows), far from its other values", na
	))
	expect_identical(statement(c(rep(5, 20), rep(-1, 3), rep(999, 3))), paste0(
		"x has 6 rows (23.1%) equal to -1 (3 rows) or 999 (3 rows), far from its other values", na
	))
	## Only -999 is far from ages, and one reason holds for both
	expect_identical(statement(add(add(age, -9), -999)), paste0(
		"x has 6 rows (1.96%) equal to -999 (3 rows) or -9 (3 rows), the column's only negative values", na
	))
	## More than three are named without their counts
	expect_identical(statement(add(add(add(add(income, -9), -99), -999), -9999)), paste0(
		"x has 12 rows (3.85%) equal to -9999, -999, -99 or -9, the column's only negative values", na
	))
	## A code in under 3 rows is not reported, and does not hide the other
	one <- ": likely a code for missing, so check and set it to NA before using the column"
	expect_identical(statement(add(add(income, -9, 2L), -999)), paste0(
		"x has 3 rows (0.984%) equal to -999, the column's only negative value in 3 or more rows", one, "; -9 (2 rows) may be one too."
	))
	expect_identical(statement(add(add(income, -9), -999, 2L)), paste0(
		"x has 3 rows (0.984%) equal to -9, the column's only negative value in 3 or more rows", one, "; -999 (2 rows) may be one too."
	))
	expect_identical(statement(add(add(add(income, -9), -99), -999, 1L)), paste0(
		"x has 6 rows (1.95%) equal to -99 (3 rows) or -9 (3 rows), the column's only negative values in 3 or more rows", sub(".", "", na, fixed = TRUE), "; -999 (1 row) may be one too."
	))
	expect_identical(flagged(data.frame(x = add(add(income, -Inf), c(-999, -9), 6L)), "coded_missing"), character())
	expect_identical(flagged(data.frame(x = rep(c(-9, -99), 5)), "coded_missing"), character())
})

test_that("several positive codes are all found, and none is shown as an ordinary value", {
	set.seed(1)
	age <- sample(18:60, 300, TRUE)
	codes <- function(...) {
		f <- value_findings(data.frame(x = c(...)), "coded_missing")
		if (nrow(f)) f$evidence[[1L]][c("code", "code_rows", "other_min", "other_max")]
	}
	expect_identical(codes(age, rep(999, 30), rep(9999, 3)), list(code = c(999L, 9999L), code_rows = c(30L, 3L), other_min = 18L, other_max = 60L))
	expect_identical(codes(age, rep(9999, 30), rep(99999, 3))$code, c(9999L, 99999L))
	expect_identical(codes(rep(1:5, 50), rep(99, 6), rep(999, 4)), list(code = c(99L, 999L), code_rows = c(6L, 4L), other_min = 1L, other_max = 5L))
	expect_identical(codes(rep(1:2, 50), rep(9, 6), rep(99, 4)), list(code = c(9L, 99L), code_rows = c(6L, 4L), other_min = 1L, other_max = 2L))
	expect_identical(codes(rep(1:5, 50), rep(99, 3), rep(999, 4), rep(9999, 5))$code, c(9999L, 999L, 99L))
	## A code in most of the rows does not make the next one a price
	expect_identical(codes(rep(1:5, 10), rep(99, 80), rep(999, 4))$code, c(99L, 999L))
	expect_identical(flagged(data.frame(x = rep(c(9, 99, 999), c(20, 10, 5))), "coded_missing"), character())
	expect_identical(flagged(data.frame(x = rep(c(9, 10, 15, 20, 99), c(55, 15, 10, 10, 10))), "coded_missing"), character())
	expect_identical(flagged(data.frame(x = rep(c(99, 100, 150, 200, 999), c(55, 15, 10, 10, 10))), "coded_missing"), character())
	## At both ends
	expect_identical(codes(rep(1:5, 50), rep(99, 6), rep(999, 4), rep(-99, 5))$code, c(99L, -99L, 999L))
})

test_that("a code in under 3 rows is named as one that may be a code too, and hides nothing", {
	set.seed(1)
	finding <- function(x, ...) value_findings(data.frame(x = x), "coded_missing", ...)
	f <- finding(c(rep(1:5, 50), rep(99, 6), 999, 999))
	expect_identical(f$statement, paste0(
		"x has 6 rows (2.33%) equal to 99, far from its other values: likely a code for missing, so check and set it to NA ",
		"before using the column; 999 (2 rows) may be one too."
	))
	expect_identical(f$evidence[[1L]], list(rows = 6L, share = 6 / 258, code = 99L, rare_code = 999L, rare_code_rows = 2L, other_min = 1L, other_max = 5L))
	age <- c(18:90, 18:90)
	f <- finding(c(age, rep(-999, 5), -9, -9))
	expect_match(f$statement, "-999, far from its other values: .*; -9 \\(2 rows\\) may be one too\\.$")
	expect_identical(f$evidence[[1L]]$other_min, 18L)
	f <- finding(c(age, rep(-999, 5), -9, -9), values = FALSE)
	expect_match(f$statement, "far from its other values: .*; another value \\(2 rows\\) may be one too\\.$")
	expect_identical(f$evidence[[1L]], list(rows = 5L, share = 5 / 153, rare_code_rows = 2L))
	f <- finding(c(age, rep(-999, 5), -9, -9, -99))
	expect_match(f$statement, "; -9 \\(2 rows\\) and -99 \\(1 row\\) may be too\\.$")
	f <- finding(c(age, rep(-999, 5), -9, -9, -99), values = FALSE)
	expect_match(f$statement, "; 2 other values \\(3 rows\\) may be too\\.$")
	## A rare positive code says nothing about the negative values
	f <- finding(c(age, rep(-9, 3), 999))
	expect_match(f$statement, "-9, the column's only negative value: .*; 999 \\(1 row\\) may be one too\\.$")
	## Among ordinary negative values -9 is one of them
	f <- finding(c(-8:30, -8:30, -9, -9, rep(9999, 3)))
	expect_null(f$evidence[[1L]]$rare_code)
	expect_identical(f$evidence[[1L]]$other_min, -9L)
	## Rare codes alone are no finding
	expect_identical(nrow(finding(c(age, -999, -9, 999))), 0L)
})

test_that("a positive code is not the next step, nor close to the one other value", {
	with <- function(other, code) length(flagged(data.frame(x = rep(c(other, code), 20)), "coded_missing"))
	for (p in list(c(98, 99), c(998, 999), c(95, 99), c(90, 99), c(900, 999), c(50, 99), c(5, 9), c(-998, -999), c(-990, -999))) {
		expect_identical(with(p[1L], p[2L]), 0L, info = toString(p))
	}
	for (p in list(c(1, 99), c(0, 999), c(0, 99), c(1, 9), c(37, 99), c(5, -1), c(1, -9), c(2, 9999))) {
		expect_identical(with(p[1L], p[2L]), 1L, info = toString(p))
	}
})

test_that("price tiers and values close to a code are left alone, and real codes are all still named", {
	codes <- function(x) value_findings(data.frame(x = x), "coded_missing")$evidence[1L][[1L]]$code
	tiers <- function(values, rows) expect_null(codes(rep(values, rows)), info = toString(values))
	## Two or more positive codes above one value
	for (values in list(c(0, 9, 99), c(0, 99, 999), c(10, 99, 999))) {
		tiers(values, c(10, 40, 10))
		tiers(values, c(60, 20, 10))
	}
	## Less than a quarter of the code's size away, though most rows are one value and the IQR is 0
	tiers(c(95, 96, 99), c(80, 10, 10))
	tiers(c(97, 97.5, 99), c(80, 10, 10))
	tiers(c(996, 997, 999), c(80, 10, 10))
	tiers(c(74, 74.5, 99), c(80, 10, 10))
	expect_identical(codes(rep(c(74, 74.25, 99), c(80, 10, 10))), 99L)
	expect_null(codes(rep(c(-74, -74.5, -99), c(80, 10, 10))))

	set.seed(1)
	age <- sample(18:60, 300, TRUE)
	expect_identical(codes(c(rep(1:5, 50), rep(99, 6), rep(999, 4))), c(99L, 999L))
	expect_identical(codes(c(rep(1:2, 50), rep(9, 6), rep(99, 4))), c(9L, 99L))
	expect_identical(codes(c(sample(300:500, 300, TRUE), rep(999, 3))), 999L)
	expect_identical(codes(c(age, rep(999, 30), rep(9999, 3))), c(999L, 9999L))
	expect_identical(codes(c(age, rep(-99, 3), rep(999, 3))), c(-99L, 999L))
	expect_identical(codes(c(round(rlnorm(300, 10.8, 0.5)), rep(-99:-97, 3))), -99:-97)
	expect_identical(codes(c(round(rnorm(300, 20, 3)), rep(-99, 3))), -99L)
	expect_identical(codes(c(round(rnorm(300, 10, 8)), rep(-999, 3))), -999L)
	expect_identical(codes(c(sample(990:1030, 300, TRUE), rep(9999, 3))), 9999L)
})

test_that("whole numbers that run on from a negative code are codes too", {
	set.seed(1)
	add <- function(x, codes, n = 3L) c(rep(codes, n), x)
	age <- sample(18:90, 300, TRUE)
	income <- round(rlnorm(300, 10.8, 0.5))
	statement <- function(x) value_findings(data.frame(x = x), "coded_missing")$statement
	codes <- function(x) value_findings(data.frame(x = x), "coded_missing")$evidence[[1L]]$code
	expect_identical(statement(add(income, c(-99, -98, -97))), paste0(
		"x has 9 rows (2.91%) equal to -99 (3 rows), -98 (3 rows) or -97 (3 rows), the column's only negative values: ",
		"likely codes for missing, so check and set them to NA before using the column."
	))
	expect_identical(codes(add(age, c(-99, -98))), c(-99L, -98L))
	expect_identical(codes(add(rep(1:5, 60), c(-8, -9))), c(-9L, -8L))
	expect_identical(codes(add(age, c(-9, -8, -99, -98))), c(-99L, -98L, -9L, -8L))
	expect_identical(codes(add(add(age, c(-9, -8)), 999)), c(-9L, -8L, 999L))
	quiet <- function(x) expect_identical(flagged(data.frame(x = x), "coded_missing"), character())
	## At most 3 in a row, each in 3 rows, down to a listed code, whole, and no other negative value
	quiet(add(age, c(-99, -98, -97, -96)))
	quiet(c(add(age, -99), -98, -98))
	quiet(c(add(age, -98), -99, -99))
	quiet(add(age, c(-98, -97)))
	quiet(add(age, c(-9, -8.5)))
	quiet(c(add(age, c(-99, -98)), -5))
	quiet(c(add(age, c(-99, -98)), -Inf))
	## Real scales
	for (x in list(-10:0, -9:9, -5:5, -9:0, -10:10)) quiet(rep(x, 20))
})

test_that("the ends of the other values are printed in full", {
	ends <- function(...) {
		r <- format(agent_report(data.frame(x = c(rep(-99999, 3), ...))))
		sub(".*(other_min=.*)", "\\1", grep("code=-99999", r, value = TRUE, fixed = TRUE))
	}
	expect_identical(ends(1:9999), "other_min=1; other_max=9999")
	expect_identical(ends(0.123456, 1:20, 1234.56), "other_min=0.123456; other_max=1234.56")
	expect_identical(ends(1:20, 12345678901), "other_min=1; other_max=12345678901")
	## Without hundreds of zeros
	expect_identical(ends(1e-290, 1:20), "other_min=1e-290; other_max=20")
	expect_no_warning(huge <- ends(0.0001, 1e100))
	expect_identical(huge, "other_min=0.0001; other_max=1e+100")
})

test_that("several codes: evidence and numbers hold each code and its rows, and values = FALSE none of the codes", {
	d <- data.frame(x = c(rep(-999, 5), rep(-9, 3), rep(1000:1099, 2)), y = rep(1:104, 2), z = c(rep(999, 3), rep(1:5, 41)))
	r <- agent_report(d, max_findings = 100L, data_expr = "d")
	f <- r$findings[r$findings$rule == "coded_missing"]
	expect_identical(f$evidence[[1L]], list(rows = 8L, share = 8 / 208, code = c(-999L, -9L), code_rows = c(5L, 3L), other_min = 1000L, other_max = 1099L))
	expect_identical(names(f$evidence[[2L]]), c("rows", "share", "code", "other_min", "other_max"))
	m <- agent_section(r, "missing")
	expect_identical(m$n_coded, c(8L, 0L, 3L))
	expect_identical(m$code, c("-999, -9", NA, "999"))
	expect_identical(m$code_rows, c("5, 3", NA, "3"))
	## Evidence is rounded to 3 digits, codes are not
	printed <- format(agent_report(data.frame(x = c(rep(c(-9999, -99999), 3), 1:100))))
	expect_true(any(grepl("code=-99999, -9999; code_rows=3, 3", printed, fixed = TRUE)))
	r <- agent_report(d, max_findings = 100L, data_expr = "d", values = FALSE)
	f <- r$findings[r$findings$rule == "coded_missing"]
	expect_identical(f$statement[1L], paste0(
		"x has 8 rows (3.85%) equal to one of 2 values, far from its other values: likely codes for missing, so check and set them ",
		"to NA before using the column."
	))
	expect_identical(f$evidence[[1L]], list(rows = 8L, share = 8 / 208, code_rows = c(5L, 3L)))
	m <- agent_section(r, "missing")
	expect_false("code" %in% names(m))
	expect_identical(m$code_rows, c("5, 3", NA, "3"))
	expect_false(any(grepl("-9|999", c(format(r), utils::capture.output(print(m))))))
	## With codes at both ends, the reasons are not told apart
	d <- data.frame(x = c(rep(-9, 3), rep(999, 3), 18:90))
	expect_match(value_findings(d, "coded_missing", values = FALSE)$statement,
	             "equal to one of 2 values, far from its other values or its only negative value: likely codes", fixed = TRUE)
	expect_calls_run(d)
})

test_that("prices ending in 9 and labels of -1 and 1 hold no codes", {
	for (p in list(c(9, 19, 49, 99), c(9, 29, 99), c(99, 299, 999), c(49, 99), c(499, 999, 1499, 1999, 2999, 4999, 9999))) {
		x <- rep(p, times = rev(seq_along(p)) * 5L)
		expect_identical(flagged(data.frame(x = x), "coded_missing"), character(), info = toString(p))
	}
	## Half of the other values, counted in rows
	expect_identical(flagged(data.frame(x = c(rep(19, 10), rep(20, 10), rep(99, 3))), "coded_missing"), character())
	expect_identical(flagged(data.frame(x = c(rep(19, 9), rep(20, 11), rep(99, 3))), "coded_missing"), "x")
	## -1 does not end in 9, and a negative code is not a price
	expect_identical(flagged(data.frame(x = c(rep(c(-1, 2), 10), rep(99, 3))), "coded_missing"), "x")
	expect_identical(flagged(data.frame(x = c(rep(c(9, 19, 29), 10), rep(-99, 3))), "coded_missing"), "x")
	expect_identical(flagged(data.frame(x = rep(c(-1, 1), 20)), "coded_missing"), character())
	expect_identical(flagged(data.frame(x = c(rep(1, 20), rep(-9, 3))), "coded_missing"), "x")
})

test_that("coded_missing leaves missing and infinite values out, and draws two values with plot_bar", {
	d <- data.frame(x = c(rep(NA, 5), rep(20:40, 3), rep(-99, 3), Inf, -Inf))
	f <- value_findings(d, "coded_missing")
	expect_identical(f$evidence[[1L]]$rows, 3L)
	expect_identical(f$evidence[[1L]]$share, 3 / nrow(d))
	d <- data.frame(x = c(rep(1, 20), rep(-9, 3)), y = 1:23)
	expect_identical(value_findings(d, "coded_missing")$call, 'DataExplorer::plot_bar(as.data.frame(d)["x"])')
	expect_calls_run(d)
	for (x in list(rep(-999, 5), rep(Inf, 5), c(-999, NA, NA), numeric())) {
		expect_identical(flagged(data.frame(x = x), "coded_missing"), character())
	}
})

test_that("ordinary columns hold no codes", {
	set.seed(1)
	n <- 2000L
	d <- data.frame(
		year = sample(1950:2024, n, TRUE),
		age = pmin(sample(18:99, n, TRUE), 99),
		score = c(rep(99, 60), sample(0:100, n - 60L, TRUE)),
		score_99 = c(rep(99, 60), sample(40:99, n - 60L, TRUE)),
		price = sample(c(499, 999, 1499, 1999, 2999, 4999, 6999, 9999), n, TRUE),
		likert = sample(1:9, n, TRUE),
		rating = sample(0:10, n, TRUE, prob = c(rep(1, 8), 5, 20, 30)),
		id = seq_len(n),
		temperature = round(rnorm(n, 5, 12)),
		longitude = round(runif(n, -99, -90), 2),
		zip = sample(c(501:99950, 99999, 99999, 99999), n),
		credit = sample(300:850, n, TRUE),
		percent = c(rep(99, 40), round(runif(n - 40L, 0, 100))),
		count = pmin(round(rexp(n, 1 / 200)), 999),
		mostly_zero = c(rep(0, n - 200L), rpois(200, 60))
	)
	expect_identical(flagged(d, "coded_missing"), character())
})

## Text for missing

test_that("text_missing fires for each text, whatever its case and outer spaces, in text and factors", {
	for (text in c("", "na", "N/A", "#N/A", "NaN", "NULL", "nil", " Missing ", "UNKNOWN", "?", "-", "--", ".", "  ", "\tn/a")) {
		d <- data.frame(g = c(rep(c("a", "b"), 10), text, text), stringsAsFactors = FALSE)
		expect_identical(value_findings(d, "text_missing")$evidence[[1L]]$rows, 2L, info = text)
		expect_identical(flagged(data.frame(g = factor(d$g)), "text_missing"), "g", info = text)
	}
	for (text in c("nab", "n/a?", "unknown road", "0", "...", "not available")) {
		expect_identical(flagged(data.frame(g = c(rep(c("a", "b"), 10), text, text)), "text_missing"), character(), info = text)
	}
})

test_that("text_missing counts the rows and quotes the most common texts", {
	## The most common text comes last
	d <- data.frame(g = c(rep(c("a", "b"), 40), "n/a", "", "", rep("?", 8), rep("N/A", 9)), x = 1:100, stringsAsFactors = FALSE)
	f <- value_findings(d, "text_missing")
	expect_identical(f$section, "missing")
	expect_identical(f$score, 0.7)
	expect_identical(f$statement, "g has 20 rows (20%) holding text such as \"N/A\" or \"?\" that may mean missing.")
	expect_identical(f$evidence[[1L]], list(rows = 20L, share = 0.2, texts = c("\"N/A\"", "\"?\"", "\"\"", "\"n/a\"")))
	expect_identical(f$call, 'DataExplorer::plot_bar(as.data.frame(d)["g"])')
	expect_calls_run(d)
	d <- data.frame(g = c("a", "b", "?"))
	expect_identical(value_findings(d, "text_missing")$statement, "g has 1 row (33.3%) holding text such as \"?\" that may mean missing.")
	## Factor levels without rows are not values
	expect_identical(flagged(data.frame(g = factor(c("a", "b"), levels = c("a", "b", "?"))), "text_missing"), character())
	## plot_bar draws at most 50 categories, a missing value counting as one
	many <- data.frame(g = c(paste0("L", 1:49), "?", NA), h = rep(c("a", "b", "c"), 17))
	expect_true(is.na(value_findings(many, "text_missing")$call))
	expect_calls_run(many)
})

test_that("\"none\" counts only next to another text for missing", {
	expect_identical(flagged(data.frame(fence = rep(c("None", "Wood", "Wire"), 10)), "text_missing"), character())
	f <- value_findings(data.frame(fence = c(rep(c("None", "Wood", "Wire"), 10), "?")), "text_missing")
	expect_identical(f$evidence[[1L]]$rows, 11L)
})

test_that("\"-\" does not count beside \"+\"", {
	expect_identical(flagged(data.frame(rhesus = rep(c("+", "-"), 20)), "text_missing"), character())
	expect_identical(flagged(data.frame(rhesus = factor(rep(c(" +", "-"), 20))), "text_missing"), character())
	f <- value_findings(data.frame(strand = c(rep(c("+", "-"), 20), "None", ".")), "text_missing")
	expect_identical(f$evidence[[1L]][c("rows", "texts")], list(rows = 2L, texts = c("\".\"", "\"None\"")))
	expect_identical(flagged(data.frame(g = c(rep(c("+", "-"), 20), "none")), "text_missing"), character())
	expect_identical(flagged(data.frame(g = rep(c("a+", "-"), 20)), "text_missing"), "g")
})

test_that("state codes and other short codes are not text for missing", {
	d <- data.frame(state = rep(state.abb, 4), sign = rep(c("+", "++"), 100), answer = rep(c("no", "n", "yes", "y"), 50))
	expect_identical(flagged(d, "text_missing"), character())
})

## Spelling variants

test_that("spelling_variants groups levels that differ only in case or spacing", {
	d <- data.frame(
		state = c(rep("NY", 10), rep("ny", 5), rep("NY ", 3), rep("CA", 20), "TX", "tx"),
		town = rep(c("New York", "Boston"), 20), stringsAsFactors = FALSE
	)
	f <- value_findings(d, "spelling_variants")
	expect_identical(f$columns, list("state"))
	expect_identical(f$section, "categories")
	expect_identical(f$score, 0.7)
	expect_identical(f$statement, paste0(
		"state has 2 groups of levels that differ only in case or spacing, such as \"NY\", \"ny\" and \"NY \" ",
		"(20 rows in all): merge them if they mean the same."
	))
	expect_identical(f$evidence[[1L]], list(groups = 2L, levels = 5L, rows = 20L))
	expect_identical(f$call, 'DataExplorer::plot_bar(as.data.frame(d)["state"])')
	expect_calls_run(d)
	d <- data.frame(town = factor(rep(c("New  York", "new York", "Boston"), 10)))
	expect_identical(value_findings(d, "spelling_variants")$statement, paste0(
		"town has 1 group of levels that differ only in case or spacing, such as \"New  York\" and \"new York\" ",
		"(20 rows): merge them if they mean the same."
	))
	## A non-breaking space, as pages and spreadsheets give
	expect_identical(flagged(data.frame(g = rep(c("a b", "a\u00a0b", "c"), 10)), "spelling_variants"), "g")
	expect_identical(flagged(data.frame(g = rep(c("a-b", "a b", "ab", "abc"), 10)), "spelling_variants"), character())
})

test_that("spelling_variants leaves identifiers alone", {
	## Case-sensitive identifiers, unique per row
	id <- c(paste0("k", 1:20), paste0("K", 1:20))
	expect_identical(flagged(data.frame(id = id, g = rep(c("a", "b"), 20)), "spelling_variants"), character())
	expect_identical(flagged(data.frame(id = c(id, id), g = rep(c("a", "b"), 40)), "spelling_variants"), "id")
})

test_that("quoted text stays on one line, short and valid", {
	long <- paste(rep("word", 100), collapse = " ")
	d <- data.frame(g = c(rep(c(long, toupper(long), "a\nb", "A b", "\n?"), 5), "x"), h = rep(c("p", "q"), 13), stringsAsFactors = FALSE)
	f <- agent_report(d)$findings
	s <- f$statement[f$rule %in% c("spelling_variants", "text_missing")]
	expect_length(s, 2L)
	expect_false(any(grepl("\n", s)))
	expect_true(all(nchar(s) < 300L))
	## Texts that differ only after the cut would look the same: the statement does without them
	d <- data.frame(g = rep(paste(strrep("a", 45), c("b", "B", "c")), 5), h = rep(c("p", "q", "r"), 5))
	expect_identical(value_findings(d, "spelling_variants")$statement, paste0(
		"g has 1 group of levels that differ only in case or spacing (10 rows): merge them if they mean the same."
	))
	## Bytes that are not valid text are left alone
	expect_identical(.text_key(c("CAF\xe9 ", " A  b", "A\tb ", "a\u00a0B", "\u00a0 \n", "a b")), c("CAF\xe9 ", "a b", "a b", "a b", "", "a b"))
})

## Infinite values

test_that("infinite_values counts the infinite values of a column", {
	set.seed(1)
	d <- data.frame(a = c(Inf, -Inf, Inf, rnorm(57)), b = rnorm(60), only = Inf)
	f <- value_findings(d, "infinite_values")
	expect_identical(f$columns, list("a", "only"))
	expect_identical(f$section, rep("distribution", 2L))
	expect_identical(f$score, c(0.8, 0.8))
	expect_identical(f$statement[1L], "a has 3 infinite values: its mean, correlations and pca cannot use them.")
	expect_identical(f$evidence[[1L]], list(infinite = 3L, share = 0.05))
	expect_true(all(is.na(f$call)))
	expect_identical(nrow(value_findings(data.frame(a = c(1, 2, NaN, NA)), "infinite_values")), 0L)
	expect_identical(value_findings(data.frame(a = c(1:5, Inf)), "infinite_values")$statement,
	                 "a has 1 infinite value: its mean, correlations and pca cannot use it.")
})

test_that("nothing the report gives uses a column's infinite values", {
	set.seed(1)
	d <- data.frame(a = c(Inf, rnorm(59)), b = rnorm(60))
	d$y <- replace(d$a, 1L, 0) + d$b
	r <- agent_report(d, max_findings = 100L)
	shape <- agent_section(r, "distribution")
	expect_true(is.na(shape$mean[shape$feature == "a"]))
	expect_false("a" %in% unlist(agent_section(r, "correlation")[c("feature_1", "feature_2")]))
	expect_match(r$skipped$reason[r$skipped$section == "pca"], "Infinite values in a", fixed = TRUE)
	## Compared with the response, they are read as missing
	p <- agent_section(agent_report(d, response = "y"), "response")
	expect_identical(p$n[p$feature == "a"], 59L)
	## A column of one infinite value is dropped, and the analysis runs
	r <- agent_report(transform(d, a = Inf))
	expect_false("a" %in% agent_section(r, "pca")$feature)
	expect_gt(nrow(agent_section(r, "pca")), 0L)
})

## All four

mixed_data <- function(n = 200L) {
	set.seed(1)
	data.frame(
		x = c(rep(-9999, 12), round(rnorm(n - 12L, 50, 10))),
		g = c(rep("N/A", 8), rep("SECRET", 60), rep("secret", 40), rep("open", n - 108L)),
		w = c(rep(Inf, 3), rnorm(n - 3L)),
		y = rnorm(n), stringsAsFactors = FALSE
	)
}

test_that("values = FALSE prints no code, text or level", {
	d <- mixed_data()
	r <- agent_report(d, values = FALSE, max_findings = 100L, data_expr = "d")
	f <- r$findings
	s <- function(rule) f$statement[f$rule == rule]
	expect_identical(s("coded_missing"), paste0(
		"x has 12 rows (6%) equal to one value, far from its other values: likely a code for missing, so check and set it to NA ",
		"before using the column."
	))
	expect_identical(s("text_missing"), "g has 8 rows (4%) holding text that may mean missing.")
	expect_identical(s("spelling_variants"), paste0(
		"g has 1 group of levels that differ only in case or spacing (100 rows): merge them if they mean the same."
	))
	expect_identical(s("infinite_values"), "w has 3 infinite values: its mean, correlations and pca cannot use them.")
	numbers <- agent_section(r, c("missing", "categories", "distribution"))
	printed <- c(format(r), utils::capture.output(print(numbers)), unlist(lapply(f$evidence, .format_evidence)))
	for (v in c("9999", "N/A", "SECRET", "secret", "open")) expect_false(any(grepl(v, printed, fixed = TRUE)), info = v)
	## With values they are there
	printed <- format(agent_report(d))
	for (v in c("-9999", "\"N/A\"", "\"SECRET\" and \"secret\"")) expect_true(any(grepl(v, printed, fixed = TRUE)), info = v)
})

test_that("coded_missing comes before the skew and outliers a code makes, for every goal", {
	d <- mixed_data()
	d$t <- as.Date("2020-01-01") + seq_len(nrow(d))
	for (goal in .agent_goals) {
		f <- agent_report(d, goal = goal, response = if (goal %in% c("predict", "forecast")) "y", max_findings = 100L)$findings
		about_x <- f$rule[vapply(f$columns, identical, TRUE, "x")]
		expect_identical(about_x[1L], "coded_missing", info = goal)
		expect_true(all(c("skewed", "outliers") %in% about_x), info = goal)
	}
})

test_that("the counts are of all the rows, also when the report samples", {
	d <- mixed_data(5000L)
	f <- agent_report(d, max_rows = 100L, max_findings = 100L)$findings
	n <- function(rule, name) f$evidence[[which(f$rule == rule)]][[name]]
	expect_identical(n("coded_missing", "rows"), 12L)
	expect_identical(n("text_missing", "rows"), 8L)
	expect_identical(n("spelling_variants", "rows"), 100L)
	expect_identical(n("infinite_values", "infinite"), 3L)
})

test_that("the section numbers hold every column's counts, and the code only with values", {
	d <- mixed_data()
	d$all <- NA
	r <- agent_report(d, data_expr = "d")
	m <- agent_section(r, "missing")
	expect_identical(names(m), c("feature", "n_missing", "pct_missing", "missing_with", "n_coded", "code", "code_rows", "n_missing_text"))
	expect_identical(m$n_coded, c(12L, NA, 0L, 0L, NA))
	expect_identical(m$code, c("-9999", NA, NA, NA, NA))
	expect_identical(m$n_missing_text, c(NA, 8L, NA, NA, NA))
	cats <- agent_section(r, "categories")
	expect_identical(cats$variant_groups, 1L)
	expect_identical(cats$variant_rows, 100L)
	expect_identical(agent_section(r, "distribution")$n_infinite, c(0L, 3L, 0L))
	r <- agent_report(d, values = FALSE, data_expr = "d")
	expect_false("code" %in% names(agent_section(r, "missing")))
	expect_true("n_coded" %in% names(agent_section(r, "missing")))
})

test_that("more than five columns with codes are summed up", {
	d <- as.data.frame(stats::setNames(lapply(1:7, function(i) c(rep(i:(i + 5), 5), rep(-99, 3))), paste0("v", 1:7)))
	f <- value_findings(d, "coded_missing")
	expect_identical(nrow(f), 6L)
	expect_identical(f$statement[6L], '2 more columns: with likely codes for missing; DataExplorer::agent_section(d, "missing") lists them.')
})
