## Bad values that look like good ones (#297): coded_missing, text_missing, spelling_variants, infinite_values and
## lone_values (#325)


## Columns of `d` that `rule_id` reports
flagged <- function(d, rule_id) as.character(unlist(rule_findings(d, rule_id)$columns))

## Coded missing values

test_that("coded_missing fires for a repeated code far from the other values", {
	set.seed(1)
	d <- data.frame(age = c(rep(-999, 4), sample(18:90, 96, TRUE)), n = rnorm(100))
	f <- rule_findings(d, "coded_missing")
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
		expect_identical(rule_findings(d, "coded_missing")$evidence[[1L]]$code, as.integer(code), info = code)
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
	expect_identical(rule_findings(d, "coded_missing")$statement, paste0(
		"income has 3 rows (0.99%) equal to -999, the column's only negative value: likely a code for missing, so check and ",
		"set it to NA before using the column."
	))
	expect_identical(rule_findings(d, "coded_missing", values = FALSE)$statement, paste0(
		"income has 3 rows (0.99%) equal to one value, the column's only negative value: likely a code for missing, so check and ",
		"set it to NA before using the column."
	))
	age <- sample(18:90, 300, TRUE)
	for (code in c(-9, -99, -999, -9999, -99999)) {
		expect_identical(flagged(data.frame(x = add(income, code)), "coded_missing"), "x", info = code)
		expect_identical(flagged(data.frame(x = add(age, code)), "coded_missing"), "x", info = code)
	}
	## Far away, the distance is the reason
	expect_match(rule_findings(data.frame(x = add(age, -999)), "coded_missing")$statement, "far from its other values", fixed = TRUE)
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
	statement <- function(x, ...) rule_findings(data.frame(x = x), "coded_missing", ...)$statement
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
		f <- rule_findings(data.frame(x = c(...)), "coded_missing")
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
	finding <- function(x, ...) rule_findings(data.frame(x = x), "coded_missing", ...)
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
	codes <- function(x) rule_findings(data.frame(x = x), "coded_missing")$evidence[1L][[1L]]$code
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
	statement <- function(x) rule_findings(data.frame(x = x), "coded_missing")$statement
	codes <- function(x) rule_findings(data.frame(x = x), "coded_missing")$evidence[[1L]]$code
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
	expect_match(rule_findings(d, "coded_missing", values = FALSE)$statement,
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
	f <- rule_findings(d, "coded_missing")
	expect_identical(f$evidence[[1L]]$rows, 3L)
	expect_identical(f$evidence[[1L]]$share, 3 / nrow(d))
	d <- data.frame(x = c(rep(1, 20), rep(-9, 3)), y = 1:23)
	expect_identical(rule_findings(d, "coded_missing")$call, 'DataExplorer::plot_bar(as.data.frame(d)["x"])')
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
		d <- data.frame(g = c(rep(c("a", "b"), 10), text, text))
		expect_identical(rule_findings(d, "text_missing")$evidence[[1L]]$rows, 2L, info = text)
		expect_identical(flagged(data.frame(g = factor(d$g)), "text_missing"), "g", info = text)
	}
	for (text in c("nab", "n/a?", "unknown road", "0", "...", "not available")) {
		expect_identical(flagged(data.frame(g = c(rep(c("a", "b"), 10), text, text)), "text_missing"), character(), info = text)
	}
})

test_that("text_missing counts the rows and quotes the most common texts", {
	## The most common text comes last
	d <- data.frame(g = c(rep(c("a", "b"), 40), "n/a", "", "", rep("?", 8), rep("N/A", 9)), x = 1:100)
	f <- rule_findings(d, "text_missing")
	expect_identical(f$section, "missing")
	expect_identical(f$score, 0.7)
	expect_identical(f$statement, "g has 20 rows (20%) holding text such as \"N/A\" or \"?\" that may mean missing.")
	expect_identical(f$evidence[[1L]], list(rows = 20L, share = 0.2, texts = c("\"N/A\"", "\"?\"", "\"\"", "\"n/a\"")))
	expect_identical(f$call, 'DataExplorer::plot_bar(as.data.frame(d)["g"])')
	expect_calls_run(d)
	d <- data.frame(g = c("a", "b", "?"))
	expect_identical(rule_findings(d, "text_missing")$statement, "g has 1 row (33.3%) holding text such as \"?\" that may mean missing.")
	## Factor levels without rows are not values
	expect_identical(flagged(data.frame(g = factor(c("a", "b"), levels = c("a", "b", "?"))), "text_missing"), character())
	## plot_bar draws at most 50 categories, a missing value counting as one
	many <- data.frame(g = c(paste0("L", 1:49), "?", NA), h = rep(c("a", "b", "c"), 17))
	expect_true(is.na(rule_findings(many, "text_missing")$call))
	expect_calls_run(many)
})

test_that("\"none\" counts only next to another text for missing", {
	expect_identical(flagged(data.frame(fence = rep(c("None", "Wood", "Wire"), 10)), "text_missing"), character())
	f <- rule_findings(data.frame(fence = c(rep(c("None", "Wood", "Wire"), 10), "?")), "text_missing")
	expect_identical(f$evidence[[1L]]$rows, 11L)
})

test_that("\"-\" does not count beside \"+\"", {
	expect_identical(flagged(data.frame(rhesus = rep(c("+", "-"), 20)), "text_missing"), character())
	expect_identical(flagged(data.frame(rhesus = factor(rep(c(" +", "-"), 20))), "text_missing"), character())
	f <- rule_findings(data.frame(strand = c(rep(c("+", "-"), 20), "None", ".")), "text_missing")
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
		town = rep(c("New York", "Boston"), 20)
	)
	f <- rule_findings(d, "spelling_variants")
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
	expect_identical(rule_findings(d, "spelling_variants")$statement, paste0(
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
	d <- data.frame(g = c(rep(c(long, toupper(long), "a\nb", "A b", "\n?"), 5), "x"), h = rep(c("p", "q"), 13))
	f <- agent_report(d)$findings
	s <- f$statement[f$rule %in% c("spelling_variants", "text_missing")]
	expect_length(s, 2L)
	expect_false(any(grepl("\n", s)))
	expect_true(all(nchar(s) < 300L))
	## Texts that differ only after the cut would look the same: the statement does without them
	d <- data.frame(g = rep(paste(strrep("a", 45), c("b", "B", "c")), 5), h = rep(c("p", "q", "r"), 5))
	expect_identical(rule_findings(d, "spelling_variants")$statement, paste0(
		"g has 1 group of levels that differ only in case or spacing (10 rows): merge them if they mean the same."
	))
	## Bytes that are not valid text are left alone
	expect_identical(.text_key(c("CAF\xe9 ", " A  b", "A\tb ", "a\u00a0B", "\u00a0 \n", "a b")), c("CAF\xe9 ", "a b", "a b", "a b", "", "a b"))
})

## Infinite values

test_that("infinite_values counts the infinite values of a column", {
	set.seed(1)
	d <- data.frame(a = c(Inf, -Inf, Inf, rnorm(57)), b = rnorm(60), only = Inf)
	f <- rule_findings(d, "infinite_values")
	expect_identical(f$columns, list("only", "a"))
	expect_identical(f$section, rep("distribution", 2L))
	expect_identical(f$score, c(0.8, 0.8))
	expect_identical(f$statement[2L], "a has 3 infinite values: its mean, correlations and pca cannot use them.")
	expect_identical(f$evidence[[2L]], list(infinite = 3L, share = 0.05))
	expect_true(all(is.na(f$call)))
	expect_identical(nrow(rule_findings(data.frame(a = c(1, 2, NaN, NA)), "infinite_values")), 0L)
	expect_identical(rule_findings(data.frame(a = c(1:5, Inf)), "infinite_values")$statement,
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

## Values far from all the others

## 2,000 values from 0 to 10, in steps of 0.01
even <- function(n = 2000L) rep(seq(0, 10, length.out = 1001L), length.out = n)

test_that("lone_values names a value far from all the others, with the range of the rest (#325)", {
	d <- data.frame(x = c(even(1999), 1048.361), b = rep(1:10, 200))
	f <- rule_findings(d, "lone_values")
	expect_identical(f$columns, list("x"))
	expect_identical(f$section, "distribution")
	expect_equal(f$score, 0.65)
	expect_identical(f$statement, "x has 1 value far from all the others: 1048, while the rest run from 0 to 10; check whether it is an error.")
	expect_equal(f$evidence[[1L]], list(rows = 1L, value = "1048.361", other_min = 0L, other_max = 10L, gap_to_range = 103.8361))
	expect_identical(f$call, 'DataExplorer::plot_histogram(as.data.frame(d)["x"])')
	expect_calls_run(d)
	## Without values from the data
	f <- rule_findings(d, "lone_values", values = FALSE)
	expect_identical(f$statement, "x has 1 value far from all the others, by 104 times the range of the rest; check whether it is an error.")
	expect_named(f$evidence[[1L]], c("rows", "gap_to_range"))
	## At every goal, the response too
	for (goal in .agent_goals) {
		d$t <- as.Date("2020-01-01") + seq_len(nrow(d))
		f <- agent_report(d, goal = goal, response = if (goal != "explore") "x", max_findings = 100L)$findings
		expect_identical(f$columns[f$rule == "lone_values"], list("x"), info = goal)
		if (goal != "explore") expect_identical(f$rule[1L], "lone_values", info = goal)
	}
})

test_that("lone_values takes each end by itself, and several values (#325)", {
	says <- function(x) rule_findings(data.frame(x = x), "lone_values")$statement
	expect_identical(says(c(-500, even(1999))), "x has 1 value far from all the others: -500, while the rest run from 0 to 10; check whether it is an error.")
	## One at each end: neither hides the other
	expect_identical(says(c(-500, even(1998), 500)),
	                 "x has 2 values far from all the others: -500 and 500, while the rest run from 0 to 10; check whether they are errors.")
	expect_match(rule_findings(data.frame(x = c(-500, even(1998), 800)), "lone_values", values = FALSE)$statement,
	             "far from all the others, by at least 50 times the range of the rest; check whether they are errors.", fixed = TRUE)
	## The same value twice; whole numbers in full
	expect_identical(says(c(even(2998), 220712, 220712)),
	                 "x has 2 values far from all the others: 220712 (2 rows), while the rest run from 0 to 10; check whether they are errors.")
	expect_identical(says(c(even(3997), 900, 220712, 220712)),
	                 "x has 3 values far from all the others: 900 and 220712 (2 rows), while the rest run from 0 to 10; check whether they are errors.")
	expect_identical(.far_values(c(-500, even(1998), 500))[c("values", "other_min", "other_max")],
	                 list(values = c(-500, 500), other_min = 0, other_max = 10))
	## The greatest ones only, when the next belong to the rest
	expect_identical(.far_values(c(even(2998), 10.5, 1e6))$values, 1e6)
})

test_that("lone_values asks for few rows, a wide gap and enough distinct values (#325)", {
	th <- .agent_thresholds
	far <- function(x) length(.far_values(x)$values)
	## At most 0.1% of the rows, and 5
	expect_identical(far(c(even(999), 1000)), 1L)
	expect_identical(far(c(even(998), 1000)), 0L)
	expect_identical(far(c(even(1998), 1000, 1000)), 2L)
	expect_identical(far(c(even(1997), 1000, 1000)), 0L)
	expect_identical(far(c(even(99995), 1000 + 1:5)), 5L)
	expect_identical(far(c(even(99994), 1000 + 1:6)), 0L)
	## The gap is at least the range of the rest
	expect_identical(far(c(even(1999), 20)), 1L)
	expect_identical(far(c(even(1999), 19.99)), 0L)
	## Counts and constants
	expect_identical(far(c(rep(0, 9999), 1)), 0L)
	expect_identical(far(rep(3, 2000)), 0L)
	expect_identical(far(c(rep(0:8, 1000), 500)), 0L)
	expect_identical(far(c(rep(0:9, 1000), 500)), 1L)
	expect_null(.far_values(numeric()))
	expect_null(.far_values(rep(NA_real_, 5000)))
	## Neither missing nor infinite values count
	expect_identical(far(c(even(999), 1000, rep(NA, 10), Inf, -Inf)), 1L)
	expect_identical(far(c(even(998), 1000, rep(NA, 10), Inf)), 0L)
	## The values around the middle can all be the same, and lie at one end
	expect_identical(.far_values(c(rep(0, 1500), 1:499, -1e6))$values, -1e6)
	## Huge numbers
	expect_identical(.far_values(c(even(1999), 1e300))$values, 1e300)
	expect_identical(.far_values(c(even(1998), 1.7e308, -1.7e308))$values, c(-1.7e308, 1.7e308))
})

test_that("lone_values is no part of a long tail (#325)", {
	## Each value is twice the next: the gap is wide, and so are all the others
	tail <- c(even(1980), 2^(4:23))
	expect_null(.far_values(tail))
	expect_identical(.far_values(c(tail, 2^90))$values, 2^90)
	skip_on_cran()
	## Of 20,000 such sets 0.3% had one at most (t, 10,000 rows)
	draws <- list(rnorm = stats::rnorm, rexp = stats::rexp, rlnorm = stats::rlnorm, rt = function(n) stats::rt(n, 3))
	for (draw in names(draws)) for (n in c(100, 1000, 10000)) {
		found <- withr::with_seed(325, sum(replicate(200, !is.null(.far_values(draws[[draw]](n))))))
		expect_lte(found, 2L, label = paste(draw, n))
	}
})

test_that("lone_values leaves out identifiers and reported codes, and reads every row (#325)", {
	n <- 5000L
	d <- data.frame(x = c(1e6, even(n - 1L)), y = even(n))
	## A sample of 500 rows misses it
	f <- rule_findings(d, "lone_values", max_rows = 500)
	expect_identical(f$evidence[[1L]]$value, 1000000L)
	d$id <- c(seq_len(n - 1L), 900000L)
	expect_identical(flagged(d, "lone_values"), "x")
	## A code in 3 rows is coded_missing's, one in a single row is not
	d <- data.frame(x = c(rep(-9999, 3), even(n - 3L)))
	expect_identical(flagged(d, "coded_missing"), "x")
	expect_length(flagged(d, "lone_values"), 0L)
	d$x[4L] <- 1e6
	f <- rule_findings(d, "lone_values")
	expect_identical(f$statement, paste(
		"x has 1 value far from all the others: 1000000, while the rest without the likely codes for missing run from 0 to 10;",
		"check whether it is an error."
	))
	expect_identical(flagged(data.frame(x = c(-9999, even(n - 1L))), "lone_values"), "x")
})

test_that("lone_values covers skew, heavy tails and outliers that are only its own (#325)", {
	about <- function(x, ...) {
		f <- agent_report(data.frame(x = x), max_findings = 100L, ...)$findings
		f$rule[vapply(f$columns, identical, TRUE, "x") & f$section == "distribution"]
	}
	expect_identical(about(c(even(1999), 1e6)), "lone_values")
	## A long tail stays skewed without its one odd value, and the finding on it says the same as before
	x <- withr::with_seed(1, stats::rlnorm(5000))
	x[1L] <- 1e9
	expect_identical(about(x), c("lone_values", "skewed", "heavy_tails", "outliers"))
	## Skew of its own, but no heavy tails
	x <- c(even(2000)^3, 1e9)
	expect_gt(.skew(x[-2001L]), 1)
	expect_identical(about(x), c("lone_values", "skewed"))
	## The full details keep the numbers of all the values
	n <- agent_section(data.frame(x = c(even(1999), 1e6)), "distribution")
	expect_gt(n$skewness, 40)
	## A sample without the value has none of its skew
	expect_identical(about(c(1e6, even(5000)), max_rows = 500), "lone_values")
})

test_that("a response skewed only by its lone values has no finding on its skew (#325)", {
	about <- function(d, ...) {
		f <- agent_report(d, response = "y", goal = "predict", max_findings = 100L, ...)$findings
		f[vapply(f$columns, identical, TRUE, "y") & f$rule %in% c("target_balance", "lone_values", "skewed", "heavy_tails", "outliers")]
	}
	d <- data.frame(x = even(2000), y = c(rev(even(1999)), 1e6))
	expect_identical(about(d)$rule, "lone_values")
	expect_identical(about(d, values = FALSE)$rule, "lone_values")
	expect_calls_run(d, response = "y", goal = "predict")
	## Skewed all the same: the finding is as before, with the skewness of all the values
	d$y <- withr::with_seed(1, stats::rlnorm(2000))
	d$y[1L] <- 1e9
	f <- about(d)
	expect_identical(f$rule, c("lone_values", "target_balance", "heavy_tails", "outliers"))
	expect_identical(f$statement[2L], paste0("y is skewed to the right (skewness ", .num(.skew(d$y)), ")."))
	expect_identical(f$evidence[[2L]], list(skewness = .skew(d$y), unique_values = 2000L))
	## Only another column has such a value
	d$y <- even(2000)^3
	d$x[1L] <- 1e6
	expect_identical(about(d)$rule, "target_balance")
	## Classes have no skew to lose
	d$y <- rep(c("a", "b"), c(1900, 100))
	expect_match(about(d)$statement, "^y is imbalanced")
	## The response is named itself, however many columns have such values
	d <- as.data.frame(stats::setNames(rep(list(c(even(1999), 1e6)), 7), c(paste0("v", 1:6), "y")))
	expect_identical(about(d)$rule, "lone_values")
})

test_that("lone values of the response come first and say what is computed with them (#325)", {
	n <- 3000L
	d <- withr::with_seed(1, data.frame(a = stats::rnorm(n), b = stats::rnorm(n)))
	d$y <- d$a + d$b + withr::with_seed(2, stats::rnorm(n, sd = 0.5))
	d$y[5L] <- 1e4
	first <- function(d, ...) agent_report(d, response = "y", max_findings = 1L, ...)$findings
	says <- function(...) sub("^.*; check", "check", first(...)$statement)
	f <- first(d, goal = "predict")
	expect_identical(f$rule, "lone_values")
	expect_equal(f$score, 1.5)
	expect_identical(f$statement, paste0(
		"y has 1 value far from all the others: 10000, while the rest run from ", signif(min(d$y), 3), " to ", signif(max(d$y[-5L]), 3),
		"; check whether it is an error: the baseline and the relationships with y are computed with it, so if it is wrong, ",
		"run the report again without it."
	))
	expect_match(first(d, goal = "predict", values = FALSE)$statement, "the baseline and the relationships with y are computed with it", fixed = TRUE)
	for (goal in c("explore", "cluster")) {
		expect_identical(says(d, goal = goal), paste(
			"check whether it is an error: the relationships with y are computed with it, so if it is wrong, run the report again without it."
		), info = goal)
	}
	## Several values
	two <- d
	two$y[6L] <- 2e4
	expect_identical(says(two, goal = "predict"), paste(
		"check whether they are errors: the baseline and the relationships with y are computed with them, so if they are wrong,",
		"run the report again without them."
	))
	## A forecast has a baseline of its own, and here nothing to relate to the response
	time <- data.frame(when = as.Date("2015-01-01") + seq_len(n), y = d$y)
	expect_identical(says(time, goal = "forecast"),
	                 "check whether it is an error: the baseline is computed with it, so if it is wrong, run the report again without it.")
	## The series with the most rows are scored: not the one with the value
	time <- data.frame(when = as.Date("2015-01-01") + rep(1:300, 12), g = rep(sprintf("g%02d", 1:12), each = 300))
	time$y <- withr::with_seed(3, stats::rnorm(3600))
	time$y[3500L] <- 1e4
	time <- time[-(3301:3310), ]
	expect_identical(says(time, goal = "forecast"), says(d, goal = "explore"))
	## Neither
	expect_identical(says(d["y"], goal = "explore"), "check whether it is an error.")
	## The sample misses the value, and so do the relationships; the baseline reads all the rows
	expect_identical(says(d, goal = "predict", max_rows = 200),
	                 "check whether it is an error: the baseline is computed with it, so if it is wrong, run the report again without it.")
	## Nor are they when the other columns have no value in its row
	bare <- d
	bare[5L, c("a", "b")] <- NA
	expect_identical(says(bare, goal = "explore"), "check whether it is an error.")
	expect_identical(says(bare, goal = "predict"),
	                 "check whether it is an error: the baseline is computed with it, so if it is wrong, run the report again without it.")
	bare$b[5L] <- Inf
	expect_identical(says(bare, goal = "explore"), "check whether it is an error.")
	bare$b[5L] <- 0
	expect_identical(says(bare, goal = "explore"), says(d, goal = "explore"))
	## No other column says so
	x <- data.frame(y = d$a, x = d$y)
	f <- agent_report(x, response = "y", max_findings = 100L)$findings
	expect_match(f$statement[f$rule == "lone_values"], "check whether it is an error.", fixed = TRUE)
	expect_equal(f$score[f$rule == "lone_values"], 0.65)
})

test_that("a report cut short still has the lone values of the response (#325)", {
	n <- 3000L
	long <- function(i) paste0("p", paste(rep("long", 11), collapse = "_"), i)
	## Many findings, each with long names
	d <- withr::with_seed(1, as.data.frame(stats::setNames(lapply(1:48, function(i) {
		b <- stats::rnorm(n)
		switch(i %% 6 + 1, ifelse(stats::runif(n) < 0.75, NA, b), exp(2 * b), c(rep(-999, 900), b[-(1:900)]),
		       sample(c("N/A", "Alpha", "alpha", "beta "), n, TRUE), rep(7, n), ifelse(stats::runif(n) < 0.01, Inf, b))
	}), long(1:48))))
	d$y <- withr::with_seed(2, stats::rnorm(n)) + log(d[[long(1)]])
	d$y[1500L] <- 1e4
	r <- agent_report(d, response = "y", goal = "predict", max_findings = 100L)
	out <- paste(utils::capture.output(print(r)), collapse = "\n")
	expect_match(out, "did not fit above", fixed = TRUE)
	expect_match(out, "y has 1 value far from all the others: 10000", fixed = TRUE)
	expect_false(grepl("y is skewed", out, fixed = TRUE))
})

test_that("lone_values ranks no lower than what it covers (#325)", {
	f <- function(rule, score) .finding("distribution", rule, score, "Something.", list(), "x")
	local_mocked_bindings(.only_lone = function(ctx, rule, column) TRUE)
	for (score in c(0.9, 0.1)) {
		kept <- .drop_repeats(rbind(f("lone_values", 0.65), f("outliers", score)), NULL)$findings
		expect_identical(kept$rule, "lone_values")
		expect_identical(kept$score, max(0.65, score))
	}
})

test_that("skew the other way without the lone values is theirs (#325)", {
	x <- withr::with_seed(5, round(100 * stats::rbeta(5000, 8, 1.2)))
	expect_lt(.skew(x), -1)
	x[1L] <- 990
	expect_gt(.skew(x), 30)
	d <- data.frame(x = x, y = x[5000:1])
	f <- agent_report(d, response = "y", goal = "predict", max_findings = 100L)$findings
	expect_length(intersect(f$rule, c("skewed", "target_balance")), 0L)
	expect_setequal(unlist(f$columns[f$rule == "lone_values"]), c("x", "y"))
	## The same way
	x[1L] <- -900
	d <- data.frame(x = x, y = x[5000:1])
	f <- agent_report(d, response = "y", goal = "predict", max_findings = 100L)$findings
	expect_true(all(c("skewed", "target_balance") %in% f$rule))
})

test_that("lone_values writes enough digits to tell the values and the ends apart (#325)", {
	n <- 2999L
	says <- function(x) {
		f <- rule_findings(data.frame(x = x), "lone_values")
		## The evidence tells them apart too
		e <- f$evidence[[1L]]
		expect_true(all(diff(as.numeric(c(e$other_min, e$other_max))) > 0))
		expect_identical(anyDuplicated(e$value), 0L)
		sub("; check.*$", "", sub("^.*others: ", "", f$statement))
	}
	among <- function(from, to, digits) round(seq(from, to, length.out = n), digits)
	expect_identical(says(c(among(40.701, 40.739, 4), 40.7999)), "40.8, while the rest run from 40.7 to 40.74")
	expect_identical(says(c(among(-73.99, -73.93, 4), -73.71)), "-73.7, while the rest run from -74 to -73.9")
	expect_identical(says(c(among(101.21, 101.39, 2), 101.78)), "101.8, while the rest run from 101.2 to 101.4")
	expect_identical(says(c(among(1234.05, 1234.45, 2), 1235.2)), "1235.2, while the rest run from 1234 to 1234.4")
	expect_identical(says(c(1e16 + 2 * (1:n), 3e16)), "3e+16, while the rest run from 1e+16 to 1.000000000001e+16")
	## Two lone values: both are told apart, unless they differ by no more than the error of a sum
	expect_identical(says(c(among(0, 10, 3), 1000.2, 1000.4)), "1000.2 and 1000.4, while the rest run from 0 to 10")
	expect_identical(says(c(among(0, 0.01, 6), 0.1 + 0.2, 0.3)), "0.3 (2 rows), while the rest run from 0 to 0.01")
	## The usual digits when they are enough
	expect_identical(says(c(among(0, 42.57886, 5), 1048.361)), "1048, while the rest run from 0 to 42.6")
	## The table's values are apart as well
	expect_identical(agent_section(data.frame(x = c(1e16 + 2 * (1:n), 3e16)), "distribution")$lone_values, "3e+16")
	expect_identical(agent_section(data.frame(x = c(among(0, 1, 4), 1000.00001, 1000.00002)), "distribution")$lone_values, "1000.00001, 1000.00002")
})

test_that("the distribution table counts and gives the lone values (#325)", {
	d <- data.frame(x = c(-500, even(4998), 1048.361), y = even(5000), id = seq_len(5000),
	                few = c(even(500), rep(NA, 4500)), when = as.Date("2020-01-01") + 1:5000)
	n <- agent_section(d, "distribution")
	expect_identical(n$feature, c("x", "y", "id", "few", "when"))
	## NA where they are not looked for
	expect_identical(n$n_lone, c(2L, 0L, NA, NA, NA))
	expect_identical(n$lone_values, c("-500, 1048.361", NA, NA, NA, NA))
	n <- agent_section(d, "distribution", values = FALSE)
	expect_identical(n$n_lone, c(2L, 0L, NA, NA, NA))
	expect_false("lone_values" %in% names(n))
	## More columns than are named
	d <- as.data.frame(stats::setNames(rep(list(c(even(1999), 1e6)), 7), paste0("v", 1:7)))
	f <- rule_findings(d, "lone_values")
	expect_identical(nrow(f), 6L)
	expect_identical(f$statement[6L],
	                 '2 more columns: with values far from all the others; DataExplorer::agent_section(d, "distribution") lists them.')
})

## Codes, text, levels and infinite values together

mixed_data <- function(n = 200L) {
	set.seed(1)
	data.frame(
		x = c(rep(-9999, 12), round(rnorm(n - 12L, 50, 10))),
		g = c(rep("N/A", 8), rep("SECRET", 60), rep("secret", 40), rep("open", n - 108L)),
		w = c(rep(Inf, 3), rnorm(n - 3L)),
		y = rnorm(n)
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
	expect_identical(names(m), c("feature", "n_missing", "pct_missing", "missing_with", "n_coded", "code", "code_rows", "n_missing_text", "n_invalid_text"))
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
	f <- rule_findings(d, "coded_missing")
	expect_identical(nrow(f), 6L)
	expect_identical(f$statement[6L], '2 more columns: with likely codes for missing; DataExplorer::agent_section(d, "missing") lists them.')
})

test_that("codes for missing in the same rows are no relationship (#354)", {
	set.seed(1)
	n <- 1000
	coded <- sample(n, 40)
	d <- data.frame(a = round(stats::rnorm(n, 50, 9), 1), b = round(stats::rnorm(n, 50, 9), 1), z = stats::rnorm(n))
	plain <- d
	d[coded, c("a", "b")] <- -999
	related <- c("near_duplicate", "strong_correlation", "leakage", "top_predictors", "response_strongest")
	expect_gt(stats::cor(d$a, d$b), 0.99)
	expect_length(intersect(related, agent_report(d, max_findings = 100L)$findings$rule), 0L)
	expect_length(intersect(related, agent_report(d, response = "b", max_findings = 100L)$findings$rule), 0L)
	expect_length(intersect(related, agent_report(d, response = "b", goal = "explore", max_findings = 100L)$findings$rule), 0L)
	## The numbers are those of the data with NA in their place, and the data is as it was
	plain[coded, c("a", "b")] <- NA
	before <- data.table::copy(d)
	drop <- function(x) x[setdiff(names(x), "correlated_group")]
	expect_equal(drop(agent_section(d, "correlation")), drop(agent_section(plain, "correlation")))
	n_plain <- agent_section(plain, "response", response = "z")
	expect_equal(agent_section(d, "response", response = "z")[names(n_plain)], n_plain)
	expect_identical(d, before)
	## A relationship that is there is found, and says how
	d$c <- ifelse(d$a == -999, stats::rnorm(n), d$a + stats::rnorm(n))
	expect_match(rule_findings(d, "near_duplicate")$statement,
	             "^a and c are almost perfectly correlated \\(r = 0\\.99[0-9]* without the likely codes for missing; the chart includes them\\)\\.$")
	expect_match(rule_findings(d, "leakage", response = "a")$statement, "\\(correlation 0\\.99[0-9]* without the likely codes for missing; the chart includes them\\)")
})

test_that("codes for missing in the response come first, and the report says what is computed with them (#354)", {
	set.seed(1)
	n <- 1000
	d <- data.frame(x = stats::rnorm(n), z = stats::rnorm(n))
	d$y <- round(d$x * 5 + stats::rnorm(n, 50), 1)
	d$y[sample(n, 40)] <- -999
	f <- agent_report(d, response = "y", max_findings = 100L)$findings
	expect_identical(f$rule[1L], "coded_missing")
	expect_match(f$statement[1L], "before using the column; the baseline is computed with it, so run the report again after that.", fixed = TRUE)
	## Without a baseline nothing is computed with them
	f <- rule_findings(d, "coded_missing", response = "y", goal = "explore")
	expect_match(f$statement, "set it to NA before using the column.", fixed = TRUE)
	expect_equal(.score("coded_missing", 1, case = "response"), 1)
	expect_equal(.score("coded_missing", 0), 0.5)
})

test_that("in many rows more than five may be far from all the others (#354)", {
	skip_on_cran()
	x <- withr::with_seed(1, stats::rnorm(1e6))
	x[1:10] <- 1e5 + 1:10
	f <- rule_findings(data.frame(x = x), "lone_values")
	expect_match(f$statement, "^x has 10 values far from all the others: 100001, 100002, 100003, 100004, 100005 and 5 more, while ")
	x[1:11] <- 1e5 + 1:11
	expect_identical(nrow(rule_findings(data.frame(x = x), "lone_values")), 0L)
	expect_identical(nrow(rule_findings(data.frame(x = x[1:1e5]), "lone_values")), 0L)
})

test_that("a response that differs in the rows with a code is found (#354)", {
	set.seed(1)
	n <- 4000
	before <- stats::rbinom(n, 1, 0.04)
	d <- data.frame(age = round(stats::rnorm(n, 40, 10)), pdays = as.integer(ifelse(before == 1, stats::rpois(n, 6), 999)))
	d$y <- stats::rbinom(n, 1, ifelse(before == 1, 0.64, 0.09))
	r <- agent_report(d, response = "y", max_findings = 100L, data_expr = "d")
	f <- r$findings[r$findings$rule == "missing_by_target"]
	expect_match(f$statement, "^y differs where pdays has a likely code for missing: its classes are mixed differently there \\(total variation distance 0\\.[45]")
	expect_equal(f$evidence[[1L]]$pct_missing_or_coded, mean(d$pdays == 999))
	expect_match(rule_findings(d, "no_predictors", response = "y")$statement, " Likely codes for missing were left out of pdays; but y differs where pdays has one.", fixed = TRUE)
	expect_equal(agent_section(r, "predict")$missing_difference[agent_section(r, "predict")$feature == "pdays"], f$evidence[[1L]]$difference)
	## The chart's column says which rows are meant
	local_device()
	drawn <- sub("plot_bar(", "(function(data, by) data)(", f$call, fixed = TRUE)
	drawn <- eval(parse(text = sub("DataExplorer::", "", drawn, fixed = TRUE)))
	expect_identical(drawn[["pdays is missing or coded"]], as.character(d$pdays == 999))
	expect_no_error(suppressMessages(eval(parse(text = f$call))))
	## A code is a value
	expect_true(is.na(rule_findings(d, "missing_by_target", response = "y", values = FALSE)$call))
	## With missing values too, for a numeric response
	d$pdays[1:200] <- NA
	d$y <- stats::rnorm(n) + 3 * (is.na(d$pdays) | d$pdays == 999)
	f <- rule_findings(d, "missing_by_target", response = "y")
	expect_match(f$statement, "^y differs where pdays is missing or has a likely code for missing: its mean is ")
	## Missing together is about missing values alone
	d$other <- ifelse(is.na(d$pdays), NA, d$age)
	expect_identical(rule_findings(d, "missing_together")$columns, list(c("pdays", "other")))
})

test_that("a code for missing is no class of the response (#354)", {
	set.seed(1)
	d <- data.frame(y = sample(c(1:5, 99), 2000, TRUE, c(0.2, 0.3, 0.3, 0.17, 0.03, 0.01)), x = stats::rnorm(2000))
	f <- rule_findings(d, "target_balance", response = "y")
	share <- mean(d$y[d$y != 99] == 5)
	expect_identical(f$statement, paste0("y is imbalanced: its smallest class, '5', holds ", .pct(share), " of rows without the likely codes for missing."))
	expect_identical(f$evidence[[1L]]$classes, 5L)
	d$y[d$y == 5] <- 4
	expect_identical(nrow(rule_findings(d, "target_balance", response = "y")), 0L)
	## Nor does it make a number skewed
	d$y <- replace(round(stats::rnorm(2000, 50, 9), 1), 1:80, -999)
	expect_identical(nrow(rule_findings(d, "target_balance", response = "y")), 0L)
	d$y <- replace(round(stats::rlnorm(2000), 2), 1:80, -999)
	expect_match(rule_findings(d, "target_balance", response = "y")$statement,
	             "^y is skewed to the right \\(skewness [0-9.]+ without the likely codes for missing; the chart includes them\\)\\.$")
})

test_that("no predictors is not the last word when the response differs where a column has a code or none (#354)", {
	both <- function(d, ...) {
		f <- agent_report(d, response = "y", goal = "predict", max_findings = 100L, ...)$findings
		## Below the finding that names the column
		expect_gt(match("no_predictors", f$rule), max(which(f$rule == "missing_by_target")))
		f$statement[f$rule == "no_predictors"]
	}
	set.seed(303)
	n <- 1500
	y <- stats::rbinom(n, 1, 0.3)
	d <- data.frame(close = ifelse(y == 1, round(stats::runif(n, 1, 60)), 999), z = stats::rnorm(n), y = y)
	expect_match(both(d), " Likely codes for missing were left out of close; but y differs where close has one.", fixed = TRUE)
	d$open <- d$close
	expect_match(both(d), "left out of close, open; but y differs where close and open have one.", fixed = TRUE)
	d$open <- NULL
	d$close[1:50] <- NA
	expect_match(both(d), "left out of close; but y differs where close is missing or has one.", fixed = TRUE)
	## Values that are missing, beside a code that says nothing
	d <- data.frame(fee = ifelse(y == 1, NA, stats::rnorm(n)), z = replace(round(stats::rnorm(n, 50, 9)), seq_len(60), -999), y = y)
	expect_match(both(d), "; each was tested on its own. Likely codes for missing were left out of z; but y differs where fee is missing.", fixed = TRUE)
	d$z <- stats::rnorm(n)
	expect_match(both(d), "[^.]; but y differs where fee is missing\\.$")
	## Nothing to add, and the score of before
	d$fee <- stats::rnorm(n)
	f <- rule_findings(d, "no_predictors", response = "y")
	expect_no_match(f$statement, "but y differs")
	expect_equal(f$score, 0.7 * 1.5)
})

test_that("without the predict goal the response is compared where a column is missing or has a code (#354)", {
	set.seed(303)
	n <- 1500
	y <- stats::rbinom(n, 1, 0.3)
	d <- data.frame(close = ifelse(y == 1, round(stats::runif(n, 1, 60)), 999), z = stats::rnorm(n), y = y)
	## The code set to NA, as the report advises, keeps the finding
	for (goal in c("explore", "forecast")) for (how in c("has a likely code for missing", "is missing")) {
		x <- d
		if (how == "is missing") x$close[x$close == 999] <- NA
		if (goal == "forecast") x$day <- as.Date("2020-01-01") + seq_len(n)
		r <- agent_report(x, response = "y", goal = goal, max_findings = 100L)
		f <- r$findings[r$findings$section == "response"]
		expect_identical(f$rule, "response_missing")
		expect_match(f$statement, paste0("^y differs where close ", how, ": its classes are mixed differently there"))
		expect_no_match(paste(utils::capture.output(print(r)), collapse = " "), "nothing notable:[^:]*response")
	}
	## The numbers of the predict goal
	d$gap <- replace(stats::rnorm(n), y == 1 & stats::runif(n) < 0.5, NA)
	e <- agent_report(d, response = "y", goal = "explore", max_findings = 100L)
	p <- agent_report(d, response = "y", goal = "predict", max_findings = 100L)
	of <- function(r, wanted) r$findings[r$findings$rule == wanted, c("statement", "evidence", "columns", "call")]
	expect_identical(of(e, "response_missing")$columns, list(c("close", "y"), c("gap", "y")))
	expect_identical(of(e, "response_missing"), of(p, "missing_by_target"))
	n_e <- agent_section(e, "response")
	n_p <- agent_section(p, "predict")
	j <- c("missing_difference", "missing_p_adjusted")
	expect_identical(n_e[match(c("close", "gap", "z"), n_e$feature), j], n_p[match(c("close", "gap", "z"), n_p$feature), j], ignore_attr = TRUE)
	## Also when no column can be compared by its values
	d <- data.frame(day = replace(as.Date("2020-01-01") + seq_len(n), y == 1, NA), y = y)
	expect_identical(rule_findings(d, "response_missing", response = "y", goal = "explore")$columns, list(c("day", "y")))
	n_d <- agent_section(d, "response", response = "y", goal = "explore")
	expect_identical(n_d$feature, "day")
	expect_identical(names(n_d), names(n_e))
	## Without any the section has the columns it had
	d <- data.frame(z = stats::rnorm(n), y = y)
	expect_false("missing_difference" %in% names(agent_section(d, "response", response = "y", goal = "explore")))
	## A mean date is no number to read
	d <- data.frame(close = ifelse(y == 1, 1:60, 999), y = as.Date("2020-01-01") + sample(100, n, TRUE) - 300 * y)
	f <- rule_findings(d, "response_missing", response = "y", goal = "explore")
	expect_match(f$statement, "^y differs where close has a likely code for missing: its means there and elsewhere are [0-9.]+ standard deviations apart\\.$")
	expect_named(f$evidence[[1L]], c("pct_missing_or_coded", "difference"))
})

test_that("a baseline that reads codes for missing as values says so (#361)", {
	d <- withr::with_seed(1, data.frame(dose = round(stats::rnorm(300, 20, 4)), age = round(stats::rnorm(300, 45, 12)), e = stats::rnorm(300, 0, 3)))
	at <- withr::with_seed(2, sample(300L, 40L))
	d$score <- 2 * d$dose + d$e
	d$e <- NULL
	coded <- d
	coded$dose[at] <- -999
	f <- agent_report(coded, "score", goal = "predict", max_findings = 100L)$findings
	expect_match(f$statement[f$rule == "baseline_fit"], " It reads the likely codes for missing in dose as values: set them to NA and run the report again.", fixed = TRUE)
	expect_match(f$statement[f$rule == "baseline_weak"], "guess: the likely codes for missing in dose, read as values, can hide a signal\\.$")
	## Nor is the clean feature said to carry the model alone
	coded$score <- coded$score + 0.3 * coded$age
	f <- agent_report(coded, "score", goal = "predict", max_findings = 100L)$findings
	expect_false("baseline_dominant" %in% f$rule)
	expect_match(f$statement[f$rule == "baseline_fit"], "codes for missing in dose as values", fixed = TRUE)
	expect_no_match(agent_report(d, "score", goal = "predict", max_findings = 100L)$findings$statement, "codes for missing", fixed = TRUE)
})

test_that("codes in a column that says nothing do not hide that one feature carries the baseline (#361)", {
	d <- withr::with_seed(2, data.frame(leak = stats::rnorm(400), z = stats::rnorm(400), misc = round(stats::rnorm(400, 30, 5))))
	d$y <- ifelse(d$leak + withr::with_seed(3, stats::rnorm(400, 0, 0.35)) > 0, "yes", "no")
	d$misc[withr::with_seed(4, sample(400L, 30L))] <- -999
	f <- agent_report(d, "y", goal = "predict", max_findings = 100L)$findings
	expect_match(f$statement[f$rule == "baseline_dominant"], "^leak alone carries .*: check that it is known at prediction time\\.$")
	## A column dropped for its codes, which it shares with another, is named too
	d <- withr::with_seed(5, data.frame(a = round(stats::rnorm(300, 20, 4)), b = round(stats::rnorm(300, 20, 4)), z = stats::rnorm(300)))
	d$y <- d$a + 2 * d$b + withr::with_seed(6, stats::rnorm(300))
	d[withr::with_seed(7, sample(300L, 40L)), c("a", "b")] <- -999
	b <- agent_baseline(d, "y")
	expect_match(b$recipe$action, "dropped: near-duplicate of", fixed = TRUE, all = FALSE)
	f <- agent_report(d, "y", goal = "predict", max_findings = 100L)$findings
	expect_match(f$statement[f$rule == "baseline_fit"], "codes for missing in a and b as values", fixed = TRUE)
	expect_false("baseline_dominant" %in% f$rule)
})

test_that("a forecast baseline finds no reason in a response with codes for missing (#361)", {
	d <- data.frame(day = as.Date("2023-01-01") + 0:729)
	d$sales <- withr::with_seed(2, round(100 + 20 * (seq_len(730) %% 7 == 0) + stats::rnorm(730, 0, 3)))
	d$sales[withr::with_seed(3, sample(730L, 50L))] <- -999
	f <- agent_report(d, "sales", goal = "forecast", max_findings = 100L)$findings
	expect_match(f$statement[f$rule == "forecast_weak"], "does not beat repeating the last value by 10% or more\\.$")
})

test_that("a code for missing in the response is not named as a class with few rows (#361)", {
	d <- withr::with_seed(1, data.frame(x = stats::rnorm(400), z = stats::rnorm(400)))
	d$flag <- as.integer(d$x + withr::with_seed(2, stats::rnorm(400)) > 0)
	d$flag[1:12] <- -9L
	f <- agent_report(d, "flag", goal = "predict", max_findings = 100L)$findings
	expect_no_match(f$statement[f$rule == "baseline_fit"], "Only", fixed = TRUE)
})
