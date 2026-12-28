skip_if_not_installed("ellmer")
skip_if_not_installed("S7")

fixture_dir <- test_path("fixtures")

tool_names <- function(tools) vapply(tools, function(t) S7::prop(t, "name"), "")

test_that("agent_tools() gives profile_data and profile_section, in that order", {
	tools <- agent_tools()
	expect_equal(tool_names(tools), c("profile_data", "profile_section"))
	expect_true(all(vapply(tools, inherits, NA, "ellmer::ToolDef")))
	expect_match(S7::prop(tools[[1]], "description"), "first", ignore.case = TRUE)
	args <- S7::prop(S7::prop(tools[[1]], "arguments"), "properties")
	expect_match(S7::prop(args$data, "description"), "CSV, TSV or Parquet")
	expect_match(S7::prop(args$goal, "description"), "cluster: group the rows")
	expect_equal(S7::prop(args$goal, "values"), c("explore", "predict", "cluster", "forecast"))
	expect_false(S7::prop(args$goal, "required"))
	args2 <- S7::prop(S7::prop(tools[[2]], "arguments"), "properties")
	expect_identical(names(args2), c("data", "section", "response", "goal", "values", "n"))
	expect_identical(S7::prop(args2$n, "description"), paste(
		"Optional, 50 by default. Most rows to return for the correlation and pca sections, strongest first;",
		"the other sections always come whole."
	))
	expect_false(S7::prop(args2$n, "required"))
	expect_match(S7::prop(args2$section, "description"), paste(.agent_sections, collapse = ", "), fixed = TRUE)
	expect_identical(S7::prop(args2$goal, "description"), S7::prop(args$goal, "description"))
	expect_identical(S7::prop(args2$values, "description"), S7::prop(args$values, "description"))
	expect_match(S7::prop(tools[[2]], "description"), "Full details line", fixed = TRUE)
})

test_that("both tools are annotated as read-only, so a client can tell that they only read", {
	annotations <- lapply(agent_tools(), function(t) S7::prop(t, "annotations"))
	hints <- list(read_only_hint = TRUE, destructive_hint = FALSE, idempotent_hint = TRUE, open_world_hint = FALSE)
	titles <- c("Profile a dataset", "Get the full details of a profile")
	for (i in 1:2) {
		expect_identical(annotations[[i]][["title"]], titles[i])
		expect_identical(annotations[[i]][names(hints)], hints)
		expect_setequal(names(annotations[[i]]), c("title", names(hints)))
	}
})

test_that("tools can be called directly, with paths resolved against root", {
	withr::local_dir(fixture_dir)
	tools <- agent_tools()
	out <- tools[[1]](data = "sales.csv")
	expect_type(out, "character")
	expect_length(out, 1L)
	expect_match(out, "\n(Data: |Setup: d <- )data\\.table::fread\\(file = \"")
	sec <- tools[[2]](data = "sales.csv", section = "missing")
	expect_type(sec, "character")
	expect_length(sec, 1L)
})

test_that("a relative path is resolved against root, not the working directory", {
	root <- normalizePath(fixture_dir, winslash = "/", mustWork = TRUE)
	tools <- agent_tools(root = root)
	withr::local_dir(tempdir())
	expect_match(tools[[1]](data = "sales.csv"), "\n(Data: |Setup: d <- )data\\.table::fread\\(file = \"")
})

test_that("profile_section says so when a section has no numbers", {
	withr::local_dir(fixture_dir)
	out <- agent_tools()[[2]](data = "sales.csv", section = "missing")
	expect_true(length(out) == 1L && nzchar(out))
})

test_that("a data frame in envir is used by name", {
	d <- data.frame(a = c(1, 2, 3, 4, 5, 6), b = c(2, 4, 5, 9, 10, 12))
	tools <- agent_tools(envir = environment(), root = fixture_dir)
	out <- tools[[1]](data = "d")
	section <- tools[[2]](data = "d", section = "distribution, structure")
	withr::with_options(list(OutDec = ","), {
		expect_identical(tools[[1]](data = "d"), out)
		expect_identical(tools[[2]](data = "d", section = "distribution, structure"), section)
	})
	expect_match(out, "Data: d", fixed = TRUE)
	`odd name` <- d
	out <- agent_tools(envir = environment())[[1]](data = "odd name")
	expect_match(out, "Data: `odd name`", fixed = TRUE)
})

test_that("a non-data-frame object in envir is refused, not read as a path", {
	x <- 1:3
	tools <- agent_tools(envir = environment(), root = fixture_dir)
	expect_error(tools[[1]](data = "x"), "x is not a data frame.", fixed = TRUE)
})

test_that("paths outside the root, URLs and unknown types are refused", {
	root <- file.path(tempdir(), "de-root")
	dir.create(root, showWarnings = FALSE)
	outside <- file.path(tempdir(), "de-outside.csv")
	file.copy(file.path(fixture_dir, "sales.csv"), outside, overwrite = TRUE)
	file.copy(file.path(fixture_dir, "sales.csv"), file.path(root, "in.csv"), overwrite = TRUE)
	writeLines("x", file.path(root, "a.xlsx"))
	tools <- agent_tools(root = root)
	expect_match(tools[[1]](data = "in.csv"), "fread", fixed = TRUE)
	expect_error(tools[[1]](data = "../de-outside.csv"), "outside the allowed folder", fixed = TRUE)
	expect_error(tools[[1]](data = outside), "outside the allowed folder", fixed = TRUE)
	expect_error(tools[[1]](data = "https://x/y.csv"), "URLs are not supported; download the file first.", fixed = TRUE)
	expect_error(tools[[1]](data = "a.xlsx"), "Unsupported file type: .xlsx. Use CSV, TSV or Parquet.", fixed = TRUE)
	expect_error(tools[[1]](data = "missing.csv"))
	expect_error(tools[[1]](data = "/etc/hosts"), "outside the allowed folder", fixed = TRUE)
})

test_that("a sibling folder sharing the root's prefix is outside", {
	base <- file.path(tempdir(), "de-prefix")
	dir.create(file.path(base, "data"), recursive = TRUE, showWarnings = FALSE)
	dir.create(file.path(base, "data2"), showWarnings = FALSE)
	file.copy(file.path(fixture_dir, "sales.csv"), file.path(base, "data2", "s.csv"), overwrite = TRUE)
	tools <- agent_tools(root = file.path(base, "data"))
	expect_error(tools[[1]](data = file.path(base, "data2", "s.csv")), "outside the allowed folder", fixed = TRUE)
})

test_that("a symlink inside root pointing outside is refused", {
	skip_on_os("windows")
	root <- file.path(tempdir(), "de-link-root")
	dir.create(root, showWarnings = FALSE)
	outside <- file.path(tempdir(), "de-link-outside.csv")
	file.copy(file.path(fixture_dir, "sales.csv"), outside, overwrite = TRUE)
	link <- file.path(root, "link.csv")
	unlink(link)
	skip_if_not(file.symlink(outside, link))
	expect_error(agent_tools(root = root)[[1]](data = "link.csv"), "outside the allowed folder", fixed = TRUE)
})

test_that("Parquet is read when nanoparquet is installed", {
	skip_if_not_installed("nanoparquet")
	root <- file.path(tempdir(), "de-parquet")
	dir.create(root, showWarnings = FALSE)
	nanoparquet::write_parquet(data.table::fread(file.path(fixture_dir, "sales.csv")), file.path(root, "sales.parquet"))
	out <- agent_tools(root = root)[[1]](data = "sales.parquet")
	expect_match(out, "\n(Data: |Setup: d <- )nanoparquet::read_parquet\\(\"")
})

test_that("the root comes from the option and is fixed when agent_tools() is called", {
	withr::local_options(DataExplorer.agent_root = fixture_dir)
	tools <- agent_tools()
	withr::local_options(DataExplorer.agent_root = tempdir())
	expect_match(tools[[1]](data = "sales.csv"), "fread", fixed = TRUE)
})

test_that("outside paths are refused before existence is reported", {
	root <- file.path(tempdir(), "de-probe-root")
	dir.create(file.path(root, "sub"), recursive = TRUE, showWarnings = FALSE)
	tools <- agent_tools(root = root)
	expect_error(tools[[1]](data = file.path(tempdir(), "no-such-file.csv")), "outside the allowed folder", fixed = TRUE)
	expect_error(tools[[1]](data = "../no-such-file.csv"), "outside the allowed folder", fixed = TRUE)
	expect_error(tools[[1]](data = "/no/such/dir/x.csv"), "outside the allowed folder", fixed = TRUE)
	expect_error(tools[[1]](data = "sub/../../no-such-file.csv"), "outside the allowed folder", fixed = TRUE)
	expect_error(tools[[1]](data = "no-such-file.csv"), "File not found: no-such-file.csv", fixed = TRUE)
})

test_that("a missing ellmer package is named", {
	local_mocked_bindings(.has_package = function(pkg) FALSE)
	expect_error(
		agent_tools(),
		"agent_tools() needs the ellmer package: install.packages(\"ellmer\")",
		fixed = TRUE
	)
})

test_that("a missing nanoparquet package is named", {
	root <- file.path(tempdir(), "de-parquet-missing")
	dir.create(root, showWarnings = FALSE)
	writeLines("x", file.path(root, "s.parquet"))
	tools <- agent_tools(root = root)
	local_mocked_bindings(.has_package = function(pkg) pkg != "nanoparquet")
	expect_error(
		tools[[1]](data = "s.parquet"),
		"Reading Parquet needs the nanoparquet package: install.packages(\"nanoparquet\")",
		fixed = TRUE
	)
})

test_that("paths are resolved as the operating system does", {
	skip_on_os("windows")
	base <- file.path(tempdir(), "de-os")
	unlink(base, recursive = TRUE)
	root <- file.path(base, "root")
	outdir <- file.path(base, "outside")
	dir.create(file.path(root, "sub", "x"), recursive = TRUE)
	dir.create(outdir)
	file.copy(file.path(fixture_dir, "sales.csv"), file.path(outdir, "secret.csv"))
	file.copy(file.path(fixture_dir, "sales.csv"), file.path(root, "my sales.csv"))
	skip_if_not(file.symlink(file.path(outdir, "secret.csv"), file.path(root, "flink.csv")))
	skip_if_not(file.symlink(outdir, file.path(root, "dlink")))
	skip_if_not(file.symlink(root, file.path(base, "rootlink")))
	tools <- agent_tools(root = root)
	outside <- "outside the allowed folder"
	for (p in c("flink.csv", "sub/../flink.csv", "dlink/secret.csv")) {
		expect_error(tools[[1]](data = p), outside, fixed = TRUE, label = p)
	}
	# nothing is learnt about what lies outside
	for (p in c("../x", "sub/../../x", "dlink/nodir/x.csv", "dlink/odir/missing.csv", "dlink/missing.csv")) {
		expect_error(tools[[1]](data = p), outside, fixed = TRUE, label = p)
	}
	# a ".." over a missing folder is a missing file, as the operating system sees it, and is never read
	for (p in c("zzz/../flink.csv", "sub/zzz/../../flink.csv", "zzz/../dlink/secret.csv")) {
		expect_error(tools[[1]](data = p), "File not found", fixed = TRUE, label = p)
	}
	expect_error(tools[[2]](data = "nope/../flink.csv", section = "overview"), "File not found", fixed = TRUE)
	# missing under root, or reached over a missing folder that stays inside
	expect_error(tools[[1]](data = "zzz/../nothing.csv"), "File not found", fixed = TRUE)
	expect_error(tools[[1]](data = "sub/x/missing.csv"), "File not found", fixed = TRUE)
	# root given through a symlink
	linked <- agent_tools(root = file.path(base, "rootlink"))
	expect_error(linked[[1]](data = "sub/x/missing.csv"), "File not found", fixed = TRUE)
	expect_error(linked[[1]](data = "dlink/nodir/x.csv"), outside, fixed = TRUE)
	# the path printed is the path read, and a name with a space is only ever a file
	out <- linked[[1]](data = "my sales.csv")
	expect_match(out, paste0("data.table::fread(file = \"", normalizePath(root, winslash = "/"), "/my sales.csv\")"), fixed = TRUE)
	out <- tools[[1]](data = "sub/../my sales.csv")
	expect_match(out, "/root/my sales.csv\")", fixed = TRUE)
})

test_that("profile_section gives several sections, with the goal and values passed through", {
	set.seed(5)
	d <- data.frame(x1 = stats::rnorm(200), x2 = stats::rnorm(200), g = sample(c("a", "b", "c"), 200, TRUE))
	d$y <- 2 * d$x1 + stats::rnorm(200)
	tools <- agent_tools(envir = environment(), root = fixture_dir)
	out <- tools[[2]](data = "d", section = "predict, baseline", response = "y", goal = "predict")
	lines <- strsplit(out, "\n", fixed = TRUE)[[1]]
	expect_true(all(c("== predict ==", "== baseline ==") %in% lines))
	expect_lt(match("== predict ==", lines), match("== baseline ==", lines))
	expect_true(any(grepl("importance", lines, fixed = TRUE)))
	## The goal is passed: without it, the cluster section has no numbers
	out <- tools[[2]](data = "d", section = "cluster,forecast", goal = "cluster")
	lines <- strsplit(out, "\n", fixed = TRUE)[[1]]
	expect_true("== cluster ==" %in% lines)
	expect_true("No numbers for section forecast." %in% lines)
	expect_identical(tools[[2]](data = "d", section = "cluster"), "No numbers for section cluster.")
	## values = FALSE leaves out the columns holding values
	expect_false(grepl("top_level", tools[[2]](data = "d", section = "categories", values = FALSE), fixed = TRUE))
	expect_true(grepl("top_level", tools[[2]](data = "d", section = "categories"), fixed = TRUE))
	expect_error(tools[[2]](data = "d", section = "overview, nope"), "Unknown section: nope")
})

test_that("profile_section prints every row, whatever max.print is", {
	d <- data.frame(a = seq_len(300), b = stats::rnorm(300))
	tools <- agent_tools(envir = environment(), root = fixture_dir)
	withr::local_options(max.print = 10)
	lines <- strsplit(tools[[2]](data = "d", section = "structure, distribution"), "\n", fixed = TRUE)[[1]]
	expect_false(any(grepl("max.print", lines, fixed = TRUE)))
	expect_equal(getOption("max.print"), 10)
})

test_that("profile_section cuts long correlation and pca tables, and says so under each", {
	set.seed(7)
	d <- as.data.frame(matrix(stats::rnorm(20 * 100), 100, 20))
	tools <- agent_tools(envir = environment(), root = fixture_dir)
	run <- function(...) strsplit(tools[[2]](data = "d", ...), "\n", fixed = TRUE)[[1]]
	lines <- run(section = "correlation")
	expect_length(lines, 52L)
	expect_identical(lines[52], "Showing the strongest 50 of 190 rows; pass a larger n for more.")
	expect_identical(run(section = "correlation", n = NULL), lines)
	expect_length(run(section = "correlation", n = 200L), 191L)
	expect_length(run(section = "correlation", n = 190L), 191L)
	total <- nrow(agent_section(d, "pca"))
	expect_false(any(grepl("Showing", run(section = "pca", n = total), fixed = TRUE)))
	lines <- run(section = "pca", n = total - 1L)
	expect_identical(lines[length(lines)], paste0("Showing the strongest ", total - 1L, " of ", total, " rows; pass a larger n for more."))
	lines <- run(section = "correlation,overview,pca", n = 3L)
	expect_identical(sum(grepl("^Showing the strongest 3 of [0-9]+ rows; pass a larger n for more\\.$", lines)), 2L)
	expect_identical(lines[match("== overview ==", lines) - 2L], "Showing the strongest 3 of 190 rows; pass a larger n for more.")
	expect_false(any(grepl("Showing", run(section = "overview", n = 1L), fixed = TRUE)))
	expect_error(tools[[2]](data = "d", section = "correlation", n = 0L), "`n` must be a positive number.", fixed = TRUE)
})

## The file functions .agent_data() reaches while finding `data`, and the error it ends with
file_calls <- function(data, root) {
	calls <- character()
	record <- function(name) function(...) {
		calls <<- c(calls, name)
		stop("touched the file system")
	}
	message <- local({
		local_mocked_bindings(
			file.exists = record("file.exists"), dir.exists = record("dir.exists"), file.info = record("file.info"),
			normalizePath = record("normalizePath"), path.expand = record("path.expand"),
			Sys.readlink = record("Sys.readlink"), .package = "base"
		)
		tryCatch(.agent_data(data, NULL, root), error = conditionMessage)
	})
	list(calls = calls, message = message)
}

test_that("a network path is refused before anything looks it up", {
	real <- normalizePath(fixture_dir, winslash = "/", mustWork = TRUE)
	tools <- agent_tools(root = real)
	## A root as Windows writes it, which need not exist: nothing is looked up
	for (root in c(real, "C:/de/fixtures")) {
		paths <- c(
			"//host/share/x.csv", "\\\\host\\share\\x.csv", "/\\host\\share\\x.csv", "\\/host/share/x.csv",
			"//", "\\\\?\\C:\\x.csv", paste0("//", sub("^/", "", root), "/sales.csv"),
			"\\??\\C:\\x.csv", "\\??\\UNC\\host\\share\\x.csv", "/??/UNC/host/share/x.csv", "\\??/C:/x.csv"
		)
		for (p in paths) {
			out <- file_calls(p, root)
			expect_identical(out$calls, character(), label = p)
			expect_match(out$message, "Path is outside the allowed folder", fixed = TRUE, label = p)
		}
	}
	for (p in paths) expect_error(tools[[1]](data = p), "outside the allowed folder", fixed = TRUE, label = p)
})

test_that("under a network root, only paths that lie under it as text are looked up", {
	for (root in c("//host/share", "//host/share/", "\\\\host/share", "\\\\host\\share")) {
		for (p in c("//host/share/x.csv", "\\\\host\\share\\sub\\x.csv", "/\\host/share/x.csv", "\\/host\\share/a..b.csv")) {
			expect_identical(file_calls(p, root)$calls, "file.exists", label = p)
		}
		for (p in c(
			"//host/other/x.csv", "//other/share/x.csv", "//host/shared/x.csv", "//host/share",
			"//host/share/../other/x.csv", "\\\\host\\share\\..\\other\\x.csv", "//host/share/sub/.."
		)) {
			out <- file_calls(p, root)
			expect_identical(out$calls, character(), label = p)
			expect_match(out$message, "Path is outside the allowed folder", fixed = TRUE, label = p)
		}
	}
})

## A CSV file of `lines` in a folder of its own
csv_root <- function(lines, env = parent.frame()) {
	root <- withr::local_tempdir(.local_envir = env)
	writeLines(lines, file.path(root, "f.csv"), useBytes = TRUE)
	root
}

## Rows of a table with columns a, b and c, after its header
csv_rows <- function(n) c("a,b,c", paste(seq_len(n), seq_len(n) %% 7, rep_len(c("u", "v", "w"), n), sep = ","))

test_that("both tools say first that only part of a file was read, without quoting it", {
	lines <- csv_rows(1000)
	lines[301] <- "300,secretval,x,extra,more"
	root <- csv_root(lines)
	tools <- agent_tools(root = root)
	note <- "Only part of the file was read: reading stopped at line 301, so the rows after it are missing."
	for (values in c(TRUE, FALSE)) {
		expect_no_warning(profile <- tools[[1]](data = "f.csv", values = values))
		expect_no_warning(one <- tools[[2]](data = "f.csv", section = "overview", values = values))
		expect_no_warning(two <- tools[[2]](data = "f.csv", section = "overview,missing", values = values))
		for (out in c(profile, one, two)) {
			expect_identical(strsplit(out, "\n", fixed = TRUE)[[1]][1:2], c(note, ""))
			expect_false(grepl("secretval|extra|<<", out))
		}
	}
	expect_match(profile, "299 rows x 3 columns", fixed = TRUE)
	## A file read whole has no such line
	root <- csv_root(csv_rows(1000))
	expect_match(agent_tools(root = root)[[1]](data = "f.csv"), "^DataExplorer findings")
})

test_that("other warnings of the reader are quoted only when they cannot hold data", {
	first <- function(lines) {
		root <- csv_root(lines)
		expect_no_warning(out <- agent_tools(root = root)[[1]](data = "f.csv"))
		expect_false(grepl("secret", out, fixed = TRUE))
		strsplit(out, "\n", fixed = TRUE)[[1]][1]
	}
	expect_match(first(c("a,b", csv_rows(200)[-1])), "^The file was read with a warning: Detected 2 column names but the data has 3 columns")
	## Any reader, and a text it does not know
	said <- .with_read_note({
		warning("Unknown: secret")
		warning("Unknown: secret 2")
		1
	})
	expect_identical(said, list(value = 1, note = "The file was read with a warning; read it in R to see it."))
	expect_identical(.with_read_note(2), list(value = 2, note = NULL))
	## About a call before this one, not about the file
	before <- "Previous fread() session was not cleaned up properly. Cleaned up ok at the beginning of this fread() call."
	expect_null(.with_read_note(warning(before))$note)
})

test_that("a last line that the reader left out counts as a file read in part", {
	note <- "Only part of the file was read: its last line was left out, as it does not fit the columns."
	for (last in c("total secret", "201,secret", "201,1,secret,2,3", "Total g\xe9n\xe9ral secret")) {
		tools <- agent_tools(root = csv_root(c(csv_rows(200), last)))
		expect_no_warning(profile <- tools[[1]](data = "f.csv"))
		expect_no_warning(section <- tools[[2]](data = "f.csv", section = "overview"))
		for (out in c(profile, section)) {
			expect_identical(strsplit(out, "\n", fixed = TRUE)[[1]][1:2], c(note, ""))
			expect_false(grepl("secret|<<", out))
		}
		expect_match(profile, "200 rows x 3 columns", fixed = TRUE)
	}
})

test_that("a row that is not UTF-8 stops neither tool, and is not quoted in a warning", {
	lines <- csv_rows(1000)
	lines[301] <- "300,secret caf\xe9,x,extra"
	tools <- agent_tools(root = csv_root(lines))
	expect_no_warning(profile <- tools[[1]](data = "f.csv"))
	expect_no_warning(section <- tools[[2]](data = "f.csv", section = "overview"))
	for (out in c(profile, section)) {
		expect_match(out, "^Only part of the file was read: reading stopped at line 301, so the rows after it are missing\\.\n\n")
		expect_false(grepl("secret", out, fixed = TRUE))
	}
	expect_match(profile, "299 rows x 3 columns", fixed = TRUE)
	## A text that .with_read_note does not know
	expect_no_warning(said <- .with_read_note({
		warning("Unknown: caf\xe9 3")
		1
	}))
	expect_identical(said$note, "The file was read with a warning; read it in R to see it.")
	## In a session whose locale has no such characters
	withr::local_locale(LC_CTYPE = "C")
	expect_no_warning(out <- tools[[1]](data = "f.csv"))
	expect_match(out, "^Only part of the file was read: reading stopped at line 301, ")
})

test_that("the line about the file stays when the text reaches its limit", {
	n <- 400
	d <- as.data.frame(lapply(stats::setNames(nm = paste0("a_long_name_of_column_number_", 1:80)), function(i) {
		x <- rep(1:20, length.out = n) + (seq_len(n) == 7) * 1e6
		x[seq_len(n) %% 3 == 0] <- NA
		x
	}))
	root <- withr::local_tempdir()
	data.table::fwrite(d, file.path(root, "f.csv"))
	lines <- readLines(file.path(root, "f.csv"))
	lines[391] <- paste0(lines[391], ",1,2")
	writeLines(lines, file.path(root, "f.csv"))
	out <- agent_tools(root = root)[[1]](data = "f.csv")
	expect_match(out, "^Only part of the file was read: reading stopped at line 391, ")
	expect_match(out, "did not fit above", fixed = TRUE)
	expect_lte(nchar(out) + 1L, .agent_thresholds$max_chars)
})

test_that("a warning while reading Parquet is said in the same way", {
	skip_if_not_installed("nanoparquet")
	root <- withr::local_tempdir()
	nanoparquet::write_parquet(data.frame(a = 1:30, b = 30:1), file.path(root, "f.parquet"))
	local_mocked_bindings(read_parquet = function(file) {
		warning("secret")
		data.frame(a = 1:30, b = 30:1)
	}, .package = "nanoparquet")
	expect_no_warning(out <- agent_tools(root = root)[[1]](data = "f.parquet"))
	expect_match(out, "^The file was read with a warning; read it in R to see it\\.\n\nDataExplorer findings")
})

test_that("the tools' descriptions say that such a line exists", {
	for (tool in agent_tools()) expect_match(S7::prop(tool, "description"), "only part of the file was read", fixed = TRUE)
})

test_that("the line about the file does not depend on the session's language", {
	lines <- csv_rows(100)
	lines[51] <- "50,secret,x,extra"
	root <- csv_root(lines)
	tools <- agent_tools(root = root)
	withr::local_envvar(LANGUAGE = "fr")
	if (getRversion() >= "4.2.0") bindtextdomain(NULL)
	expect_match(tools[[1]](data = "f.csv"), "^Only part of the file was read: reading stopped at line 51, ")
	expect_identical(Sys.getenv("LANGUAGE"), "fr")
	withr::local_envvar(LANGUAGE = NA)
	tools[[1]](data = "f.csv")
	expect_identical(Sys.getenv("LANGUAGE", NA), NA_character_)
})
