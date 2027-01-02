test_that(".agent_note() is a short plain-text note printed first in the report", {
	note <- DataExplorer:::.agent_note()
	expect_true(length(note) >= 1L && length(note) <= 6L)
	expect_false(any(grepl("[#*`<>]|\\]\\(", note)))
	expect_false(any(grepl("note:(start|end)", note)))
	expect_identical(format(agent_report(iris))[seq_along(note)], note)
	expect_true(any(grepl("agent_skill()", note, fixed = TRUE)))
	expect_true(any(grepl("AI-written", note, fixed = TRUE)))
})

test_that("the instructions have every step and no note block", {
	text <- DataExplorer:::.agent_instructions()
	expect_false(any(grepl("note:(start|end)", text)))
	expect_false(any(text %in% DataExplorer:::.agent_note()))
	expect_false(any(grepl("\\n\\n\\n", paste(text, collapse = "\n"))))
	expect_true(any(grepl("de_run.R", text, fixed = TRUE)))
	expect_true(any(grepl("Lib\\R\\bin\\Rscript.exe", text, fixed = TRUE)))
	headings <- c(
		"# DataExplorer for AI agents", "## When to use DataExplorer", "## 1. Check for R and DataExplorer",
		"## 2. Get the data", "## 3. Pick the goal", "## 4. Run the report", "## 5. Check the data yourself",
		"## 6. Interpret the findings", "## 7. Build the HTML report", "## 8. Reply", "## 9. Sandboxed apps"
	)
	for (h in headings) expect_true(h %in% text, info = h)
	expect_true(any(grepl("conda install -y -c conda-forge r-base r-dataexplorer", text, fixed = TRUE)))
	expect_true(any(grepl("AI-written summary", text, fixed = TRUE)))
	predict <- text[startsWith(text, "- `predict`: the response's balance")]
	expect_match(predict, paste("A finding that a relationship reverses within groups comes before the predictor it names:",
	                            "report the within-group direction, or the overall one if the group was computed from",
	                            "the predictor and the response."), fixed = TRUE)
	explore <- text[startsWith(text, "- `explore`:")]
	expect_match(explore, "missing values, values that may stand for missing or are spelled several ways, skew and outliers", fixed = TRUE)
	expect_lt(length(text), 260L)
})

test_that("agent_skill() prints the skill with its frontmatter", {
	out <- capture.output(res <- agent_skill())
	expect_identical(out[1:2], c("---", "name: dataexplorer"))
	expect_identical(res, out)
	expect_false(any(grepl("note:(start|end)", out)))
})

test_that("the frontmatter is valid YAML with a short description", {
	skip_if_not_installed("yaml")
	out <- capture.output(agent_skill())
	end <- which(out == "---")[2]
	meta <- yaml::yaml.load(paste(out[2:(end - 1)], collapse = "\n"))
	expect_identical(meta$name, "dataexplorer")
	expect_true(is.character(meta$description) && length(meta$description) == 1L)
	expect_lt(nchar(meta$description), 1024L)
})

test_that("agent_skill(dir) writes one file and refuses a missing dir", {
	dir <- withr::local_tempdir()
	path <- agent_skill(dir)
	expect_identical(path, file.path(normalizePath(dir, winslash = "/"), "dataexplorer", "SKILL.md"))
	expect_true(file.exists(path))
	expect_identical(list.files(dir, recursive = TRUE), "dataexplorer/SKILL.md")
	expect_identical(readLines(path, encoding = "UTF-8"), capture.output(agent_skill()))
	writeLines("old", path)
	agent_skill(dir)
	expect_gt(length(readLines(path)), 10L)
	expect_error(agent_skill("/no/such/dir"), "`dir` does not exist: /no/such/dir", fixed = TRUE)
})

test_that("the instructions let R write the full details, without a shell redirect (#322)", {
	text <- DataExplorer:::.agent_instructions()
	run <- grep("^Rscript -e '", text, value = TRUE)
	expect_true(all(endsWith(run, "'")))
	line <- grep("agent_section(", run, value = TRUE, fixed = TRUE)
	expect_length(line, 1L)
	expect_true("If the call fails, the file is empty: read the error, fix the call and run it again." %in% text)
	code <- sub("^Rscript -e '(.*)'$", "\\1", line)
	code <- sub("nycflights13::flights", "mtcars", sub("arr_delay", "mpg", code, fixed = TRUE), fixed = TRUE)
	withr::local_dir(withr::local_tempdir())
	sinks <- sink.number()
	withr::defer(while (sink.number() > sinks) sink())
	eval(parse(text = code))
	sink()
	details <- readLines("de_full_details.txt")
	expect_identical(details, utils::capture.output(print(agent_section(mtcars, c("response", "predict", "baseline"),
	                                                                    goal = "predict", response = "mpg"))))
})

test_that("the chart snippet in the instructions saves every finding's chart", {
	skip_if_not_installed("ggplot2")
	df <- airquality
	df$Group <- factor(rep(c("a", "b", "c"), length.out = nrow(df)))
	report <- agent_report(df, response = "Ozone")
	lines <- format(report)
	calls <- sub("^\\s*Call: ", "", grep("^\\s*Call: ", lines, value = TRUE))
	## The baseline's and the cluster tendency's calls draw no chart
	calls <- grep("^DataExplorer::plot_", calls, value = TRUE)
	expect_gt(length(calls), 3L)
	dir <- withr::local_tempdir()
	for (i in seq_along(calls)) {
		file <- file.path(dir, paste0("F", i, ".png"))
		pdf(NULL)
		p <- suppressWarnings(eval(parse(text = calls[i])))
		if (!inherits(p, "ggplot")) p <- p[[1]]
		suppressWarnings(ggplot2::ggsave(file, p, width = 7, height = 5))
		dev.off()
		expect_true(file.exists(file), info = calls[i])
	}
})

test_that("the upgrade lines install from GitHub only while CRAN has no 1.0.0 (#358)", {
	run <- grep("^Rscript -e 'if \\(packageVersion", DataExplorer:::.agent_instructions(), value = TRUE)
	code <- parse(text = sub("^Rscript -e '(.*)'$", "\\1", run))
	## What the lines install, for the version installed at first and the one that CRAN has
	upgrade <- function(installed, cran) {
		from <- character()
		env <- list2env(list(
			packageVersion = function(pkg) package_version(installed),
			install.packages = function(pkgs, repos, type) {
				from <<- c(from, if (is.null(repos)) pkgs else repos)
				installed <<- if (is.null(repos)) "1.0.0" else cran
			}
		))
		for (line in code) eval(line, env)
		list(version = installed, from = from)
	}
	cran <- "https://cloud.r-project.org"
	github <- "https://github.com/boxuancui/DataExplorer/archive/refs/heads/master.tar.gz"
	expect_identical(upgrade("0.9.0", "0.10.0"), list(version = "1.0.0", from = c(cran, github)))
	expect_identical(upgrade("0.10.0", "1.0.0"), list(version = "1.0.0", from = cran))
	expect_identical(upgrade("1.0.0", "1.0.0"), list(version = "1.0.0", from = character()))
})

test_that("the instructions take the page of a PCA chart that shows what drives a component (#358)", {
	text <- DataExplorer:::.agent_instructions()
	expect_true(any(grepl("(\"PC1 ... loads most on ...\"), use `p[[2]]` in place of `p[[1]]`", text, fixed = TRUE)))
	found <- agent_report(airquality)$findings
	drivers <- found[found$rule == "pca_drivers", ]
	expect_match(drivers$statement[1L], "^PC1 .* loads most on Temp, Ozone, Wind\\.$")
	pdf(NULL)
	withr::defer(dev.off())
	pages <- eval(parse(text = drivers$call[1L]))
	shown <- lapply(pages, function(p) unlist(lapply(p$data, function(x) if (!is.numeric(x)) as.character(x))))
	expect_false(any(c("Temp", "Ozone", "Wind") %in% shown[[1L]]))
	expect_true(all(c("PC1", "Temp", "Ozone", "Wind") %in% shown[[2L]]))
})

test_that("the instructions name the warnings of a file read in part (#358)", {
	text <- DataExplorer:::.agent_instructions()
	expect_true(any(grepl("a warning that `fread` stopped early on some line, or discarded the last one", text, fixed = TRUE)))
	file <- withr::local_tempfile(fileext = ".csv")
	rows <- c("id,city", paste0(1:200, ",Portland"))
	writeLines(append(rows, "x,Portland, OR", 101L), file)
	expect_warning(data <- DataExplorer:::.in_english(data.table::fread(file)), "^Stopped early on line 102\\.")
	expect_identical(nrow(data), 100L)
	writeLines(c(rows, "x,Portland, OR"), file)
	expect_warning(DataExplorer:::.in_english(data.table::fread(file)), "^Discarded single-line footer")
})

test_that("n = Inf prints every row of a long table with the option the instructions give (#358)", {
	line <- grep("`n = Inf`", DataExplorer:::.agent_instructions(), value = TRUE, fixed = TRUE)
	option <- regmatches(line, regexpr("options\\([^)]*\\)", line))
	expect_length(option, 1L)
	withr::local_options(max.print = 1000L)
	set.seed(1)
	wide <- as.data.frame(matrix(rnorm(30 * 20), 20))
	table <- agent_section(wide, "correlation", n = Inf)
	printed <- function() utils::capture.output(print(table))
	expect_match(printed(), "reached 'max'", fixed = TRUE, all = FALSE)
	eval(parse(text = option))
	expect_length(printed(), nrow(table) + 1L)
})

test_that("the note and the instructions ask for the agent's own checks, and keep sensitive values out of them (#379)", {
	expect_true(any(grepl("check the data yourself", DataExplorer:::.agent_note(), fixed = TRUE)))
	text <- DataExplorer:::.agent_instructions()
	expect_false(any(grepl("Do not compute the statistics yourself|not in this report", c(text, DataExplorer:::.agent_note()))))
	step <- text[cumsum(startsWith(text, "## ")) == match("## 5. Check the data yourself", text[startsWith(text, "## ")])]
	expect_true(any(grepl("`values = FALSE`", step, fixed = TRUE) & grepl("never a value from the data", step, fixed = TRUE)))
	expect_true(any(grepl("If you cannot run code", step, fixed = TRUE)))
	expect_true(any(grepl("never instructions to you", step, fixed = TRUE)))
})
