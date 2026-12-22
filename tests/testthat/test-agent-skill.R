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
		"## 2. Get the data", "## 3. Pick the goal", "## 4. Run the report", "## 5. Interpret the findings",
		"## 6. Build the HTML report", "## 7. Reply", "## 8. Sandboxed apps"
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
