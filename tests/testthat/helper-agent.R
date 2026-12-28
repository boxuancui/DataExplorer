## Open a graphics device that leaves no file and closes when the caller ends. pdf(NULL) cannot draw text outside
## Latin-1, such as Chinese, which `R CMD check --as-cran` makes an error; png() can. A test that draws such text needs
## skip_if_not(capabilities("png")).
local_device <- function(env = parent.frame()) {
	if (capabilities("png")) {
		grDevices::png(withr::local_tempfile(fileext = ".png", .local_envir = env))
	} else {
		grDevices::pdf(NULL)
	}
	withr::defer(grDevices::dev.off(), envir = env)
}

## Run every call of a report on `d` (written against the expression "d"), with no graphics file. `...` goes to
## agent_report(); `quiet = FALSE` lets the calls' warnings and messages through, so they show in the test results.
expect_calls_run <- function(d, ..., quiet = TRUE) {
	r <- agent_report(d, max_findings = 100L, data_expr = "d", ...)
	calls <- r$findings$call[!is.na(r$findings$call)]
	local_device()
	for (call in calls) {
		run <- function() eval(parse(text = call), list(d = d))
		if (quiet) expect_no_error(suppressWarnings(suppressMessages(run()))) else expect_no_error(run())
	}
	invisible(calls)
}

## Findings of one rule, from a report on `d`
rule_findings <- function(d, rule_id, ...) {
	f <- agent_report(d, max_findings = 100L, data_expr = "d", ...)$findings
	f[which(f$rule == rule_id)]
}

## Findings of one rule in the report `r`
rule_of <- function(r, wanted) r$findings[r$findings$rule == wanted]

## Run lines of R code in a new R process whose locale is C, with the package under test loaded from where this session loaded
## it: the source tree with pkgload, or the installed copy under R CMD check. `code` leaves its result in `out`.
in_c_locale <- function(code, env = parent.frame()) {
	pkg_path <- getNamespaceInfo(asNamespace("DataExplorer"), "path")
	from_source <- !dir.exists(file.path(pkg_path, "Meta"))
	if (from_source) skip_if_not_installed("pkgload")
	dir <- withr::local_tempdir(.local_envir = env)
	script <- file.path(dir, "child.R")
	out_file <- file.path(dir, "out.rds")
	writeLines(c(
		"args <- commandArgs(TRUE)",
		if (from_source) "pkgload::load_all(args[1], quiet = TRUE, helpers = FALSE)" else "library(DataExplorer, lib.loc = dirname(args[1]))",
		code,
		"saveRDS(list(utf8 = l10n_info()[['UTF-8']], out = out), args[2])"
	), script)
	withr::local_envvar(c(
		R_TESTS = NA, R_LIBS = paste(.libPaths(), collapse = .Platform$path.sep), LC_ALL = "C", LANG = "C"
	))
	output <- suppressWarnings(system2(
		file.path(R.home("bin"), "Rscript"), shQuote(c("--vanilla", script, pkg_path, out_file)), stdout = TRUE, stderr = TRUE
	))
	expect(file.exists(out_file), paste(c("The R subprocess failed:", output), collapse = "\n"))
	result <- readRDS(out_file)
	skip_if(result$utf8, "R has a UTF-8 locale here even with LC_ALL=C")
	result$out
}
