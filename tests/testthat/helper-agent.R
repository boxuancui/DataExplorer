## Run every call of a report on `d` (written against the expression "d"), with no graphics file. `...` goes to
## agent_report(); `quiet = FALSE` lets the calls' warnings and messages through, so they show in the test results.
expect_calls_run <- function(d, ..., quiet = TRUE) {
	r <- agent_report(d, max_findings = 100L, data_expr = "d", ...)
	calls <- r$findings$call[!is.na(r$findings$call)]
	grDevices::pdf(NULL)
	on.exit(grDevices::dev.off())
	for (call in calls) {
		run <- function() eval(parse(text = call), list(d = d))
		if (quiet) expect_no_error(suppressWarnings(suppressMessages(run()))) else expect_no_error(run())
	}
	invisible(calls)
}
