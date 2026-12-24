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
