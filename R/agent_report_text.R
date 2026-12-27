## The agent report as text

#' Format and print an agent report
#'
#' The text agents read: the line about a file read with a warning, the note, the header, the labels of the columns the findings are about, the findings, the
#' skipped sections, the sections with nothing notable and the Full details block (\code{.format_full_details}). When
#' the text would be longer than \code{.agent_thresholds$max_chars} characters (counting a newline per line), findings are kept
#' in rank order as long as each still fits with the block, and those left out are counted with those beyond
#' \code{max_findings}. A finding summing up the rest of a rule's is kept only with all of that rule's others: alone, "13 more
#' columns" would be more than nothing. Findings keep their rank's number. Labels are printed only in the room the findings leave.
#' @param x a \code{de_agent_report} object.
#' @param \dots ignored.
#' @return \code{format} returns a character vector, one element per line; \code{print} returns \code{x}
#' invisibly.
#' @noRd
#' @export
format.de_agent_report <- function(x, ...) .with_point(.report_lines(x))

#' The lines of a report
#' @param x a \code{de_agent_report}.
#' @return a character vector.
#' @noRd
.report_lines <- function(x) {
	h <- x$header
	f <- x$findings
	n <- nrow(f)
	header <- c(
		if (!is.null(h$long_expr)) {
			paste0("Data: ", h$data_expr, "  # stands for an expression of ", .count(h$long_expr),
			       " characters: assign the data to a name and pass that name as `data_expr`")
		} else if (isTRUE(h$unnamed)) {
			paste0("Data: ", h$data_expr, "  # the data was not given by a name: replace `data` in the lines below by the name of your data, ",
			       "or give that name as `data_expr`")
		} else if (is.null(h$setup)) {
			paste0("Data: ", h$data_expr)
		},
		if (!is.null(h$setup)) paste0("Setup: ", h$setup, "  # run this before any Call line"),
		paste0(.n_of(h$rows, "row"), " x ", .n_of(h$columns, "column"), ": ", .format_kinds(h$kinds)),
		.format_units(x),
		paste0("Response: ", if (is.null(h$response)) "none" else h$response),
		paste0("Goal: ", h$goal, if (h$goal_assumed) " (assumed)"),
		if (!is.null(h$sampled)) {
			paste0("Sampled: ", .count(h$sampled$rows_used), " of ", .count(h$sampled$rows_total), " rows (seed ",
			       h$sampled$seed, ")")
		}
	)
	finding_lines <- lapply(seq_len(n), function(i) {
		c(
			paste0(i, ". [", f$section[i], "] ", f$statement[i]),
			if (length(f$evidence[[i]])) paste0("   Evidence: ", .format_evidence(f$evidence[[i]])),
			if (!is.na(f$call[i])) paste0("   Call: ", f$call[i])
		)
	})
	skipped <- if (nrow(x$skipped)) c("Skipped sections:", paste0("- ", x$skipped$section, ": ", x$skipped$reason))
	nothing <- setdiff(x$checked, x$covered)
	quiet <- c(
		if (length(nothing)) paste0("Checked, nothing notable: ", paste(nothing, collapse = ", ")),
		if (length(x$covered)) {
			paste0("Checked, nothing that findings of other sections do not say: ", paste(x$covered, collapse = ", "))
		}
	)
	## The text with the findings `kept` (by rank), the others counted as omitted, and the lines `labels`
	text <- function(kept, labels = NULL) {
		omitted <- x$omitted + n - length(kept)
		omitted_sections <- intersect(.agent_sections, c(x$omitted_sections, f$section[setdiff(seq_len(n), kept)]))
		findings <- c(paste0("Findings (", length(kept), " of ", n + x$omitted, ", most important first):"), unlist(finding_lines[kept]))
		full <- .format_full_details(x, omitted, omitted_sections)
		blocks <- list(h$read_note, x$note, header, if (length(labels)) c(.labels_header, labels), findings, skipped, quiet, full)
		blocks <- blocks[lengths(blocks) > 0L]
		## A name or a level with a line break must not pass for another line of the report. Calls hold none: deparsed names
		## write it as an escape, and data_expr is one line.
		.one_line(unlist(lapply(seq_along(blocks), function(i) c(if (i > 1L) "", blocks[[i]]))))
	}
	size <- function(lines) sum(nchar(lines)) + length(lines)
	fits <- function(lines) size(lines) <= .agent_thresholds$max_chars
	## Findings come first: labels get the room they leave, and the last named go first
	with_labels <- function(kept, out) {
		columns <- .labelled_columns(h$labels, f[kept], finding_lines[kept], .agent_thresholds$label_columns)
		lines <- .label_lines(h$labels[columns])
		block <- size(c("", .labels_header)) + cumsum(nchar(lines) + 1L)
		lines <- lines[size(out) + block <= .agent_thresholds$max_chars]
		if (length(lines)) text(kept, lines) else out
	}
	out <- text(seq_len(n))
	if (fits(out)) return(with_labels(seq_len(n), out))
	## In rank order, keep each finding that still fits; the text of the last one kept is the text. Rules cap their
	## findings, so there are at most a few hundred to try.
	kept <- integer()
	out <- text(kept)
	rule <- paste(f$section, f$rule)
	for (i in seq_len(n)) {
		## A rule's summary comes after its other findings
		if (f$id[i] %in% x$summaries && !all(which(rule[seq_len(i - 1L)] == rule[i]) %in% kept)) next
		candidate <- text(c(kept, i))
		if (fits(candidate)) {
			kept <- c(kept, i)
			out <- candidate
		}
	}
	with_labels(kept, out)
}

#' The line with the units of the time differences
#' @param x a \code{de_agent_report} object.
#' @return e.g. "Units: took in mins (time differences, read as numbers)", or \code{NULL} without any.
#' @noRd
.format_units <- function(x) {
	if (!length(x$header$units)) return(NULL)
	paste0(
		"Units: ", paste(.units_of(x$header$units), collapse = ", "), " (time differences, read as numbers",
		if (.many_units(x)) "; the distribution section has the unit of each", ")"
	)
}

#' Columns and their unit
#' @param units the units, named by column.
#' @return a string for each unit, e.g. "took and wait in mins".
#' @noRd
.units_of <- function(units) {
	by_unit <- split(names(units), factor(units, unique(units)))
	paste(vapply(by_unit, .some_names, ""), "in", names(by_unit))
}

#' Has a report more time differences in one unit than a line names, and a table with the unit of each?
#' @param x a \code{de_agent_report} object.
#' @noRd
.many_units <- function(x) NROW(x$sections$distribution) > 0L && any(table(x$header$units) > .agent_thresholds$names_shown)

#' The sections of each goal
#'
#' The sections whose numbers an agent needs for the goal, named in the Full details line.
#' @noRd
.agent_goal_sections <- list(
	explore = character(),
	predict = c("response", "predict", "baseline"),
	cluster = "cluster",
	forecast = c("forecast", "baseline")
)

#' The Full details block
#'
#' One \code{agent_section()} call for the goal's sections (and the likely targets when the goal was assumed), the
#' structure section when the data has labels (it has the longer ones, and line 2 says so), the distribution section when the
#' Units line cannot name every time difference, then the sections of
#' the findings left out, those with numbers, with the arguments that reproduce the report. When a correlation or pca
#' table listed has more than \code{.agent_thresholds$full_rows} rows, the call takes that many as \code{n}, and line 2 names
#' the tables it cuts.
#' @param x a \code{de_agent_report} object.
#' @param omitted the number of findings left out.
#' @param omitted_sections their sections.
#' @return the block's lines, or \code{NULL} when it names no section.
#' @noRd
.format_full_details <- function(x, omitted, omitted_sections) {
	h <- x$header
	## The goal's sections in the goal's order, those of the labels and the units, then those of the findings left out in report order
	sections <- c(
		.agent_goal_sections[[h$goal]], if (isTRUE(h$goal_assumed)) "targets", if (length(h$labels)) "structure",
		if (.many_units(x)) "distribution"
	)
	sections <- unique(c(sections, intersect(.agent_sections, omitted_sections)))
	sections <- sections[vapply(sections, function(s) NROW(x$sections[[s]]) > 0L, TRUE)]
	if (!length(sections)) return(NULL)
	long <- intersect(.agent_long_sections, sections)
	most <- .agent_thresholds$full_rows
	cut <- long[vapply(long, function(s) nrow(x$sections[[s]]) > most, TRUE)]
	args <- c(h$given_data, deparse1(sections), h$call_args, if (length(cut)) paste0("n = ", most))
	c(
		paste0("Full details: DataExplorer::agent_section(", paste(args, collapse = ", "), ")"),
		paste0(
			"Run it before you suggest next steps. It prints ", if (length(cut)) "the numbers" else "every row",
			if (length(sections) == 1L) " of this section" else " of these sections",
			if ("baseline" %in% sections) {
				if (h$goal == "forecast") {
					", including the baseline's errors against each yardstick, what each part of the model adds and how it was set up"
				} else {
					", including the baseline's scores, every column's importance and the cleaning recipe"
				}
			},
			if (length(cut)) {
				paste0(
					"; ", paste(cut, collapse = " and "), if (length(cut) == 1L) " shows" else " show",
					" only the strongest rows (", if (isTRUE(h$tool)) "pass a larger n for more" else "n = Inf gives all", ")"
				)
			},
			if (length(h$labels)) "; structure has the longer labels",
			"."
		),
		if (omitted > 0L) {
			paste0(
				.n_of(omitted, "finding"), " did not fit above",
				if (!all(omitted_sections %in% sections)) {
					""
				} else if (omitted == 1L) {
					"; its section is included"
				} else {
					"; their sections are included"
				},
				"."
			)
		}
	)
}

#' Print an agent report
#' @noRd
#' @export
print.de_agent_report <- function(x, ...) {
	cat(format(x, ...), sep = "\n")
	invisible(x)
}
