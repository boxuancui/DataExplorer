#' Print or save the instructions for AI agents
#'
#' The instructions that tell an AI agent how to use DataExplorer end to end: check for R, get the data, pick the
#' goal, run \link{agent_report}, interpret the findings, build an HTML report with charts and reply. They come as
#' a skill (a \code{SKILL.md} file in the Agent Skills format) that coding agents such as Claude Code and Codex read.
#'
#' With \code{dir = NULL} the skill is printed. With \code{dir}, it is saved as \code{dataexplorer/SKILL.md} inside
#' \code{dir}, which must exist; \code{dataexplorer/} is created if needed, and an existing
#' \code{dataexplorer/SKILL.md} is overwritten. Nothing else is written, and nothing is written unless \code{dir}
#' is given.
#'
#' @param dir folder to save the skill into, e.g., a skills folder of an agent, or \code{NULL} to print it.
#' @return with \code{dir = NULL}, the skill's lines, invisibly; otherwise the path of the file written, invisibly.
#' @examples
#' agent_skill()
#'
#' dir <- tempfile()
#' dir.create(dir)
#' agent_skill(dir)
#' @seealso \link{agent_report}, \link{agent_tools}
#' @export
agent_skill <- function(dir = NULL) {
	text <- .agent_skill_text()
	if (is.null(dir)) {
		writeLines(text)
		return(invisible(text))
	}
	if (!(is.character(dir) && length(dir) == 1L && !is.na(dir) && dir.exists(dir))) {
		stop("`dir` does not exist: ", paste(format(dir), collapse = " "), call. = FALSE)
	}
	folder <- file.path(normalizePath(dir, winslash = "/"), "dataexplorer")
	if (!dir.exists(folder)) dir.create(folder)
	path <- file.path(folder, "SKILL.md")
	con <- file(path, "wb")
	on.exit(close(con))
	writeLines(enc2utf8(text), con, sep = "\n", useBytes = TRUE)
	invisible(path)
}

#' The text of the skill
#' @return a character vector, one element per line: the frontmatter, then the instructions.
#' @noRd
.agent_skill_text <- function() {
	description <- paste(
		"Use when asked to explore, profile, summarise or check a dataset (a CSV, TSV or Parquet file, an R data",
		"frame, or a dataset in an R package), to find what predicts a column, natural groups or trends over time,",
		"or to turn data into an HTML report with charts. Runs the DataExplorer R package and installs R if needed."
	)
	c("---", "name: dataexplorer", paste0("description: ", description), "---", "", .agent_instructions())
}

#' The instructions for AI agents
#' The note is for readers of a report, so it is left out here.
#' @return a character vector, one element per line, without the note block (markers and lines between them).
#' @noRd
.agent_instructions <- function() {
	lines <- .agent_file()
	note <- .note_lines(lines)
	start <- note[1L]
	lines <- lines[-note]
	## One empty line stays of those before and after it
	if (start > 1L && start <= length(lines) && !nzchar(lines[start - 1L]) && !nzchar(lines[start])) lines <- lines[-start]
	lines
}

#' How to present the findings
#'
#' The note printed first in the agent report: the lines of the instructions between the note markers.
#' @return a character vector, one element per line.
#' @noRd
.agent_note <- function() {
	lines <- .agent_file()
	note <- .note_lines(lines)
	lines[note[-c(1L, length(note))]]
}

#' Where the note is in the instructions
#' @param lines the instructions, one element per line.
#' @return the positions of its lines, the markers included.
#' @noRd
.note_lines <- function(lines) {
	start <- which(lines == "<!-- note:start -->")
	end <- which(lines == "<!-- note:end -->")
	if (length(start) != 1L || length(end) != 1L || end <= start + 1L) stop("The instructions have no note.")
	start:end
}

#' Read the instructions file
#' @return a character vector, one element per line.
#' @noRd
.agent_file <- function() {
	path <- system.file("agent", "instructions.md", package = "DataExplorer")
	if (!nzchar(path)) stop("The instructions file is missing from the installed package.")
	readLines(path, encoding = "UTF-8", warn = FALSE)
}
