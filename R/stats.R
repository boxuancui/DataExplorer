#' Create a statistics object
#'
#' The statistics of one report section, computed without drawing anything: plot functions draw them,
#' and other readers (such as the report planner) can use the same numbers.
#' @param section name of the section, e.g. "bar".
#' @param tables a named list of data.tables (or matrices, or lists of data.tables).
#' @param notes character vector of notes, each the exact text of the message or warning the plot function emits.
#' @param skipped \code{NULL}, or the reason the section was skipped.
#' @return an object of class \code{de_stats}: a list with \code{section}, \code{tables}, \code{notes} and \code{skipped}.
#' Stops, with \code{validate_de_stats}'s error, when the object would be malformed.
#' @noRd
new_de_stats <- function(section, tables = list(), notes = character(), skipped = NULL) {
	x <- structure(list(section = section, tables = tables, notes = notes, skipped = skipped), class = "de_stats")
	validate_de_stats(x)
	x
}

#' Validate a statistics object
#'
#' @param x object to check.
#' @return \code{x}, invisibly; stops if \code{x} is not a well-formed \code{de_stats} object.
#' @noRd
validate_de_stats <- function(x) {
	if (!inherits(x, "de_stats")) stop("`x` must be a de_stats object.")
	if (!is.character(x$section) || length(x$section) != 1L || is.na(x$section)) {
		stop("`section` must be a single string.")
	}
	tables <- x$tables
	if (!is.list(tables) || is.data.frame(tables)) stop("`tables` must be a list.")
	if (length(tables) && (is.null(names(tables)) || any(!nzchar(names(tables))))) {
		stop("`tables` must be named.")
	}
	is_tables <- function(t) .is_table(t) || (is.list(t) && all(vapply(t, .is_table, TRUE)))
	if (!all(vapply(tables, is_tables, TRUE))) {
		stop("`tables` must contain data frames, matrices or lists of them.")
	}
	if (!is.character(x$notes)) stop("`notes` must be a character vector.")
	if (!is.null(x$skipped) && (!is.character(x$skipped) || length(x$skipped) != 1L)) {
		stop("`skipped` must be NULL or a single string.")
	}
	invisible(x)
}

#' Is it a table?
#' @param t object to check.
#' @return \code{TRUE} for a data frame or a matrix.
#' @noRd
.is_table <- function(t) is.data.frame(t) || is.matrix(t)

#' Format and print statistics
#'
#' Show the section, the dimensions of each table, the notes and the reason for skipping, if any.
#' @param x a \code{de_stats} object.
#' @param \dots ignored.
#' @return \code{format} returns a character vector, one element per line; \code{print} returns \code{x} invisibly.
#' @noRd
#' @export
format.de_stats <- function(x, ...) {
	dims <- function(t) paste0(nrow(t), " x ", ncol(t))
	tables <- vapply(names(x$tables), function(nm) {
		t <- x$tables[[nm]]
		paste0("  ", nm, ": ", if (.is_table(t)) dims(t) else paste(vapply(t, dims, ""), collapse = ", "))
	}, "", USE.NAMES = FALSE)
	notes <- unlist(lapply(x$notes, function(note) {
		lines <- strsplit(note, "\n", fixed = TRUE)[[1]]
		c(paste0("  note: ", lines[1]), paste0("        ", lines[-1]))
	}))
	skipped <- if (!is.null(x$skipped)) paste0("  skipped: ", x$skipped)
	c(paste0("<de_stats: ", x$section, ">"), tables, notes, skipped)
}

#' Print statistics
#' @noRd
#' @export
print.de_stats <- function(x, ...) {
	cat(format(x, ...), sep = "\n")
	invisible(x)
}

#' Skip a section
#'
#' Signal that a section cannot run on this data, with the message its plot function has always given.
#' Callers can catch the condition by its class, \code{dataexplorer_skip}; it also carries the section and the
#' notes recorded before the skip.
#' @param message the error message.
#' @param call the call to report, usually the plot function's.
#' @param section name of the section.
#' @param notes notes recorded so far.
#' @noRd
.stats_skip <- function(message, call = NULL, section = NA_character_, notes = character()) {
	stop(errorCondition(message, class = "dataexplorer_skip", call = call, section = section, notes = notes))
}

#' Skip a section with nothing left besides \code{by}
#'
#' \code{.stats_skip} with the message plot functions give when \code{by} was the only feature they could plot
#' (#226).
#' @param by name of the \code{by} feature.
#' @inheritParams .stats_skip
#' @noRd
.stats_skip_by <- function(by, call = NULL, section = NA_character_, notes = character()) {
	.stats_skip(paste0("No features left to plot after removing `", by, "`"), call, section, notes)
}

#' Statistics, or why they were skipped
#'
#' Evaluate statistics; when the section is skipped, return statistics that say why, with the notes recorded
#' before the skip. Other errors are not caught.
#' @param expr expression computing statistics.
#' @param section name of the section.
#' @return a \code{de_stats} object.
#' @noRd
.stats_or_skip <- function(expr, section) {
	tryCatch(expr, dataexplorer_skip = function(e) {
		new_de_stats(section, notes = e$notes, skipped = conditionMessage(e))
	})
}

#' Record a note
#'
#' Signal a note where it arises, so that a plot function can emit it as a message or warning in the order it
#' always has (also when an error follows it). Without a handler nothing is shown.
#' @param text the exact text of the message (without its final newline) or warning.
#' @param type "message" or "warning".
#' @return \code{text}, to be kept in the notes of the statistics.
#' @noRd
.stats_note <- function(text, type = c("message", "warning")) {
	type <- match.arg(type)
	note <- structure(class = c("dataexplorer_note", "condition"), list(message = text, call = NULL, type = type))
	withRestarts(signalCondition(note), muffleNote = function() NULL)
	text
}

#' Emit notes as messages and warnings
#'
#' Evaluate \code{expr}, emitting each note it records as the message or warning plot functions have always given.
#' @param expr expression computing statistics.
#' @param call the plot function's call, which its messages and warnings carry.
#' @return the value of \code{expr}.
#' @noRd
.with_notes <- function(expr, call) {
	withCallingHandlers(expr, dataexplorer_note = function(note) {
		if (identical(note$type, "warning")) {
			warning(simpleWarning(note$message, call))
		} else {
			message(simpleMessage(paste0(note$message, "\n"), call))
		}
		invokeRestart("muffleNote")
	})
}
