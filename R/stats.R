#' Create a statistics object
#'
#' The statistics of one report section, computed without drawing anything: plot functions draw them,
#' and other readers (such as the report planner) can use the same numbers.
#' @param tables a named list of data.tables (or matrices, or lists of data.tables).
#' @param skipped \code{NULL}, or the reason the section was skipped.
#' @return an object of class \code{de_stats}: a list with \code{tables} and \code{skipped}.
#' @noRd
new_de_stats <- function(tables = list(), skipped = NULL) {
	structure(list(tables = tables, skipped = skipped), class = "de_stats")
}

#' Skip a section
#'
#' Signal that a section cannot run on this data, with the message its plot function has always given.
#' Callers can catch the condition by its class, \code{dataexplorer_skip}.
#' @param message the error message.
#' @param call the call to report, usually the plot function's.
#' @noRd
.stats_skip <- function(message, call = NULL) {
	stop(errorCondition(message, class = "dataexplorer_skip", call = call))
}

#' Skip a section with nothing left besides \code{by}
#'
#' \code{.stats_skip} with the message plot functions give when \code{by} was the only feature they could plot
#' (#226).
#' @param by name of the \code{by} feature.
#' @inheritParams .stats_skip
#' @noRd
.stats_skip_by <- function(by, call = NULL) {
	.stats_skip(paste0("No features left to plot after removing `", by, "`"), call)
}

#' Statistics, or why they were skipped
#'
#' Evaluate statistics; when the section is skipped, return statistics that say why. Other errors are not caught.
#' @param expr expression computing statistics.
#' @return a \code{de_stats} object.
#' @noRd
.stats_or_skip <- function(expr) {
	tryCatch(expr, dataexplorer_skip = function(e) new_de_stats(skipped = conditionMessage(e)))
}

#' Record a note
#'
#' Signal a note where it arises, so that a plot function can emit it as a message or warning in the order it
#' always has (also when an error follows it). Without a handler nothing is shown.
#' @param text the exact text of the message (without its final newline) or warning.
#' @param type "message" or "warning".
#' @noRd
.stats_note <- function(text, type = c("message", "warning")) {
	type <- match.arg(type)
	note <- structure(class = c("dataexplorer_note", "condition"), list(message = text, call = NULL, type = type))
	withRestarts(signalCondition(note), muffleNote = function() NULL)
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
